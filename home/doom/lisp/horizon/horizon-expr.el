;;; horizon-expr.el --- Values that follow other values, without any code -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A lesson is data somebody else may have written: a model, or a stranger
;; who shared a course.  It still wants to be alive: a plot that follows a
;; slider, a hint that appears after the second miss, a total that adds up
;; what was typed.  This file is how, without ever running code that came
;; with a lesson.
;;
;; An expression is a number, a string, t, nil, or a list (WORD ARGUMENT...)
;; whose WORD is one of `horizon-expr-words'.  Nothing else can be said, so
;; nothing else can happen: no word reads a file, calls a command or loops
;; without end.  Work is counted, and an expression that would take more
;; than `horizon-expr-budget' steps stops with an error.
;;
;;   (state "speed")                  what the part named speed holds now
;;   (* 2 (state "speed"))
;;   (if (> (state "tries") 1) "Look at the units." "")
;;   (map "x" (range 0 10 1) (* (var "x") (var "x")))     0 1 4 9 ...
;;
;; In JSON an expression is written as an array with the word first,
;; ["*", 2, ["state", "speed"]], and `horizon-expr-from-json' reads it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar horizon-expr-budget 20000
  "How many steps one expression may take before it is stopped.")

(defvar horizon-expr--left 0 "Steps left for the expression being worked out.")

(define-error 'horizon-expr-error "Expression")

(defconst horizon-expr--numeric
  '((+ . +) (- . -) (* . *) (min . min) (max . max) (abs . abs)
    (sqrt . sqrt) (exp . exp) (sin . sin) (cos . cos) (tan . tan)
    (floor . floor) (ceil . ceiling) (round . round))
  "Words that are a function of numbers, and the function.")

(defconst horizon-expr-words
  (append (mapcar #'car horizon-expr--numeric)
          '(/ mod pow ln log10 = != < <= > >= and or not if
              state var concat str number fixed length nth first last list range
              map filter sum mean count contains lower upper trim reverse sort
              join pick clamp between pi e))
  "Every word an expression may use.")

(defun horizon-expr-valid-p (expr)
  "Non-nil when EXPR is an expression: plain values and known words only."
  (cond ((or (numberp expr) (stringp expr) (memq expr '(t nil))) t)
        ((consp expr)
         (and (symbolp (car expr)) (memq (car expr) horizon-expr-words)
              (proper-list-p expr)
              (cl-every #'horizon-expr-valid-p (cdr expr))))))

(defun horizon-expr--step ()
  (when (< (setq horizon-expr--left (1- horizon-expr--left)) 0)
    (signal 'horizon-expr-error '("too much work"))))

(defun horizon-expr--number (value)
  (cond ((numberp value) value)
        ((and (stringp value) (string-match-p "\\`[ \t]*[-+]?[0-9]*[.,]?[0-9]+\\(?:[eE][-+]?[0-9]+\\)?[ \t]*\\'" value))
         (string-to-number (replace-regexp-in-string "," "." value)))
        (t (signal 'horizon-expr-error (list "not a number" value)))))

(defun horizon-expr--text (value)
  (cond ((stringp value) value)
        ((null value) "")
        ((eq value t) "true")
        ((integerp value) (number-to-string value))
        ((floatp value)
         (if (= value (ffloor value)) (number-to-string (truncate value))
           (string-trim-right (string-trim-right (format "%.6f" value) "0+") "\\.")))
        ((listp value) (mapconcat #'horizon-expr--text value ", "))
        (t (format "%s" value))))

(defun horizon-expr--truth (value)
  "Whether VALUE counts as true: not nil, not 0, not the empty string."
  (not (or (null value) (equal value 0) (equal value 0.0) (equal value ""))))

(defun horizon-expr--equal (a b)
  (cond ((and (numberp a) (numberp b)) (= a b))
        ((and (stringp a) (stringp b)) (string= a b))
        (t (equal a b))))

(defun horizon-expr--eval (expr state env)
  (horizon-expr--step)
  (if (not (consp expr)) expr
    (let ((word (car expr)) (args (cdr expr)))
      (cl-flet* ((value (e) (horizon-expr--eval e state env))
                 (num (e) (horizon-expr--number (value e)))
                 (values () (mapcar #'value args))
                 (items (e) (let ((v (value e)))
                              (if (listp v) v (signal 'horizon-expr-error (list "not a list" v))))))
        (pcase word
          ((guard (assq word horizon-expr--numeric))
           (when (and (memq word '(+ * min max)) (null args) (memq word '(min max)))
             (signal 'horizon-expr-error (list "nothing given" word)))
           (let ((result (apply (cdr (assq word horizon-expr--numeric)) (mapcar #'num args))))
             (if (and (floatp result) (or (isnan result) (= (abs result) 1.0e+INF)))
                 (signal 'horizon-expr-error (list "no number" word))
               result)))
          ('/ (let ((a (float (num (car args)))) (b (num (cadr args))))
                (if (zerop b) (signal 'horizon-expr-error '("division by zero")) (/ a b))))
          ('mod (let ((b (num (cadr args))))
                  (if (zerop b) (signal 'horizon-expr-error '("division by zero"))
                    (mod (num (car args)) b))))
          ('pow (let ((result (expt (float (num (car args))) (num (cadr args)))))
                  (if (or (isnan result) (= (abs result) 1.0e+INF))
                      (signal 'horizon-expr-error '("no number" pow))
                    result)))
          ((or 'ln 'log10)
           (let ((x (num (car args))))
             (if (<= x 0) (signal 'horizon-expr-error (list "no logarithm" x))
               (if (eq word 'ln) (log x) (log x 10)))))
          ('pi float-pi)
          ('e float-e)
          ('= (horizon-expr--equal (value (car args)) (value (cadr args))))
          ('!= (not (horizon-expr--equal (value (car args)) (value (cadr args)))))
          ((or '< '<= '> '>=) (funcall word (num (car args)) (num (cadr args))))
          ('and (cl-every (lambda (e) (horizon-expr--truth (value e))) args))
          ('or (cl-some (lambda (e) (let ((v (value e))) (and (horizon-expr--truth v) v))) args))
          ('not (not (horizon-expr--truth (value (car args)))))
          ('if (if (horizon-expr--truth (value (car args))) (value (cadr args))
                 (value (caddr args))))
          ('state (funcall state (horizon-expr--text (value (car args)))))
          ('var (let ((cell (assoc (horizon-expr--text (value (car args))) env)))
                  (if cell (cdr cell)
                    (signal 'horizon-expr-error (list "no such variable" (car args))))))
          ((or 'concat 'str) (mapconcat #'horizon-expr--text (values) ""))
          ('number (num (car args)))
          ('fixed (let ((digits (if (cdr args) (truncate (num (cadr args))) 2)))
                    (format (format "%%.%df" (min 12 (max 0 digits))) (num (car args)))))
          ('length (let ((v (value (car args)))) (if (stringp v) (length v) (length (items (car args))))))
          ('nth (nth (truncate (num (car args))) (items (cadr args))))
          ('first (car (items (car args))))
          ('last (car (last (items (car args)))))
          ('list (values))
          ('range
           (let* ((from (num (car args))) (to (num (cadr args)))
                  (step (if (cddr args) (num (caddr args)) 1)) out)
             (when (<= step 0) (signal 'horizon-expr-error '("step must be more than 0")))
             (while (<= from (+ to 1e-9))
               (horizon-expr--step)
               (push from out)
               (setq from (+ from step)))
             (nreverse out)))
          ((or 'map 'filter)
           (let ((name (horizon-expr--text (value (car args)))) out)
             (dolist (item (items (cadr args)))
               (let ((result (horizon-expr--eval (caddr args) state (cons (cons name item) env))))
                 (if (eq word 'map) (push result out)
                   (when (horizon-expr--truth result) (push item out)))))
             (nreverse out)))
          ('sum (apply #'+ (mapcar #'horizon-expr--number (items (car args)))))
          ('mean (let ((list (items (car args))))
                   (if (null list) (signal 'horizon-expr-error '("mean of nothing"))
                     (/ (float (apply #'+ (mapcar #'horizon-expr--number list))) (length list)))))
          ('count (cl-count-if #'horizon-expr--truth (items (car args))))
          ('contains (let ((whole (value (car args))) (part (value (cadr args))))
                       (if (stringp whole)
                           (and (string-search (downcase (horizon-expr--text part)) (downcase whole)) t)
                         (and (cl-member part whole :test #'horizon-expr--equal) t))))
          ('lower (downcase (horizon-expr--text (value (car args)))))
          ('upper (upcase (horizon-expr--text (value (car args)))))
          ('trim (string-trim (horizon-expr--text (value (car args)))))
          ('reverse (let ((v (value (car args)))) (if (stringp v) (reverse v) (reverse (items (car args))))))
          ('sort (let ((list (copy-sequence (items (car args)))))
                   (if (cl-every #'numberp list) (sort list #'<)
                     (sort list (lambda (a b) (string< (horizon-expr--text a) (horizon-expr--text b)))))))
          ('join (mapconcat #'horizon-expr--text (items (car args))
                            (if (cdr args) (horizon-expr--text (value (cadr args))) ", ")))
          ('pick (let ((key (value (car args))) (pairs (cdr args)) found)
                   ;; (pick KEY k1 v1 k2 v2 ... [else])
                   (while (and (cdr pairs) (not found))
                     (if (horizon-expr--equal key (value (car pairs)))
                         (setq found (list (value (cadr pairs))))
                       (setq pairs (cddr pairs))))
                   (cond (found (car found)) (pairs (value (car pairs))))))
          ('clamp (min (num (caddr args)) (max (num (cadr args)) (num (car args)))))
          ('between (let ((x (num (car args)))) (and (<= (num (cadr args)) x) (<= x (num (caddr args))))))
          (_ (signal 'horizon-expr-error (list "unknown word" word))))))))

(defun horizon-expr-eval (expr &optional state env)
  "The value of EXPR.  STATE is a function of a name that gives what the
part of that name holds; ENV an alist of variable names to values.  An
expression that is not valid, or goes wrong, signals `horizon-expr-error'."
  (unless (horizon-expr-valid-p expr)
    (signal 'horizon-expr-error (list "not an expression" expr)))
  (let ((horizon-expr--left horizon-expr-budget))
    (condition-case err
        (horizon-expr--eval expr (or state #'ignore) env)
      (horizon-expr-error (signal (car err) (cdr err)))
      (error (signal 'horizon-expr-error (list (error-message-string err)))))))

(defun horizon-expr-value (expr &optional state env default)
  "The value of EXPR, or DEFAULT when it goes wrong."
  (condition-case nil (horizon-expr-eval expr state env)
    (horizon-expr-error default)))

(defun horizon-expr-from-json (json)
  "The expression written in JSON, as `json-parse-string' gives it with
arrays as lists or vectors, false as :false and null as :null."
  (cond ((eq json :false) nil)
        ((eq json :null) nil)
        ((vectorp json) (horizon-expr-from-json (append json nil)))
        ((and (consp json) (stringp (car json)))
         (cons (intern (car json)) (mapcar #'horizon-expr-from-json (cdr json))))
        ((consp json) (cons 'list (mapcar #'horizon-expr-from-json json)))
        (t json)))

(defun horizon-expr-names (expr)
  "The names EXPR asks the state for, when they are written out."
  (cond ((not (consp expr)) nil)
        ((and (eq (car expr) 'state) (stringp (cadr expr))) (list (cadr expr)))
        (t (delete-dups (cl-mapcan #'horizon-expr-names (cdr expr))))))

(provide 'horizon-expr)
;;; horizon-expr.el ends here
