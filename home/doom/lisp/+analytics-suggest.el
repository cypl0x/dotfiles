;;; lisp/+analytics-suggest.el --- A list of suggestions on an analytics page -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; What the analytics pages about a prose text and an agent session share: a
;; numbered list of suggestions, the most worth it first, each with the
;; figures or quotes it rests on.
;;
;; A suggestion is a plist:
;;   :id      a string that names it over time (what x dismisses)
;;   :impact  0-100, how much it is worth
;;   :title   what to do, one line
;;   :why     a list of strings: the evidence, an example
;;   :do      a function RET calls, and :does, what that is in a few words
;;
;; A page calls `+analytics-suggest-insert' where the list goes, sets
;; `+analytics-suggest-file' and `+analytics-suggest-refresh' in its buffer
;; and binds the commands +analytics-suggest/ in its :more.
;;
;; Also here because both draw the same way: headings, large figures, a line
;; of blocks, and the one tip from a model, kept so that none comes twice.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(eval-and-compile
  (require '+redact (expand-file-name
                     "+redact" (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                                        buffer-file-name default-directory)))))

(defvar-local +analytics-suggest-file nil "File with the ids of this page's dismissed suggestions.")
(defvar-local +analytics-suggest-refresh nil "Function that draws this page again.")

;;;; Drawing

(defun +analytics-suggest-heading (text)
  "Insert the heading TEXT."
  (insert "\n" (propertize text 'face '(:inherit (bold font-lock-keyword-face) :height 1.15)) "\n\n"))

(defun +analytics-suggest-figure (value label)
  "Insert VALUE large and LABEL beside it."
  (insert (propertize (format "%10s" value) 'face '(:inherit bold :height 1.3))
          "  " (propertize label 'face 'shadow) "\n"))

(defun +analytics-suggest-number (n)
  "N with commas between the thousands."
  (let ((s (number-to-string (round n))))
    (while (string-match "\\`\\(-?[0-9]+\\)\\([0-9]\\{3\\}\\)" s)
      (setq s (replace-match "\\1,\\2" nil nil s)))
    s))

(defun +analytics-suggest-spark (values &optional low high)
  "VALUES as a line of blocks between LOW and HIGH."
  (let* ((low (or low (apply #'min values))) (high (or high (apply #'max values)))
         (span (max 1e-9 (- high low))))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (max 0 (min 7 (floor (* 7.999 (/ (- v low) (float span)))))))))
               values "")))

;;;; The one tip

(declare-function familiar-request "ext:familiar" (prompt &rest args))
(defvar familiar-models)

(defun +analytics-suggest-tips (file)
  "The tips given so far, kept in FILE, newest first: ((TIME . TEXT) …)."
  (and (file-readable-p file)
       (ignore-errors (with-temp-buffer (insert-file-contents file) (read (current-buffer))))))

(defun +analytics-suggest-show-tips (file name)
  "Show the tips kept in FILE in the buffer NAME."
  (let ((tips (or (+analytics-suggest-tips file) (user-error "No tips yet"))))
    (with-current-buffer (get-buffer-create name)
      (let ((inhibit-read-only t))
        (erase-buffer)
        (pcase-dolist (`(,time . ,text) tips)
          (insert (propertize time 'face 'shadow) "  " text "\n\n")))
      (goto-char (point-min))
      (special-mode)
      (visual-line-mode 1)
      (pop-to-buffer (current-buffer)))))

(defun +analytics-suggest-tip (file prompt)
  "Ask a model PROMPT for one tip; show it and keep it in FILE.
What looks like a password or key in PROMPT stays here (`+redact')."
  (unless (require 'familiar nil t) (user-error "familiar isn't available"))
  (let ((model (alist-get 'smart familiar-models)))
    (message "✦ Looking for the one tip…")
    (familiar-request
     (+redact prompt) :task 'review :model model
     :callback (lambda (response _info)
                 (if (not (stringp response)) (message "No tip: the request failed")
                   (let ((text (string-trim response)) (print-length nil) (print-level nil)
                         (message-truncate-lines nil))
                     (make-directory (file-name-directory file) t)
                     (with-file-modes #o600
                       (with-temp-file file
                         (prin1 (seq-take (cons (cons (format-time-string "%F %R") text)
                                                (+analytics-suggest-tips file))
                                          100)
                                (current-buffer))))
                     (message "%s %s" (propertize (format "✦ Tip (%s):" model) 'face 'shadow) text)))))))

;;;; The list

(defun +analytics-suggest--dismissed ()
  "The ids of this page's dismissed suggestions."
  (let ((file +analytics-suggest-file))
    (and file (file-readable-p file)
         (ignore-errors (with-temp-buffer
                          (insert-file-contents file)
                          (read (current-buffer)))))))

(defun +analytics-suggest--put (ids)
  "Keep IDS as this page's dismissed suggestions."
  (let ((print-length nil) (print-level nil) (file +analytics-suggest-file))
    (make-directory (file-name-directory file) t)
    (with-temp-file file (prin1 ids (current-buffer)))))

(defun +analytics-suggest-wrap (text width)
  "TEXT as lines of at most WIDTH characters, broken between words."
  (with-temp-buffer
    (insert text)
    (let ((fill-column width) (sentence-end-double-space nil)
          (fill-prefix nil) (adaptive-fill-mode nil))
      (fill-region (point-min) (point-max)))
    (split-string (buffer-string) "\n" t)))

(defun +analytics-suggest--bar (impact)
  "IMPACT (0-100) as a bar of six columns."
  (let ((full (max 1 (round (* 6 (/ impact 100.0))))))
    (concat (propertize (make-string full ?█)
                        'face (cond ((>= impact 60) 'error) ((>= impact 35) 'warning) (t 'shadow)))
            (make-string (- 6 full) ?\s))))

(defun +analytics-suggest-sort (suggestions)
  "SUGGESTIONS, the most worth it first."
  (sort (copy-sequence suggestions)
        (lambda (a b) (> (plist-get a :impact) (plist-get b :impact)))))

(defun +analytics-suggest-insert (suggestions)
  "Insert SUGGESTIONS, most worth it first, without the dismissed ones."
  (let* ((dismissed (+analytics-suggest--dismissed))
         (shown (seq-remove (lambda (s) (member (plist-get s :id) dismissed))
                            (+analytics-suggest-sort suggestions)))
         (hidden (- (length suggestions) (length shown)))
         (n 0))
    (unless shown
      (insert "  Nothing stands out.  a asks an agent for a second look.\n"))
    (dolist (s shown)
      (let ((start (point)))
        (insert (format " %2d " (cl-incf n)) (+analytics-suggest--bar (plist-get s :impact)) " "
                (propertize (plist-get s :title) 'face 'bold)
                (if-let* ((does (plist-get s :does)))
                    (propertize (format "   [RET: %s]" does) 'face 'shadow)
                  "")
                "\n")
        (dolist (why (plist-get s :why))
          (dolist (line (+analytics-suggest-wrap why 96))
            (insert "            " (propertize line 'face 'shadow) "\n")))
        (put-text-property start (point) '+analytics-suggestion s)))
    (when (> hidden 0)
      (insert (propertize (format "\n  %d dismissed are not shown (U: show them again).\n" hidden)
                          'face 'shadow)))))

(defun +analytics-suggest-at-point ()
  "The suggestion at point, or nil."
  (get-text-property (point) '+analytics-suggestion))

(defun +analytics-suggest/open ()
  "Do what the suggestion at point says, or push the button there."
  (interactive)
  (let ((do (plist-get (+analytics-suggest-at-point) :do)))
    (cond (do (funcall do))
          ((button-at (point)) (push-button))
          (t (user-error "Nothing to open on this line")))))

(defun +analytics-suggest/dismiss ()
  "Hide the suggestion at point, for good (U brings all back)."
  (interactive)
  (let ((id (plist-get (or (+analytics-suggest-at-point) (user-error "No suggestion on this line")) :id)))
    (+analytics-suggest--put (cons id (delete id (+analytics-suggest--dismissed))))
    (funcall +analytics-suggest-refresh)))

(defun +analytics-suggest/undismiss ()
  "Show every dismissed suggestion again."
  (interactive)
  (+analytics-suggest--put nil)
  (funcall +analytics-suggest-refresh))

(defun +analytics-suggest--move (step)
  "To the start of the next suggestion, or the previous if STEP is negative."
  (let ((here (+analytics-suggest-at-point)) (from (point)) found)
    (while (and (not found) (zerop (forward-line step)) (not (and (eobp) (> step 0))))
      (let ((s (+analytics-suggest-at-point)))
        (when (and s (not (eq s here))) (setq found s))))
    (if (not found)
        (progn (goto-char from) (user-error "No more suggestions that way"))
      ;; Its first line, coming from below too.
      (while (and (not (bobp))
                  (eq found (get-text-property (1- (point)) '+analytics-suggestion)))
        (forward-line -1)))))

(defun +analytics-suggest/next ()
  "To the next suggestion."
  (interactive)
  (+analytics-suggest--move 1))

(defun +analytics-suggest/previous ()
  "To the previous suggestion."
  (interactive)
  (+analytics-suggest--move -1))

(provide '+analytics-suggest)
;;; +analytics-suggest.el ends here
