;;; horizon-expr-test.el --- Tests of Horizon's expressions -*- lexical-binding: t; -*-

;;; Commentary:

;; emacs -Q --batch -l horizon-expr-test.el -f ert-run-tests-batch-and-exit

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'horizon-expr)

(defun horizon-expr-test-state (alist)
  (lambda (name) (cdr (assoc name alist))))

(ert-deftest horizon/expr-plain-values-and-arithmetic ()
  (should (= (horizon-expr-eval 3) 3))
  (should (equal (horizon-expr-eval "a") "a"))
  (should (= (horizon-expr-eval '(+ 1 2 3)) 6))
  (should (= (horizon-expr-eval '(* 2 (- 10 4))) 12))
  (should (= (horizon-expr-eval '(/ 1 4)) 0.25))
  (should (= (horizon-expr-eval '(pow 2 10)) 1024.0))
  (should (= (horizon-expr-eval '(round 2.6)) 3))
  (should (= (horizon-expr-eval '(clamp 12 0 10)) 10))
  (should (horizon-expr-eval '(between 5 0 10)))
  (should (< (abs (- (horizon-expr-eval '(sin (/ (pi) 2))) 1.0)) 1e-9))
  ;; Text that is a number counts as one: a typed answer.
  (should (= (horizon-expr-eval '(+ "2" "3,5")) 5.5)))

(ert-deftest horizon/expr-truth-and-choice ()
  (should (horizon-expr-eval '(and (> 3 2) (= "a" "a"))))
  (should-not (horizon-expr-eval '(and (> 3 2) (= 1 2))))
  (should (equal (horizon-expr-eval '(if (> 1 2) "yes" "no")) "no"))
  (should (equal (horizon-expr-eval '(or "" 0 "third")) "third"))
  (should (horizon-expr-eval '(not "")))
  (should (equal (horizon-expr-eval '(pick "b" "a" 1 "b" 2 9)) 2))
  (should (equal (horizon-expr-eval '(pick "z" "a" 1 "b" 2 9)) 9))
  (should-not (horizon-expr-eval '(pick "z" "a" 1))))

(ert-deftest horizon/expr-follows-the-state ()
  (let ((state (horizon-expr-test-state '(("speed" . 4) ("name" . "Ada") ("tries" . 2)))))
    (should (= (horizon-expr-eval '(* 2 (state "speed")) state) 8))
    (should (equal (horizon-expr-eval '(concat "Hello " (state "name") ", " (state "speed") " km") state)
                   "Hello Ada, 4 km"))
    (should (equal (horizon-expr-eval '(if (> (state "tries") 1) "Look at the units." "") state)
                   "Look at the units."))
    ;; What is not there is nothing, not an error.
    (should-not (horizon-expr-eval '(state "missing") state))
    (should (equal (horizon-expr-names '(+ (state "a") (* 2 (state "b")) (state "a"))) '("a" "b")))))

(ert-deftest horizon/expr-lists ()
  (should (equal (horizon-expr-eval '(range 0 4)) '(0 1 2 3 4)))
  (should (equal (horizon-expr-eval '(map "x" (range 0 3) (* (var "x") (var "x")))) '(0 1 4 9)))
  (should (equal (horizon-expr-eval '(filter "x" (list 1 5 2 8) (> (var "x") 2))) '(5 8)))
  (should (= (horizon-expr-eval '(sum (list 1 2 3))) 6))
  (should (= (horizon-expr-eval '(mean (list 1 2 3 4))) 2.5))
  (should (equal (horizon-expr-eval '(sort (list 3 1 2))) '(1 2 3)))
  (should (equal (horizon-expr-eval '(join (list "a" "b") " + ")) "a + b"))
  (should (horizon-expr-eval '(contains "Hello World" "world")))
  (should (horizon-expr-eval '(contains (list 1 2 3) 2)))
  (should (equal (horizon-expr-eval '(fixed 3.14159 2)) "3.14"))
  (should (equal (horizon-expr-eval '(str 2.50 " and " 3)) "2.5 and 3")))

(ert-deftest horizon/expr-nothing-else-can-be-said ()
  (should-not (horizon-expr-valid-p '(shell-command "ls")))
  (should-not (horizon-expr-valid-p '(+ 1 (delete-file "x"))))
  (should-not (horizon-expr-valid-p '(+ 1 . 2)))
  (should-not (horizon-expr-valid-p 'some-variable))
  (should-not (horizon-expr-valid-p '((lambda () 1))))
  (let ((called nil))
    (cl-letf (((symbol-function 'horizon-expr-test-danger) (lambda (&rest _) (setq called t))))
      (should-error (horizon-expr-eval '(horizon-expr-test-danger)) :type 'horizon-expr-error)
      (should-error (horizon-expr-eval '(if t (horizon-expr-test-danger) 1)) :type 'horizon-expr-error)
      (should-not called)))
  (should (eq (horizon-expr-value '(shell-command "ls") nil nil 'fallback) 'fallback)))

(ert-deftest horizon/expr-what-goes-wrong-is-an-error-not-a-crash ()
  (should-error (horizon-expr-eval '(/ 1 0)) :type 'horizon-expr-error)
  (should-error (horizon-expr-eval '(+ 1 "apple")) :type 'horizon-expr-error)
  (should-error (horizon-expr-eval '(ln 0)) :type 'horizon-expr-error)
  (should-error (horizon-expr-eval '(var "x")) :type 'horizon-expr-error)
  (should-error (horizon-expr-eval '(range 0 10 0)) :type 'horizon-expr-error)
  (should-error (horizon-expr-eval '(pow 10 10000)) :type 'horizon-expr-error)
  (should (= (horizon-expr-value '(/ 1 0) nil nil 0) 0)))

(ert-deftest horizon/expr-work-is-bounded ()
  (let ((horizon-expr-budget 500))
    (should-error (horizon-expr-eval '(sum (range 0 100000))) :type 'horizon-expr-error)
    (should-error (horizon-expr-eval
                   '(map "x" (range 0 50) (map "y" (range 0 50) (* (var "x") (var "y")))))
                  :type 'horizon-expr-error)
    (should (= (horizon-expr-eval '(sum (range 0 100))) 5050))))

(ert-deftest horizon/expr-from-json ()
  (should (equal (horizon-expr-from-json ["*" 2 ["state" "speed"]]) '(* 2 (state "speed"))))
  (should (equal (horizon-expr-from-json ["if" :false "a" :null]) '(if nil "a" nil)))
  (should (equal (horizon-expr-from-json ["map" "x" [1 2 3] ["var" "x"]])
                 '(map "x" (list 1 2 3) (var "x"))))
  (should (equal (horizon-expr-eval (horizon-expr-from-json ["sum" [1 2 3]])) 6)))

(provide 'horizon-expr-test)
;;; horizon-expr-test.el ends here
