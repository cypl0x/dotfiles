;;; familiar-babel-test.el --- Prompts as Org source blocks -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; No network: `familiar-request' is replaced by a recorder that answers.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(unless (fboundp 'test-familiar--with)
  (load (expand-file-name "familiar-test" (file-name-directory (or load-file-name buffer-file-name))) nil t))
(when test-familiar-available
  (require 'familiar-babel))

(defvar test-familiar-babel--asked nil "The calls of `familiar-request', newest first.")

(defmacro test-familiar-babel--with (answer &rest body)
  "Run BODY with `familiar-request' answering ANSWER (nil: it fails; `never': silence)."
  (declare (indent 1))
  `(progn
     (skip-unless test-familiar-available)
     (let ((test-familiar-babel--asked nil)
           (org-confirm-babel-evaluate nil)
           (inhibit-message t))
       (cl-letf (((symbol-function 'familiar-request)
                  (lambda (prompt &rest args)
                    (push (cons prompt args) test-familiar-babel--asked)
                    (let ((callback (plist-get args :callback)))
                      (pcase ,answer
                        ('never nil)
                        ('nil (run-at-time 0.01 nil callback nil '(:status "overloaded")))
                        (text (run-at-time 0.01 nil callback text '(:tokens (:input 1)))))))))
         ,@body))))

(defun test-familiar-babel--run (text)
  "Execute the first source block of the Org TEXT; return the buffer's text after."
  (with-temp-buffer
    (org-mode)
    (insert text)
    (goto-char (point-min))
    (re-search-forward "^#\\+begin_src")
    (org-babel-execute-src-block)
    (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest familiar-babel/a-block-is-asked-and-answered-below ()
  (test-familiar-babel--with "A **bold** claim, and `code`."
    (let ((after (test-familiar-babel--run "#+begin_src familiar\nSay something.\n#+end_src\n")))
      ;; Below it, quoted, as Org.
      (should (string-match-p
               "#\\+RESULTS:\n#\\+begin_quote\nA \\*bold\\* claim, and =code=\\.\n#\\+end_quote"
               after)))
    (pcase-let ((`(,prompt . ,args) (car test-familiar-babel--asked)))
      (should (equal prompt "Say something."))
      (should (eq (plist-get args :task) 'babel))
      (should (equal (plist-get args :system) familiar-babel-system))
      (should-not (plist-get args :via))
      (should-not (plist-get args :model))
      (should-not (plist-get args :effort)))))

(ert-deftest familiar-babel/an-answer-beginning-in-bold ()
  "gptel's converter garbled bold at the very start of a text."
  (test-familiar-babel--with "**Sum:** 8"
    (should (string-match-p "#\\+begin_quote\n\\*Sum:\\* 8\n#\\+end_quote"
                            (test-familiar-babel--run
                             "#+begin_src familiar\nSum.\n#+end_src\n")))))

(ert-deftest familiar-babel/header-arguments ()
  (test-familiar-babel--with "# Kept"
    (let* ((familiar-models '((fast . fast-model) (smart . smart-model)))
           (after (test-familiar-babel--run
                   (concat "#+begin_src familiar :via agent :tier smart :effort low"
                           " :system \"Be terse.\" :format markdown :wrap example\nGo.\n#+end_src\n"))))
      ;; Markdown kept, wrapped as asked.
      (should (string-match-p "#\\+begin_example\n# Kept\n#\\+end_example" after))
      (pcase-let ((`(,_prompt . ,args) (car test-familiar-babel--asked)))
        (should (eq (plist-get args :via) 'agent))
        (should (eq (plist-get args :model) 'smart-model))
        (should (equal (plist-get args :effort) "low"))
        (should (equal (plist-get args :system) "Be terse."))))
    ;; A model named outright; an unknown tier or backend is said, nothing asked.
    (setq test-familiar-babel--asked nil)
    (test-familiar-babel--run "#+begin_src familiar :model opus\nGo.\n#+end_src\n")
    (should (eq (plist-get (cdr (car test-familiar-babel--asked)) :model) 'opus))
    (setq test-familiar-babel--asked nil)
    (should-error (test-familiar-babel--run "#+begin_src familiar :tier huge\nGo.\n#+end_src\n")
                  :type 'user-error)
    (should-error (test-familiar-babel--run "#+begin_src familiar :via pigeon\nGo.\n#+end_src\n")
                  :type 'user-error)
    (should-error (test-familiar-babel--run "#+begin_src familiar\n\n#+end_src\n")
                  :type 'user-error)
    (should-not test-familiar-babel--asked)))

(ert-deftest familiar-babel/variables-go-into-the-prompt ()
  (test-familiar-babel--with "ok"
    (test-familiar-babel--run
     (concat "#+name: fruit\n| apple | 3 |\n| pear  | 5 |\n\n"
             "#+begin_src familiar :var rows=fruit :var who=\"Ada\"\n"
             "For {{who}}, sum:\n{{rows}}\nand leave {{unknown}} alone.\n#+end_src\n"))
    (should (equal (car (car test-familiar-babel--asked))
                   "For Ada, sum:\napple\t3\npear\t5\nand leave {{unknown}} alone."))))

(ert-deftest familiar-babel/failure-and-silence-are-errors ()
  (test-familiar-babel--with nil
    (should (string-match-p
             "overloaded"
             (cadr (should-error
                    (test-familiar-babel--run "#+begin_src familiar\nGo.\n#+end_src\n"))))))
  (test-familiar-babel--with 'never
    (should (string-match-p
             "No answer within"
             (cadr (should-error
                    (test-familiar-babel--run
                     "#+begin_src familiar :timeout 0.2\nGo.\n#+end_src\n")))))))

(ert-deftest familiar-babel/not-asked-again-on-export ()
  (skip-unless test-familiar-available)
  (should (equal (alist-get :eval org-babel-default-header-args:familiar) "no-export"))
  (should (equal (alist-get "familiar" org-src-lang-modes nil nil #'equal) 'text)))

(provide 'familiar-babel-test)
;;; familiar-babel-test.el ends here
