;;; familiar-magit-test.el --- Tests for familiar-magit -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; familiar in Magit's menus.  The menu tests need Magit and skip without.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(unless (fboundp 'test-familiar--with)
  (load (expand-file-name "familiar-test" (file-name-directory (or load-file-name buffer-file-name))) nil t))
(when test-familiar-available
  (require 'familiar-magit))

(defvar test-familiar-magit--has-magit
  (and test-familiar-available
       (require 'magit-commit nil t) (require 'magit-diff nil t) (require 'git-commit nil t)))

(defmacro test-familiar-magit--in-repo (&rest body)
  "Run BODY in a repository with one commit and a staged file a.txt."
  `(let* ((repo (make-temp-file "familiar-repo" t))
          (default-directory (file-name-as-directory repo)))
     (unwind-protect
         (progn
           (dolist (args '(("init" "-q" "-b" "main")
                           ("-c" "user.name=t" "-c" "user.email=t@t"
                            "commit" "-q" "--allow-empty" "-m" "chore: start")))
             (apply #'process-file "git" nil nil nil args))
           (write-region "hello\n" nil "a.txt")
           (process-file "git" nil nil nil "add" "a.txt")
           ,@body)
       (delete-directory repo t))))

(defun test-familiar-magit--key (prefix key)
  "The command KEY runs in PREFIX, or nil."
  (when-let* ((suffix (ignore-errors (transient-get-suffix prefix key))))
    (plist-get (if (keywordp (cadr suffix)) (cdr suffix) (nth 2 suffix)) :command)))

(ert-deftest familiar-magit/message-knows-why ()
  "What the author says about why goes to the model with the diff."
  (test-familiar--with "fix(x): stop the leak"
    (test-familiar-magit--in-repo
     (with-temp-buffer
       (insert "\n# Please enter the commit message\n")
       (familiar-commit-message-with-rationale "the cache grew without bound")
       (should (string-prefix-p "fix(x): stop the leak\n" (buffer-string)))
       (let ((prompt (car (car requests))))
         (should (string-match-p "Why the change was made.*\nthe cache grew without bound" prompt))
         (should (string-match-p "\\+hello" prompt))))
     ;; Nothing said: as without.
     (setq requests nil)
     (with-temp-buffer
       (familiar-commit-message-with-rationale "  ")
       (should-not (string-match-p "Why the change was made" (car (car requests))))))))

(ert-deftest familiar-magit/commit-of-everything-sees-the-unstaged ()
  (test-familiar--with "feat: all of it"
    (test-familiar-magit--in-repo
     (process-file "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                   "commit" "-q" "-m" "feat: a")
     (write-region "hello\nworld\n" nil "a.txt")
     ;; Nothing staged: refused, unless the commit takes everything changed.
     (with-temp-buffer
       (should-error (familiar-commit-message) :type 'user-error)
       (let ((familiar-commit-diff-args '("HEAD")))
         (familiar-commit-message))
       (should (string-match-p "\\+world" (car (car requests))))))))

(ert-deftest familiar-magit/commit-writes-into-the-buffer-that-opens ()
  (skip-unless test-familiar-magit--has-magit)
  (test-familiar--with "feat(x): add file"
    (test-familiar-magit--in-repo
     (let ((git-commit-setup-hook nil) created)
       (cl-letf (((symbol-function 'magit-commit-create)
                  (lambda (args)
                    (setq created args)
                    ;; What with-editor does once git asks for the message.
                    (with-temp-buffer
                      (insert "\n# Please enter the commit message\n")
                      (run-hooks 'git-commit-setup-hook)
                      (should (string-prefix-p "feat(x): add file\n" (buffer-string)))))))
         (familiar-magit-commit '("--no-verify"))
         (should (equal created '("--no-verify")))
         (should (= (length requests) 1))
         (should (string-match-p "\\+hello" (car (car requests))))
         ;; Once: the next commit buffer is left alone.
         (should-not git-commit-setup-hook)
         ;; --all: about everything changed; why, when said.
         (write-region "hello\nworld\n" nil "a.txt")
         (familiar-magit-commit-with-rationale "greet everyone" '("--all"))
         (should (= (length requests) 2))
         (should (string-match-p "\\+world" (car (car requests))))
         (should (string-match-p "greet everyone" (car (car requests))))
         ;; A commit that never opens a buffer leaves nothing behind.
         (cl-letf (((symbol-function 'magit-commit-create)
                    (lambda (_) (user-error "Nothing staged"))))
           (should-error (familiar-magit-commit nil) :type 'user-error)
           (should-not git-commit-setup-hook)))))))

(ert-deftest familiar-magit/explains-what-is-there ()
  (test-familiar--with "It adds a file."
    (test-familiar-magit--in-repo
     (cl-letf (((symbol-function 'display-buffer) #'ignore))
       ;; Staged changes.
       (with-temp-buffer (familiar-magit-explain))
       (should (string-match-p "\\`Explain what is staged" (car (car requests))))
       (should (string-match-p "\\+hello" (car (car requests))))
       ;; A diff buffer: what it shows.
       (with-temp-buffer
         (insert "--- a/x\n+++ b/x\n@@ -1 +1 @@\n-old\n+new\n")
         (diff-mode)
         (familiar-magit-explain))
       (should (string-match-p "\\`Explain the diff shown" (car (car requests))))
       (should (string-match-p "\\+new" (car (car requests))))
       ;; A commit at point.
       (cl-letf (((symbol-function 'magit-commit-at-point) (lambda () "HEAD")))
         (with-temp-buffer (familiar-magit-explain)))
       (should (string-match-p "\\`Explain commit HEAD" (car (car requests))))
       (should (string-match-p "chore: start" (car (car requests))))
       ;; Nothing: said.
       (process-file "git" nil nil nil "reset" "-q" "--hard")
       (cl-letf (((symbol-function 'magit-commit-at-point) (lambda () nil)))
         (with-temp-buffer
           (should-error (familiar-magit-explain) :type 'user-error)))))))

(ert-deftest familiar-magit/mode-adds-and-removes ()
  (skip-unless test-familiar-magit--has-magit)
  (let ((familiar-magit-commit-keys '("M-g" . "M-r"))
        (was familiar-magit-mode))
    (unwind-protect
        (progn
          (familiar-magit-mode 1)
          (should (eq (test-familiar-magit--key 'magit-commit "g") 'familiar-magit-commit))
          (should (eq (test-familiar-magit--key 'magit-commit "G") 'familiar-magit-commit-with-rationale))
          (should (eq (test-familiar-magit--key 'magit-diff "x") 'familiar-magit-explain))
          (should (eq (test-familiar-magit--key 'magit-diff "v") 'familiar-review))
          ;; Magit's own are where they were.
          (should (eq (test-familiar-magit--key 'magit-commit "c") 'magit-commit-create))
          (should (eq (keymap-lookup git-commit-mode-map "M-g") 'familiar-commit-message))
          (should (eq (keymap-lookup git-commit-mode-map "M-r") 'familiar-commit-message-with-rationale))
          ;; On twice: each entry once.
          (familiar-magit-mode 1)
          (should (eq (test-familiar-magit--key 'magit-commit "g") 'familiar-magit-commit))
          (familiar-magit-mode -1)
          (should-not (test-familiar-magit--key 'magit-commit "g"))
          (should-not (test-familiar-magit--key 'magit-commit "G"))
          (should-not (test-familiar-magit--key 'magit-diff "x"))
          (should-not (keymap-lookup git-commit-mode-map "M-g"))
          (should (eq (test-familiar-magit--key 'magit-commit "c") 'magit-commit-create)))
      (familiar-magit-mode (if was 1 -1)))))

(ert-deftest familiar-magit/stays-when-gptel-magit-installs-later ()
  ;; gptel-magit puts its own commands on the same keys when Magit is first
  ;; used: c g then wrote the message over the API, whatever familiar was
  ;; set to (seen in a real Doom session).
  (skip-unless test-familiar-magit--has-magit)
  (let ((familiar-magit-commit-keys '("M-g" . "M-r"))
        (was familiar-magit-mode)
        (had (featurep 'gptel-magit)))
    (provide 'gptel-magit)
    (cl-letf (((symbol-function 'gptel-magit-install)
               (lambda ()
                 (keymap-set git-commit-mode-map "M-g" #'ignore)
                 (transient-append-suffix 'magit-commit #'magit-commit-create
                   '("g" "Generate commit" gptel-magit-commit-generate))
                 (transient-append-suffix 'magit-commit "g"
                   '("r" "Generate with rationale"
                     gptel-magit-commit-generate-with-rationale)))))
      (unwind-protect
          (progn
            (familiar-magit-mode -1)
            (familiar-magit-mode 1)
            (gptel-magit-install)
            (should (eq (test-familiar-magit--key 'magit-commit "g") 'familiar-magit-commit))
            (should (eq (test-familiar-magit--key 'magit-commit "G")
                        'familiar-magit-commit-with-rationale))
            (should-not (test-familiar-magit--key 'magit-commit "r"))
            (should (eq (keymap-lookup git-commit-mode-map "M-g") 'familiar-commit-message))
            ;; Off: gptel-magit's are back.
            (familiar-magit-mode -1)
            (should (eq (test-familiar-magit--key 'magit-commit "g")
                        'gptel-magit-commit-generate))
            (should (eq (test-familiar-magit--key 'magit-commit "r")
                        'gptel-magit-commit-generate-with-rationale)))
        (familiar-magit-mode -1)
        (ignore-errors (transient-remove-suffix 'magit-commit "g"))
        (ignore-errors (transient-remove-suffix 'magit-commit "r"))
        (keymap-set git-commit-mode-map "M-g" nil)
        (unless had (setq features (delq 'gptel-magit features))))
      (familiar-magit-mode (if was 1 -1)))))

(provide 'familiar-magit-test)
;;; familiar-magit-test.el ends here
