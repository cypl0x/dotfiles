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
          (should (eq (test-familiar-magit--key 'magit-commit "G") 'familiar-magit-commit-menu))
          (should (eq (test-familiar-magit--key 'magit-diff "x") 'familiar-magit-explain))
          (should (eq (test-familiar-magit--key 'magit-diff "v") 'familiar-review))
          ;; Magit's own are where they were.
          (should (eq (test-familiar-magit--key 'magit-commit "c") 'magit-commit-create))
          (should (eq (keymap-lookup git-commit-mode-map "M-g") 'familiar-commit-message))
          (should (eq (keymap-lookup git-commit-mode-map "M-r") 'familiar-magit-commit-menu))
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
                        'familiar-magit-commit-menu))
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

;;;; As you say: instructions, thoroughly

(ert-deftest familiar-magit/instructions-standing-and-for-once ()
  "How to write it goes to the model: what always holds, and what was said now."
  (test-familiar--with "feat: x"
    (test-familiar-magit--in-repo
     (with-temp-buffer
       (let ((familiar-commit-instructions "Conventional Commits.  A body that says why."))
         (familiar-commit-message nil nil "End with Co-Authored-By: Claude <c@example.org>")
         (let ((prompt (car (car requests))))
           (should (string-match-p "Instructions from the author" prompt))
           (should (string-match-p "Conventional Commits\\.  A body that says why\\.\nEnd with Co-Authored-By"
                                   prompt))
           ;; Before the diff, after the house style.
           (should (< (string-match "Recent commit subjects" prompt)
                      (string-match "Instructions from the author" prompt)
                      (string-match "Staged diff" prompt))))
         ;; Only what always holds.
         (familiar-commit-message)
         (should (string-match-p "A body that says why\\.\n\nStaged diff" (car (car requests)))))
       ;; None: not mentioned.
       (let ((familiar-commit-instructions nil))
         (familiar-commit-message)
         (should-not (string-match-p "Instructions from the author" (car (car requests)))))))))

(ert-deftest familiar-magit/a-long-diff-is-cut-its-summary-kept ()
  (let ((familiar-commit-max-diff-chars 30))
    (let ((prompt (familiar--commit-prompt (concat " a.txt | 1 +\n" (make-string 100 ?x)) "feat: a")))
      (should (string-match-p "a\\.txt | 1 \\+" prompt))
      (should (string-match-p "the diff is cut here" prompt))
      (should (< (length prompt) 250)))))

(ert-deftest familiar-magit/thoroughly ()
  "A thorough message: recent messages whole, a tier higher, tools to look with."
  (skip-unless test-familiar-available)
  (test-familiar-magit--in-repo
   (process-file "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                 "commit" "-q" "-m" "feat: a file" "-m" "Because one was needed.")
   (write-region "hello\nworld\n" nil "a.txt")
   (process-file "git" nil nil nil "add" "a.txt")
   (let (asked)
     (cl-letf (((symbol-function 'familiar-request)
                (lambda (prompt &rest args) (setq asked (cons prompt args)))))
       (with-temp-buffer
         (familiar-commit-message nil nil nil t)))
     (let ((prompt (car asked)) (args (cdr asked)))
       (should (string-match-p "The last commit messages, whole" prompt))
       (should (string-match-p "Because one was needed\\." prompt))
       (should (eq (plist-get args :escalate) t))
       (should (equal (plist-get args :system) familiar--commit-system-thorough))
       (should (equal (mapcar #'gptel-tool-name (plist-get args :reads))
                      '("git_log" "git_show" "read_file"))))
     ;; Not thorough: none of it.
     (cl-letf (((symbol-function 'familiar-request)
                (lambda (prompt &rest args) (setq asked (cons prompt args)))))
       (with-temp-buffer (familiar-commit-message)))
     (should-not (plist-get (cdr asked) :reads))
     (should-not (string-match-p "The last commit messages" (car asked)))
     ;; `familiar-commit-thorough': thoroughly unless said otherwise.
     (let ((familiar-commit-thorough t))
       (cl-letf (((symbol-function 'familiar-request)
                  (lambda (prompt &rest args) (setq asked (cons prompt args)))))
         (with-temp-buffer (familiar-commit-message))
         (should (equal (plist-get (cdr asked) :system) familiar--commit-system-thorough))
         (with-temp-buffer (familiar-commit-message nil nil nil 'quick))
         (should (equal (plist-get (cdr asked) :system) familiar--commit-system)))))))

(ert-deftest familiar-magit/look-ups-stay-inside-the-repository ()
  "The tools read commits and files of this repository, and nothing else."
  (skip-unless test-familiar-available)
  (test-familiar-magit--in-repo
   (process-file "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                 "commit" "-q" "-m" "feat: a file")
   (write-region "hello\nworld\nagain\n" nil "a.txt")
   (process-file "git" nil nil nil "add" "a.txt")
   (write-region "not staged\n" nil "a.txt")
   (let* ((root (file-name-as-directory (file-truename default-directory)))
          (tools (familiar--commit-tools root t))
          (worktree (familiar--commit-tools root nil))
          (call (lambda (name &rest args)
                  ;; From elsewhere: the tools know their repository.
                  (let ((default-directory temporary-file-directory))
                    (apply (gptel-tool-function
                            (seq-find (lambda (tool) (equal (gptel-tool-name tool) name)) tools))
                           args)))))
     (should (string-match-p "feat: a file" (funcall call "git_log")))
     (should (string-match-p "chore: start" (funcall call "git_log" 5)))
     (should-not (string-match-p "chore: start" (funcall call "git_log" 5 "a.txt")))
     (should (string-match-p "\\+hello" (funcall call "git_show" "HEAD")))
     (should (string-match-p "\\+hello" (funcall call "git_show" "HEAD~0" "a.txt")))
     ;; As staged, not as the working tree has it.
     (should (equal (funcall call "read_file" "a.txt") "hello\nworld\nagain\n"))
     (should (equal (funcall call "read_file" "a.txt" 2 2) "world"))
     ;; As the working tree has it, for a commit of everything.
     (setq tools worktree)
     (should (equal (funcall call "read_file" "a.txt") "not staged\n"))
     ;; Not out of the repository, and no options in disguise.
     (dolist (bad '("../x" "/etc/passwd" "-o/tmp/x" "a/../../x" ""))
       (should (string-prefix-p "Error" (funcall call "read_file" bad))))
     (should (string-prefix-p "Error" (funcall call "git_log" 3 "--output=/tmp/x")))
     (dolist (bad '("--output=/tmp/x" "HEAD; rm -rf x" "main" "-p" ""))
       (should (string-prefix-p "Error" (funcall call "git_show" bad))))
     (should (string-prefix-p "Error" (funcall call "git_show" "HEAD" "../x")))
     ;; A link out of the repository isn't followed.
     (make-symbolic-link "/etc/hostname" "out")
     (should (string-prefix-p "Error" (funcall call "read_file" "out"))))))

(ert-deftest familiar-magit/the-menu-says-why-how-and-how-thoroughly ()
  (skip-unless test-familiar-magit--has-magit)
  (let (wrote committed)
    (cl-letf (((symbol-function 'familiar-commit-message)
               (lambda (&rest args) (setq wrote args)))
              ((symbol-function 'familiar-magit--commit)
               (lambda (&rest args) (setq committed args))))
      ;; From Magit's commit menu: a commit, with its arguments.
      (let ((familiar-magit--commit-args '("--all")))
        (familiar-magit-commit-as-said
         '("--why=the cache grew" "--how=a long body; Co-Authored-By: Claude" "--thorough"))
        (should (equal committed
                       '(("--all") "the cache grew" "a long body; Co-Authored-By: Claude" t nil)))
        (should-not wrote))
      ;; In a commit message buffer: written there.
      (with-temp-buffer
        (setq-local git-commit-mode t)
        (familiar-magit-commit-as-said '("--tier-up"))
        ;; Not ticked in the menu: not thoroughly, whatever the default.
        (should (equal wrote '(t nil nil quick)))))
    ;; The menu opens with thoroughly ticked where it is the default.
    (let ((value (plist-get (symbol-plist 'familiar-magit-commit-menu) 'transient--prefix)))
      (let ((familiar-commit-thorough t))
        (should (equal (funcall (oref value default-value)) '("--thorough"))))
      (let ((familiar-commit-thorough nil))
        (should-not (funcall (oref value default-value)))))
    ;; The menu's heading says what always holds.
    (let ((familiar-commit-instructions "Conventional Commits"))
      (should (string-match-p "Always: Conventional Commits" (familiar-magit--standing))))
    (let ((familiar-commit-instructions nil))
      (should (string-match-p "No standing instructions" (familiar-magit--standing))))))

(ert-deftest familiar/reads-pass-on-the-answer-only ()
  "With tools to look things up, the callback gets the answer, not the way to it."
  (skip-unless test-familiar-available)
  (let* ((familiar-backend test-familiar-backend)
         (familiar-ledger-file (make-temp-file "familiar-ledger"))
         (familiar--spent nil)
         (familiar-request-via 'api)
         (familiar-task-via nil)
         (tool (gptel-make-tool :name "look" :description "Look" :args nil
                                :function (lambda () "seen") :category "test"))
         got offered)
    (unwind-protect
        (cl-letf (((symbol-function 'gptel-request)
                   (cl-function
                    (lambda (_prompt &key callback &allow-other-keys)
                      (setq offered gptel-tools)
                      (let ((info (list :tokens (list :input 10 :output 5 :cached 0))))
                        ;; Said before looking; the calls; their results; the answer.
                        (plist-put info :tool-use '((:name "look")))
                        (funcall callback "Let me look first." info)
                        (funcall callback '(tool-result . nil) info)
                        (plist-put info :tool-use nil)
                        (funcall callback "feat: the answer" info))))))
          (familiar-request "p" :task 'commit :reads (list tool)
                            :callback (lambda (response _info) (push response got)))
          (should (equal got '("feat: the answer")))
          (should (equal offered (list tool))))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar/reads-are-served-to-the-agent-and-withdrawn ()
  (skip-unless test-familiar-available)
  (require 'familiar-agent)
  (require 'familiar-agent-tools)
  (let* ((familiar-ledger-file (make-temp-file "familiar-ledger"))
         (familiar--spent nil)
         (familiar-mcp-http--server nil)
         (familiar-mcp-http-port 0)
         (tool (gptel-make-tool :name "look" :description "Look" :args nil
                                :function (lambda () "seen") :category "test"))
         options finish got)
    (unwind-protect
        (cl-letf (((symbol-function 'familiar-agent-available-p) (lambda (&rest _) t))
                  ((symbol-function 'familiar-agent-request)
                   (lambda (_prompt &rest args)
                     (setq options (plist-get args :options)
                           finish (plist-get args :callback)))))
          (familiar-request "p" :task 'commit :via 'agent :reads (list tool) :silent t
                            :callback (lambda (response _info) (push response got)))
          ;; Its tools, run unasked, where the agent finds them.
          (should (equal (plist-get options :allowed-tools) '("mcp__emacs__look")))
          (should (file-readable-p (plist-get options :mcp-config)))
          (should (= (hash-table-count familiar-agent-tools--offers) 1))
          (funcall finish "feat: the answer"
                   (list :tokens '(:input 1 :output 1 :cached 0) :model "claude-haiku-5-5"))
          (should (equal got '("feat: the answer")))
          ;; Answered: no longer served, the token's file gone.
          (should (= (hash-table-count familiar-agent-tools--offers) 0))
          (should-not (file-exists-p (plist-get options :mcp-config))))
      (clrhash familiar-agent-tools--offers)
      (when (process-live-p familiar-mcp-http--server) (delete-process familiar-mcp-http--server))
      (delete-file familiar-ledger-file))))

(provide 'familiar-magit-test)

;;; familiar-magit-test.el ends here
