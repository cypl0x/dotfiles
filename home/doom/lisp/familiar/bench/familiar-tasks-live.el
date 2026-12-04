;;; familiar-tasks-live.el --- Live check: familiar's tasks on the subscription -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The commands that aren't conversations (commit message, explain), with
;; `familiar-request-via' set to the agent, against the real Claude Code, in
;; a temporary repository.  Two short answers from the fast model, on the
;; subscription.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-tasks-live.el \
;;         -f familiar-tasks-live
;;
;;; Code:

(require 'familiar)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-agent-claude)

(defun familiar-tasks-live--wait (predicate what)
  "Wait for PREDICATE at most two minutes, or fail naming WHAT."
  (let ((deadline (+ (float-time) 120)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (unless (funcall predicate) (error "Timed out: %s" what))))

(defun familiar-tasks-live ()
  "Run the live check; print what came back; exit non-zero on a failure."
  (let* ((repo (make-temp-file "familiar-tasks-live" t))
         (default-directory (file-name-as-directory repo))
         (familiar-ledger-file (expand-file-name "ledger.eld" repo))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (familiar-request-via 'agent)
         (familiar-task-via nil)
         (familiar-notify-function (lambda (title body) (princ (format "NOTIFY %s: %s\n" title body))))
         (ok t))
    (cl-flet ((check (what value)
                (princ (format "%-52s %s\n" what (if value "ok" "FAILED")))
                (unless value (setq ok nil))))
      (unwind-protect
          (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
                    ((symbol-function 'pop-to-buffer) (lambda (&rest _) nil))
                    ((symbol-function 'gptel-request)
                     (lambda (&rest _) (error "Asked the API"))))
            (dolist (args '(("init" "-q" "-b" "main")
                            ("-c" "user.name=t" "-c" "user.email=t@t"
                             "commit" "-q" "--allow-empty" "-m" "chore: start the project")))
              (apply #'process-file "git" nil nil nil args))
            (write-region "(defun add (a b)\n  \"Add A and B.\"\n  (+ a b))\n" nil "add.el")
            (process-file "git" nil nil nil "add" "add.el")
            ;; A commit message into the buffer it is asked from.
            (with-temp-buffer
              (insert "\n# Please enter the commit message\n")
              (let ((started (float-time)))
                (familiar-commit-message)
                (familiar-tasks-live--wait (lambda () (> (buffer-size) 40)) "commit message")
                (princ (format "commit message (%.1f s): %s\n" (- (float-time) started)
                               (car (split-string (buffer-string) "\n")))))
              (check "a commit message in house style"
                     (string-match-p "\\`[a-z]+\\(?:([^)]+)\\)?: " (buffer-string))))
            ;; An explanation, streamed into its buffer.
            (with-temp-buffer
              (emacs-lisp-mode)
              (insert-file-contents "add.el")
              (goto-char 8)
              (familiar-explain))
            (familiar-tasks-live--wait (lambda () (= (length (familiar--ledger)) 2)) "explanation")
            (let ((out (get-buffer "*familiar*")))
              (check "an explanation in its buffer"
                     (and out (with-current-buffer out
                                (princ (format "explanation: %s…\n"
                                               (truncate-string-to-width
                                                (replace-regexp-in-string "\n+" " " (buffer-string)) 150)))
                                (princ (format "its header: %s\n" header-line-format))
                                (and (string-match-p "add\\|sum" (buffer-string))
                                     ;; Streamed to its end: the token counts are in.
                                     (string-match-p "[0-9]+ in / [0-9]+ out" header-line-format))))))
            (let ((ledger (familiar--ledger)))
              (princ (format "ledger: %S\n" ledger))
              (check "both on the subscription, nothing spent"
                     (and (equal (sort (mapcar (lambda (e) (nth 2 e)) ledger) #'string<) '(commit explain))
                          (seq-every-p (lambda (e) (and (eq (nth 10 e) 'agent) (= (nth 6 e) 0.0))) ledger)
                          (= (familiar-spent) 0.0)))
              (check "worth something at API prices"
                     (seq-every-p (lambda (e) (> (nth 11 e) 0)) ledger))))
        (familiar-agent-stop-all)
        (delete-directory repo t)))
    (princ (if ok "TASKS LIVE OK\n" "TASKS LIVE FAILED\n"))
    (kill-emacs (if ok 0 1))))

(provide 'familiar-tasks-live)
;;; familiar-tasks-live.el ends here
