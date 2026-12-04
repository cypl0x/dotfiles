;;; familiar-ask-live.el --- Live check: M-ß answered by the agent -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; `familiar-ask' with @agent against the real Claude Code, in a batch Emacs
;; (not your session), conversations, ledger and history in a temporary
;; directory.  Three short answers from the fast model, on the subscription.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-ask-live.el \
;;         -f familiar-ask-live
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-history)

(defun familiar-ask-live--wait (buffer-name)
  "Wait until the agent's turn in the buffer named BUFFER-NAME is over."
  (let ((deadline (+ (float-time) 120)))
    (while (and (< (float-time) deadline)
                (or (not (get-buffer buffer-name))
                    (buffer-local-value 'familiar-ask--agent-turn (get-buffer buffer-name))))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.2)
    (when (buffer-local-value 'familiar-ask--agent-turn (get-buffer buffer-name))
      (error "Timed out"))))

(defun familiar-ask-live ()
  "Ask, follow up, change backend words; print the conversation and the ledger."
  (let* ((tmp (make-temp-file "familiar-ask-live" t))
         (familiar-ask-directory (expand-file-name "ask/" tmp))
         (familiar-history-directory (expand-file-name "history/" tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (name familiar-ask--buffer-name)
         (default-directory (file-name-as-directory tmp)))
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (with-temp-buffer
            (emacs-lisp-mode)
            (insert "(defun add (a b)\n  \"Add A and B.\"\n  (- a b))\n")
            (goto-char 8)
            (familiar-ask "Is there a bug in this function? One sentence. Then a fenced elisp block with the fix. @agent @fast")
            (familiar-ask-live--wait name)
            ;; Another effort: another process, which must take the session up.
            (familiar-ask "Name the function you just fixed, one word, in `code` markup. @follow-up @effort:low")
            (familiar-ask-live--wait name)
            (with-current-buffer name
              (let ((session familiar-ask--agent-session))
                (princ (format "effort: %s  tools offered: %d\n"
                               (familiar-agent-session-effort session)
                               (length (plist-get (familiar-agent-session-options session)
                                                  :emacs-tools))))
                (unless (equal (familiar-agent-session-effort session) "low")
                  (error "@effort didn't reach the agent"))))
            (with-current-buffer name
              (princ (replace-regexp-in-string
                      "^#\\+begin_context\\(?:.\\|\n\\)*?#\\+end_context" "[context]"
                      (buffer-substring-no-properties (point-min) (point-max))))
              (princ (format "\nheader: %s\n" (familiar-ask--header-line)))
              (princ (format "suggestions: %S\n" (mapcar #'car (familiar-ask-suggestions))))
              (princ (format "saved: %s  session: %s\n" (not (buffer-modified-p))
                             (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION")))
              (unless (string-match-p "(\\+ a b)" (buffer-string)) (error "No fix in the answer"))
              (unless (string-match-p "=add=" (buffer-string)) (error "Follow-up lost the conversation, or no Org markup")))
            (princ (format "ledger: %S\n" (familiar--ledger)))
            (princ (format "spent: %s\n" (familiar-spent)))
            (princ "ASK LIVE OK\n"))
        (familiar-agent-stop-all)
        (when (get-buffer name)
          (with-current-buffer name (set-buffer-modified-p nil))
          (kill-buffer name))
        (delete-directory tmp t)))))

(provide 'familiar-ask-live)
;;; familiar-ask-live.el ends here
