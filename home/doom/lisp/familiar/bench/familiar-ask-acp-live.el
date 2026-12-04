;;; familiar-ask-acp-live.el --- Live check: M-ß answered by an ACP agent -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; `familiar-ask' with @agent over the ACP transport, against the real
;; `familiar-agent-acp-command', in a batch Emacs (not your session): the
;; agent is given Emacs' tools as an MCP server of its session and must use
;; one; a follow-up stays in the session.  Two short answers.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-ask-acp-live.el \
;;         -f familiar-ask-acp-live
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-agent-acp)
(require 'familiar-agent-claude)        ; for the variables it unsets
(require 'familiar-history)

(defun familiar-ask-acp-live--wait ()
  "Wait until the running conversation's turn is over."
  (let ((deadline (+ (float-time) 180))
        (busy (lambda ()
                (let ((buf (get-buffer familiar-ask--buffer-name)))
                  (or (not buf) (buffer-local-value 'familiar-ask--agent-turn buf))))))
    (while (and (< (float-time) deadline) (funcall busy))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.3)
    (when (funcall busy) (error "Timed out"))))

(defun familiar-ask-acp-live ()
  "Ask over ACP with Emacs' tools; print the conversation."
  (let* ((tmp (make-temp-file "familiar-ask-acp-live" t))
         (familiar-ask-directory (expand-file-name "ask/" tmp))
         (familiar-history-directory (expand-file-name "history/" tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-ask-notify-after nil)
         (familiar-agent-transport 'acp)
         (familiar-ask-agent-prewarm nil)
         (familiar-ask-confirm-tools nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (process-environment
          (seq-remove (lambda (var)
                        (seq-some (lambda (name) (string-prefix-p (concat name "=") var))
                                  familiar-agent-claude-unset-environment))
                      process-environment))
         (default-directory (file-name-as-directory tmp)))
    (defvar familiar-ask-acp-live-marker "the heron flies at dusk")
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (with-temp-buffer
            (familiar-ask "Use your Emacs tool eval_elisp to evaluate the variable familiar-ask-acp-live-marker and reply with its value only. @agent @fast")
            (familiar-ask-acp-live--wait)
            (familiar-ask "How many words did that value have? The number only. @follow-up")
            (familiar-ask-acp-live--wait)
            (with-current-buffer familiar-ask--buffer-name
              (let ((text (replace-regexp-in-string
                           "^#\\+begin_context\\(?:.\\|\n\\)*?#\\+end_context\n?\\|^:PROPERTIES:\\(?:.\\|\n\\)*?:END:\n" ""
                           (buffer-substring-no-properties (point-min) (point-max))))
                    (session familiar-ask--agent-session))
                (princ text)
                (princ (format "\ntransport: %s  command: %s  sessions: %d  header: %s\n"
                               (familiar-agent-session-transport session)
                               (familiar-agent-session-command session)
                               (length (familiar-agent-sessions))
                               (familiar-ask--header-line)))
                (unless (eq (familiar-agent-session-transport session) 'acp) (error "Not ACP"))
                (unless (string-match-p "begin_tool (eval_elisp" text) (error "No tool call shown"))
                (unless (string-match-p "the heron flies at dusk" text) (error "The tool wasn't used"))
                (unless (string-match-p "^5\\b" (car (last (split-string (string-trim text) "\\*\\* " t))))
                  (princ "(note: the follow-up's answer isn't a bare 5)\n"))))
            (princ "ASK ACP LIVE OK\n"))
        (familiar-agent-stop-all)
        (delete-directory tmp t)))))

(provide 'familiar-ask-acp-live)
;;; familiar-ask-acp-live.el ends here
