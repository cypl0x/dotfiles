;;; familiar-queue-live.el --- Live check: asked while the agent answers -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Against the real Claude Code, in a batch Emacs (not your session), with
;; conversations, ledger and history in a temporary directory: two
;; follow-ups asked while the first answer is being written wait and are
;; asked in order, in the same session; then what the last answer took and
;; how the conversation is answered.  Three short answers from the fast
;; model, on the subscription.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-queue-live.el \
;;         -f familiar-queue-live
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-history)

(defun familiar-queue-live--wait (buffer-name)
  "Wait until nothing is answered or waits in the buffer named BUFFER-NAME."
  (let ((deadline (+ (float-time) 180))
        (busy (lambda ()
                (or (not (get-buffer buffer-name))
                    (buffer-local-value 'familiar-ask--agent-turn (get-buffer buffer-name))
                    (buffer-local-value 'familiar-ask--queue (get-buffer buffer-name))))))
    (while (and (< (float-time) deadline) (funcall busy))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.3)
    (when (funcall busy) (error "Timed out"))))

(defun familiar-queue-live ()
  "Ask three times without waiting; print the conversation and what it took."
  (let* ((tmp (make-temp-file "familiar-queue-live" t))
         (familiar-ask-directory (expand-file-name "ask/" tmp))
         (familiar-history-directory (expand-file-name "history/" tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-ask-notify-after nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (name familiar-ask--buffer-name)
         (default-directory (file-name-as-directory tmp)))
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (with-temp-buffer
            (text-mode)
            (insert "A list: apple, pear, plum.\n")
            (familiar-ask "Remember the number 41. Reply with exactly: noted @agent @fast @effort:low")
            (familiar-ask "Add one to the number you remember. Reply with the result only. @follow-up")
            (familiar-ask "Add one again to your last result. Reply with the result only. @follow-up")
            (with-current-buffer name
              (princ (format "waiting: %d  header: %s\n" (length familiar-ask--queue)
                             (familiar-ask--header-line)))
              (unless (= (length familiar-ask--queue) 2) (error "Not queued")))
            (familiar-queue-live--wait name)
            (with-current-buffer name
              (let ((text (replace-regexp-in-string
                           "^#\\+begin_context\\(?:.\\|\n\\)*?#\\+end_context\n?" ""
                           (buffer-substring-no-properties (point-min) (point-max)))))
                (princ text)
                (unless (string-match-p
                         "noted\\(?:.\\|\n\\)*\\*\\* Add one to\\(?:.\\|\n\\)*42\\(?:.\\|\n\\)*\\*\\* Add one again\\(?:.\\|\n\\)*43"
                         text)
                  (error "Not answered in order, or the agent lost the conversation")))
              (princ (format "\nusage: %s\n" (familiar-ask--usage-text familiar-ask--last-usage)))
              (pcase-dolist (`(,label . ,value) (familiar-ask--inspect-lines))
                (princ (format "%-15s %s\n" (concat label ":") value)))
              (unless (= (length (familiar-agent-sessions)) 1) (error "More than one process"))
              (unless familiar-ask--unseen (error "Not marked as unseen"))
              (princ (format "mode line: %s\n" (familiar-ask--mode-line))))
            (princ "QUEUE LIVE OK\n"))
        (familiar-agent-stop-all)
        (delete-directory tmp t)))))

(provide 'familiar-queue-live)
;;; familiar-queue-live.el ends here
