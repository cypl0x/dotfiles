;;; familiar-fork-live.el --- Live check: a conversation continued in a copy -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Against the real Claude Code, in a batch Emacs (not your session), with
;; conversations, ledger and history in a temporary directory: a
;; conversation is forked; the copy's agent knows what was said (its session
;; is forked, nothing is sent again) and has a session id of its own; the
;; original, reopened, knows nothing of what the copy was told.  Four short
;; answers from the fast model, on the subscription.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-fork-live.el \
;;         -f familiar-fork-live
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-history)

(defun familiar-fork-live--wait ()
  "Wait until the running conversation's turn is over."
  (let ((deadline (+ (float-time) 180))
        (busy (lambda ()
                (let ((buf (get-buffer familiar-ask--buffer-name)))
                  (or (not buf) (buffer-local-value 'familiar-ask--agent-turn buf))))))
    (while (and (< (float-time) deadline) (funcall busy))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.3)
    (when (funcall busy) (error "Timed out"))))

(defun familiar-fork-live--follow-up (text)
  "Type TEXT in the running conversation, send it, and return the answer."
  (with-current-buffer familiar-ask--buffer-name
    (goto-char (point-max))
    (insert text)
    (familiar-ask-send-follow-up))
  (familiar-fork-live--wait)
  (with-current-buffer familiar-ask--buffer-name
    (let ((turn (familiar-ask--last-turn)))
      (string-trim (buffer-substring-no-properties (car (plist-get turn :answer))
                                                   (cdr (plist-get turn :answer)))))))

(defun familiar-fork-live ()
  "Ask, fork, ask in the copy, ask in the original; print what each knows."
  (let* ((tmp (make-temp-file "familiar-fork-live" t))
         (familiar-ask-directory (expand-file-name "ask/" tmp))
         (familiar-history-directory (expand-file-name "history/" tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-ask-notify-after nil)
         (familiar-ask-agent-tools nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (default-directory (file-name-as-directory tmp))
         original original-id copy-id)
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
              ((symbol-function 'pop-to-buffer) #'ignore))
      (unwind-protect
          (with-temp-buffer
            (familiar-ask "Remember the word: heron. Reply with exactly: noted @agent @fast @effort:low")
            (familiar-fork-live--wait)
            (with-current-buffer familiar-ask--buffer-name
              (setq original buffer-file-name
                    original-id (familiar-ask--agent-kept-id))
              (familiar-ask-fork))
            (let ((answer (familiar-fork-live--follow-up
                           "Which word did I ask you to remember? Then remember a second one: otter. Reply with the first word only.")))
              (with-current-buffer familiar-ask--buffer-name
                (setq copy-id (familiar-ask--agent-kept-id))
                (princ (format "copy:     %s  answered %S  session %s  fork pending: %s\n"
                               (file-name-base buffer-file-name) answer copy-id
                               (familiar-ask--agent-property "FAMILIAR_AGENT_FORK"))))
              (unless (string-match-p "heron" answer) (error "The copy's agent lost the conversation"))
              (when (equal copy-id original-id) (error "The copy has the original's session")))
            (familiar-ask-open-conversation original)
            (let ((answer (familiar-fork-live--follow-up
                           "Did I ask you to remember a second word? Reply with exactly yes or no. Then the first word.")))
              (with-current-buffer familiar-ask--buffer-name
                (princ (format "original: %s  answered %S  session %s\n"
                               (file-name-base buffer-file-name) answer
                               (familiar-ask--agent-kept-id)))
                (unless (equal (familiar-ask--agent-kept-id) original-id)
                  (error "The original's session changed")))
              (unless (string-match-p "heron" answer) (error "The original lost the conversation"))
              (when (string-match-p "otter" answer) (error "The original knows what the copy was told")))
            (princ "FORK LIVE OK\n"))
        (familiar-agent-stop-all)
        (delete-directory tmp t)))))

(provide 'familiar-fork-live)
;;; familiar-fork-live.el ends here
