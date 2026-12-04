;;; familiar-agent-live.el --- Live checks of the agent backend -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Against the real Claude Code, in sessions of their own in a temporary
;; directory (never one you work in).  Uses the subscription: a handful of
;; one-line answers from the small model.
;;
;;   emacs -Q --batch -L . -l bench/familiar-agent-live.el -f familiar-agent-live
;;
;;; Code:

(require 'familiar-agent)
(require 'familiar-agent-claude)

(defun familiar-agent-live--wait (predicate seconds what)
  "Wait for PREDICATE at most SECONDS, or fail naming WHAT."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless (funcall predicate) (error "Timed out: %s" what))))

(defun familiar-agent-live--ask (session prompt &optional on-text)
  "Ask SESSION PROMPT and wait; return the `done' event (or signal the error)."
  (let (end)
    (familiar-agent-prompt
     session prompt
     (lambda (e)
       (pcase (plist-get e :type)
         ('text (when on-text (funcall on-text e)))
         ((or 'done 'error) (setq end e)))))
    (familiar-agent-live--wait (lambda () end) 120 prompt)
    (when (eq (plist-get end :type) 'error) (error "Turn failed: %s" (plist-get end :message)))
    end))

(defun familiar-agent-live ()
  "Run the live checks; print what was measured; exit non-zero on a failure."
  (let* ((dir (make-temp-file "familiar-agent-live" t))
         (default-directory (file-name-as-directory dir))
         (t0 (float-time))
         (session (familiar-agent-start :model "haiku" :system "You are a terse test responder."
                                        :options '(:name "familiar live check")))
         id)
    (unwind-protect
        (progn
          ;; 1. Does the agent get ready before it is asked anything?
          (let ((ready (condition-case nil
                           (progn (familiar-agent-live--wait
                                   (lambda () (familiar-agent-session-ready session)) 8 "ready")
                                  (- (float-time) t0))
                         (error nil))))
            (princ (format "ready before a prompt: %s\n" (if ready (format "yes, %.2f s" ready) "no"))))
          ;; 2. Two turns in one process: it keeps the conversation.
          (let ((one (familiar-agent-live--ask session "Remember the number 41. Reply with exactly: ok"))
                (two (familiar-agent-live--ask session "That number plus one? Digits only.")))
            (princ (format "turn 1: %S  first token %.2f s, total %.2f s, tokens %S\n"
                           (plist-get one :text) (plist-get one :first-token)
                           (plist-get one :seconds) (plist-get one :tokens)))
            (princ (format "turn 2: %S  first token %.2f s, total %.2f s, tokens %S\n"
                           (plist-get two :text) (plist-get two :first-token)
                           (plist-get two :seconds) (plist-get two :tokens)))
            (princ (format "billing: %s  model: %s  cost %s  equivalent %s\n"
                           (plist-get two :billing) (plist-get two :model)
                           (plist-get two :cost) (plist-get two :equivalent)))
            (unless (string-match-p "42" (plist-get two :text)) (error "Conversation not kept"))
            (unless (eq (plist-get two :billing) 'subscription) (error "Not on the subscription")))
          (princ (format "rate limit: %S\n" (familiar-agent-session-rate-limit session)))
          ;; 3. Cancel mid-answer.
          (let* ((seen 0) cancelled-at
                 (end (familiar-agent-live--ask
                       session "Count from 1 to 300, one number per line."
                       (lambda (_e)
                         (when (= (cl-incf seen) 2)
                           (setq cancelled-at (float-time))
                           (familiar-agent-cancel session))))))
            (princ (format "cancel: stop-reason %S, cancelled %S, %d chars, ended %.2f s after the cancel, session %s\n"
                           (plist-get end :stop-reason) (plist-get end :cancelled)
                           (length (plist-get end :text)) (- (float-time) cancelled-at)
                           (familiar-agent-session-state session)))
            (unless (plist-get end :cancelled) (error "Not cancelled")))
          ;; 4. Still usable after the cancel.
          (let ((after (familiar-agent-live--ask session "Reply with exactly: alive")))
            (princ (format "after cancel: %S\n" (plist-get after :text))))
          ;; 5. Resume in a new process.
          (setq id (familiar-agent-session-id session))
          (familiar-agent-stop session)
          (familiar-agent-live--wait
           (lambda () (not (process-live-p (familiar-agent-session-process session)))) 10 "exit")
          (let* ((resumed (familiar-agent-start :model "haiku" :options (list :resume id)))
                 (end (familiar-agent-live--ask resumed "Which number did I ask you to remember? Digits only.")))
            (princ (format "resumed %s: %S (session id now %s)\n" id (plist-get end :text)
                           (familiar-agent-session-id resumed)))
            (familiar-agent-stop resumed)
            (unless (string-match-p "41" (plist-get end :text)) (error "Resume lost the conversation")))
          (princ "LIVE OK\n"))
      (familiar-agent-stop-all)
      (delete-directory dir t))))

(provide 'familiar-agent-live)
;;; familiar-agent-live.el ends here
