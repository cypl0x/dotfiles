;;; familiar-acp-live.el --- Live check and timing of the ACP transport -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The `acp' transport against a real ACP agent (`familiar-agent-acp-command',
;; claude-agent-acp by default), in a session of its own in a temporary
;; directory: two short turns, with the time to the first word.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-acp-live.el \
;;         -f familiar-acp-live
;;
;;; Code:

(require 'familiar-agent)
(require 'familiar-agent-acp)
(require 'familiar-agent-claude)        ; for the variables it unsets

(defvar familiar-acp-live-model "haiku" "The model asked for (nil: the agent's).")

(defun familiar-acp-live--turn (session prompt)
  "Ask SESSION PROMPT; return the event that ended the turn."
  (let (end (deadline (+ (float-time) 120)))
    (familiar-agent-prompt session prompt
                           (lambda (e) (when (memq (plist-get e :type) '(done error)) (setq end e))))
    (while (and (not end) (< (float-time) deadline)) (accept-process-output nil 0.01))
    (unless end (error "Timed out: %s" prompt))
    (when (eq (plist-get end :type) 'error) (error "Turn failed: %s" (plist-get end :message)))
    end))

(defun familiar-acp-live ()
  "Two turns; print timings; exit non-zero on a failure."
  (let* ((dir (make-temp-file "familiar-acp-live" t))
         ;; As the claude transport does: not this Emacs' own agent's
         ;; environment, nor an API key.
         (process-environment
          (seq-remove (lambda (var)
                        (seq-some (lambda (name) (string-prefix-p (concat name "=") var))
                                  familiar-agent-claude-unset-environment))
                      process-environment))
         (started (float-time))
         (session (familiar-agent-start :transport 'acp :directory dir
                                        :model familiar-acp-live-model
                                        :system "Answer in one short line."))
         (ok t))
    (unwind-protect
        (let* ((first (familiar-acp-live--turn session "Reply with exactly: pong"))
               (cold (- (float-time) started))
               (second (familiar-acp-live--turn session "What did I just ask you to reply with? One word.")))
          (princ (format "command: %s  model: %s  session: %s\n"
                         (string-join familiar-agent-acp-command " ")
                         (or (plist-get first :model) "the agent's own")
                         (familiar-agent-session-id session)))
          (princ (format "turn 1: %S  first word %.2f s after the prompt was ready, %.2f s after the start; total %.2f s\n"
                         (string-trim (plist-get first :text))
                         (or (plist-get first :first-token) -1)
                         cold (plist-get first :seconds)))
          (princ (format "turn 2: %S  first word %.2f s, total %.2f s\n"
                         (string-trim (plist-get second :text))
                         (or (plist-get second :first-token) -1) (plist-get second :seconds)))
          (princ (format "tokens: %S  cost said: %S\n" (plist-get second :tokens)
                         (plist-get second :equivalent)))
          (unless (string-match-p "pong" (plist-get first :text)) (setq ok nil))
          (unless (string-match-p "pong" (plist-get second :text)) (setq ok nil)))
      (familiar-agent-stop session)
      (delete-directory dir t))
    (princ (if ok "ACP LIVE OK\n" "ACP LIVE FAILED\n"))
    (kill-emacs (if ok 0 1))))

(provide 'familiar-acp-live)
;;; familiar-acp-live.el ends here
