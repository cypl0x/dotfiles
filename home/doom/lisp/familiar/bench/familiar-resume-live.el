;;; familiar-resume-live.el --- Live check: a conversation across two Emacsen -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Against the real Claude Code: one batch Emacs asks and exits; a second
;; one reopens the conversation's file and follows up.  The agent must know
;; what was said (its session is resumed by the id kept in the file) without
;; being sent it again, and the follow-up must go to the agent though the
;; default is the API.  FAMILIAR_RESUME_DIR is a directory both share.
;;
;;   d=$(mktemp -d)
;;   FAMILIAR_RESUME_DIR=$d emacs -Q --batch -l test/familiar-test-helper.el \
;;       -l bench/familiar-resume-live.el -f familiar-resume-live-first
;;   FAMILIAR_RESUME_DIR=$d emacs -Q --batch -l test/familiar-test-helper.el \
;;       -l bench/familiar-resume-live.el -f familiar-resume-live-second
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-history)

(defmacro familiar-resume-live--with (&rest body)
  "Run BODY with everything kept under FAMILIAR_RESUME_DIR."
  `(let* ((tmp (file-name-as-directory (or (getenv "FAMILIAR_RESUME_DIR")
                                           (error "Set FAMILIAR_RESUME_DIR"))))
          (familiar-ask-directory (expand-file-name "ask/" tmp))
          (familiar-history-directory (expand-file-name "history/" tmp))
          (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
          (familiar--spent nil)
          (familiar-budget nil)
          (familiar-ask-backend 'api)
          (familiar-ask-notify-after nil)
          (familiar-ask-agent-tools nil)
          (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
          (default-directory tmp))
     (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil))
               ((symbol-function 'pop-to-buffer) #'ignore)
               ((symbol-function 'gptel-send) (lambda (&rest _) (error "Went to the API"))))
       (unwind-protect (progn ,@body)
         (familiar-agent-stop-all)))))

(defun familiar-resume-live--wait ()
  "Wait until the running conversation's turn is over and saved."
  (let ((deadline (+ (float-time) 180))
        (busy (lambda ()
                (let ((buf (get-buffer familiar-ask--buffer-name)))
                  (or (not buf) (buffer-local-value 'familiar-ask--agent-turn buf))))))
    (while (and (< (float-time) deadline) (funcall busy))
      (accept-process-output nil 0.05))
    (accept-process-output nil 0.3)
    (when (funcall busy) (error "Timed out"))))

(defun familiar-resume-live-first ()
  "Ask, and leave."
  (familiar-resume-live--with
   (with-temp-buffer
     (familiar-ask "Remember the word: bittern. Reply with exactly: noted @agent @fast @effort:low")
     (familiar-resume-live--wait)
     (with-current-buffer familiar-ask--buffer-name
       (princ (format "first Emacs (pid %d): %s  session %s  saved %s\n" (emacs-pid)
                      (file-name-nondirectory buffer-file-name)
                      (familiar-ask--agent-kept-id) (not (buffer-modified-p))))))))

(defun familiar-resume-live-second ()
  "Reopen what the first left, and follow up."
  (familiar-resume-live--with
   (let ((file (car (directory-files familiar-ask-directory t "\\.org\\'")))
         id)
     (familiar-ask-open-conversation file)
     (with-current-buffer familiar-ask--buffer-name
       (setq id (familiar-ask--agent-kept-id))
       (unless (eq familiar-ask--backend 'agent) (error "Not the agent's any more")))
     (familiar-ask "Which word did I ask you to remember? The word only. @follow-up")
     (familiar-resume-live--wait)
     (with-current-buffer familiar-ask--buffer-name
       (let* ((turn (familiar-ask--last-turn))
              (answer (string-trim (buffer-substring-no-properties
                                    (car (plist-get turn :answer)) (cdr (plist-get turn :answer)))))
              (session familiar-ask--agent-session))
         (princ (format "second Emacs (pid %d): answered %S  session %s  resumed %s\n" (emacs-pid)
                        answer (familiar-ask--agent-kept-id)
                        (plist-get (familiar-agent-session-options session) :resume)))
         (unless (string-match-p "bittern" answer) (error "The agent lost the conversation"))
         (unless (equal (familiar-ask--agent-kept-id) id) (error "Another session"))
         (princ "RESUME LIVE OK\n"))))))

(provide 'familiar-resume-live)
;;; familiar-resume-live.el ends here
