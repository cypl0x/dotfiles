;;; lisp/+agent-notify.el --- An agent-shell that needs you says so on the desktop -*- lexical-binding: t; -*-
;;
;; What Claude Code's Notification hook does for a session in a terminal
;; (home/hyprland/scripts/claude-notify.sh), for sessions in agent-shell:
;;
;;   a questionnaire        sticky, critical   until you answer it
;;   a permission question  sticky, critical   until you answer it
;;   an error               sticky, critical   until you look
;;   the turn is finished   sticky, normal     until you look (only turns of
;;                          `+agent-notify-done-min-seconds' or more)
;;
;; Nothing is sent while you are looking at the session (its buffer or its
;; prompt box in a window of the focused frame).  Clicking a notification
;; goes to the session.  A notification closes by itself once it is answered
;; or you look at the session, so none pile up (as 175 once did with the
;; terminal hook).  SPC o N lists what was sent (+notify.el).
;;
;; Through agent-shell's own events (`agent-shell-subscribe-to'), no advice.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)

(declare-function agent-shell-subscribe-to "ext:agent-shell" (&rest args))
(declare-function agent-shell-viewport--buffer "ext:agent-shell-viewport" (&rest args))
(declare-function notifications-notify "notifications" (&rest params))
(declare-function notifications-close-notification "notifications" (id &optional bus))
(declare-function +notify--log "+notify" (title body &optional urgency))
(defvar agent-shell--state)

(defgroup +agent-notify nil
  "Desktop notifications when an agent-shell session needs you."
  :group 'agent-shell)

(defcustom +agent-notify-kinds '(question permission error done)
  "What is announced on the desktop.
`question' a questionnaire, `permission' a permission question, `error'
a failed request, `done' a finished turn."
  :type '(set (const question) (const permission) (const error) (const done))
  :group '+agent-notify)

(defcustom +agent-notify-done-min-seconds 20
  "A turn that finished faster than this is not announced.
You are most likely still there."
  :type 'number
  :group '+agent-notify)

(defvar +agent-notify-watching-function #'+agent-notify--watching-p
  "Called with a shell buffer: non-nil when you are looking at that session.")

(defvar +agent-notify-send-function #'+agent-notify--desktop
  "Called with BUFFER, KIND, TITLE, BODY: sends it, returns an id or nil.")

(defvar +agent-notify-close-function #'+agent-notify--desktop-close
  "Called with the id `+agent-notify-send-function' returned.")

(defvar-local +agent-notify--open nil
  "The notifications still showing for this session: ((KIND . ID) …).")

(defvar-local +agent-notify--turn-start nil
  "When the running turn began (`float-time'), or nil.")

(defvar-local +agent-notify--subscribed nil
  "Non-nil once this shell's events are subscribed to.")

;;;; Are you looking? ─────────────────────────────────────────────────────────

(defun +agent-notify--session-buffers (buffer)
  "BUFFER and its prompt box (viewport), if it has one."
  (delq nil
        (list buffer
              (and (fboundp 'agent-shell-viewport--buffer)
                   (ignore-errors
                     (agent-shell-viewport--buffer :shell-buffer buffer
                                                   :existing-only t))))))

(defun +agent-notify--watching-p (buffer)
  "Non-nil when BUFFER's session is in a window of a frame that has focus."
  (let ((buffers (+agent-notify--session-buffers buffer)))
    (cl-some (lambda (frame)
               (and (eq (frame-focus-state frame) t)
                    (cl-some (lambda (window) (memq (window-buffer window) buffers))
                             (window-list frame 'no-minibuffer))))
             (frame-list))))

;;;; Sending and closing ─────────────────────────────────────────────────────

(defun +agent-notify--focus-emacs ()
  "Ask the compositor for Emacs' window: Wayland gives no focus to who asks."
  (when (getenv "HYPRLAND_INSTANCE_SIGNATURE")
    (when-let* ((program (or (executable-find "hypr-dispatch")
                             (and (executable-find "hyprctl") "hyprctl"))))
      (apply #'call-process program nil 0 nil
             (append (and (equal program "hyprctl") '("dispatch"))
                     (list "focuswindow" (format "pid:%d" (emacs-pid))))))))

(defun +agent-notify-jump (buffer)
  "Go to the session in BUFFER: its window if it has one, else show it."
  (when (buffer-live-p buffer)
    (if-let* ((window (get-buffer-window buffer t)))
        (progn (select-frame-set-input-focus (window-frame window))
               (select-window window))
      (select-frame-set-input-focus (selected-frame))
      (pop-to-buffer buffer))
    (+agent-notify--focus-emacs)
    (+agent-notify--close buffer)))

(defun +agent-notify--desktop (buffer kind title body)
  "Send TITLE and BODY for BUFFER; sticky, critical unless KIND is `done'."
  (when (require 'notifications nil t)
    (ignore-errors
      (notifications-notify
       :app-name "Emacs · agent"
       :title title
       :body body
       :urgency (if (eq kind 'done) 'normal 'critical)
       :timeout 0                       ; stays until closed
       :actions '("default" "Go to the session")
       :on-action (lambda (&rest _) (+agent-notify-jump buffer))
       :on-close (lambda (id &rest _)
                   (when (buffer-live-p buffer)
                     (with-current-buffer buffer
                       (setq +agent-notify--open
                             (cl-remove id +agent-notify--open :key #'cdr)))))))))

(defun +agent-notify--desktop-close (id)
  (ignore-errors (notifications-close-notification id)))

(defun +agent-notify--close (buffer &optional kind)
  "Close BUFFER's notifications, all of them or those of KIND."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let (keep)
        (pcase-dolist (`(,k . ,id) +agent-notify--open)
          (if (or (not kind) (eq k kind))
              (funcall +agent-notify-close-function id)
            (push (cons k id) keep)))
        (setq +agent-notify--open (nreverse keep))))))

(defun +agent-notify--send (buffer kind title body)
  "Announce KIND for BUFFER unless you are looking at it or it is switched off."
  (when (and (memq kind +agent-notify-kinds)
             (buffer-live-p buffer)
             (not (funcall +agent-notify-watching-function buffer)))
    (+agent-notify--close buffer kind)  ; one of a kind at a time
    (let ((body (truncate-string-to-width
                 (string-trim (replace-regexp-in-string "[ \t\n]+" " " (or body "")))
                 300 nil nil "…")))
      (when (fboundp '+notify--log)
        (+notify--log title body (unless (eq kind 'done) 'critical)))
      (when-let* ((id (funcall +agent-notify-send-function buffer kind title body)))
        (with-current-buffer buffer
          (push (cons kind id) +agent-notify--open))))))

;;;; What happened ───────────────────────────────────────────────────────────

(defun +agent-notify--name (buffer)
  "How the session in BUFFER is named in a notification's title."
  (let ((name (buffer-name buffer)))
    (if (string-match "\\`\\*?\\(.*?\\)\\*?\\'" name) (match-string 1 name) name)))

(defun +agent-notify--duration (seconds)
  "SECONDS as \"45 s\", \"3 min\" or \"1 h 05 min\"."
  (cond ((< seconds 90) (format "%d s" (round seconds)))
        ((< seconds 3600) (format "%d min" (round seconds 60)))
        (t (format "%d h %02d min" (floor seconds 3600)
                   (floor (mod seconds 3600) 60)))))

(defun +agent-notify--on-event (event)
  "Handle agent-shell's EVENT in the shell buffer (the current buffer)."
  (let ((buffer (current-buffer))
        (data (map-elt event :data)))
    (pcase (map-elt event :event)
      ('input-submitted
       (setq +agent-notify--turn-start (float-time))
       (+agent-notify--close buffer))
      ('elicitation-request
       (+agent-notify--send
        buffer 'question
        (format "%s asks" (+agent-notify--name buffer))
        (or (map-elt data :message)
            (map-nested-elt agent-shell--state
                            (list :tool-calls (map-elt data :tool-call-id) :title))
            "A question is waiting for your answer")))
      ('elicitation-response (+agent-notify--close buffer 'question))
      ('permission-request
       (+agent-notify--send
        buffer 'permission
        (format "%s needs permission" (+agent-notify--name buffer))
        (or (map-nested-elt data '(:tool-call :title)) "A tool call waits for you")))
      ('permission-response (+agent-notify--close buffer 'permission))
      ('error
       (setq +agent-notify--turn-start nil)
       (+agent-notify--send
        buffer 'error
        (format "%s failed" (+agent-notify--name buffer))
        (format "%s" (or (map-elt data :message) "The request failed"))))
      ('turn-complete
       (let ((took (and +agent-notify--turn-start
                        (- (float-time) +agent-notify--turn-start))))
         (setq +agent-notify--turn-start nil)
         (+agent-notify--close buffer 'question)
         (+agent-notify--close buffer 'permission)
         (when (and took (>= took +agent-notify-done-min-seconds))
           (+agent-notify--send
            buffer 'done
            (format "%s is waiting for you" (+agent-notify--name buffer))
            (format "Finished after %s" (+agent-notify--duration took))))))
      ('clean-up (+agent-notify--close buffer)))))

;;;; The context is nearly full ──────────────────────────────────────────────
;;
;; Claude Code's hook (home/claude/context-watch.sh) warns when a session's
;; context is nearly full.  It knows the session by its id and its directory
;; only: with two or three sessions in agent-shell, "Session in doom." did
;; not say which.  The hook asks here first.  A session of agent-shell is
;; announced under the name its buffer has, and a click goes to it; any other
;; session the hook announces itself.

(defun +agent-notify-session-buffer (id)
  "The agent-shell buffer of the session with the id ID, or nil."
  (seq-find (lambda (buffer)
              (with-current-buffer buffer
                (and (derived-mode-p 'agent-shell-mode)
                     (bound-and-true-p agent-shell--state)
                     (equal id (ignore-errors
                                 (map-nested-elt agent-shell--state '(:session :id)))))))
            (buffer-list)))

(defun +agent-notify--wrap (text width)
  "TEXT in lines of at most WIDTH characters.
The notification daemon shows 41 whole; longer ones it cuts or breaks badly."
  (with-temp-buffer
    (insert text)
    (let ((fill-column width) (sentence-end-double-space nil))
      (fill-region (point-min) (point-max)))
    (string-trim (buffer-string))))

(defun +agent-notify-context (id left)
  "Say that the session ID has LEFT percent of its context left.
For the context hook.  Returns t when ID is a session of agent-shell and the
notification was sent (the hook then sends none of its own), else nil.
Sent also while you look at the session: what to do is in no buffer yet."
  (when-let* ((buffer (+agent-notify-session-buffer id)))
    (+agent-notify--close buffer 'context)
    (let ((title (format "Claude: %d%% context left" left))
          (body (concat (+agent-notify--wrap (+agent-notify--name buffer) 41) "\n"
                        "It was told to reach a stopping point\n"
                        "and to write its notes for the summary.\n"
                        "When it stops, type /compact there.\n"
                        "A click goes to the session.")))
      (when (fboundp '+notify--log) (+notify--log title body 'critical))
      (when-let* ((sent (funcall +agent-notify-send-function buffer 'context title body)))
        (with-current-buffer buffer
          (push (cons 'context sent) +agent-notify--open))
        t))))

;;;; Wiring ──────────────────────────────────────────────────────────────────

(defun +agent-notify--subscribe (buffer)
  "Subscribe to BUFFER's events, once, when it is an agent-shell with a state."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (and (not +agent-notify--subscribed)
                 (derived-mode-p 'agent-shell-mode)
                 (bound-and-true-p agent-shell--state)
                 (fboundp 'agent-shell-subscribe-to))
        (agent-shell-subscribe-to :shell-buffer buffer
                                  :on-event #'+agent-notify--on-event)
        (setq +agent-notify--subscribed t)))))

(defun +agent-notify-setup-h ()
  "On `agent-shell-mode-hook': subscribe once the shell has its state."
  (let ((buffer (current-buffer)))
    (run-at-time 0 nil #'+agent-notify--subscribe buffer)))

(defun +agent-notify-seen-h (&rest _)
  "Close the notifications of every session you are looking at now."
  (dolist (buffer (buffer-list))
    (when (and (buffer-local-value '+agent-notify--open buffer)
               (funcall +agent-notify-watching-function buffer))
      (+agent-notify--close buffer))))

(add-hook 'agent-shell-mode-hook #'+agent-notify-setup-h)
(add-hook 'window-selection-change-functions #'+agent-notify-seen-h)
(add-hook 'window-buffer-change-functions #'+agent-notify-seen-h)
(add-function :after after-focus-change-function #'+agent-notify-seen-h)

;; Sessions already running when this file is loaded.
(dolist (buffer (buffer-list))
  (+agent-notify--subscribe buffer))

(provide '+agent-notify)
;;; +agent-notify.el ends here
