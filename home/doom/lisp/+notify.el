;;; lisp/+notify.el --- Desktop notifications from Emacs -*- lexical-binding: t; -*-
;;
;; `+notify' sends a desktop notification (D-Bus → notify-send fallback)
;; and echoes to *Messages*.  Use it from anywhere:
;;
;;   (+notify "Build done" "nrs finished in 42 s")
;;   (+notify "Error" "flake check failed" :urgency 'critical)
;;   (+notify "Timer" "Tea is ready" :timeout 10000)
;;
;;; Code:

(require 'notifications nil t)

(defvar +notify-app-name "Emacs"
  "Application name shown in desktop notifications.")

;;;###autoload
(cl-defun +notify (title body &key urgency timeout)
  "Send a desktop notification with TITLE and BODY.
Also `message' it to *Messages*.
URGENCY is `low', `normal' (default), or `critical'.
TIMEOUT is milliseconds before the notification expires."
  (+notify--log title body urgency)
  (message "%s: %s" title body)
  (cond
   ((fboundp 'notifications-notify)
    (apply #'notifications-notify
           :app-name +notify-app-name
           :title title
           :body body
           (append (when urgency (list :urgency urgency))
                   (when timeout (list :timeout timeout)))))
   ((executable-find "notify-send")
    (apply #'call-process "notify-send" nil 0 nil
           `("-a" ,+notify-app-name
             ,@(pcase urgency
                 ('critical '("-u" "critical"))
                 ('low '("-u" "low"))
                 (_ nil))
             ,@(when timeout (list "-t" (number-to-string timeout)))
             ,title ,body)))))

;;;; Notification log — browsable, searchable ─────────────────────────────────

(defvar +notify-log nil
  "Recent notifications: ((TIMESTAMP TITLE BODY URGENCY) ...).")

(defvar +notify-log-max 500
  "Maximum notifications kept in the log.")

(defun +notify--log (title body &optional urgency)
  "Record a notification in `+notify-log'."
  (push (list (format-time-string "%Y-%m-%d %H:%M:%S") title body urgency)
        +notify-log)
  (when (> (length +notify-log) +notify-log-max)
    (setq +notify-log (seq-take +notify-log +notify-log-max))))

(defun +notify/log ()
  "Show the notification log in a buffer."
  (interactive)
  (let ((buf (get-buffer-create "*notifications*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Notifications\n\n" 'face '(:weight bold :height 1.3)))
        (if (null +notify-log)
            (insert (propertize "No notifications yet.\n" 'face 'shadow))
          (dolist (entry +notify-log)
            (pcase-let ((`(,time ,title ,body ,urgency) entry))
              (insert (propertize time 'face 'shadow) "  "
                      (propertize title 'face
                                  (pcase urgency
                                    ('critical 'error)
                                    ('low 'shadow)
                                    (_ 'bold)))
                      "\n")
              (when (and body (not (string-empty-p body)))
                (insert "  " body "\n"))
              (insert "\n")))))
      (+notify-log-mode)
      (goto-char (point-min)))
    (pop-to-buffer buf)))

(defvar +notify-log-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "q" #'quit-window)
    (define-key map "g" #'+notify/log)
    (define-key map "/" #'occur)
    map))

(define-derived-mode +notify-log-mode special-mode "Notifications"
  "Browse notifications. / to search, q to quit, g to refresh.")

(after! evil
  (evil-set-initial-state '+notify-log-mode 'normal)
  (evil-define-key 'normal +notify-log-mode-map
    "q" #'quit-window
    "gr" #'+notify/log
    "/" #'evil-ex-search-forward))

(map! :leader :desc "Notifications" "o N" #'+notify/log)

(provide '+notify)
;;; +notify.el ends here
