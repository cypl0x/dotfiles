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

(provide '+notify)
;;; +notify.el ends here
