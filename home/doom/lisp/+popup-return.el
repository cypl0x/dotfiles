;;; lisp/+popup-return.el --- a closed popup gives back the one it replaced -*- lexical-binding: t; -*-

;; Two popups with the same side and slot share one window: the second
;; takes the window of the first, and closing the second deletes that
;; window, so the first is gone as well.  A word looked up with leo
;; (SPC l w) from the conversation with the assistant (SPC o l ?) ended
;; with no conversation on screen.  `org-capture' has no such trouble: it
;; puts the window configuration back itself.
;;
;; Here: when one popup is closed (q or ESC inside it, `+popup/close') and
;; its window showed another popup before, that one is displayed again by
;; its own rule, and selected when the closed one was.  The popups form a
;; stack: closing the one that came back deletes the window as before.
;; ESC outside the popups (`+popup/close-all') still closes all of them.

(declare-function +popup-window-p "ext:popup" (&optional window))
(defvar +popup-buffer-mode)

(defcustom +popup-return t
  "Non-nil: a closed popup gives back the popup whose window it took."
  :type 'boolean
  :group 'convenience)

(defun +popup-return--previous (window)
  "The popup buffer WINDOW showed before its present one, or nil.
Only one that is alive, is still a popup and is on no window of the frame."
  (let ((now (window-buffer window)))
    (seq-some (lambda (entry)
                (let ((buffer (car entry)))
                  (and (buffer-live-p buffer)
                       (not (eq buffer now))
                       (not (get-buffer-window buffer))
                       (boundp '+popup-buffer-mode)
                       (buffer-local-value '+popup-buffer-mode buffer)
                       buffer)))
              (window-prev-buffers window))))

(defun +popup-return-a (fn &optional window force-p)
  "Around `+popup/close' (FN, WINDOW, FORCE-P): give back the replaced popup."
  (let* ((window (or window (selected-window)))
         (previous (and +popup-return
                        (window-live-p window)
                        (+popup-window-p window)
                        (+popup-return--previous window)))
         (selected (eq window (selected-window)))
         (closed (funcall fn window force-p)))
    (when (and closed previous
               (not (window-live-p window))
               (buffer-live-p previous)
               (not (get-buffer-window previous)))
      (when-let* ((shown (display-buffer previous))
                  (selected))
        (select-window shown)))
    closed))

(advice-add '+popup/close :around #'+popup-return-a)

(provide '+popup-return)
;;; +popup-return.el ends here
