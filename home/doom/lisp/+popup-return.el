;;; lisp/+popup-return.el --- a closed popup gives back the one it replaced -*- lexical-binding: t; -*-

;; Two popups with the same side and slot share one window: the second
;; takes the window of the first, and closing the second deletes that
;; window, so the first is gone as well.  A word looked up with leo
;; (SPC l w) from the conversation with the assistant (SPC o l ?) ended
;; with no conversation on screen.  `org-capture' has no such trouble: it
;; puts the window configuration back itself.
;;
;; Here: when a popup is displayed in a window that shows another popup,
;; the window remembers the one it showed.  When the newcomer is closed
;; (q or ESC inside it, `+popup/close'), the remembered one is displayed
;; again by its own rule, and selected when the closed one was.  The
;; popups form a stack: closing the one that came back deletes the window
;; as before.  ESC outside the popups (`+popup/close-all') still closes
;; all of them.
;;
;; Only a popup that was taken over comes back.  A buffer put into a
;; popup's window on purpose (an analytics page switched to another with
;; 1 to 5) replaces it, and q then closes the window: going by what the
;; window had shown before brought every page visited back, one q each.

(declare-function +popup-window-p "ext:popup" (&optional window))
(declare-function +popup-windows "ext:popup" ())
(defvar +popup-buffer-mode)
(defvar +analytics-keys-mode nil)

(defcustom +popup-return t
  "Non-nil: a closed popup gives back the popup whose window it took."
  :type 'boolean
  :group 'convenience)

(defun +popup-return--popup-p (buffer)
  "Non-nil if BUFFER is alive and still a popup."
  (and (buffer-live-p buffer)
       (boundp '+popup-buffer-mode)
       (buffer-local-value '+popup-buffer-mode buffer)))

(defun +popup-return-note-a (fn buffer &rest args)
  "Around `+popup-buffer' (FN, BUFFER, ARGS): note the popup BUFFER replaces.
The window's parameter `+popup-return' holds the popups it showed before
the present one, the last first."
  (let* ((before (and +popup-return
                      (mapcar (lambda (window)
                                (list window (window-buffer window)
                                      (window-parameter window '+popup-return)))
                              (+popup-windows))))
         (window (apply fn buffer args)))
    (when (and +popup-return (windowp window) (window-live-p window))
      (pcase-let ((`(,_ ,shown ,earlier) (assq window before)))
        (cond
         ;; A window of its own: nothing to give back.
         ((null shown) (set-window-parameter window '+popup-return nil))
         ;; Asked for in this very window (an analytics page switched
         ;; with 1 to 5; the window is dedicated, so the request ends up
         ;; here): it replaces what was shown, nothing is added.
         ((and (eq window (selected-window))
               (memq 'display-buffer-same-window
                     (ensure-list (car-safe display-buffer-overriding-action)))))
         ;; It took the window of another popup.
         ((not (eq shown (window-buffer window)))
          (set-window-parameter
           window '+popup-return
           (cons shown (delq (window-buffer window) (delq shown earlier))))))))
    window))

(defun +popup-return--previous (window)
  "The popups WINDOW showed before its present one that can come back.
Those that are alive, still popups and on no window of the frame, the
last shown first."
  (let ((now (window-buffer window)))
    (seq-filter (lambda (buffer)
                  (and (not (eq buffer now))
                       ;; The analytics pages replace one another in one
                       ;; window (keys 1 to 5): closing one closes them.
                       (not (and (buffer-local-value '+analytics-keys-mode now)
                                 (buffer-local-value '+analytics-keys-mode buffer)))
                       (+popup-return--popup-p buffer)
                       (not (get-buffer-window buffer))))
                (window-parameter window '+popup-return))))

(defun +popup-return-a (fn &optional window force-p)
  "Around `+popup/close' (FN, WINDOW, FORCE-P): give back the replaced popup."
  (let* ((window (or window (selected-window)))
         (previous (and +popup-return
                        (window-live-p window)
                        (+popup-window-p window)
                        (+popup-return--previous window)))
         (selected (eq window (selected-window)))
         (closed (funcall fn window force-p)))
    (when (and closed previous (not (window-live-p window)))
      (when-let* ((shown (display-buffer (car previous))))
        ;; The one that came back had its own predecessors.
        (when (window-live-p shown)
          (set-window-parameter shown '+popup-return (cdr previous))
          (when selected (select-window shown)))))
    closed))

(advice-add '+popup-buffer :around #'+popup-return-note-a)
(advice-add '+popup/close :around #'+popup-return-a)

(provide '+popup-return)
;;; +popup-return.el ends here
