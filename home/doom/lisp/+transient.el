;;; lisp/+transient.el --- Reopen the last transient menu -*- lexical-binding: t; -*-
;;
;; SPC ' reopened the last minibuffer; now it reopens whatever closed last,
;; a minibuffer or a transient menu (magit's, casual's, the Tailscale or
;; well-formed menu …).  C-u SPC ' picks from the menus used lately, newest
;; first, with where each was opened.  Inside a reopened menu, C-M-p brings
;; back the arguments it had (transient's own history).
;;
;;; Code:

(require 'cl-lib)
(require 'eieio)

(defvar transient--prefix)
(defvar +minibuffer--ring)
(defvar +minibuffer--closed-at)
(declare-function transient-setup "ext:transient" (&optional name layout edit &rest params))
(declare-function +minibuffer/resume "+completion" ())

(defvar +transient-ring-size 20
  "How many transient menus `+transient/resume' remembers.")

(defvar +transient--ring nil
  "Transient menus opened, newest first: plists (:prefix :scope :buffer :time).")

(defvar +transient--resuming nil)

(defun +transient--record-a (&optional name _layout _edit &rest _params)
  "After `transient-setup' opened prefix NAME: remember it."
  (when (and name (symbolp name) (bound-and-true-p transient--prefix))
    (let ((entry (list :prefix name
                       :scope (ignore-errors (funcall #'eieio-oref transient--prefix (intern "scope")))
                       :buffer (buffer-name)
                       :time (float-time))))
      (setq +transient--ring
            (seq-take (cons entry (cl-remove name +transient--ring
                                             :key (lambda (e) (plist-get e :prefix))))
                      +transient-ring-size)))))

(with-eval-after-load 'transient
  (advice-add 'transient-setup :after #'+transient--record-a))

(defun +transient--open (entry)
  (let ((prefix (plist-get entry :prefix))
        (scope (plist-get entry :scope)))
    (if scope
        ;; Opened for something (a branch, a peer): open it for that again.
        (transient-setup prefix nil nil :scope scope)
      (call-interactively prefix))))

;;;###autoload
(defun +transient/resume (&optional choose)
  "Reopen the last transient menu; with CHOOSE (\\[universal-argument]),
pick one of the recent ones."
  (interactive "P")
  (unless +transient--ring (user-error "No transient menu to reopen yet"))
  (+transient--open
   (if (not choose)
       (car +transient--ring)
     (let* ((choices (mapcar (lambda (e)
                               (cons (format "%-32s %s, %s ago"
                                             (plist-get e :prefix) (plist-get e :buffer)
                                             (let ((s (- (float-time) (plist-get e :time))))
                                               (cond ((< s 60) (format "%ds" s))
                                                     ((< s 3600) (format "%dmin" (/ s 60)))
                                                     (t (format "%dh" (/ s 3600))))))
                                     e))
                             +transient--ring)))
       (cdr (assoc (completing-read "Reopen menu: " choices nil t) choices))))))

;;;###autoload
(defun +resume/last (&optional choose)
  "Reopen what closed last: a minibuffer (`+minibuffer/resume') or a
transient menu (`+transient/resume').  With CHOOSE (\\[universal-argument]),
pick one of the recent menus."
  (interactive "P")
  (let ((menu (plist-get (car +transient--ring) :time))
        (mini (and (bound-and-true-p +minibuffer--ring) (bound-and-true-p +minibuffer--closed-at))))
    (cond (choose (+transient/resume t))
          ((and menu (or (not mini) (> menu mini))) (+transient/resume))
          (t (+minibuffer/resume)))))

(map! :leader :desc "Reopen last minibuffer or menu" "'" #'+resume/last)

;;; A window the menu borrowed is given back
;;
;; When a menu finds no room for a window of its own it is shown in a window
;; that has a buffer already.  Transient marks that window `no-other-window'
;; and, at the end, asks the window's `quit-restore' parameter whether the
;; window was borrowed.  Since Emacs 31 a window that was itself once filled
;; by `display-buffer' keeps that first record and gets the new one as
;; `quit-restore-prev', so transient (0.13.9) takes the window for its own:
;; it deletes it, or the whole frame when it is the frame's only window, and
;; where that fails the window stays `no-other-window' for good, so
;; `other-window' (SPC w w) can no longer leave or reach it.

(defvar transient--window)

(defun +transient--borrowed-p (window)
  "Non-nil when transient's menu sits in WINDOW, which showed a buffer
before, and transient would not notice that."
  (and (window-live-p window)
       (not (eq (car (window-parameter window 'quit-restore)) 'other))
       (eq (car (window-parameter window 'quit-restore-prev)) 'other)))

(defun +transient--release (window)
  "Give WINDOW the `no-other-window' it had before the menu took it."
  (set-window-parameter window 'no-other-window
                        (window-parameter window 'prev--no-other-window))
  (set-window-parameter window 'prev--no-other-window nil))

(defun +transient--give-back-a (fn &rest args)
  "Around `transient--delete-window' (FN, ARGS): a borrowed window gets
its buffer and its `no-other-window' back instead of being deleted."
  (let ((window (bound-and-true-p transient--window)))
    (if (not (+transient--borrowed-p window))
        (apply fn args)
      (+transient--release window)
      (with-demoted-errors "Giving back the menu's window: %S"
        (quit-restore-window window))
      ;; The rest (killing the menu's buffer) without the window.
      (let ((transient--window nil))
        (apply fn args)))))

(defun +transient--heal-windows ()
  "Release the windows an earlier menu left `no-other-window'.
Returns how many."
  (let ((healed 0))
    (dolist (frame (frame-list))
      (dolist (window (window-list frame 'nomini))
        (when (and (window-parameter window 'no-other-window)
                   (assq 'prev--no-other-window (window-parameters window))
                   (eq (car (window-parameter window 'quit-restore-prev)) 'other)
                   (not (eq window (bound-and-true-p transient--window))))
          (+transient--release window)
          (set-window-parameter window 'quit-restore-prev nil)
          (cl-incf healed))))
    healed))

(with-eval-after-load 'transient
  (advice-add 'transient--delete-window :around #'+transient--give-back-a)
  (+transient--heal-windows))

;;; No menu's first opening loads libraries
;;
;; Before it shows a menu, transient loads every suffix command that is
;; still an autoload.  The first `SPC A' of a session so loaded agent-shell,
;; agent-recall and gptel's menu, 74 libraries in 1.7 s; the buffer menu
;; loaded consult (1.0 s), the discovery menu helpful and embark (0.6 s),
;; all measured in the lab.  What the menus of this configuration would load
;; is loaded ahead instead: one command at a time in idle moments after
;; startup, a key press putting the rest off until the next pause.

(defvar +transient-preload-menus "\\`\\+"
  "Menus whose commands are loaded ahead: a regexp on their names, or nil
for none.")

(defvar +transient-preload-idle 0.75
  "Seconds of idleness before each further command is loaded ahead.")

(defvar +transient--preload-tried nil
  "Commands `+transient--preload-step' has tried, loaded or not.")

(defvar +transient--preload-timer nil)

(defun +transient--layout-commands (layout)
  "The commands of a menu's LAYOUT.
Walked without assuming its shape, which changed between versions of
transient: a command is what stands after :command in any list."
  (let (out)
    (cl-labels ((walk (x depth)
                  (cond ((> depth 30))
                        ((vectorp x) (mapc (lambda (y) (walk y (1+ depth))) x))
                        ((consp x)
                         (while (consp x)
                           (if (and (eq (car x) :command) (consp (cdr x)))
                               (progn (when (and (cadr x) (symbolp (cadr x))) (push (cadr x) out))
                                      (setq x (cddr x)))
                             (walk (car x) (1+ depth))
                             (setq x (cdr x))))))))
      (ignore-errors (walk layout 0)))
    (delete-dups (nreverse out))))

(defun +transient-preload-pending ()
  "Commands of the menus matching `+transient-preload-menus' that are still
autoloads and were not tried yet."
  (let (out)
    (when +transient-preload-menus
      (mapatoms
       (lambda (menu)
         (when (and (get menu 'transient--prefix)
                    (string-match-p +transient-preload-menus (symbol-name menu)))
           (dolist (command (+transient--layout-commands (get menu 'transient--layout)))
             (when (and (fboundp command) (autoloadp (symbol-function command))
                        (not (memq command +transient--preload-tried)))
               (cl-pushnew command out)))))))
    out))

(defun +transient--preload-step ()
  "Load what one pending command is in, then come again while Emacs stays
idle.  Input interrupts the load; the command is then tried again later."
  (setq +transient--preload-timer nil)
  (when-let* ((command (car (+transient-preload-pending))))
    (let ((loaded (while-no-input
                    (let ((default-directory (if (file-directory-p default-directory)
                                                 default-directory
                                               user-emacs-directory))
                          (inhibit-message t)
                          ;; Input during a hook would drop everybody's change hooks.
                          (inhibit-modification-hooks t))
                      (ignore-errors (autoload-do-load (symbol-function command) command)))
                    'done)))
      ;; Interrupted: `while-no-input' returned t, the command stays pending.
      (when (eq loaded 'done) (push command +transient--preload-tried)))
    (+transient--preload-schedule)))

(defun +transient--preload-schedule ()
  "See to it that `+transient--preload-step' runs in the next idle moment."
  (unless (or noninteractive (timerp +transient--preload-timer))
    (setq +transient--preload-timer
          (run-with-idle-timer (time-add (or (current-idle-time) 0) +transient-preload-idle)
                               nil #'+transient--preload-step))))

;; After startup, when every file of the configuration has defined its menus.
(add-hook 'doom-after-init-hook #'+transient--preload-schedule 110)

(provide '+transient)
;;; +transient.el ends here
