;;; lisp/+kill-ring.el --- M-y: when each copy was made; one copy of each -*- lexical-binding: t; -*-
;;
;; The kill ring is unlimited and persisted (config.el).  Two additions:
;;
;; - When: each kill's time is kept, keyed by the MD5 of its text (so the
;;   table savehist writes holds no text, no secrets), and M-y shows it
;;   after each candidate.  Kills from before this existed have no time.
;; - One copy: killing text already in the ring moves it to the front
;;   instead of adding a second copy.  `kill-do-not-save-duplicates' only
;;   catches the same text twice in a row; consult's M-y hid the rest, but
;;   they still filled the ring (1004 of 3699 on 2026-12-05).
;;
;;; Code:

(require 'seq)

(defvar +kill-ring-times (make-hash-table :test #'equal)
  "MD5 of a kill's text → when it was last killed (a float time).")

(defun +kill-ring--key (string)
  (md5 (substring-no-properties string) nil nil 'utf-8 t))

(defun +kill-ring-stamp-a (&rest _)
  "After `kill-new': time the newest kill; drop its older copies."
  (when-let* ((new (car-safe kill-ring))
              ((stringp new)))
    (puthash (+kill-ring--key new) (float-time) +kill-ring-times)
    (when (member new (cdr kill-ring))
      (setcdr kill-ring (delete new (cdr kill-ring)))
      (setq kill-ring-yank-pointer kill-ring))))

(advice-add 'kill-new :after #'+kill-ring-stamp-a)

(defun +kill-ring--age (time)
  "TIME as \"14:03\" today, \"Mon 14:03\" this week, else \"2026-11-30 14:03\"."
  (let ((days (/ (- (float-time) time) 86400)))
    (format-time-string (cond ((and (< days 1)
                                    (equal (format-time-string "%F" time) (format-time-string "%F")))
                               "%H:%M")
                              ((< days 6) "%a %H:%M")
                              (t "%F %H:%M"))
                        time)))

(defun +kill-ring-annotate (candidate)
  "When CANDIDATE was killed, or nil when that isn't known."
  (when-let* ((time (gethash (+kill-ring--key candidate) +kill-ring-times)))
    (concat (propertize " " 'display '(space :align-to (- right 18)))
            (propertize (+kill-ring--age time) 'face 'completions-annotations))))

(defun +kill-ring-annotated-a (fn &rest args)
  "Around consult's kill-ring menu (FN): candidates show when they were killed."
  (let ((completion-extra-properties
         (append (list :annotation-function #'+kill-ring-annotate) completion-extra-properties)))
    (apply fn args)))

(with-eval-after-load 'consult
  (advice-add 'consult--read-from-kill-ring :around #'+kill-ring-annotated-a))

(defun +kill-ring-prune ()
  "Forget the times of text no longer in the kill ring."
  (let ((live (make-hash-table :test #'equal :size (length kill-ring))))
    (dolist (s kill-ring)
      (when (stringp s) (puthash (+kill-ring--key s) t live)))
    (maphash (lambda (k _) (unless (gethash k live) (remhash k +kill-ring-times)))
             +kill-ring-times)))

(defun +kill-ring-dedupe ()
  "Keep only the newest copy of each kill."
  (setq kill-ring (delete-dups kill-ring)
        kill-ring-yank-pointer kill-ring))

(with-eval-after-load 'savehist
  (defvar savehist-additional-variables)
  (add-to-list 'savehist-additional-variables '+kill-ring-times)
  (add-hook 'savehist-save-hook #'+kill-ring-prune))

;; The kill ring savehist restored may hold old duplicates.
(add-hook 'savehist-mode-hook #'+kill-ring-dedupe)

(provide '+kill-ring)
;;; +kill-ring.el ends here
