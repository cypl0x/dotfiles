;;; lisp/+org-archive.el --- Finished tasks move to archive.org once they are old -*- lexical-binding: t; -*-
;;
;; The task lists (inbox, mess) fill up with done items.  Here
;; they go to one file, ~/vault/archive/archive.org, under "From FILE"
;; headings (a directory below, so that the agenda doesn't read it):
;;
;;   M-x +org/archive-old   finished entries older than 30 days (C-u: ask
;;                          how many days): listed first, moved after a yes
;;   C-c C-x C-s            one subtree by hand (Org's own), same place
;;
;; Finished: a done keyword (DONE, KILL, …).  Its age: the CLOSED date, else
;; the newest inactive timestamp in the entry (notes like "*Done [DATE]*").
;; An entry with no date, or with an unfinished child, stays.
;;
;;; Code:

(require 'cl-lib)

(declare-function org-archive-subtree "org-archive" (&optional find-done))
(declare-function org-entry-get "org" (epom property &optional inherit literal-nil))
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function org-map-entries "org" (func &optional match scope &rest skip))
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading element))
(declare-function org-get-todo-state "org" ())
(declare-function org-time-string-to-time "org" (s))
(defvar org-directory)
(defvar org-done-keywords)
(defvar org-archive-location)
(defvar org-ts-regexp-inactive)
(defvar org-not-done-keywords)
(defvar org-heading-regexp)
(declare-function outline-next-heading "outline" ())

(defvar +org-archive-files '("inbox.org" "mess.org")
  "Files whose old finished entries go to the archive, in `org-directory'.")

(defvar +org-archive-days 30 "Finished for this many days or more: archived.")

(defun +org-archive-file ()
  (expand-file-name "archive/archive.org" org-directory))

(with-eval-after-load 'org
  (setq org-archive-location (concat (+org-archive-file) "::* From %s")))

(defun +org-archive--age (now)
  "Days since the entry at point was finished, or nil if it has no date."
  (let ((closed (org-entry-get nil "CLOSED"))
        newest)
    (if closed
        (setq newest (org-time-string-to-time closed))
      (save-excursion
        (let ((end (save-excursion (outline-next-heading) (point))))
          (while (re-search-forward org-ts-regexp-inactive end t)
            (let ((time (org-time-string-to-time (match-string 0))))
              (when (or (null newest) (time-less-p newest time)) (setq newest time)))))))
    (and newest (/ (float-time (time-subtract now newest)) 86400))))

(defun +org-archive--whole-subtree-done-p ()
  "Non-nil if no heading below the one at point is unfinished."
  (save-excursion
    (let ((end (save-excursion (org-end-of-subtree t t) (point)))
          (ok t))
      (forward-line 1)
      (while (and ok (re-search-forward org-heading-regexp end t))
        (when (member (org-get-todo-state) org-not-done-keywords) (setq ok nil)))
      ok)))

(defun +org-archive-candidates (days &optional now)
  "Finished entries of `+org-archive-files' older than DAYS.
A list of (FILE HEADING AGE MARKER), outermost entries only."
  (let ((now (or now (current-time))) out)
    (dolist (f +org-archive-files)
      (let ((file (expand-file-name f org-directory)))
        (when (file-exists-p file)
          (with-current-buffer (find-file-noselect file)
            (let (inside)                 ; end of the last entry taken
              (org-map-entries
               (lambda ()
                 (unless (and inside (< (point) inside))
                   (let ((age (and (member (org-get-todo-state) org-done-keywords)
                                   (+org-archive--age now))))
                     (when (and age (>= age days) (+org-archive--whole-subtree-done-p))
                       (push (list file (org-get-heading t t t t) age (point-marker)) out)
                       (setq inside (save-excursion (org-end-of-subtree t t) (point)))))))
               nil 'file))))))
    (nreverse out)))

;;;###autoload
(defun +org/archive-old (&optional ask)
  "Move finished entries older than `+org-archive-days' to archive.org.
They are listed first and moved only after a yes.  With ASK (C-u), ask
how many days."
  (interactive "P")
  (require 'org-archive)
  (let* ((days (if ask (read-number "Finished at least how many days ago? " +org-archive-days)
                 +org-archive-days))
         (cands (+org-archive-candidates days)))
    (if (null cands)
        (message "Nothing finished %d days ago or earlier" days)
      (with-current-buffer (get-buffer-create "*archive candidates*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert (format "%d entries finished %d days ago or earlier go to %s:\n\n"
                          (length cands) days (abbreviate-file-name (+org-archive-file))))
          (dolist (c cands)
            (insert (format "  %-12s %4d days  %s\n" (file-name-nondirectory (nth 0 c))
                            (round (nth 2 c)) (nth 1 c)))))
        (goto-char (point-min))
        (special-mode)
        (display-buffer (current-buffer)))
      (if (not (yes-or-no-p (format "Archive these %d entries? " (length cands))))
          (message "Nothing archived")
        (make-directory (file-name-directory (+org-archive-file)) t)
        ;; From the bottom of each file up, so the markers above stay put.
        (dolist (c (sort (copy-sequence cands)
                         (lambda (a b) (> (marker-position (nth 3 a)) (marker-position (nth 3 b))))))
          (with-current-buffer (marker-buffer (nth 3 c))
            (save-excursion
              (goto-char (nth 3 c))
              (org-archive-subtree))))
        (dolist (f (cons (+org-archive-file)
                         (mapcar (lambda (f) (expand-file-name f org-directory)) +org-archive-files)))
          (when-let* ((buf (find-buffer-visiting f)))
            (with-current-buffer buf (when (buffer-modified-p) (save-buffer)))))
        (when-let* ((win (get-buffer-window "*archive candidates*"))) (quit-window t win))
        (message "Archived %d entries to %s" (length cands) (abbreviate-file-name (+org-archive-file)))))))

(provide '+org-archive)
;;; +org-archive.el ends here
