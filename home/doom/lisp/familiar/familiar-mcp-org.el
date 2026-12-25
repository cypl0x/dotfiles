;;; familiar-mcp-org.el --- Org headings as MCP tools for agents -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; An agent that keeps tasks and notes in Org can do it with eval_elisp, but
;; writes the same search and the same `insert' anew each time, and each
;; step is a request of its own, which reads the whole conversation again.
;; These tools do a whole step in one call and answer in a line or a few:
;;
;;   org_query   headings by tags, state and words, one line each
;;   org_read    one heading with what is under it
;;   org_update  a heading's state, tags, dates, and a dated note
;;   org_add     a new heading
;;   org_refile  a heading moved elsewhere
;;
;; There are few on purpose: every tool's description is read by the model.
;; None folds or unfolds anything: what is visible is the user's business
;; and tells an agent nothing.
;;
;; Changes go through the file's buffer (`familiar-mcp-edit-function'), so
;; edits the user has not saved are kept, and undo takes them back.
;;
;; `org' in `familiar-mcp-powers' offers them.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'org)

(defvar familiar-mcp-edit-function)
(declare-function familiar-mcp--throw "familiar-mcp" (fmt &rest args))
(declare-function familiar-mcp--cut "familiar-mcp" (text))
(declare-function familiar-mcp--edit-in-buffer "familiar-mcp" (file fn))

(defcustom familiar-mcp-org-limit 50
  "How many headings org_query lists unless asked for another number."
  :type 'natnum :group 'familiar-mcp)

;;;; Files and headings

(defun familiar-mcp-org--file (file)
  "FILE as an absolute path; a relative one is under `org-directory'."
  (let ((path (expand-file-name file org-directory)))
    (unless (file-regular-p path) (familiar-mcp--throw "No file %s" path))
    path))

(defun familiar-mcp-org--files (file)
  "The files FILE means: the agenda files (nil), a directory's, or itself."
  (cond ((or (null file) (string-empty-p file))
         (or (org-agenda-files) (familiar-mcp--throw "No agenda files; name a file")))
        ((file-directory-p (expand-file-name file org-directory))
         (directory-files (expand-file-name file org-directory) t "\\`[^.#].*\\.org\\'"))
        (t (list (familiar-mcp-org--file file)))))

(defun familiar-mcp-org--name (path)
  "PATH as the tools take it: relative to `org-directory' when it is in there."
  (if (file-in-directory-p path org-directory)
      (file-relative-name path org-directory)
    (abbreviate-file-name path)))

(defun familiar-mcp-org--read (path fn)
  "Call FN in PATH's text as Emacs has it, widened, point at the start.
In the buffer that visits it, else in a temporary one: looking something up
leaves no buffers behind."
  (if-let* ((buf (find-buffer-visiting path)))
      (with-current-buffer buf
        (org-with-wide-buffer (goto-char (point-min)) (funcall fn)))
    (with-temp-buffer
      (insert-file-contents path)
      (setq default-directory (file-name-directory path))
      (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
      (goto-char (point-min))
      (funcall fn))))

(defun familiar-mcp-org--edit (path fn)
  "Call FN in PATH's buffer for a change; return what to say about saving."
  (if (eq (funcall (or (bound-and-true-p familiar-mcp-edit-function)
                       #'familiar-mcp--edit-in-buffer)
                   path
                   (lambda ()
                     (unless (derived-mode-p 'org-mode)
                       (familiar-mcp--throw "%s is not an Org file" path))
                     (funcall fn)))
          'saved)
      "saved" "in its buffer, not saved (it has unsaved edits)"))

(defun familiar-mcp-org--title ()
  "The title of the heading at point, without state, priority and tags."
  (substring-no-properties (or (org-get-heading t t t t) "")))

(defun familiar-mcp-org--row ()
  "The heading at point as a line of a list."
  (let ((state (org-get-todo-state))
        (tags (org-get-tags nil t))
        (title (truncate-string-to-width (familiar-mcp-org--title) 160 nil nil "…"))
        (deadline (org-entry-get nil "DEADLINE"))
        (scheduled (org-entry-get nil "SCHEDULED")))
    (substring-no-properties
     (concat (format "%d: " (line-number-at-pos))
             (make-string (1- (org-outline-level)) ?*)
             (and (> (org-outline-level) 1) " ")
             (and state (concat state " "))
             title
             (and tags (format " :%s:" (string-join tags ":")))
             (and scheduled (concat " scheduled " scheduled))
             (and deadline (concat " deadline " deadline))))))

(defun familiar-mcp-org--goto (heading)
  "Move to HEADING: its title, a part of it no other has, or its line number."
  (let ((wanted (string-trim (replace-regexp-in-string "\\`\\*+ +" "" heading)))
        exact part)
    (when (string-empty-p wanted) (familiar-mcp--throw "No heading named"))
    (goto-char (point-min))
    (while (re-search-forward org-heading-regexp nil t)
      (let ((title (save-excursion (beginning-of-line) (familiar-mcp-org--title)))
            (at (line-beginning-position)))
        (cond ((string= title wanted) (push at exact))
              ((string-search (downcase wanted) (downcase title)) (push at part)))))
    (let ((found (nreverse (or exact part))))
      (cond
       ((and (null found) (string-match-p "\\`[0-9]+\\'" wanted))
        (goto-char (point-min))
        (forward-line (1- (string-to-number wanted)))
        (unless (org-at-heading-p)
          (familiar-mcp--throw "Line %s is no heading now; use its title" wanted)))
       ((null found) (familiar-mcp--throw "No heading “%s”" wanted))
       ((cdr found)
        (familiar-mcp--throw
         "%d headings match “%s”; name one by its line:\n%s" (length found) wanted
         (mapconcat (lambda (at) (goto-char at) (familiar-mcp-org--row))
                    (seq-take found 10) "\n")))
       (t (goto-char (car found)))))))

;;;; Reading

(defun familiar-mcp-org--words-p (words text)
  "Whether TEXT has all of WORDS, and none of those that begin with a minus."
  (let ((case-fold-search t))
    (cl-every (lambda (word)
                (if (string-match "\\`-\\(.+\\)" word)
                    (not (string-match-p (regexp-quote (match-string 1 word)) text))
                  (string-match-p (regexp-quote word) text)))
              words)))

(defun familiar-mcp-org-query (&optional file match text limit)
  "List the headings of FILE that MATCH and whose text has TEXT, LIMIT at most.

MCP Parameters:
  file - Org file or directory (relative: to the notes); default: agenda files
  match - Org match (tags/state/property), e.g. LEVEL=1+emacs-draft/!TODO
  text - Words title or own text must all have; -word: must not have
  limit - How many at most (default 50)"
  (let ((limit (or limit familiar-mcp-org-limit))
        (words (split-string (or text "") nil t))
        (match (and match (not (string-empty-p match)) match))
        (count 0)
        (out nil))
    (dolist (path (familiar-mcp-org--files file))
      (when (file-readable-p path)
        (let (rows)
          (familiar-mcp-org--read
           path
           (lambda ()
             (org-map-entries
              (lambda ()
                (when (or (null words)
                          (familiar-mcp-org--words-p
                           words (buffer-substring-no-properties
                                  (point) (save-excursion (outline-next-heading) (point)))))
                  (setq count (1+ count))
                  (when (<= count limit) (push (familiar-mcp-org--row) rows))))
              match)))
          (when rows
            (push (format "%s\n%s" (familiar-mcp-org--name path)
                          (string-join (nreverse rows) "\n"))
                  out)))))
    (cond ((zerop count) "No heading matches.")
          (t (concat (string-join (nreverse out) "\n")
                     (and (> count limit) (format "\n[%d more; limit %d]" (- count limit) limit)))))))

(defun familiar-mcp-org-read (file heading)
  "The text of HEADING in FILE with everything under it.

MCP Parameters:
  file - Org file, absolute or under the notes directory
  heading - Its title, a part of the title no other has, or its line number"
  (familiar-mcp-org--read
   (familiar-mcp-org--file file)
   (lambda ()
     (familiar-mcp-org--goto heading)
     (let ((line (line-number-at-pos)) (beg (point)))
       (org-end-of-subtree t)
       (familiar-mcp--cut (format "[line %d]\n%s" line
                                  (buffer-substring-no-properties beg (point))))))))

;;;; Changing

(defun familiar-mcp-org--stamp ()
  "The time now as an inactive Org timestamp."
  (format-time-string (org-time-stamp-format t t)))

(defun familiar-mcp-org--shift (text level)
  "TEXT with its headings moved so that the topmost is at LEVEL."
  (let ((top nil))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "^\\(\\*+\\) " nil t)
        (let ((n (length (match-string 1)))) (setq top (if top (min top n) n))))
      (when top
        (goto-char (point-min))
        (while (re-search-forward "^\\(\\*+\\) " nil t)
          (replace-match (make-string (+ level (- (length (match-string 1)) top)) ?*)
                         t t nil 1)))
      (string-trim (buffer-string) "\n+" "[ \t\n]+"))))

(defun familiar-mcp-org--set-state (state)
  "Give the heading at point STATE; return what to say about it."
  (let* ((none (member (downcase state) '("" "none")))
         (before (org-get-todo-state)))
    (unless (or none (member state org-todo-keywords-1))
      (familiar-mcp--throw "No state %s here; there are: %s, none" state
                           (string-join org-todo-keywords-1 " ")))
    (if (equal before (and (not none) state))
        (format "state was %s already" (or before "none"))
      ;; A state may ask for a note: the time is recorded, nothing is asked.
      ;; Org writes even that through a window of its own, after the command.
      (let ((org-inhibit-logging (or org-inhibit-logging 'note)))
        (org-todo (if none 'none state))
        (when (memq 'org-add-log-note (default-value 'post-command-hook))
          (save-window-excursion (save-current-buffer (org-add-log-note)))))
      (let ((after (save-excursion (org-back-to-heading t) (org-get-todo-state))))
        (concat (format "state %s → %s" (or before "none") (or after "none"))
                (unless (equal after (and (not none) state))
                  (format " (not %s: it repeats, or an open task below blocks it)" state)))))))

(defun familiar-mcp-org--set-tags (tags)
  "Change the tags of the heading at point to TAGS (or by its +x -y).
Return what to say about it."
  (let* ((words (split-string tags "[ \t,:]+" t))
         (now (org-get-tags nil t))
         (new (if (and words (cl-every (lambda (w) (string-match-p "\\`[-+]." w)) words))
                  (progn
                    (dolist (w words)
                      (let ((tag (substring w 1)))
                        (setq now (if (eq (aref w 0) ?+) (append (remove tag now) (list tag))
                                    (remove tag now)))))
                    now)
                (remove "none" words))))
    (org-set-tags new)
    (format "tags %s" (if new (format ":%s:" (string-join new ":")) "none"))))

(defun familiar-mcp-org--set-date (what date)
  "Set WHAT (`scheduled' or `deadline') of the heading at point to DATE."
  (let ((set (if (eq what 'scheduled) #'org-schedule #'org-deadline))
        (org-log-reschedule nil) (org-log-redeadline nil))
    (if (member (downcase date) '("" "none"))
        (progn (funcall set '(4)) (format "%s removed" what))
      (unless (string-match-p "\\`[<]?[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]" date)
        (familiar-mcp--throw "Not a date: %s (YYYY-MM-DD [HH:MM] [+1w])" date))
      (funcall set nil date)
      (format "%s %s" what date))))

(defun familiar-mcp-org--note (note)
  "Append NOTE, dated, to the own text of the heading at point."
  (let ((text (concat (familiar-mcp-org--stamp) " "
                      ;; A line that begins with a star would be a heading.
                      (replace-regexp-in-string "^\\*" " *" (string-trim note)))))
    (org-back-to-heading t)
    (let ((heading (line-end-position)))
      (org-end-of-meta-data)
      (let ((body (point)))
        (goto-char heading)
        (if (outline-next-heading) nil (goto-char (point-max)))
        (skip-chars-backward " \t\n")
        (insert (if (>= (point) body) "\n\n" "\n") text)
        (when (eobp) (insert "\n"))))))

(defun familiar-mcp-org-update (file heading &optional state tags scheduled deadline note)
  "Change HEADING in FILE: its STATE, TAGS, SCHEDULED, DEADLINE; add a NOTE.

MCP Parameters:
  file - Org file, absolute or under the notes directory
  heading - Its title, a part of the title no other has, or its line number
  state - New state, e.g. DONE; none removes it
  tags - \"+new -old\" changes the tags, \"a b\" replaces them
  scheduled - YYYY-MM-DD, with a time or repeater if wanted; none removes it
  deadline - The same
  note - Org text appended to its own text, after a timestamp made for you"
  (unless (or state tags scheduled deadline note) (familiar-mcp--throw "Nothing to change"))
  (let* ((path (familiar-mcp-org--file file))
         said title
         (saved (familiar-mcp-org--edit
                 path
                 (lambda ()
                   (familiar-mcp-org--goto heading)
                   (setq title (familiar-mcp-org--title))
                   (let ((at (copy-marker (point))))
                     (cl-flet ((do-it (fn &rest args)
                                 (goto-char at)
                                 (push (apply fn args) said)))
                       (when state (do-it #'familiar-mcp-org--set-state state))
                       (when tags (do-it #'familiar-mcp-org--set-tags tags))
                       (when scheduled (do-it #'familiar-mcp-org--set-date 'scheduled scheduled))
                       (when deadline (do-it #'familiar-mcp-org--set-date 'deadline deadline))
                       (when note
                         (do-it (lambda () (familiar-mcp-org--note note) "note added"))))
                     (set-marker at nil))))))
    (format "“%s”: %s; %s" title (string-join (nreverse said) ", ") saved)))

(defun familiar-mcp-org--insert-under (parent text)
  "Insert TEXT, a subtree, as the last one under PARENT, or of the buffer (nil).
Return its line."
  (let ((level 1))
    (if (not parent) (goto-char (point-max))
      (familiar-mcp-org--goto parent)
      (setq level (1+ (org-outline-level)))
      (org-end-of-subtree t t))
    (let ((after (not (eobp))))
      (skip-chars-backward " \t\n")
      (let ((gap (point)))
        (skip-chars-forward " \t\n")
        (when after (beginning-of-line))
        (delete-region gap (point)))
      (unless (bobp) (insert "\n\n"))
      (let ((line (line-number-at-pos)))
        (insert (familiar-mcp-org--shift text level) (if after "\n\n" "\n"))
        line))))

(defun familiar-mcp-org-add (file title &optional state tags body parent)
  "Add a heading TITLE to FILE, with STATE, TAGS and BODY, under PARENT.

MCP Parameters:
  file - Org file, absolute or under the notes directory
  title - The heading, without stars, state and tags
  state - e.g. TODO (optional)
  tags - Names with spaces between (optional)
  body - Org text under it; headings in it become its children (optional)
  parent - Heading to put it under; default: top level, at the end of the file"
  (let* ((path (familiar-mcp-org--file file))
         (title (string-trim (replace-regexp-in-string "\\`\\*+ +\\|[\n\r]+" " " title)))
         (tags (split-string (or tags "") "[ \t,:+]+" t))
         line
         (saved
          (familiar-mcp-org--edit
           path
           (lambda ()
             (when (string-empty-p title) (familiar-mcp--throw "No title"))
             (when (and state (not (member state org-todo-keywords-1)))
               (familiar-mcp--throw "No state %s here; there are: %s" state
                                    (string-join org-todo-keywords-1 " ")))
             (setq line
                   (familiar-mcp-org--insert-under
                    (and parent (not (string-empty-p parent)) parent)
                    (concat "* " (and state (concat state " ")) title
                            (and tags (format " :%s:" (string-join tags ":")))
                            "\n" (familiar-mcp-org--stamp) "\n"
                            (and body (not (string-blank-p body))
                                 (concat "\n" (familiar-mcp-org--shift body 2))))))))))
    (format "%s:%d added; %s" (familiar-mcp-org--name path) line saved)))

(defun familiar-mcp-org-refile (file heading to &optional parent)
  "Move HEADING and what is under it from FILE to the file TO, under PARENT.

MCP Parameters:
  file - Org file, absolute or under the notes directory
  heading - Its title, a part of the title no other has, or its line number
  to - Org file it goes to (may be the same)
  parent - Heading there to put it under; default: top level, at the end"
  (let* ((from (familiar-mcp-org--file file))
         (to (familiar-mcp-org--file to))
         (parent (and parent (not (string-empty-p parent)) parent))
         (source (or (find-buffer-visiting from) (find-file-noselect from)))
         start text line)
    (with-current-buffer source
      (org-with-wide-buffer
       (familiar-mcp-org--goto heading)
       (setq text (buffer-substring-no-properties
                   (point) (save-excursion (org-end-of-subtree t t) (point)))
             ;; What is inserted right here goes before it.
             start (copy-marker (point) t))))
    (unwind-protect
        (let* ((there
                (familiar-mcp-org--edit
                 to (lambda ()
                      (when (and parent (eq (current-buffer) source))
                        (familiar-mcp-org--goto parent)
                        (when (<= start (point) (+ start (length text) -1))
                          (familiar-mcp--throw "A heading can't go under itself")))
                      (setq line (familiar-mcp-org--insert-under parent text)))))
               (here
                (familiar-mcp-org--edit
                 from (lambda ()
                        (goto-char start)
                        ;; The blank lines at its end may have gone already.
                        (let ((body (string-trim-right text)))
                          (unless (and (<= (+ start (length body)) (point-max))
                                       (string= body (buffer-substring-no-properties
                                                      start (+ start (length body)))))
                            (familiar-mcp--throw "Copied, but it changed meanwhile and was left in %s" from)))
                        (delete-region (point) (progn (org-end-of-subtree t t) (point)))
                        (when (eobp)
                          (skip-chars-backward " \t\n")
                          (unless (bobp) (delete-region (point) (point-max)) (insert "\n")))))))
          (format "moved to %s, about line %d (%s); %s: %s"
                  (familiar-mcp-org--name to) line there
                  (familiar-mcp-org--name from) here))
      (set-marker start nil))))

(defconst familiar-mcp-org-tools
  '((familiar-mcp-org-query
     :id "org_query" :read-only t
     :description "Find headings (tasks, notes) in the user's Org files: one line each with line number, state, title, tags.")
    (familiar-mcp-org-read
     :id "org_read" :read-only t
     :description "One Org heading with everything under it.")
    (familiar-mcp-org-update
     :id "org_update" :read-only nil
     :description "Change an Org heading in one call: state, tags, dates, and/or append a note with the current time. Saves unless the user has unsaved edits.")
    (familiar-mcp-org-add
     :id "org_add" :read-only nil
     :description "Add an Org heading, stamped with the current time.")
    (familiar-mcp-org-refile
     :id "org_refile" :read-only nil
     :description "Move an Org heading with everything under it."))
  "The tools of `org' in `familiar-mcp-powers'.")

(provide 'familiar-mcp-org)
;;; familiar-mcp-org.el ends here
