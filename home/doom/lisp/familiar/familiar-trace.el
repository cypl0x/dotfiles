;;; familiar-trace.el --- Who wrote what: an agent's text marked where it stands -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Text an agent writes into a buffer is remembered as that agent's: in any
;; buffer, visiting a file or not, saved or not.  You see it without the
;; text being changed:
;;
;;   - a thin bar in the fringe beside lines with an agent's text, in the
;;     agent's colour (`familiar-trace-fringe');
;;   - at the line the cursor rests on, after a moment: who wrote it and
;;     when (`familiar-trace-blame');
;;   - where an agent wrote or read last, for a while: a cursor in its
;;     colour and its name at the end of the line
;;     (`familiar-trace-presence-seconds').
;;
;;   M-x familiar-trace-mode     on or off, everywhere
;;   M-x familiar-trace-at-point who wrote the text at point, and its extent
;;   M-x familiar-trace-next     the next stretch of an agent's text
;;   M-x familiar-trace-previous the one before
;;   M-x familiar-trace-list     pick one of the buffer's stretches
;;   M-x familiar-trace-tint     colour all of the agents' text (a toggle)
;;   M-x familiar-trace-forget   make text yours: here, the region, or all
;;
;; How: while something of familiar acts, `familiar-footprint--actor' names
;; it (the MCP server binds it to the agent's session around each tool
;; call, so `edit_file' and whatever `eval_elisp' changes count; so do
;; familiar's own tools and @inline).  A change made meanwhile gets the
;; text property `familiar-trace'.  A change made otherwise is yours: text
;; you type or paste into an agent's stretch carries no mark, and what you
;; delete is gone with its mark; undo brings both back.
;;
;; The marks of a file are kept beside Emacs's other state when it is saved
;; (`familiar-trace-directory': positions and a hash of each stretch, not
;; the text) and put back when the file is visited, where the text is still
;; the same.  A buffer without a file keeps its marks as long as it lives.
;;
;; familiar-footprint.el is the other half: the list of the changes, with
;; what was there before.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'color)

(defvar familiar-footprint--actor nil
  "What of familiar's changes buffers right now (a tool name, \"@inline\"), or nil.
Changes made meanwhile go in familiar-footprint.el's ledger.")

(defvar familiar-mcp-rpc--call)
(declare-function familiar-mcp-rpc-call-conn "familiar-mcp-rpc")
(declare-function familiar-mcp-rpc-agent-id "familiar-mcp-rpc")

(defgroup familiar-trace nil
  "Who wrote what: an agent's text marked where it stands."
  :group 'familiar :prefix "familiar-trace-")

(defcustom familiar-trace-fringe 'right-fringe
  "The fringe that shows a bar beside lines with an agent's text, or nil."
  :type '(choice (const :tag "Right" right-fringe) (const :tag "Left" left-fringe)
                 (const :tag "None" nil)))

(defcustom familiar-trace-blame t
  "Whether the line the cursor rests on says who wrote it."
  :type 'boolean)

(defcustom familiar-trace-blame-delay 0.4
  "Seconds the cursor rests before its line says who wrote it."
  :type 'number)

(defcustom familiar-trace-presence-seconds 90
  "How long an agent's cursor stays where it wrote or read last; nil: no cursor."
  :type '(choice natnum (const :tag "No cursor" nil)))

(defcustom familiar-trace-persist t
  "Whether a file's marks are kept when it is saved and put back on a visit."
  :type 'boolean)

(defcustom familiar-trace-directory (locate-user-emacs-file "familiar-trace/")
  "Where the marks of files are kept."
  :type 'directory)

(defcustom familiar-trace-name-width 28
  "Columns an agent's name may take beside the text."
  :type 'natnum)

(defface familiar-trace-agent-0 '((((background dark)) :foreground "#61afef")
                                  (t :foreground "#2a6fbb"))
  "Colour of the first agent.")
(defface familiar-trace-agent-1 '((((background dark)) :foreground "#e5a04b")
                                  (t :foreground "#b5651d"))
  "Colour of the second agent.")
(defface familiar-trace-agent-2 '((((background dark)) :foreground "#98c379")
                                  (t :foreground "#3f7d2a"))
  "Colour of the third agent.")
(defface familiar-trace-agent-3 '((((background dark)) :foreground "#c678dd")
                                  (t :foreground "#8e3aa8"))
  "Colour of the fourth agent.")
(defface familiar-trace-agent-4 '((((background dark)) :foreground "#56b6c2")
                                  (t :foreground "#1b7f8c"))
  "Colour of the fifth agent.")
(defface familiar-trace-agent-5 '((((background dark)) :foreground "#e06c75")
                                  (t :foreground "#b03a48"))
  "Colour of the sixth agent.")

(defconst familiar-trace--palette 6 "How many agent colours there are.")

(defface familiar-trace-blame '((t :inherit shadow :slant italic))
  "Face of the words that say who wrote a line.")

;;;; Who acts

(defvar familiar-trace--colours (make-hash-table :test #'equal)
  "Agent id to the number of its colour, in the order the agents appeared.")

(defun familiar-trace--face (id)
  "The face of the agent ID."
  (intern (format "familiar-trace-agent-%d"
                  (or (gethash id familiar-trace--colours)
                      (puthash id (% (hash-table-count familiar-trace--colours)
                                     familiar-trace--palette)
                               familiar-trace--colours)))))

(defun familiar-trace--agent ()
  "(ID . NAME) of what acts now.
An agent on the MCP server is told apart by its session; familiar's own
tools share one id."
  (let ((conn (and (bound-and-true-p familiar-mcp-rpc--call)
                   (familiar-mcp-rpc-call-conn familiar-mcp-rpc--call))))
    (cons (if (and conn (fboundp 'familiar-mcp-rpc-agent-id))
              (familiar-mcp-rpc-agent-id conn)
            "familiar")
          (format "%s" familiar-footprint--actor))))

(defvar familiar-trace--stamp nil "The stamp given last.")

(defun familiar-trace--make-stamp (id name time)
  "The stamp for agent ID called NAME at TIME (a float).
One that equals the last given is that one again: stretches written in one
go stay one stretch."
  (let ((last familiar-trace--stamp))
    (if (and last (equal (plist-get last :id) id) (equal (plist-get last :name) name)
             (< (abs (- time (plist-get last :time))) 5))
        last
      (setq familiar-trace--stamp (list :id id :name name :time time)))))

;;;; The marks

(defvar-local familiar-trace--marked nil
  "Non-nil once this buffer has had an agent's text.")

(defvar-local familiar-trace--tint nil
  "Non-nil while all of the agents' text here is coloured.")

(defun familiar-trace--skip-p ()
  "Return non-nil if the current buffer is not one to account for.
Emacs's own working buffers, the minibuffer, and buffers that are read-only
\(lists and views a program fills)."
  (or buffer-read-only (minibufferp)
      (string-prefix-p " " (buffer-name))
      (eq (current-buffer) (messages-buffer))))

(defvar familiar-trace--unseen nil
  "Non-nil while marks are put on text nobody looks at (a file read aside).")

(defun familiar-trace--setup ()
  "Turn on the display of agents' text in the current buffer."
  (unless (or familiar-trace--marked familiar-trace--unseen)
    (setq familiar-trace--marked t)
    (jit-lock-register #'familiar-trace--fontify)))

(defun familiar-trace--mark (beg end stamp)
  "Make the text from BEG to END the writing of STAMP's agent."
  (when (< beg end)
    (familiar-trace--setup)
    (with-silent-modifications
      (put-text-property beg end 'familiar-trace stamp))
    (unless familiar-trace--unseen (jit-lock-refontify beg end))))

(defun familiar-trace--unmark (beg end)
  "Make the text from BEG to END nobody's."
  (when (text-property-not-all beg end 'familiar-trace nil)
    (with-silent-modifications
      (remove-list-of-text-properties beg end '(familiar-trace)))
    (when familiar-trace--marked (jit-lock-refontify beg end))))

(defun familiar-trace--after-change (beg end _len)
  "Account for the change between BEG and END.
While something of familiar acts it is that agent's; else it is yours,
except what undo brings back, which stays whose it was."
  (cond
   ;; A file read anew is neither's: what stayed the same keeps its marks.
   ((or (bound-and-true-p revert-buffer-in-progress-p)
        (bound-and-true-p revert-buffer-in-progress)))
   (familiar-footprint--actor
    (unless (familiar-trace--skip-p)
      (let ((agent (familiar-trace--agent)))
        (familiar-trace--mark
         beg end (familiar-trace--make-stamp (car agent) (cdr agent) (float-time)))
        (familiar-trace--show-presence (car agent) (cdr agent) end "writing"))))
   ((and (< beg end) (not undo-in-progress))
    (familiar-trace--unmark beg end))))

(defun familiar-trace--runs (&optional beg end)
  "The stretches of agents' text between BEG and END: a list of (BEG END STAMP)."
  (let ((pos (or beg (point-min))) (end (or end (point-max))) runs)
    (while (< pos end)
      (let ((stamp (get-text-property pos 'familiar-trace))
            (next (next-single-property-change pos 'familiar-trace nil end)))
        (when stamp (push (list pos next stamp) runs))
        (setq pos next)))
    (nreverse runs)))

;;;; Showing them

(when (fboundp 'define-fringe-bitmap)
  (define-fringe-bitmap 'familiar-trace-bar [#b00011000] nil nil '(center repeated)))

(defun familiar-trace--tint-face (id)
  "A background for the text of agent ID: its colour, mostly the background's."
  (let* ((fg (face-foreground (familiar-trace--face id) nil t))
         (bg (face-background 'default nil t))
         (a (and fg (color-name-to-rgb fg)))
         (b (and bg (color-name-to-rgb bg))))
    (if (and a b)
        (list :background
              (apply #'color-rgb-to-hex
                     (append (cl-mapcar (lambda (x y) (+ (* 0.18 x) (* 0.82 y))) a b) '(2)))
              :extend t)
      'highlight)))

(defun familiar-trace--fontify (beg end)
  "Display what agents wrote on the lines between BEG and END (for jit-lock)."
  (save-excursion
    (goto-char beg) (setq beg (line-beginning-position))
    (goto-char end) (setq end (if (bolp) end (line-beginning-position 2))))
  (remove-overlays beg end 'familiar-trace-display t)
  (let ((fringe (and familiar-trace-fringe (fboundp 'define-fringe-bitmap)))
        (line -1))
    (pcase-dolist (`(,b ,e ,stamp) (familiar-trace--runs beg end))
      (let ((id (plist-get stamp :id)))
        (when familiar-trace--tint
          (let ((ov (make-overlay b e nil t nil)))
            (overlay-put ov 'familiar-trace-display t)
            (overlay-put ov 'face (familiar-trace--tint-face id))))
        (when fringe
          (save-excursion
            (goto-char b)
            (forward-line 0)
            (while (< (point) e)
              (when (> (point) line)
                (setq line (point))
                (let ((ov (make-overlay (point) (point))))
                  (overlay-put ov 'familiar-trace-display t)
                  (overlay-put ov 'before-string
                               (propertize "|" 'display
                                           (list familiar-trace-fringe 'familiar-trace-bar
                                                 (familiar-trace--face id))))))
              (forward-line 1)
              (when (and (eobp) (not (bolp))) (goto-char e))))))))
  `(jit-lock-bounds ,beg . ,end))

(defun familiar-trace--refresh ()
  "Redisplay the agents' text of the whole current buffer."
  (when familiar-trace--marked
    (save-restriction (widen) (jit-lock-refontify (point-min) (point-max)))))

(defun familiar-trace--name (name)
  "NAME, as short as beside the text it has to be."
  (truncate-string-to-width (replace-regexp-in-string "[\n\t ]+" " " name)
                            familiar-trace-name-width nil nil "…"))

(defun familiar-trace--when (time)
  "TIME (a float) as the clock, with how long ago it was."
  (let* ((s (max 0 (truncate (- (float-time) time))))
         (ago (cond ((< s 60) "just now")
                    ((< s 3600) (format "%d min ago" (/ s 60)))
                    ((< s 86400) (format "%d h ago" (/ s 3600)))
                    (t (format "%d d ago" (/ s 86400))))))
    (format "%s, %s"
            (format-time-string
             (if (equal (format-time-string "%F" time) (format-time-string "%F"))
                 "%H:%M" "%F %H:%M")
             time)
            ago)))

(defun familiar-trace--fitting (eol window &rest texts)
  "The first of TEXTS that fits after the line end EOL in WINDOW, or nil.
Where long lines are cut off and not wrapped, the first: nothing there
moves the text.  WINDOW nil stands for a buffer no window shows."
  (if (or truncate-lines (not (window-live-p window)))
      (car texts)
    (let* ((width (max 1 (window-max-chars-per-line window)))
           (room (- width 1 (mod (save-excursion (goto-char eol) (current-column)) width))))
      (cl-find-if (lambda (text) (<= (string-width text) room)) texts))))

;;;; Who wrote the line the cursor is on

(defvar familiar-trace--blame-overlay nil "The overlay that says who wrote a line.")
(defvar familiar-trace--blame-timer nil "The timer that will say who wrote a line.")

(defun familiar-trace--stamp-here ()
  "The stamp of the text at point, before point, or first on its line."
  (or (get-text-property (point) 'familiar-trace)
      (and (> (point) (line-beginning-position))
           (get-text-property (1- (point)) 'familiar-trace))
      (nth 2 (car (familiar-trace--runs (line-beginning-position)
                                        (min (point-max) (1+ (line-end-position))))))))

(defun familiar-trace--blame (buffer)
  "Say at the end of the cursor's line in BUFFER who wrote it."
  (setq familiar-trace--blame-timer nil)
  (when (and (eq buffer (current-buffer)) (eq buffer (window-buffer)))
    (when-let* ((stamp (familiar-trace--stamp-here))
                (eol (line-end-position))
                ;; Not beside an agent's cursor: that names the agent already.
                ((not (cl-some (lambda (ov) (overlay-get ov 'familiar-trace-until))
                               (overlays-in eol eol))))
                (dot (propertize "◆ " 'face (familiar-trace--face (plist-get stamp :id))))
                (name (familiar-trace--name (plist-get stamp :name)))
                (text (familiar-trace--fitting
                       eol (selected-window)
                       (concat "   " dot
                               (propertize (format "%s · %s" name
                                                   (familiar-trace--when (plist-get stamp :time)))
                                           'face 'familiar-trace-blame))
                       (concat "   " dot (propertize name 'face 'familiar-trace-blame))
                       (concat " " dot))))
      (let ((ov (make-overlay eol eol)))
        ;; The cursor stays before the words when it is at the line's end.
        (put-text-property 0 1 'cursor t text)
        (overlay-put ov 'after-string text)
        (overlay-put ov 'priority -10)
        (setq familiar-trace--blame-overlay ov)))))

(defun familiar-trace--post-command ()
  "Take the last line's author away; say this line's once the cursor rests."
  (when familiar-trace--blame-overlay
    (delete-overlay familiar-trace--blame-overlay)
    (setq familiar-trace--blame-overlay nil))
  (when familiar-trace--blame-timer
    (cancel-timer familiar-trace--blame-timer)
    (setq familiar-trace--blame-timer nil))
  (when (and familiar-trace--marked familiar-trace-blame)
    (setq familiar-trace--blame-timer
          (run-with-idle-timer familiar-trace-blame-delay nil
                               #'familiar-trace--blame (current-buffer)))))

;;;; Where an agent is

(defvar familiar-trace--presences nil
  "The agents' cursors: a list of (ID BUFFER OVERLAY...), newest first.")
(defvar familiar-trace--presence-timer nil "The timer that takes old cursors away.")

(defun familiar-trace--drop-presence (entry)
  "Take the cursor ENTRY away."
  (mapc #'delete-overlay (cddr entry))
  (setq familiar-trace--presences (delq entry familiar-trace--presences)))

(defun familiar-trace--sweep ()
  "Take away the cursors of agents that have been quiet for long."
  (let ((now (float-time)))
    (dolist (entry familiar-trace--presences)
      (let ((ov (nth 2 entry)))
        (when (or (not (overlay-buffer ov))
                  (> now (or (overlay-get ov 'familiar-trace-until) 0)))
          (familiar-trace--drop-presence entry)))))
  (unless familiar-trace--presences
    (when familiar-trace--presence-timer
      (cancel-timer familiar-trace--presence-timer)
      (setq familiar-trace--presence-timer nil))))

(defun familiar-trace--show-presence (id name pos doing)
  "Show the cursor of agent ID called NAME at POS in the current buffer.
DOING says what it does there (\"writing\", \"reading\")."
  (when familiar-trace-presence-seconds
    (when-let* ((old (cl-find-if (lambda (e) (and (equal (car e) id)
                                                  (eq (cadr e) (current-buffer))))
                                 familiar-trace--presences)))
      (familiar-trace--drop-presence old))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (min pos (point-max)))
        (let* ((face (familiar-trace--face id))
               (colour (face-foreground face nil t))
               (at-end (eolp))
               (eol (line-end-position))
               (label (make-overlay eol eol))
               (block (and (not at-end) (make-overlay (point) (1+ (point)))))
               (mark (if at-end (propertize " " 'face (list :background colour)) ""))
               (text (concat mark
                             (or (familiar-trace--fitting
                                  eol (get-buffer-window (current-buffer) t)
                                  (propertize (format "  ◂ %s (%s)"
                                                      (familiar-trace--name name) doing)
                                              'face face)
                                  (propertize (format "  ◂ %s" (familiar-trace--name name))
                                              'face face)
                                  (propertize " ◂" 'face face))
                                 ""))))
          (unless (string-empty-p text)
            (put-text-property 0 1 'cursor t text)
            (overlay-put label 'after-string text))
          (overlay-put label 'familiar-trace-until
                       (+ (float-time) familiar-trace-presence-seconds))
          (when block
            (overlay-put block 'face (list :background colour
                                           :foreground (face-background 'default nil t)))
            (overlay-put block 'priority 100))
          (push (delq nil (list id (current-buffer) label block))
                familiar-trace--presences))))
    (unless familiar-trace--presence-timer
      (setq familiar-trace--presence-timer
            (run-with-timer 5 5 #'familiar-trace--sweep)))))

;;;###autoload
(defun familiar-trace-seen (buffer &optional line)
  "Put the cursor of the agent acting now into BUFFER, at LINE if given.
Does nothing unless `familiar-trace-mode' is on and an agent acts."
  (when (and (bound-and-true-p familiar-trace-mode) familiar-footprint--actor
             (buffer-live-p buffer))
    (with-current-buffer buffer
      (unless (familiar-trace--skip-p)
        (let ((agent (familiar-trace--agent)))
          (familiar-trace--show-presence
           (car agent) (cdr agent)
           (save-excursion
             (save-restriction
               (widen)
               (if line
                   (progn (goto-char (point-min)) (forward-line (1- line)) (point))
                 (point))))
           "reading"))))))

;;;; Keeping a file's marks

(defun familiar-trace--store (file)
  "Return the name of the store file for what agents wrote in FILE."
  (expand-file-name (concat (secure-hash 'sha1 (file-truename file)) ".eld")
                    familiar-trace-directory))

(defun familiar-trace--save ()
  "Write the agents' stretches of the current buffer's file to its store."
  (when (and familiar-trace-persist familiar-trace--marked buffer-file-name)
    (familiar-trace--save-marks buffer-file-name)))

(defun familiar-trace--pieces (beg end)
  "BEG to END cut at the line ends: a list of (BEG . END).
A stretch is kept line by line, so that a change in one line of it loses
that line's mark and not the whole stretch's."
  (let (pieces)
    (save-excursion
      (goto-char beg)
      (while (< (point) end)
        (let ((stop (min end (line-beginning-position 2))))
          (push (cons (point) stop) pieces)
          (goto-char stop))))
    (nreverse pieces)))

(defun familiar-trace--save-marks (file)
  "Write the agents' stretches of the current buffer to the store of FILE.
The buffer has to hold what FILE holds."
  (when familiar-trace-persist
    (let ((store (familiar-trace--store file))
          (runs (save-restriction (widen) (familiar-trace--runs))))
      (if (null runs)
          (when (file-exists-p store) (delete-file store))
        (make-directory familiar-trace-directory t)
        (let* ((stamps nil)
               (marks
                (save-restriction
                  (widen)
                  (mapcan
                   (pcase-lambda (`(,b ,e ,stamp))
                     (let ((index (or (cl-position stamp stamps)
                                      (progn (setq stamps (append stamps (list stamp)))
                                             (1- (length stamps))))))
                       (mapcar
                        (pcase-lambda (`(,pb . ,pe))
                          (list pb pe index
                                (substring (secure-hash 'sha1 (buffer-substring-no-properties
                                                               pb pe))
                                           0 16)
                                (buffer-substring-no-properties pb (min pe (+ pb 24)))))
                        (familiar-trace--pieces b e))))
                   runs)))
               (print-length nil) (print-level nil)
               (coding-system-for-write 'utf-8-unix))
          (write-region
           (prin1-to-string
            (list :version 2 :file file
                  :stamps (mapcar (lambda (stamp)
                                    (list (plist-get stamp :id) (plist-get stamp :name)
                                          (plist-get stamp :time)))
                                  stamps)
                  :marks marks))
           nil store nil 'silent))))))

(defun familiar-trace--find (beg len hash head &optional guess)
  "Where the LEN characters with HASH are now: at GUESS, at BEG, or elsewhere.
HEAD is how they begin; they are looked for elsewhere only if that is
enough to tell them from other text (not a blank line, not a lone brace).
Of several places the one nearest to BEG; nil if the text is gone."
  (cl-flet ((here-p (b) (and b (>= b (point-min)) (<= (+ b len) (point-max))
                             (string-prefix-p
                              hash (secure-hash 'sha1 (buffer-substring-no-properties
                                                       b (+ b len)))))))
    (cond
     ((here-p guess) guess)
     ((here-p beg) beg)
     ((>= (length (string-trim head)) 8)
      (save-excursion
        (goto-char (point-min))
        (let ((tries 0) best)
          (while (and (< tries 200) (search-forward head nil t))
            (setq tries (1+ tries))
            (let ((b (match-beginning 0)))
              (when (and (here-p b)
                         (or (null best) (< (abs (- b beg)) (abs (- best beg)))))
                (setq best b))))
          best))))))

(defun familiar-trace--restore ()
  "Reapply the stretches kept for the current buffer's file where the text is."
  (when buffer-file-name
    (familiar-trace--restore-marks buffer-file-name)))

(defun familiar-trace--restore-marks (file)
  "Reapply the stretches kept for FILE to the current buffer with its text."
  (when familiar-trace-persist
    (let ((store (familiar-trace--store file)))
      (when (file-exists-p store)
        (when-let* ((data (ignore-errors
                            (with-temp-buffer
                              (let ((coding-system-for-read 'utf-8-unix))
                                (insert-file-contents store))
                              (read (current-buffer)))))
                    (marks (plist-get data :marks)))
          (save-restriction
            (widen)
            (let ((stamps (mapcar (pcase-lambda (`(,id ,name ,time))
                                    (list :id id :name name :time time))
                                  (plist-get data :stamps)))
                  (old nil)
                  ;; How far the text before has moved: the next piece is
                  ;; likely to have moved as far.
                  (moved 0))
              (dolist (mark marks)
                (pcase-let ((`(,beg ,end ,stamp ,hash ,head)
                             (pcase mark
                               ;; Kept before 2026-12-24: a stretch as a
                               ;; whole, with its agent written out.
                               (`(,b ,e ,id ,name ,time ,hash ,head)
                                (let ((key (list id name time)))
                                  (list b e
                                        (or (cdr (assoc key old))
                                            (let ((s (list :id id :name name :time time)))
                                              (push (cons key s) old)
                                              s))
                                        hash head)))
                               (`(,b ,e ,index ,hash ,head)
                                (list b e (nth index stamps) hash head)))))
                  (when-let* ((stamp)
                              (at (familiar-trace--find beg (- end beg) hash head
                                                        (+ beg moved))))
                    (setq moved (- at beg))
                    (familiar-trace--mark at (+ at (- end beg)) stamp)))))))))))

;;;; What an agent wrote on disk

(defcustom familiar-trace-disk-max (* 2 1024 1024)
  "Files larger than this many bytes are not accounted when written on disk."
  :type 'natnum)

(defun familiar-trace--mark-block (line old new stamp)
  "Mark the lines NEW that begin at LINE and took the place of the lines OLD.
STAMP says whose they are.  What NEW shares with OLD at its start and its
end stays whose it was; lines that are not there (the file went on) are
left alone.  Return non-nil if something was marked."
  (let* ((text (string-join new "\n"))
         (was (string-join old "\n"))
         (beg (save-excursion
                (goto-char (point-min))
                (and (zerop (forward-line (1- line))) (point))))
         (end (and beg (+ beg (length text)))))
    (when (and end (<= end (point-max))
               (string= (buffer-substring-no-properties beg end) text))
      (if (null old)
          ;; New lines: theirs with the line end.
          (progn (familiar-trace--mark beg (min (1+ end) (point-max)) stamp) t)
        (let* ((same (compare-strings was nil nil text nil nil))
               (short (min (length was) (length text)))
               (head (if (eq same t) short (1- (abs same))))
               (tail 0))
          (while (and (< (+ head tail) short)
                      (eq (aref was (- (length was) tail 1))
                          (aref text (- (length text) tail 1))))
            (setq tail (1+ tail)))
          (when (< (+ beg head) (- end tail))
            (familiar-trace--mark (+ beg head) (- end tail) stamp)
            t))))))

(defun familiar-trace--mark-hunks (hunks stamp)
  "Mark in the current buffer what HUNKS added, as the writing of STAMP's agent.
Each hunk is an alist with `newStart' (a line) and `lines' (a sequence of
the lines of a unified diff, each with its sign in front).  Return the
position after the last stretch marked, or nil."
  (let (last)
    (dolist (hunk hunks)
      (let ((line (alist-get 'newStart hunk))
            (lines (append (alist-get 'lines hunk) nil))
            old)
        (while (and (integerp line) lines)
          (let ((this (pop lines)))
            (pcase (and (stringp this) (> (length this) 0) (aref this 0))
              (?- (push (substring this 1) old))
              (?+ (let ((new (list (substring this 1))))
                    (while (and lines (string-prefix-p "+" (car lines)))
                      (push (substring (pop lines) 1) new))
                    (when (familiar-trace--mark-block line (reverse old) (reverse new) stamp)
                      (setq last (save-excursion
                                   (goto-char (point-min))
                                   (forward-line (+ line (length new) -1))
                                   (line-end-position 0))))
                    (setq line (+ line (length new)) old nil)))
              (?\\ nil)                 ; the diff's note on a missing last newline
              (_ (setq line (1+ line) old nil)))))))
    last))

;;;###autoload
(defun familiar-trace-disk-write (file id name hunks &optional whole)
  "Account for what the agent ID called NAME wrote into FILE on disk.
HUNKS says what it added (see `familiar-trace--mark-hunks'); with WHOLE
non-nil the file is new and all of it is the agent's.  A buffer that
visits FILE is read anew first, unless it has unsaved edits: then its
lines are not the file's, and nothing is marked.  Without a buffer the
marks are kept for the next visit.  Return non-nil if something was
marked."
  (when (bound-and-true-p familiar-trace-mode)
    (let* ((file (expand-file-name file))
           (stamp (familiar-trace--make-stamp id name (float-time)))
           (buffer (find-buffer-visiting file)))
      (cl-flet ((mark ()
                  (save-restriction
                    (widen)
                    (if whole
                        (progn (familiar-trace--mark (point-min) (point-max) stamp)
                               (and (< (point-min) (point-max)) (point-max)))
                      (familiar-trace--mark-hunks hunks stamp)))))
        (cond
         (buffer
          (with-current-buffer buffer
            (when (and (not (buffer-modified-p)) (file-exists-p file)
                       (not (verify-visited-file-modtime buffer)))
              (revert-buffer t t t))
            (unless (buffer-modified-p)
              (when-let* ((at (mark)))
                (familiar-trace--save-marks file)
                (familiar-trace--show-presence id name at "writing")
                t))))
         ((and (file-regular-p file)
               (< (or (file-attribute-size (file-attributes file)) 0)
                  familiar-trace-disk-max))
          (with-temp-buffer
            (insert-file-contents file)
            (let ((familiar-trace--unseen t))
              (familiar-trace--restore-marks file)
              (when (mark)
                (familiar-trace--save-marks file)
                t)))))))))

(defvar familiar-trace--claude-sessions nil
  "Claude Code session ids to (TIME ID . NAME), as looked up last.")

(defun familiar-trace--claude-session (session cwd)
  "(ID . NAME) of the Claude Code session SESSION that works in CWD.
The id is the one the MCP server gives the same session, so its text has
one colour whichever way it was written."
  (let ((known (cdr (assoc session familiar-trace--claude-sessions))))
    (if (and known (< (- (float-time) (car known)) 30))
        (cdr known)
      (let* ((dir (expand-file-name "sessions" (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))
             (found
              (cl-some
               (lambda (file)
                 (when-let* ((data (ignore-errors
                                     (with-temp-buffer
                                       (insert-file-contents file)
                                       (json-parse-buffer))))
                             ((equal (gethash "sessionId" data) session)))
                   (cons (format "claude-code:%s" (gethash "pid" data))
                         (let ((name (gethash "name" data)))
                           (and (stringp name) (not (string-empty-p name)) name)))))
               (and (file-directory-p dir) (directory-files dir t "\\.json\\'"))))
             (agent (cons (or (car found)
                              (format "claude-code:%s" (substring session 0 (min 8 (length session)))))
                          (or (cdr found)
                              (format "claude-code in %s"
                                      (file-name-nondirectory
                                       (directory-file-name (or cwd "~"))))))))
        (setf (alist-get session familiar-trace--claude-sessions nil nil #'equal)
              (cons (float-time) agent))
        agent))))

;;;###autoload
(defun familiar-trace-claude-hook (json-file)
  "Account for the file one of Claude Code's own tools just wrote.
JSON-FILE holds what a PostToolUse hook was given (at least `session_id',
`cwd', and of `tool_response': `filePath', `structuredPatch', `type');
it is deleted.  For the hook that calls this see familiar's manual."
  (let ((data (unwind-protect
                  (ignore-errors
                    (with-temp-buffer
                      (insert-file-contents json-file)
                      (json-parse-buffer :object-type 'alist :array-type 'list)))
                (ignore-errors (delete-file json-file)))))
    (when-let* ((response (alist-get 'tool_response data))
                ((listp response))
                (file (or (alist-get 'filePath response)
                          (alist-get 'file_path (alist-get 'tool_input data))))
                ((stringp file))
                (session (alist-get 'session_id data))
                (agent (familiar-trace--claude-session session (alist-get 'cwd data))))
      (familiar-trace-disk-write file (car agent) (cdr agent)
                                 (alist-get 'structuredPatch response)
                                 (equal (alist-get 'type response) "create")))))

;;;; Commands

(defun familiar-trace--run-at (pos)
  "The stretch (BEG END STAMP) of an agent's text at POS, or nil."
  (when-let* ((stamp (get-text-property pos 'familiar-trace)))
    (list (or (previous-single-property-change (1+ pos) 'familiar-trace) (point-min))
          (or (next-single-property-change pos 'familiar-trace) (point-max))
          stamp)))

;;;###autoload
(defun familiar-trace-at-point ()
  "Say who wrote the text at point and the extent of that stretch."
  (interactive)
  (pcase (or (familiar-trace--run-at (point))
             (and (> (point) (point-min)) (familiar-trace--run-at (1- (point)))))
    (`(,beg ,end ,stamp)
     (pulse-momentary-highlight-region beg end)
     (message "%s wrote this (%s): %d characters, lines %d to %d"
              (plist-get stamp :name) (familiar-trace--when (plist-get stamp :time))
              (- end beg) (line-number-at-pos beg t) (line-number-at-pos (max beg (1- end)) t)))
    (_ (message "Nobody but you wrote this"))))

;;;###autoload
(defun familiar-trace-next ()
  "Go to the next stretch of an agent's text."
  (interactive)
  (let ((pos (point)))
    (when (get-text-property pos 'familiar-trace)
      (setq pos (or (next-single-property-change pos 'familiar-trace) (point-max))))
    (let ((next (if (and (< pos (point-max)) (get-text-property pos 'familiar-trace))
                    pos
                  (next-single-property-change pos 'familiar-trace))))
      (unless next (user-error "No agent's text after this"))
      (goto-char next)
      (familiar-trace-at-point))))

;;;###autoload
(defun familiar-trace-previous ()
  "Go to the stretch of an agent's text before this one."
  (interactive)
  (let ((pos (point)))
    ;; Out of the stretch point is in, then back to the end of the one before.
    (when (and (< pos (point-max)) (get-text-property pos 'familiar-trace))
      (setq pos (or (previous-single-property-change (1+ pos) 'familiar-trace) (point-min))))
    (while (and (> pos (point-min)) (not (get-text-property (1- pos) 'familiar-trace)))
      (setq pos (or (previous-single-property-change pos 'familiar-trace) (point-min))))
    (unless (> pos (point-min)) (user-error "No agent's text before this"))
    (goto-char (car (familiar-trace--run-at (1- pos))))
    (familiar-trace-at-point)))

;;;###autoload
(defun familiar-trace-list ()
  "Pick one of the buffer's stretches of agents' text and go there."
  (interactive)
  (let* ((runs (or (save-restriction (widen) (familiar-trace--runs))
                   (user-error "No agent wrote in this buffer")))
         (rows (mapcar
                (pcase-lambda (`(,b ,e ,stamp))
                  (cons (format "%5d  %s  %s  %s"
                                (line-number-at-pos b t)
                                (string-pad (familiar-trace--name (plist-get stamp :name))
                                            familiar-trace-name-width)
                                (format-time-string "%F %H:%M" (plist-get stamp :time))
                                (truncate-string-to-width
                                 (replace-regexp-in-string
                                  "\n" "⏎" (string-trim (buffer-substring-no-properties
                                                         b (min e (+ b 80)))))
                                 60 nil nil "…"))
                        b))
                runs))
         (pick (completing-read
                "Agent's text: "
                (lambda (string pred action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity))
                    (complete-with-action action rows string pred)))
                nil t)))
    (push-mark)
    (widen)
    (goto-char (cdr (assoc pick rows)))
    (familiar-trace-at-point)))

;;;###autoload
(defun familiar-trace-tint ()
  "Colour all of the agents' text in this buffer, or stop doing so."
  (interactive)
  (setq familiar-trace--tint (not familiar-trace--tint))
  (familiar-trace--refresh)
  (message (if familiar-trace--tint
               (if familiar-trace--marked "The agents' text is coloured"
                 "No agent wrote in this buffer")
             "The agents' text is no longer coloured")))

;;;###autoload
(defun familiar-trace-forget (beg end)
  "Make the agents' text between BEG and END yours.
Interactively: the region if there is one, else the stretch at point; with
a prefix argument the whole buffer."
  (interactive
   (cond (current-prefix-arg (list (point-min) (point-max)))
         ((use-region-p) (list (region-beginning) (region-end)))
         (t (pcase (or (familiar-trace--run-at (point))
                       (user-error "Nobody but you wrote this"))
              (`(,b ,e ,_) (list b e))))))
  (familiar-trace--unmark beg end)
  (message "Yours now: %d characters" (- end beg)))

;;;; The mode

;;;###autoload
(define-minor-mode familiar-trace-mode
  "Remember which text agents wrote, and show it beside the text.
A bar in the fringe beside their lines, who and when at the cursor's line,
and a cursor where an agent is at work."
  :global t :group 'familiar-trace
  (cond
   (familiar-trace-mode
    (add-hook 'after-change-functions #'familiar-trace--after-change)
    (add-hook 'post-command-hook #'familiar-trace--post-command)
    (add-hook 'after-save-hook #'familiar-trace--save)
    (add-hook 'find-file-hook #'familiar-trace--restore)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer (familiar-trace--adopt))))
   (t
    (remove-hook 'after-change-functions #'familiar-trace--after-change)
    (remove-hook 'post-command-hook #'familiar-trace--post-command)
    (remove-hook 'after-save-hook #'familiar-trace--save)
    (remove-hook 'find-file-hook #'familiar-trace--restore)
    (familiar-trace--post-command)
    (mapc #'familiar-trace--drop-presence familiar-trace--presences)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when familiar-trace--marked
          (jit-lock-unregister #'familiar-trace--fontify)
          (save-restriction
            (widen)
            (remove-overlays (point-min) (point-max) 'familiar-trace-display t))
          ;; The marks stay in the text: on again, they show again.
          (setq familiar-trace--marked nil)))))))

(defun familiar-trace--adopt ()
  "Display agents' text the current buffer has from an earlier turn of the mode."
  (when (and (not familiar-trace--marked)
             (save-restriction
               (widen)
               (text-property-not-all (point-min) (point-max) 'familiar-trace nil)))
    (familiar-trace--setup)
    (familiar-trace--refresh)))

(provide 'familiar-trace)
;;; familiar-trace.el ends here
