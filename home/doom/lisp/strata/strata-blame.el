;;; strata-blame.el --- Who wrote this line, beside it -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; Where the cursor rests, the end of its line says in quiet words who wrote
;; it, how long ago and why:
;;
;;     ◆ Some agent · 12 min ago · “make the list shorter”   ‹ ● you 3 h ago
;;
;; "Who" is you, an agent, a program or a commit.  "Why" is what an agent was
;; asked, a commit's summary, or else what became of the words.  Behind it
;; stands who had written there before.  The words come from strata's record
;; (strata-line.el), so also for text never saved and buffers without a file;
;; lines older than the record have their commit from git.
;;
;;   M-x strata-blame-mode      on and off, everywhere
;;   M-x strata-blame-all-mode  beside every line in this buffer
;;   M-x strata-blame           the card: the whole story of the line, each
;;                              step with what it changed, and what one can do
;;                              (also a click on the words; right: a menu)
;;
;; Nothing is shown while you type, and less where little room is left.  For a
;; folded heading the words are in the echo area.  The text itself is not
;; touched.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata)
(require 'strata-line)

(declare-function strata-timeline-model "strata-timeline" (model))
(declare-function strata-timeline "strata-timeline" (&optional everywhere))
(declare-function strata-timeline--to-turn "strata-timeline" (turn &optional stay))
(declare-function strata-mouse--popup "strata-mouse" (event title items &optional more))
(declare-function posframe-show "ext:posframe")
(declare-function posframe-hide "ext:posframe")
(declare-function posframe-workable-p "ext:posframe")
(declare-function magit-show-commit "ext:magit-diff")
(declare-function evil-insert-state-p "ext:evil-states")
(declare-function evil-replace-state-p "ext:evil-states")
(declare-function vc-print-log-internal "vc")
(defvar strata-timeline-session-function)
(defvar strata-blame--card)

(defgroup strata-blame nil
  "Who wrote this line, beside it."
  :group 'strata :prefix "strata-blame-")

(defcustom strata-blame-delay 0.35
  "Seconds the cursor rests before its line says who wrote it."
  :type 'number)

(defcustom strata-blame-column 70
  "The words stand in this column, or behind the line where it is longer."
  :type 'natnum)

(defcustom strata-blame-git t
  "Whether lines the record doesn't know have their commit from git."
  :type 'boolean)

(defcustom strata-blame-icons
  '((agent . "◆") (user . "●") (program . "■") (disk . "□") (commit . "◇") (unknown . "○"))
  "What stands before the name, by the kind of author."
  :type '(alist :key-type symbol :value-type string))

(defcustom strata-blame-name-width 26
  "Columns a name may take."
  :type 'natnum)

(defvar strata-blame-colour-function #'ignore
  "Called with an author's plist; returns the author's colour, or nil.")

(defvar strata-blame-reason-function nil
  "Finds what an agent was asked.
Called with the author's plist, the time in milliseconds and a function to
call with the text, or with nil if it can't be found.  It may do so later.")

(defvar strata-blame-other-function nil
  "Asked who wrote the line at point where strata doesn't know it.
Returns (WHO . TIME), an author's plist and milliseconds, or nil.")

(defvar strata-blame-aside-properties nil
  "Overlay properties that mark words at a line's end which give way to these.")

(defvar strata-blame-inhibit-functions (list #'strata-blame--typing-p)
  "Nothing is shown while one of these returns non-nil.")

(defface strata-blame '((t :inherit shadow :slant italic))
  "The words beside a line.")
(defface strata-blame-name '((t :inherit strata-blame :weight semibold))
  "The author's name beside a line.")
(defface strata-blame-old '((t :inherit strata-blame :strike-through t))
  "Words that were replaced, beside a line.")
(defface strata-blame-mouse '((t :inherit highlight))
  "The words beside a line with the mouse over them.")
(defface strata-blame-card '((t :inherit tooltip))
  "The card.")
(defface strata-blame-chosen '((t :inherit region :extend t))
  "The chosen step in the card.")
(defface strata-blame-key '((t :inherit (bold font-lock-keyword-face)))
  "The key on a button of the card.")
(defface strata-blame-button '((t :inherit secondary-selection))
  "A button of the card.")
(defface strata-blame-button-on '((t :inherit mode-line-highlight))
  "A button of the card with the mouse or the focus on it.")

;;;; Entries: what there is to say

;; An entry is a plist:
;;   :kind    agent, user, program, disk, unknown or commit
;;   :name :time (seconds)   :who (the author's plist)
;;   :turn    a turn of `strata-line-turns'
;;   :commit :summary :with  of a commit, WITH: who wrote it with the author
;;   :moved   the line was only moved then

(defun strata-blame--short (name)
  "NAME as short as it has to be."
  (truncate-string-to-width (replace-regexp-in-string "[\n\t ]+" " " name)
                            strata-blame-name-width nil nil "…"))

(defun strata-blame--of-turn (turn)
  "The entry for TURN."
  (let* ((who (plist-get turn :who)) (author (plist-get who :author)))
    (list :kind (if (memq author '(agent user program disk)) author 'unknown)
          :name (if (eq author 'user) "you" (strata--name who))
          :time (/ (plist-get turn :end) 1000.0) :who who :turn turn
          :moved (plist-get turn :moved))))

(defun strata-blame--colour (entry)
  "The colour of ENTRY's author, or nil."
  (when-let* ((who (plist-get entry :who))) (funcall strata-blame-colour-function who)))

(defun strata-blame--icon (entry)
  "The sign for the author of ENTRY, in the author's colour."
  (let ((colour (strata-blame--colour entry)))
    (propertize (or (alist-get (plist-get entry :kind) strata-blame-icons) "·")
                'face (if colour (list :foreground colour) 'shadow))))

(defun strata-blame--ago (time)
  "How long ago TIME was, as one says it."
  (let* ((system-time-locale "C") (now (float-time)) (seconds (max 0 (truncate (- now time)))))
    (cond ((< seconds 60) "just now")
          ((< seconds 3600) (format "%d min ago" (/ seconds 60)))
          ((or (< seconds 21600) (equal (format-time-string "%F" time) (format-time-string "%F" now)))
           (format "%d h ago" (/ seconds 3600)))
          ((equal (format-time-string "%F" time) (format-time-string "%F" (- now 86400)))
           (format-time-string "yesterday %H:%M" time))
          ((< seconds 518400) (format-time-string "%a %H:%M" time))
          ((equal (format-time-string "%Y" time) (format-time-string "%Y" now))
           (format-time-string "%-d %b" time))
          (t (format-time-string "%-d %b %Y" time)))))

(defun strata-blame--words (before after)
  "What became of the words of BEFORE in AFTER: (OLD . NEW), without the same ends."
  (let* ((same (compare-strings before nil nil after nil nil)))
    (if (eq same t) (cons "" "")
      (let* ((start (1- (abs same))) (old (length before)) (new (length after)) (end 0)
             (most (- (min old new) start)))
        (while (and (< end most) (eq (aref before (- old end 1)) (aref after (- new end 1)))) (cl-incf end))
        (cl-flet ((inside (text at) (and (< 0 at (length text))
                                         (string-match-p "\\`[[:alnum:]_]\\{2\\}\\'" (substring text (1- at) (1+ at))))))
          (while (and (> start 0) (or (inside before start) (inside after start))) (cl-decf start))
          (while (and (> end 0) (or (inside before (- old end)) (inside after (- new end)))) (cl-decf end)))
        (cons (string-trim (substring before start (- old end)))
              (string-trim (substring after start (- new end))))))))

(defun strata-blame--change (turn width)
  "What TURN did to the line, in at most WIDTH columns; nil if it made it."
  (when-let* ((before (plist-get turn :before)))
    (pcase-let ((`(,old . ,new) (strata-blame--words before (plist-get turn :after))))
      (cl-flet ((cut (text room) (truncate-string-to-width text (max 4 room) nil nil "…")))
        (cond ((and (string-empty-p old) (string-empty-p new)) nil)
              ((and (string-empty-p old) (string-match "\\`[,;:.] +\\(.+\\)" new))
               (propertize (concat "+ " (cut (match-string 1 new) (- width 2))) 'face 'strata-blame))
              ((string-empty-p old) (propertize (concat "+ " (cut new (- width 2))) 'face 'strata-blame))
              ((string-empty-p new) (concat (propertize "− " 'face 'strata-blame)
                                            (propertize (cut old (- width 2)) 'face 'strata-blame-old)))
              (t (let* ((half (/ (- width 3) 2)) (first (min (string-width old) (max half (- width 3 (string-width new))))))
                   (concat (propertize (cut old first) 'face 'strata-blame-old)
                           (propertize " → " 'face 'strata-blame)
                           (propertize (cut new (- width 3 (min first (string-width old)))) 'face 'strata-blame)))))))))

;;;; What an agent was asked

(defvar strata-blame--reasons (make-hash-table :test 'equal)
  "(SESSION . TIME) to the text, `none', or `asked' while it is looked for.")

(defun strata-blame--reason (entry)
  "What the agent of ENTRY was asked, if known by now; it is looked for else."
  (when-let* ((strata-blame-reason-function) ((eq 'agent (plist-get entry :kind)))
              (turn (plist-get entry :turn)) (who (plist-get entry :who))
              (session (plist-get who :session)))
    (let* ((time (plist-get turn :end)) (key (cons session time)) (known (gethash key strata-blame--reasons)))
      (cond ((stringp known) known)
            (known nil)
            (t (puthash key 'asked strata-blame--reasons)
               (condition-case nil
                   (funcall strata-blame-reason-function who time
                            (lambda (text)
                              (puthash key (or text 'none) strata-blame--reasons)
                              (when text (strata-blame--changed))))
                 (error (puthash key 'none strata-blame--reasons)))
               (let ((now (gethash key strata-blame--reasons))) (and (stringp now) now)))))))

(defun strata-blame--one-line (text)
  "TEXT in one line."
  (string-trim (replace-regexp-in-string "[ \t\n]+" " " text)))

;;;; Commits

(defvar-local strata-blame--commits nil "(TICK . TABLE): line to commit entry, `asked' or `none'.")
(defvar strata-blame--with (make-hash-table :test 'equal) "Commit to who wrote it with its author, or `none'.")

(defun strata-blame--git-p ()
  "Non-nil if git may know this buffer's file."
  (and strata-blame-git buffer-file-name (not (file-remote-p buffer-file-name))
       (not (buffer-narrowed-p))
       (locate-dominating-file buffer-file-name ".git")))

(defun strata-blame--parse ()
  "The commits in this buffer, git's answer: a list of (LINE . ENTRY).
ENTRY is `none' for a line in no commit."
  (let ((commits (make-hash-table :test 'equal)) lines)
    (goto-char (point-min))
    (while (re-search-forward "^\\([0-9a-f]\\{40,64\\}\\) [0-9]+ \\([0-9]+\\).*\n" nil t)
      (let ((hash (match-string 1)) (line (string-to-number (match-string 2))) (facts nil))
        (while (not (or (eobp) (eq ?\t (char-after))))
          (when (looking-at "\\(author\\|author-time\\|summary\\) \\(.*\\)")
            (push (cons (match-string 1) (match-string 2)) facts))
          (forward-line 1))
        (forward-line 1)
        (when facts
          (puthash hash (if (string-match-p "\\`0+\\'" hash) 'none
                          (list :kind 'commit :commit hash :name (alist-get "author" facts "?" nil #'equal)
                                :time (string-to-number (alist-get "author-time" facts "0" nil #'equal))
                                :summary (alist-get "summary" facts "" nil #'equal)))
                   commits))
        (push (cons line (gethash hash commits 'none)) lines)))
    lines))

(defun strata-blame--git (from to)
  "Ask git for the commits of the lines FROM to TO, unless that is known.
It answers later; `strata-blame--changed' is called then."
  (let ((tick (buffer-chars-modified-tick)))
    (unless (eql tick (car strata-blame--commits))
      (setq strata-blame--commits (cons tick (make-hash-table))))
    (let ((table (cdr strata-blame--commits)) (buffer (current-buffer)))
      (while (and (<= from to) (gethash from table)) (cl-incf from))
      (while (and (<= from to) (gethash to table)) (cl-decf to))
      (when (<= from to)
        (cl-loop for line from from to to unless (gethash line table) do (puthash line 'asked table))
        (let* ((output (generate-new-buffer " *strata git*" t))
               (default-directory (file-name-directory buffer-file-name))
               (process-connection-type nil)
               (process-environment (cons "GIT_OPTIONAL_LOCKS=0" process-environment))
               (process
                (make-process
                 :name "strata-git" :buffer output :noquery t :connection-type 'pipe
                 :coding 'utf-8-unix :stderr (get-buffer-create " *strata git errors*" t)
                 :command `("git" "blame" "--porcelain" "-L" ,(format "%d,%d" from to)
                            ,@(and (buffer-modified-p) '("--contents" "-"))
                            "--" ,(file-name-nondirectory buffer-file-name))
                 :sentinel
                 (lambda (process _event)
                   (unless (process-live-p process)
                     (let ((lines (and (buffer-live-p output) (with-current-buffer output (strata-blame--parse)))))
                       (kill-buffer output)
                       (cl-loop for line from from to to do (puthash line (or (alist-get line lines) 'none) table))
                       (when (and lines (buffer-live-p buffer))
                         (with-current-buffer buffer (strata-blame--changed)))))))))
          (when (buffer-modified-p)
            (save-restriction
              (widen)
              (ignore-errors (process-send-region process (point-min) (point-max)))))
          (ignore-errors (process-send-eof process)))))))

(defun strata-blame--commit (line)
  "The entry of the commit that LINE is from, if git has said so by now."
  (let ((entry (and (eql (buffer-chars-modified-tick) (car strata-blame--commits))
                    (gethash line (cdr strata-blame--commits)))))
    (when (consp entry) (strata-blame--with entry) entry)))

(defun strata-blame--with (entry)
  "Who wrote the commit ENTRY together with its author, or nil; asks git once."
  (let* ((hash (plist-get entry :commit)) (known (gethash hash strata-blame--with)))
    (cond ((stringp known) known)
          (known nil)
          (t (puthash hash 'none strata-blame--with)
             (make-process
              :name "strata-git-with" :noquery t :connection-type 'pipe :coding 'utf-8-unix
              :command (list "git" "show" "-s" "--format=%(trailers:key=Co-Authored-By,valueonly)" hash)
              :filter (lambda (_ text)
                        (when (string-match "\\`\\([^<\n]+?\\) *<" text)
                          (puthash hash (match-string 1 text) strata-blame--with)
                          (strata-blame--changed)))
              :sentinel #'ignore)
             nil))))

;;;; The entries of a line

(defun strata-blame--told-p (entry)
  "Non-nil if ENTRY names somebody."
  (memq (plist-get entry :kind) '(agent user program commit)))

(defun strata-blame--line (&optional first)
  "The entries of the line at point, the one that counts first.
FIRST non-nil: only that one is needed.  The rest is by time, newest first."
  (let* ((story (strata-line-at first))
         (entries (mapcar #'strata-blame--of-turn (and story (strata-line-turns (strata--store) story))))
         (made (cl-find-if (lambda (entry) (and (strata-blame--told-p entry) (not (plist-get entry :moved)))) entries)))
    (unless (save-excursion (goto-char (pos-bol)) (looking-at-p "[ \t]*$"))
      (when-let* (((not made)) (strata-blame-other-function) (other (funcall strata-blame-other-function))
                  (who (car other)))
        (setq made (list :kind (plist-get who :author) :name (strata--name who) :time (/ (cdr other) 1000.0) :who who)
              entries (append entries (list made))))
      (when (and (or (not made) (not first)) (strata-blame--git-p))
        (let ((line (line-number-at-pos)))
          (strata-blame--git line line)
          (when-let* ((commit (strata-blame--commit line)))
            (setq entries (append entries (list commit)) made (or made commit))))))
    (let ((best (or made (car entries))))
      (and best (cons best (remq best entries))))))

;;;; The words

(defun strata-blame--what (entry width)
  "Why or what ENTRY was, in at most WIDTH columns, or nil."
  (let ((reason (strata-blame--reason entry)))
    (cond (reason (propertize (concat "“" (truncate-string-to-width (strata-blame--one-line reason) (max 4 (- width 2)) nil nil "…") "”")
                              'face 'strata-blame))
          ((plist-get entry :summary)
           (propertize (truncate-string-to-width (plist-get entry :summary) width nil nil "…") 'face 'strata-blame))
          ((plist-get entry :moved) (propertize "moved it" 'face 'strata-blame))
          ((plist-get entry :turn) (strata-blame--change (plist-get entry :turn) width)))))

(defun strata-blame--name-of (entry)
  "The name in ENTRY, with who wrote a commit as well."
  (let ((with (and (plist-get entry :commit) (strata-blame--with entry))))
    (concat (strata-blame--short (plist-get entry :name)) (if with (concat " with " (strata-blame--short with)) ""))))

(defun strata-blame--text (entries room)
  "What to say of ENTRIES in ROOM columns, or nil if there is too little."
  (let* ((entry (car entries)) (time (propertize (concat " · " (strata-blame--ago (plist-get entry :time))) 'face 'strata-blame))
         (colour (strata-blame--colour entry))
         (head (concat (strata-blame--icon entry) " "
                       (propertize (strata-blame--name-of entry)
                                   'face (if colour (list :inherit 'strata-blame-name :foreground colour) 'strata-blame-name))))
         (other (cl-find-if (lambda (other) (and (strata-blame--told-p other)
                                                 (not (equal (plist-get other :name) (plist-get entry :name)))))
                            (cdr entries)))
         (tail (if other (concat (propertize "   ‹ " 'face 'strata-blame) (strata-blame--icon other) " "
                                 (propertize (format "%s %s" (strata-blame--name-of other) (strata-blame--ago (plist-get other :time)))
                                             'face 'strata-blame))
                 ""))
         (used (+ (string-width head) (string-width time))))
    (cond ((< room 2) nil)
          ((< room (string-width head)) (strata-blame--icon entry))
          ((< room used) head)
          (t (when (< (- room used (string-width tail)) 24) (setq tail ""))
             (let* ((left (- room used (string-width tail) 3))
                    (what (and (>= left 12) (strata-blame--what entry (min left 80)))))
               (concat head time (if what (concat (propertize " · " 'face 'strata-blame) what) "") tail))))))

(defvar-keymap strata-blame-words-map
  :doc "Keys on the words beside a line."
  "<mouse-1>" #'strata-blame-click
  "<down-mouse-3>" #'strata-blame-menu
  "<mouse-3>" #'ignore)

(defvar strata-blame--cursor nil "Where the cursor is while point visits other lines.")

(defun strata-blame--put (entries &optional quiet window)
  "Make an overlay at the end of the line at point that tells ENTRIES.
QUIET non-nil: nothing but a bar, the line belongs to the one above.
WINDOW is where it is seen.  Return the overlay, or nil if nothing fits."
  (let* ((eol (pos-eol)) (cell (default-font-width))
         (end (car (window-absolute-pixel-position eol window)))
         (left (nth 0 (window-inside-absolute-pixel-edges window)))
         (numbers (if display-line-numbers (line-number-display-width t) 0)))
    (when end
      (let* ((column (/ (- end left numbers) (float cell)))
             (to (max strata-blame-column (+ 4 (ceiling column))))
             (width (/ (- (window-body-width window t) numbers) cell))
             (narrow (< (- width to 1) 30)))
        ;; Where the column leaves little, right behind the text.
        (when narrow (setq to (+ 3 (ceiling column))))
        (when-let* ((text (if quiet (and (> (- width to 1) 1) (propertize "│" 'face (list :foreground (or (strata-blame--colour (car entries)) (face-foreground 'shadow nil t)))))
                            (strata-blame--text entries (- width to 1)))))
          (let ((overlay (make-overlay eol eol nil t t))
                (gap (concat (propertize " " 'cursor t)
                             ;; Not :align-to, that counts from where a wrapped line began.
                             (propertize " " 'display `(space :width (,(max 1 (round (- (* cell (- to column)) cell)))))))))
            ;; Words of an overlay don't take the background of the line.
            (when-let* (((or (bound-and-true-p hl-line-mode) (bound-and-true-p global-hl-line-mode))) ((<= (pos-bol) (or strata-blame--cursor (point)) eol))
                        (back (face-background 'hl-line nil t)))
              (setq text (concat gap text) gap "")
              (add-face-text-property 0 (length text) (list :background back) t text))
            (add-text-properties (if (string-empty-p gap) 2 0) (length text)
                                 (list 'mouse-face 'strata-blame-mouse 'keymap strata-blame-words-map
                                       'help-echo "click: the story of this line   right: menu   M-x strata-blame")
                                 text)
            (overlay-put overlay 'after-string
                         ;; The cursor stays before the words at the line's end.
                         (concat gap text))
            (overlay-put overlay 'priority -10)
            (overlay-put overlay 'strata-blame entries)
            (overlay-put overlay 'window (or window (selected-window)))
            overlay))))))

;;;; At the cursor

(defvar strata-blame-mode)
(defvar strata-blame--shown nil "The overlay beside the cursor's line.")
(defvar strata-blame--state nil "(BUFFER LINE-BEGINNING TICK WINDOW) of what is shown.")
(defvar strata-blame--aside nil "Words of others put aside: a list of (OVERLAY . AFTER-STRING).")
(defvar strata-blame--said nil "(LINE-BEGINNING . TEXT): what the echo area is to say of a folded line.")
(defvar strata-blame--idle nil "The timer that waits for the cursor to rest.")
(defvar strata-blame--clock nil "The timer that keeps the times right.")

(defun strata-blame--typing-p ()
  "Non-nil while one types or chooses text."
  (or (use-region-p)
      (and (bound-and-true-p evil-local-mode)
           (or (evil-insert-state-p) (evil-replace-state-p)))
      (bound-and-true-p completion-in-region-mode)))

(defun strata-blame-hide ()
  "Take the words beside the cursor's line away."
  (when strata-blame--shown (delete-overlay strata-blame--shown))
  (pcase-dolist (`(,overlay . ,words) strata-blame--aside)
    (when (and (overlay-buffer overlay) (null (overlay-get overlay 'after-string)))
      (overlay-put overlay 'after-string words)))
  (setq strata-blame--shown nil strata-blame--state nil strata-blame--aside nil))

(defun strata-blame--eldoc (&rest _)
  "What ElDoc says of a folded line: who wrote it."
  (and strata-blame-mode (eql (pos-bol) (car strata-blame--said)) (invisible-p (pos-eol)) (cdr strata-blame--said)))

(defun strata-blame--room-p (eol)
  "Non-nil if nobody else says something at EOL; those that give way are put aside."
  (let (others aside)
    (dolist (overlay (overlays-in eol eol))
      (when (and (overlay-get overlay 'after-string) (not (overlay-get overlay 'strata-blame)))
        (if (cl-some (lambda (property) (overlay-get overlay property)) strata-blame-aside-properties)
            (push overlay aside)
          (unless (string-empty-p (string-trim (overlay-get overlay 'after-string))) (setq others t)))))
    (unless others
      (dolist (overlay aside)
        (push (cons overlay (overlay-get overlay 'after-string)) strata-blame--aside)
        (overlay-put overlay 'after-string nil))
      t)))

(defun strata-blame--now ()
  "Say who wrote the cursor's line."
  (let ((window (selected-window)))
    (when (and (eq (current-buffer) (window-buffer window)) (not (minibufferp)) (not (bound-and-true-p strata-blame-all-mode))
               (not (run-hook-with-args-until-success 'strata-blame-inhibit-functions)))
      (when-let* ((entries (while-no-input (let ((inhibit-modification-hooks t)) (strata-blame--line)))) ((consp entries)))
        (strata-blame-hide)
        (if (invisible-p (pos-eol))
            ;; A folded heading: behind it there is no place for words.
            (progn (setq strata-blame--said (cons (pos-bol) (strata-blame--text entries (- (frame-width) 2))))
                   (add-hook 'eldoc-documentation-functions #'strata-blame--eldoc -90 t)
                   (when (bound-and-true-p eldoc-mode) (eldoc-print-current-symbol-info)))
          (when (strata-blame--room-p (pos-eol))
            (setq strata-blame--shown (strata-blame--put entries nil window)
                  strata-blame--state (list (current-buffer) (pos-bol) (buffer-chars-modified-tick) window))))))))

(defun strata-blame--safely-now ()
  "Do `strata-blame--now'; an error turns nothing off and is noted."
  (condition-case err (strata-blame--now)
    (error (strata--failed 'blame err))))

(defun strata-blame--moved ()
  "Take the words away once the cursor leaves the line, or one types in it."
  (when (and strata-blame--state
             (not (and (equal strata-blame--state (list (current-buffer) (pos-bol) (buffer-chars-modified-tick) (selected-window)))
                       (not (run-hook-with-args-until-success 'strata-blame-inhibit-functions)))))
    (strata-blame-hide)))

(defconst strata-blame--story-name "*strata story*")
(defvar strata-blame--soon nil "Non-nil while the words are about to be shown anew.")

(defun strata-blame--changed ()
  "Something more is known: show the words anew, and the card."
  (unless strata-blame--soon
    (setq strata-blame--soon
          (run-with-timer
           0.03 nil
           (lambda ()
             (setq strata-blame--soon nil)
             (with-current-buffer (window-buffer (selected-window))
               (when (and strata-blame-mode (current-idle-time)) (strata-blame--safely-now))
               (when (bound-and-true-p strata-blame-all-mode) (strata-blame--draw)))
             (when strata-blame--card (strata-blame--card-draw))
             (when-let* ((story (get-buffer strata-blame--story-name)))
               (with-current-buffer story (strata-blame--card-draw))))))))

(defun strata-blame--tick ()
  "Keep the times and the line of the cursor right while nothing is typed."
  (when-let* ((idle (current-idle-time)) ((> (float-time idle) 5)))
    (with-current-buffer (window-buffer (selected-window)) (strata-blame--safely-now))))

;;;###autoload
(define-minor-mode strata-blame-mode
  "Say at the end of the cursor's line who wrote it, when and why."
  :global t :group 'strata-blame
  (dolist (timer (list strata-blame--idle strata-blame--clock)) (when timer (cancel-timer timer)))
  (setq strata-blame--idle nil strata-blame--clock nil)
  (strata-blame-hide)
  (if strata-blame-mode
      (progn (add-hook 'post-command-hook #'strata-blame--moved)
             (setq strata-blame--idle (run-with-idle-timer strata-blame-delay t #'strata-blame--safely-now)
                   strata-blame--clock (run-with-timer 20 20 #'strata-blame--tick)))
    (remove-hook 'post-command-hook #'strata-blame--moved)))

;;;; Beside every line

(defvar-local strata-blame--all nil "The overlays beside the lines.")
(defvar-local strata-blame--all-timer nil "The timer that will draw them anew.")

(defun strata-blame--draw ()
  "Say beside each line in this buffer's window who wrote it."
  (when-let* ((window (get-buffer-window)) (from (window-start window)) (to (window-end window t)))
    (mapc #'delete-overlay strata-blame--all)
    (setq strata-blame--all nil)
    (condition-case err
        (let ((strata-blame--cursor (point)))
          (save-excursion
            (when (strata-blame--git-p) (strata-blame--git (line-number-at-pos from) (line-number-at-pos to)))
            (goto-char from)
            (forward-line 0)
            (let (above)
              (while (and (< (point) to) (not (eobp)))
		(unless (invisible-p (point))
                  (let* ((entries (strata-blame--line t)) (entry (car entries))
			 (key (and entry (list (or (plist-get entry :commit) (plist-get (plist-get entry :turn) :key))
                                               (and (not (plist-get entry :commit)) (truncate (plist-get entry :time) 300))))))
                    (when entry
                      (when-let* ((overlay (strata-blame--put entries (equal key above) window)))
			(push overlay strata-blame--all)))
                    (setq above key)))
		(forward-line 1)))))
      (error (strata--failed 'blame-all err)))))

(defun strata-blame--draw-soon (&rest _)
  "Draw the words beside the lines once it is quiet."
  (when (bound-and-true-p strata-blame-all-mode)
    (when strata-blame--all-timer (cancel-timer strata-blame--all-timer))
    (setq strata-blame--all-timer
          (run-with-idle-timer 0.15 nil (lambda (buffer)
                                          (when (buffer-live-p buffer) (with-current-buffer buffer (strata-blame--draw))))
                               (current-buffer)))))

;;;###autoload
(define-minor-mode strata-blame-all-mode
  "Say beside every line of this buffer who wrote it, when and why."
  :lighter " Who" :group 'strata-blame
  (mapc #'delete-overlay strata-blame--all)
  (setq strata-blame--all nil)
  (strata-blame-hide)
  (if strata-blame-all-mode
      (progn (add-hook 'window-scroll-functions #'strata-blame--draw-soon nil t)
             (add-hook 'after-change-functions #'strata-blame--draw-soon nil t)
             (strata-blame--draw))
    (remove-hook 'window-scroll-functions #'strata-blame--draw-soon t)
    (remove-hook 'after-change-functions #'strata-blame--draw-soon t)))

;;;; The card

(defvar strata-blame--card nil
  "What the card shows: a plist :buffer :marker :entries :at :focus.
In the window with the whole story this is the buffer's own.")
(defvar strata-blame--leave nil "The function that takes the card's keys away.")
(defconst strata-blame--card-name " *strata line*")

(defvar-keymap strata-blame-card-map
  :doc "Keys while the card is shown.  Any other key closes it and does what it does."
  "j" #'strata-blame-older "k" #'strata-blame-newer
  "<down>" #'strata-blame-older "<up>" #'strata-blame-newer
  "TAB" #'strata-blame-next-button "<tab>" #'strata-blame-next-button
  "<backtab>" #'strata-blame-previous-button "S-<tab>" #'strata-blame-previous-button
  "S-<iso-lefttab>" #'strata-blame-previous-button
  "l" #'strata-blame-next-button "h" #'strata-blame-previous-button
  "<right>" #'strata-blame-next-button "<left>" #'strata-blame-previous-button
  "RET" #'strata-blame-press "<return>" #'strata-blame-press "SPC" #'strata-blame-press
  "t" #'strata-blame-timeline
  "w" #'strata-blame-open
  "r" #'strata-blame-restore
  "c" #'strata-blame-conversation
  "g" #'strata-blame-show-commit
  "y" #'strata-blame-copy
  "a" #'strata-blame-every-line
  "q" #'strata-blame-close "<escape>" #'strata-blame-close "C-g" #'strata-blame-close)

;; Whatever can be pressed carries `strata-blame-item': a command, or the
;; number of a step.  The mouse, the focus and the menu all go by that.

(defconst strata-blame--buttons
  '((strata-blame-turn "RET" "whole turn" "Show all this author did in one go; there it can be taken back")
    (strata-blame-restore "r" "as before" "Make the line what it was before this step; undo brings it back")
    (strata-blame-conversation "c" "conversation" "Go to the conversation in which the agent was asked for this")
    (strata-blame-show-commit "g" "commit" "Show the commit with all it changed")
    (strata-blame-timeline "t" "timeline" "Show this step among all others, along the time")
    (strata-blame-copy "y" "copy" "Copy who, when and why")
    (strata-blame-every-line "a" "all lines" "Say beside every line who wrote it, or no more")
    (strata-blame-open "w" "window" "Open the whole story in a window, uncut, to read, search and copy")
    (strata-blame-close "q" "close" "Close this")
    (strata-blame-newer "k" "later" "Choose the step after this one")
    (strata-blame-older "j" "earlier" "Choose the step before this one"))
  "What can be done in the card: (COMMAND KEY LABEL HELP).")

(defvar-keymap strata-blame-item-map
  :doc "The mouse on what can be pressed."
  "<mouse-1>" #'strata-blame-press-at
  "<down-mouse-3>" #'strata-blame-card-menu
  "<mouse-3>" #'ignore)

(defvar-keymap strata-blame-area-map
  :doc "The mouse anywhere on the card: a click beside the buttons does nothing."
  :parent strata-blame-item-map
  "<down-mouse-1>" #'strata-blame-hold "<drag-mouse-1>" #'strata-blame-press-at
  "<down-mouse-2>" #'strata-blame-hold "<mouse-2>" #'strata-blame-hold
  "<wheel-up>" #'strata-blame-hold "<wheel-down>" #'strata-blame-hold
  "<wheel-left>" #'strata-blame-hold "<wheel-right>" #'strata-blame-hold)

(defvar strata-blame--full nil "Non-nil while the text for the window is made: nothing is cut.")

(defun strata-blame--item (text item help)
  "TEXT, which does ITEM when it is pressed; HELP says what that is."
  (propertize text 'strata-blame-item item 'mouse-face 'strata-blame-button-on 'pointer 'hand
              'keymap strata-blame-item-map 'help-echo help))

(defun strata-blame--button (command)
  "The button for COMMAND."
  (pcase-let ((`(,_ ,key ,label ,help) (assq command strata-blame--buttons)))
    ;; In the window g begins other keys, and j and k move the cursor.
    (when (and strata-blame--full (member key '("j" "k"))) (setq key (upcase key)))
    (let ((text (concat (if (and strata-blame--full (equal key "g")) " "
                          (concat " " (propertize key 'face 'strata-blame-key) " "))
                        label " ")))
      (add-face-text-property 0 (length text) 'strata-blame-button t text)
      (strata-blame--item text command help))))

(defun strata-blame--row (commands width)
  "The buttons for COMMANDS, in as many lines as WIDTH asks for."
  (let ((used 0) (text ""))
    (dolist (button (mapcar #'strata-blame--button (delq nil commands)) text)
      (let ((long (string-width button)))
        (cond ((zerop used) (setq text (concat text " " button) used (1+ long)))
              ((> (+ used 1 long) width) (setq text (concat text "\n " button) used (1+ long)))
              (t (setq text (concat text " " button) used (+ used 1 long))))))))

(defun strata-blame--chosen ()
  "The entry chosen in the card."
  (or (nth (or (plist-get strata-blame--card :at) 0) (plist-get strata-blame--card :entries))
      (user-error "No card is shown")))

(defun strata-blame--when (time)
  "TIME with its day, and how long ago it was."
  (let* ((system-time-locale "C") (ago (strata-blame--ago time))
         (clock (format-time-string (if (equal (format-time-string "%F" time) (format-time-string "%F")) "today %H:%M" "%a %-d %b %Y, %H:%M") time)))
    (if (string-match-p "ago\\|now" ago) (concat clock ", " ago) clock)))

(defun strata-blame--fill (text width lines)
  "TEXT filled to WIDTH, at most LINES of it."
  (with-temp-buffer
    (insert (strata-blame--one-line text))
    (let ((fill-column width)) (fill-region (point-min) (point-max)))
    (goto-char (point-min))
    (when (zerop (forward-line lines))
      (unless (eobp) (delete-region (1- (point)) (point-max)) (insert " …")))
    (string-trim (buffer-string))))

(defun strata-blame--refined (before after)
  "BEFORE and AFTER as two lines, the words that differ marked: (OLD . NEW)."
  (pcase-let* ((`(,old . ,new) (strata-blame--words before after)))
    (cl-flet ((mark (line word face refine)
                (let ((line (propertize line 'face face)))
                  (when-let* (((not (string-empty-p word))) (at (string-search word line)))
                    (add-face-text-property at (+ at (length word)) refine nil line))
                  line)))
      (cons (mark before old 'diff-removed 'diff-refine-removed) (mark after new 'diff-added 'diff-refine-added)))))

(defun strata-blame--card-text (width)
  "The card's text, WIDTH columns wide."
  (let* ((entries (plist-get strata-blame--card :entries)) (at (plist-get strata-blame--card :at))
         (entry (nth at entries)) (who (plist-get entry :who)) (turn (plist-get entry :turn))
         (colour (strata-blame--colour entry)) (reason (strata-blame--reason entry))
         (indent "   ") (inner (- width 5)) (steps (if strata-blame--full (length entries) 7)))
    (cl-labels ((line (&rest parts) (concat " " (string-join (delq nil parts)) "\n"))
                (shadow (text) (propertize text 'face 'shadow))
                (quoted (text) (replace-regexp-in-string "^" indent text)))
      (concat
       (line (strata-blame--icon entry) " "
             (propertize (if (plist-get entry :commit) (strata-blame--name-of entry)
                           (truncate-string-to-width (if who (strata--name who) (plist-get entry :name)) inner nil nil "…"))
                         'face (if colour (list :foreground colour :weight 'bold) 'bold))
             (and (plist-get entry :moved) (shadow (if (integerp (plist-get entry :moved)) "  moved it here from elsewhere" "  moved it"))))
       (line "  " (strata-blame--when (plist-get entry :time))
             (when-let* ((model (plist-get who :model)))
               (require 'strata-timeline)
               (shadow (concat "  ·  " (strata-timeline-model model)))))
       (when turn
         (let ((count (plist-get turn :count)) (with (or (plist-get who :command) (plist-get who :from))))
           (line "  " (shadow (concat (if (= 1 count) "one edit" (format "%d edits" count))
                                      (if with (concat ", " (truncate-string-to-width with (- inner 14) nil nil "…")) ""))))))
       (when (plist-get entry :commit)
         (concat (line "  " (shadow (concat "commit " (substring (plist-get entry :commit) 0 9))))
                 "\n" (quoted (strata-blame--fill (plist-get entry :summary) inner 3)) "\n"))
       (when reason
         (concat "\n" (line "  " (shadow "asked"))
                 (let ((text (quoted (propertize (strata-blame--fill reason inner (if strata-blame--full 1000 4)) 'face 'italic))))
                   (if (plist-get who :session)
                       (strata-blame--item text 'strata-blame-conversation (nth 3 (assq 'strata-blame-conversation strata-blame--buttons)))
                     text))
                 "\n"))
       (when (and turn (not (plist-get entry :moved)))
         (cl-flet ((cut (text) (if strata-blame--full (string-trim text)
                                 (truncate-string-to-width (string-trim text) inner nil nil "…"))))
           (concat "\n"
                   (if-let* ((before (plist-get turn :before)))
                       (pcase-let ((`(,old . ,new) (strata-blame--refined (cut before) (cut (plist-get turn :after)))))
                         (concat (line " − " old) (line " + " new)))
                     (line " + " (propertize (cut (plist-get turn :after)) 'face 'diff-added))))))
       (when (cdr entries)
         (concat "\n" (line (shadow (format "The line's story, step %d of %d  " (1+ at) (length entries)))
                            (and (> at 0) (strata-blame--button 'strata-blame-newer)) " "
                            (and (< at (1- (length entries))) (strata-blame--button 'strata-blame-older)))
                 (let ((from (max 0 (min (- at 3) (- (length entries) steps)))))
                   (cl-loop for other in (seq-take (nthcdr from entries) steps) for n from from
                            for text = (concat (if (= n at) " ▸ " "   ") (strata-blame--icon other) " "
                                               (truncate-string-to-width (strata-blame--name-of other) 22 nil ?\s "…") " "
                                               (shadow (truncate-string-to-width (strata-blame--ago (plist-get other :time)) 15 nil ?\s)) " "
                                               (cond ((plist-get other :moved) (shadow "moved it"))
                                                     ((plist-get other :summary) (truncate-string-to-width (plist-get other :summary) (- width 46) nil nil "…"))
                                                     ((plist-get other :turn) (or (strata-blame--change (plist-get other :turn) (- width 46)) (shadow "wrote it")))
                                                     (t "")))
                            do (when (= n at) (add-face-text-property 0 (length text) 'strata-blame-chosen t text))
                            concat (concat (strata-blame--item text n "Choose this step")
                                           (if (= n at) (propertize "\n" 'face 'strata-blame-chosen) "\n"))))))
       "\n"
       (strata-blame--row
        (list (and turn 'strata-blame-turn)
              (and turn (plist-get turn :before) (not (plist-get turn :moved)) 'strata-blame-restore)
              (and (plist-get who :session) 'strata-blame-conversation)
              (and (plist-get entry :commit) 'strata-blame-show-commit)
              (and turn 'strata-blame-timeline)
              'strata-blame-copy 'strata-blame-every-line (and (not strata-blame--full) 'strata-blame-open) 'strata-blame-close)
        width)
       "\n"
       ;; Here and not in the echo area only: others write there too.
       (unless strata-blame--full
         (line (shadow (or (nth 3 (assq (plist-get strata-blame--card :focus) strata-blame--buttons))
                           "TAB: through the buttons   right click: a menu"))))))))

(defun strata-blame--items ()
  "The buttons in this buffer: a list of (COMMAND FROM . TO)."
  (let ((at (point-min)) items)
    (while (< at (point-max))
      (let ((item (get-text-property at 'strata-blame-item)) (end (next-single-char-property-change at 'strata-blame-item)))
        (when (and item (symbolp item)) (push (cons item (cons at end)) items))
        (setq at end)))
    (nreverse items)))

(defun strata-blame--card-draw ()
  "Show the card as it is now, or the window with the story."
  (if (derived-mode-p 'strata-blame-story-mode) (strata-blame--story-draw)
    (strata-blame--card-draw-frame)))

(defun strata-blame--card-draw-frame ()
  "Show the card as it is now."
  (when-let* ((marker (plist-get strata-blame--card :marker)) (buffer (marker-buffer marker))
              (window (get-buffer-window buffer)))
    (let* ((width (max 40 (min 88 (- (window-max-chars-per-line window) 6)))) (text (strata-blame--card-text width))
           (frames (and (require 'posframe nil t) (posframe-workable-p))))
      (with-current-buffer (get-buffer-create strata-blame--card-name t)
        (let ((inhibit-read-only t)) (erase-buffer)
          (insert (propertize text 'keymap strata-blame-area-map))
          (when-let* ((place (alist-get (plist-get strata-blame--card :focus) (strata-blame--items))))
            (add-face-text-property (car place) (cdr place) 'strata-blame-button-on))
          (goto-char (point-min)))
        (setq-local cursor-type nil mode-line-format nil truncate-lines t))
      (if frames
          (with-selected-window window
            (posframe-show strata-blame--card-name :position (marker-position marker)
                           ;; The card has the window's size of letters, the frame counts in its own.
                           :width (ceiling (* width (default-font-width)) (frame-char-width))
                           :border-width 1 :border-color (face-foreground 'shadow nil t)
                           :background-color (face-background 'strata-blame-card nil t)
                           :foreground-color (face-foreground 'default nil t)
                           :accept-focus nil)
            ;; A new frame stays empty until something else is drawn.
            (redisplay t))
        (display-buffer strata-blame--card-name
                        '((display-buffer-in-side-window) (side . bottom) (window-height . fit-window-to-buffer)))))))

(defun strata-blame-close ()
  "Close the card, or the window with the story."
  (interactive)
  (if (derived-mode-p 'strata-blame-story-mode) (quit-window t)
    (setq strata-blame--card nil)
    (when-let* ((leave strata-blame--leave)) (setq strata-blame--leave nil) (funcall leave))
    (when-let* ((buffer (get-buffer strata-blame--card-name)))
      (if (and (featurep 'posframe) (posframe-workable-p)) (posframe-hide strata-blame--card-name)
        (when-let* ((window (get-buffer-window buffer))) (delete-window window))))))

(defun strata-blame--on-card-p (event)
  "Non-nil if EVENT is one of the mouse on the card."
  (when-let* (((mouse-event-p event)) (window (posn-window (event-start event))) ((windowp window)))
    (equal strata-blame--card-name (buffer-name (window-buffer window)))))

(defun strata-blame--back ()
  "Select the window the card belongs to: a click on the card selects its frame."
  (when-let* ((window (plist-get strata-blame--card :window)) ((window-live-p window))
              ((equal strata-blame--card-name (buffer-name (window-buffer (selected-window))))))
    (select-window window)))

(defun strata-blame-hold ()
  "Do nothing, and leave the card as it is."
  (interactive)
  (strata-blame--back))

(defun strata-blame--item-at (event)
  "What the place of the mouse EVENT does when pressed, or nil.
Of a click with the hand not still: if it began and ended on the same."
  (let ((item (strata-blame--item-under (event-start event))))
    (and (equal item (strata-blame--item-under (event-end event))) item)))

(defun strata-blame--item-under (start)
  "What the place START, of a mouse event, does when pressed, or nil."
  (let* ((at (posn-point start)) (window (posn-window start)))
    (and (integerp at) (windowp window)
         (with-current-buffer (window-buffer window)
           (and (<= (point-min) at) (< at (point-max)) (get-text-property at 'strata-blame-item))))))

(defun strata-blame--stay-p ()
  "Non-nil while the card's keys stay: only its own commands keep it open."
  (let ((does (pcase this-command
                ('strata-blame-press (or (plist-get strata-blame--card :focus) 'strata-blame-turn))
                ('strata-blame-press-at (or (strata-blame--item-at last-command-event) 'strata-blame-hold))
                (_ this-command))))
    (or (integerp does)
        (memq does '(strata-blame-older strata-blame-newer strata-blame-copy strata-blame-card-menu
                                        strata-blame-next-button strata-blame-previous-button
                                        ;; A click on the card selects its frame first.
                                        strata-blame-hold handle-switch-frame))
        (and (eq does 'ignore) (strata-blame--on-card-p last-command-event)))))

(defun strata-blame--by-time (entries)
  "ENTRIES with the newest first; the one that counts most is at the front of them."
  (sort (copy-sequence entries)
        (lambda (a b)
          (let ((seq-a (car (last (plist-get (plist-get a :turn) :seqs)))) (seq-b (car (last (plist-get (plist-get b :turn) :seqs)))))
            ;; Within one moment, and in one document, the later step.
            (if (and seq-a seq-b (eql (plist-get (plist-get a :turn) :doc) (plist-get (plist-get b :turn) :doc)))
                (> seq-a seq-b)
              (> (plist-get a :time) (plist-get b :time)))))))

;;;###autoload
(defun strata-blame ()
  "Show the story of the line at point in a card."
  (interactive)
  (let* ((entries (strata-blame--line))
         (entries (strata-blame--by-time entries)))
    (unless entries
      (user-error (if (save-excursion (goto-char (pos-bol)) (looking-at-p "[ \t]*$")) "An empty line has no author"
                    "Nobody is known for this line: it is older than the record")))
    (when strata-blame--card (strata-blame-close))
    (strata-blame-hide)
    (setq strata-blame--card (list :buffer (current-buffer) :window (selected-window) :marker (copy-marker (point))
                                   :tick (buffer-chars-modified-tick) :entries entries :at 0 :focus nil))
    (strata-blame--card-draw)
    (setq strata-blame--leave (set-transient-map strata-blame-card-map #'strata-blame--stay-p #'strata-blame--left))))

(defun strata-blame--left ()
  "The card's keys are gone: close it, if its own command has not."
  (setq strata-blame--leave nil)
  ;; A command of the card still needs what it shows; it closes it itself.
  (unless (and (symbolp this-command) (get this-command 'strata-blame-card)) (strata-blame-close)))

(defun strata-blame-older ()
  "Choose the step before."
  (interactive)
  (plist-put strata-blame--card :at (min (1- (length (plist-get strata-blame--card :entries))) (1+ (plist-get strata-blame--card :at))))
  (strata-blame--card-draw))

(defun strata-blame-newer ()
  "Choose the step after."
  (interactive)
  (plist-put strata-blame--card :at (max 0 (1- (plist-get strata-blame--card :at))))
  (strata-blame--card-draw))

(defun strata-blame--do (item)
  "Do ITEM: a command, a function, or the number of the step to choose."
  (strata-blame--back)
  (cond ((null item) nil)
        ((integerp item) (plist-put strata-blame--card :at item) (strata-blame--card-draw))
        ((commandp item) (call-interactively item))
        (t (funcall item))))

(defun strata-blame-press ()
  "Do what the button in focus does; without one, show the whole turn.
In the window: what is at the cursor."
  (interactive)
  (strata-blame--do (or (if (derived-mode-p 'strata-blame-story-mode) (get-text-property (point) 'strata-blame-item)
                          (plist-get strata-blame--card :focus))
                        'strata-blame-turn)))
(put 'strata-blame-press 'strata-blame-card t)

(defun strata-blame-press-at (event)
  "Do what the button does that EVENT, a click, is on."
  (interactive "e")
  (let ((item (strata-blame--item-at event)))
    (unless (strata-blame--on-card-p event) (select-window (posn-window (event-start event))))
    (strata-blame--do item)))
(put 'strata-blame-press-at 'strata-blame-card t)

(defun strata-blame-next-button (&optional n)
  "Put the focus on the next button of the card, or the Nth.  RET presses it."
  (interactive "p")
  (let* ((n (or n 1)) (story (derived-mode-p 'strata-blame-story-mode))
         (items (with-current-buffer (if story (current-buffer) strata-blame--card-name) (strata-blame--items)))
         (now (if story (cl-position-if (lambda (item) (and (<= (cadr item) (point)) (< (point) (cddr item)))) items)
                (cl-position (plist-get strata-blame--card :focus) items :key #'car)))
         ;; From between two in the window: the one after, or before.
         (now (or now (and story (let ((after (or (cl-position-if (lambda (item) (> (cadr item) (point))) items) 0)))
                                   (if (> n 0) (1- after) after)))
                  (if (> n 0) -1 0)))
         (item (nth (mod (+ now n) (length items)) items)) (message-log-max nil))
    (if story
        (progn (goto-char (cadr item)) (message "%s" (nth 3 (assq (car item) strata-blame--buttons))))
      (plist-put strata-blame--card :focus (car item))
      (strata-blame--card-draw))))

(defun strata-blame-previous-button (&optional n)
  "Put the focus on the button before, or the Nth before."
  (interactive "p")
  (strata-blame-next-button (- (or n 1))))

(defmacro strata-blame--act (name doc &rest body)
  "Define the command NAME, documented by DOC: close the card and do BODY.
There `entry' is what was chosen."
  (declare (indent 1) (doc-string 2) (debug t))
  `(progn (defun ,name ()
            ,doc
            (interactive)
            (let ((entry (strata-blame--chosen)) (card strata-blame--card))
              (strata-blame-close)
              (with-current-buffer (plist-get card :buffer) ,@body)))
          (put ',name 'strata-blame-card t)))

(strata-blame--act strata-blame-turn
  "Show the whole turn the chosen step was a part of, in the list of turns.
There it can be taken back."
  (let ((seq (car (last (plist-get (plist-get entry :turn) :seqs)))) (doc (plist-get (plist-get entry :turn) :doc)))
    (unless seq (user-error "This is a commit; g shows it"))
    (unless (eql doc (car (strata-line-place))) (user-error "That was in another document"))
    (strata)
    (goto-char (point-min))
    (while (and (not (eobp))
                (not (when-let* ((turn (get-text-property (point) 'strata-turn)))
                       (memql seq (alist-get doc (strata-turn-parts turn))))))
      (forward-line 1))
    (when (eobp) (goto-char (point-min)))
    (strata--moved)))

(strata-blame--act strata-blame-timeline
  "Show the chosen step in the timeline, among all others."
  (let ((seq (car (last (plist-get (plist-get entry :turn) :seqs)))) (doc (plist-get (plist-get entry :turn) :doc)))
    (unless seq (user-error "This is a commit; g shows it"))
    (unless (eql doc (car (strata-line-place))) (user-error "That was in another document"))
    (strata-timeline)
    (if-let* ((turn (cl-find-if (lambda (turn) (memql seq (alist-get doc (strata-turn-parts turn)))) strata--turns)))
        (progn (strata-timeline--to-turn turn) (strata--moved))
      (message "This step is older than what is shown; + looks further back"))))

(strata-blame--act strata-blame-restore
  "Make the line what it was before the chosen step."
  (let ((turn (plist-get entry :turn)))
    (unless (eql (plist-get card :tick) (buffer-chars-modified-tick)) (user-error "The text has changed meanwhile"))
    (when (plist-get turn :moved) (user-error "This step only moved the line"))
    (unless (plist-get turn :before) (user-error "This step made the line; RET shows the turn, u there takes it back"))
    (barf-if-buffer-read-only)
    (save-excursion
      (goto-char (plist-get card :marker))
      (undo-boundary)
      ;; Only what differs, so the rest stays whose it is and the cursor where it is.
      (let* ((from (pos-bol)) (to (pos-eol)) (now (buffer-substring-no-properties from to)) (before (plist-get turn :before))
             (same (compare-strings now nil nil before nil nil)))
        (unless (eq same t)
          (let* ((start (1- (abs same))) (end 0) (most (- (min (length now) (length before)) start)))
            (while (and (< end most) (eq (aref now (- (length now) end 1)) (aref before (- (length before) end 1)))) (cl-incf end))
            (goto-char (- to end))
            (insert (substring before start (- (length before) end)))
            (delete-region (+ from start) (- to end)))))
      (undo-boundary))
    (message "The line is as it was before %s; undo brings the other back" (strata-blame--when (plist-get entry :time)))))

(strata-blame--act strata-blame-conversation
  "Go to the conversation in which the agent did the chosen step."
  (require 'strata-timeline)
  (unless (and strata-timeline-session-function (plist-get entry :who)) (user-error "No conversation is known for this step"))
  (funcall strata-timeline-session-function (plist-get entry :who) (plist-get entry :time)))

(strata-blame--act strata-blame-show-commit
  "Show the commit the line is from."
  (let ((commit (or (plist-get entry :commit)
                    (cl-some (lambda (other) (plist-get other :commit)) (plist-get card :entries))
                    (user-error "This line is in no commit yet"))))
    (if (require 'magit nil t) (magit-show-commit commit)
      (require 'vc)
      (vc-print-log-internal 'Git (list buffer-file-name) commit t))))

(strata-blame--act strata-blame-every-line
  "Say beside every line who wrote it, or no more."
  (ignore entry)
  (strata-blame-all-mode 'toggle))

(defun strata-blame-copy ()
  "Copy who, when and why of the chosen step."
  (interactive)
  (let ((entry (strata-blame--chosen)))
    (kill-new (string-join (delq nil (list (strata-blame--name-of entry)
                                           (format-time-string "%F %H:%M" (plist-get entry :time))
                                           (and (plist-get entry :commit) (substring (plist-get entry :commit) 0 9))
                                           (or (plist-get entry :summary) (strata-blame--reason entry))))
                           " · "))
    (message "Copied")))

;;;; The whole story in a window

(defvar-keymap strata-blame-story-mode-map
  :doc "Keys in the window with a line's story.  The cursor moves as anywhere."
  :parent special-mode-map
  "TAB" #'strata-blame-next-button "<tab>" #'strata-blame-next-button
  "<backtab>" #'strata-blame-previous-button "S-<tab>" #'strata-blame-previous-button
  "S-<iso-lefttab>" #'strata-blame-previous-button
  "RET" #'strata-blame-press "<return>" #'strata-blame-press
  "J" #'strata-blame-older "K" #'strata-blame-newer
  "r" #'strata-blame-restore "c" #'strata-blame-conversation "t" #'strata-blame-timeline
  "y" #'strata-blame-copy "a" #'strata-blame-every-line "q" #'strata-blame-close)

(define-derived-mode strata-blame-story-mode special-mode "Story"
  "The whole story of a line, uncut.

\\{strata-blame-story-mode-map}"
  (setq-local truncate-lines nil word-wrap t))

(defun strata-blame--story-draw ()
  "Write the story in this buffer anew; the cursor stays on what it was on."
  (let* ((inhibit-read-only t) (strata-blame--full t) (line (line-number-at-pos)) (item (get-text-property (point) 'strata-blame-item))
         (window (get-buffer-window)))
    (erase-buffer)
    (insert (strata-blame--card-text (max 40 (min 100 (- (if window (window-body-width window) 80) 2)))))
    (goto-char (point-min))
    (if-let* (((symbolp item)) (place (alist-get item (strata-blame--items)))) (goto-char (car place))
      (forward-line (1- line)))))

(strata-blame--act strata-blame-open
  "Open the whole story of the line in a window, to read, search and copy in."
  (ignore entry)
  (let ((buffer (get-buffer-create strata-blame--story-name)))
    (pop-to-buffer buffer '((display-buffer-in-side-window) (side . bottom) (window-height . 0.4)))
    (strata-blame-story-mode)
    (setq-local strata-blame--card (plist-put (copy-sequence card) :focus nil))
    (strata-blame--story-draw)
    (goto-char (point-min))
    (fit-window-to-buffer nil (/ (frame-height) 2) 8)))

;;;; The mouse

(defun strata-blame--take (text)
  "Copy TEXT."
  (kill-new text)
  (message "Copied: %s" (truncate-string-to-width (strata-blame--one-line text) 60 nil nil "…")))

(defun strata-blame--menu-items (entry entries card)
  "The menu for ENTRY, one of ENTRIES of a line.
CARD non-nil: it is asked for in the card, not on the words beside a line."
  (let* ((turn (plist-get entry :turn)) (who (plist-get entry :who)) (before (plist-get turn :before)) (after (plist-get turn :after))
         (commit (or (plist-get entry :commit) (cl-some (lambda (other) (plist-get other :commit)) entries)))
         (reason (strata-blame--reason entry)))
    (append
     (unless card '(("The line's story" . strata-blame)))
     (when turn '(("The whole turn, to take it back" . strata-blame-turn) ("In the timeline" . strata-blame-timeline)))
     (when (and before (not (plist-get turn :moved))) '(("Make the line what it was before" . strata-blame-restore)))
     (when (plist-get who :session) '(("Go to the conversation" . strata-blame-conversation)))
     (when commit '(("Show the commit" . strata-blame-show-commit)))
     '(("--"))
     (when (and card (cdr entries))
       (list (cons "Steps" (cl-loop for other in (seq-take entries 30) for n from 0
                                    collect (cons (format "%s, %s%s" (strata-blame--name-of other) (strata-blame--ago (plist-get other :time))
                                                          (if (eq other entry) "  (chosen)" ""))
                                                  n)))))
     (list (cons "Copy" (append '(("Who, when and why" . strata-blame-copy))
                                (when reason (list (cons "What was asked" (apply-partially #'strata-blame--take reason))))
                                (when before (list (cons "The line before" (apply-partially #'strata-blame--take before))))
                                (when after (list (cons "The line after" (apply-partially #'strata-blame--take after))))
                                (when commit (list (cons "The commit's number" (apply-partially #'strata-blame--take commit)))))))
     '(("--") ("The whole story in a window" . strata-blame-open) ("Beside every line, on/off" . strata-blame-every-line)
       ("Manual" . strata-info))
     (if card '(("Close" . strata-blame-close)) '(("Turn this off" . strata-blame-mode))))))

(defun strata-blame-card-menu (event)
  "A menu for the step the card shows, or the one EVENT is on."
  (interactive "e")
  (require 'strata-mouse)
  (let ((item (strata-blame--item-at event)))
    (unless (strata-blame--on-card-p event) (select-window (posn-window (event-start event))))
    (when (integerp item) (strata-blame--do item))
    (let ((entry (strata-blame--chosen)))
      (strata-blame--do (strata-mouse--popup event (strata-blame--name-of entry)
                                             (strata-blame--menu-items entry (plist-get strata-blame--card :entries) t))))))

(defun strata-blame--at-mouse (event)
  "Put the cursor on the line whose words EVENT is on."
  (let ((start (event-start event)))
    (select-window (posn-window start))
    (when-let* ((at (posn-point start)))
      (unless (<= (pos-bol) at (pos-eol)) (goto-char at)))))

(defun strata-blame-click (event)
  "Show the story of the line whose words EVENT is on."
  (interactive "e")
  (strata-blame--at-mouse event)
  (strata-blame))

(defun strata-blame-menu (event)
  "A menu for the line whose words EVENT is on."
  (interactive "e")
  (strata-blame--at-mouse event)
  (require 'strata-mouse)
  (let* ((entries (strata-blame--line)) (entry (car entries)))
    (when-let* ((command (strata-mouse--popup event (strata-blame--name-of entry) (strata-blame--menu-items entry entries nil))))
      (if (memq command '(strata-blame strata-blame-mode strata-info)) (call-interactively command)
        (setq strata-blame--card (list :buffer (current-buffer) :marker (copy-marker (point)) :tick (buffer-chars-modified-tick)
                                       :entries entries :at 0))
        (unwind-protect (strata-blame--do command) (setq strata-blame--card nil))))))

(provide 'strata-blame)
;;; strata-blame.el ends here
