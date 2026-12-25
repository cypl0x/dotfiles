;;; lisp/+analytics-overview.el --- All analytics pages at a glance -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics page 0 (M-x +overview/analytics): what the other nine say,
;; in one buffer.
;;
;;   What stands out    what changed much against the days before, and what
;;                      should not wait (a plan about to run out, a freeze)
;;   At a glance        three figures of every page, with the change
;;   Day by day         one line per figure over the same days, so that they
;;                      can be read against each other; RET on a day tells
;;                      all of it
;;   Suggestions        those of all pages in one list, the most worth it
;;                      first, RET goes to the suggestion on its own page
;;
;; It opens at once with what was worked out last (kept in
;; `+overview-file') and works it out again in the background when that is
;; older than `+overview-fresh' seconds; each page appears as it is ready,
;; and says how old its figures are.  The work is done by the pages' own
;; functions, in two Emacsen of their own (+analytics-overview-data.el).
;; Only the figures about this Emacs are taken here.
;;
;; Figures without a past of their own (the vault's score, its degree of
;; being self-contained) are noted once a day in the same file.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

;; Known when this file is compiled too: the next form loads from there.
(eval-and-compile
  (defconst +overview--directory
    (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name buffer-file-name default-directory))
    "Where this file is."))

(require '+analytics-suggest (expand-file-name "+analytics-suggest" +overview--directory))

(defvar +analytics-pages)
(defvar +perf-analytics-dismissed-file)
(declare-function +analytics/go "+analytics" (id))
(declare-function +claude-md/analytics "+claude-md" (&optional choose file))
(declare-function +session/analytics "+session-analytics" (&optional file))
(declare-function +prose/analytics "+prose-analytics" (&optional scope))
(declare-function +perf-analytics-data "+perf-analytics" ())
(declare-function +perf-analytics-suggestions "+perf-analytics" (data))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))

(defvar +overview-file
  (expand-file-name "analytics-overview.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the figures worked out last and those noted by day are kept.")

(defvar +overview-dismissed-file
  (expand-file-name "analytics-overview-dismissed.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the ids of the suggestions dismissed on the overview are kept.")

(defvar +overview-fresh 600 "Figures older than so many seconds are worked out again when the page opens.")
(defvar +overview-days 7 "The figures are of so many days, beside as many before.")
(defvar +overview-suggestions-shown 12 "How many suggestions the page lists.")
(defvar +overview-suggestions-per-page 3 "How many of them may be of one page.")

(defvar +overview-work '((usage datapass vault prose familiar strata) (prompts session claude-md))
  "The pages each background Emacs works out, one Emacs a list.")

;;;; What is known

(defvar +overview--state nil
  "What `+overview-file' holds: a plist.
:records is an alist of page and record (see +analytics-overview-data.el),
:kept an alist of \"PAGE/ID\" and (LABEL UNIT (DAY . VALUE) …), oldest
first, :days what the records are of.")

(defun +overview--load ()
  "Read `+overview-file', once."
  (unless +overview--state
    (setq +overview--state
          (or (and (file-readable-p +overview-file)
                   (ignore-errors (with-temp-buffer (insert-file-contents +overview-file) (read (current-buffer)))))
              (list :records nil :kept nil :days +overview-days)))
    (setq +overview-days (or (plist-get +overview--state :days) +overview-days))))

(defun +overview--save ()
  "Write `+overview-file'."
  (let ((print-length nil) (print-level nil) (new (concat +overview-file ".new")))
    (make-directory (file-name-directory +overview-file) t)
    (with-file-modes #o600
      (with-temp-file new (prin1 +overview--state (current-buffer))))
    (rename-file new +overview-file t)))

(defun +overview--record (page)
  "The record of PAGE, or nil."
  (alist-get page (plist-get +overview--state :records)))

(defun +overview--put (record)
  "Take RECORD in: it replaces its page's, its :keep is noted for today.
When a page could not be worked out, its last figures stay, with the error."
  (let* ((page (plist-get record :page)) (records (plist-get +overview--state :records)) (kept (plist-get +overview--state :kept)))
    (if-let* ((err (plist-get record :error)) (old (alist-get page records)))
        (setf (alist-get page records) (plist-put (copy-sequence old) :error err))
      (setf (alist-get page records) record))
    (pcase-dolist (`(,id ,label ,unit ,value) (plist-get record :keep))
      (let* ((key (format "%s/%s" page id)) (day (format-time-string "%F"))
             (days (assoc-delete-all day (copy-sequence (cddr (alist-get key kept nil nil #'equal))))))
        (setf (alist-get key kept nil nil #'equal)
              (cons label (cons unit (last (append days (list (cons day value))) 400))))))
    (setq +overview--state (plist-put (plist-put +overview--state :records records) :kept kept))))

(defun +overview--kept (page id)
  "The noted days of the figure ID of PAGE: ((DAY . VALUE) …)."
  (cddr (alist-get (format "%s/%s" page id) (plist-get +overview--state :kept) nil nil #'equal)))

(defun +overview--before (page figure)
  "What FIGURE of PAGE was before: its own :before, or the value noted then."
  (or (plist-get figure :before)
      (let ((day (format-time-string "%F" (- (float-time) (* 86400.0 +overview-days)))))
        ;; The last one noted before the range began.
        (cdr (car (last (seq-filter (lambda (d) (not (string< day (car d))))
                                    (+overview--kept page (plist-get figure :id)))))))))

(defun +overview--perf-record ()
  "The record about this Emacs, taken here: only it knows."
  (unless (fboundp '+perf-analytics-data)
    (load (expand-file-name "+perf-analytics" +overview--directory) nil t))
  (let* ((data (+perf-analytics-data)) (days +overview-days) (memory (plist-get data :memory))
         (freezes (mapcar (lambda (f) (cons (float-time (car f)) (cadr f))) (plist-get data :freezes)))
         (from (- (float-time) (* 86400.0 days))) (before (- from (* 86400.0 days)))
         (now (seq-filter (lambda (f) (>= (car f) from)) freezes))
         (then (seq-filter (lambda (f) (and (< (car f) from) (>= (car f) before))) freezes))
         (rss (/ (or (alist-get 'rss (ignore-errors (process-attributes (emacs-pid)))) 0) 1048576.0))
         (gc (* 3600 (/ (plist-get data :gc-seconds) (max 1.0 (plist-get data :uptime)))))
         (rows nil))
    (ignore memory)
    (dolist (f freezes) (cl-incf (alist-get (format-time-string "%F" (car f)) rows 0 nil #'equal) (cdr f)))
    (list :page 'perf :time (float-time)
          :figures
          (list (list :id 'freezes :value (length now) :text (number-to-string (length now)) :label "freezes" :before (length then) :good 'down :floor 3)
                (list :id 'gc :value gc :text (format "%.0f s" gc) :label "of every hour in the GC" :good 'down :floor 10)
                (list :id 'memory :value rss :text (format "%.1f GB" rss) :label "of memory" :good 'down :floor 1))
          :rows (list (list 'freezes "frozen" "s" (sort rows (lambda (a b) (string< (car a) (car b))))))
          :keep (list (list 'gc "GC an hour" "s" gc) (list 'memory "Emacs's memory" "GB" rss))
          :alerts (when-let* ((late (seq-filter (lambda (f) (> (car f) (- (float-time) 86400))) freezes)))
                    (list (format "Emacs froze %d time%s in the last 24 hours, %d s in all" (length late) (if (cdr late) "s" "")
                                  (apply #'+ (mapcar #'cdr late)))))
          :suggestions (mapcar (lambda (s) (list :id (plist-get s :id) :impact (plist-get s :impact) :title (plist-get s :title) :why (plist-get s :why)))
                               (+perf-analytics-suggestions data))
          :dismissed +perf-analytics-dismissed-file)))

;;;; Working it out

(defvar +overview--processes nil "The Emacsen that work, (PROCESS . PAGES).")

(defconst +overview--settings
  '(user-emacs-directory doom-cache-dir doom-data-dir doom-user-dir org-directory org-roam-directory +org-graph-directory
    +prose-analytics-vault +usage-idle-gap strata-directory strata-turn-pauses familiar-ledger-file familiar-agent-limits-file familiar-budget
    familiar-request-via familiar-task-via familiar-task-tiers familiar-models)
  "The variables whose values the background Emacsen are given.")

(defun +overview--settings-form ()
  "The form that gives a background Emacs the settings of this one."
  `(progn
     (setq +overview-data-days ,+overview-days
           ,@(cl-loop for variable in +overview--settings
                      when (boundp variable) append (list variable (list 'quote (symbol-value variable)))))
     (setq load-path
           (append ',(delete-dups (delq nil (mapcar (lambda (library)
                                                      (when-let* ((file (locate-library library)))
                                                        (file-name-directory file)))
                                                    '("gptel" "transient" "compat" "cond-let" "llama"))))
                   load-path))))

(defun +overview--working-p (&optional page)
  "Whether a background Emacs is at work, on PAGE if given."
  (seq-some (lambda (p) (and (process-live-p (car p)) (or (null page) (memq page (cdr p))))) +overview--processes))

(defun +overview--filter (process output)
  "Take the records PROCESS prints, one a line, from OUTPUT."
  (let* ((text (concat (process-get process 'rest) output)) (lines (split-string text "\n")))
    (process-put process 'rest (car (last lines)))
    (dolist (line (butlast lines))
      (when-let* ((record (and (string-prefix-p "(:page " line) (ignore-errors (car (read-from-string line))))))
        (+overview--put record)
        (when-let* ((entry (assq process +overview--processes)))
          (setcdr entry (remq (plist-get record :page) (cdr entry))))
        (+overview--redraw)))))

(defun +overview--sentinel (process _event)
  "When PROCESS has ended: say what it left undone, save, draw."
  (unless (process-live-p process)
    (let ((left (cdr (assq process +overview--processes))) (log (process-get process 'log)))
      (setq +overview--processes (assq-delete-all process +overview--processes))
      ;; Stopped by us (another range): the next one says it all.
      (unless (process-get process 'stopped)
        (dolist (page left)
          (+overview--put (list :page page :time (float-time)
                                :error (or (and (buffer-live-p log)
                                                (car (last (split-string (with-current-buffer log (buffer-string)) "\n" t))))
                                           "it ended without a word"))))
        (setq +overview--state (plist-put +overview--state :days +overview-days))
        (unless (+overview--working-p) (+overview--save))
        (+overview--redraw))
      (when (buffer-live-p log) (kill-buffer log)))))

(defun +overview--stop ()
  "Stop the background Emacsen."
  (dolist (entry +overview--processes)
    (process-put (car entry) 'stopped t)
    (when (process-live-p (car entry)) (delete-process (car entry))))
  (setq +overview--processes nil))

(defun +overview--update ()
  "Work everything out again in the background."
  (+overview--stop)
  (+overview--put (+overview--perf-record))
  (let ((settings (let ((print-length nil) (print-level nil)) (prin1-to-string (+overview--settings-form))))
        ;; A directory that is there, whatever became of the buffer's.
        (default-directory (file-name-as-directory (expand-file-name "~"))))
    (dolist (pages +overview-work)
      (let* ((log (generate-new-buffer " *overview errors*" t))
             (process
              (make-process
               :name "analytics-overview" :noquery t :connection-type 'pipe :buffer nil :stderr log
               :command (append (and (executable-find "nice") '("nice" "-n" "5"))
                                (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                                      "-l" (expand-file-name "+analytics-overview-data.el" +overview--directory)
                                      "--eval" settings "-f" "+overview-data-batch")
                                (mapcar #'symbol-name pages))
               :filter #'+overview--filter :sentinel #'+overview--sentinel)))
        ;; The pipe of the errors is a process of its own, with a word at its end.
        (when-let* ((pipe (get-buffer-process log)))
          (set-process-query-on-exit-flag pipe nil)
          (set-process-sentinel pipe #'ignore))
        (process-put process 'log log)
        (push (cons process (copy-sequence pages)) +overview--processes)))))

;;;; What stands out

(defun +overview--change (page figure)
  "How FIGURE of PAGE changed: (TEXT FACE SIZE), or nil if that is not known.
SIZE is how much it stands out: 1 is worth a sentence."
  (when-let* ((before (+overview--before page figure)) (value (plist-get figure :value)) ((numberp value)))
    (let* ((points (plist-get figure :points)) (difference (- value before))
           (share (if (zerop before) nil (/ (* 100.0 difference) (abs before))))
           (small (< (abs difference) (or (plist-get figure :floor) (if points 1 0))))
           (good (plist-get figure :good))
           (text (cond ((or (zerop difference) small) "=")
                       (points (format "%+.0f pt" difference))
                       ((null share) "new")
                       ;; Five times as much is easier to grasp than +400 %.
                       ((> share 200) (format "×%.1f" (/ value (float before))))
                       (t (format "%+.0f %%" share)))))
      (list text
            (cond ((or (null good) (equal text "=")) 'shadow)
                  ((eq (> difference 0) (eq good 'up)) 'success)
                  (t 'warning))
            (cond (small 0) (points (/ (abs difference) 8.0)) ((null share) 1.0) (t (/ (abs share) 50.0)))))))

(defun +overview--name (page) "PAGE's name." (plist-get (alist-get page +analytics-pages) :name))

(defun +overview--notable ()
  "What stands out: a list of (PAGE FACE TEXT), the alerts first, six at most."
  (let (alerts changes)
    (pcase-dolist (`(,page . ,_) +analytics-pages)
      (when-let* ((record (+overview--record page)))
        (dolist (text (plist-get record :alerts)) (push (list page 'warning text) alerts))
        (dolist (figure (plist-get record :figures))
          (pcase (+overview--change page figure)
            (`(,text ,face ,size)
             (when (>= size 1)
               (push (list size page (if (eq face 'shadow) 'default face)
                           (format "%s: %s %s, %s the %d days before" (+overview--name page)
                                   (plist-get figure :text) (plist-get figure :label)
                                   (if (string-prefix-p "×" text) (concat text " what it was in") (concat text " against"))
                                   +overview-days))
                     changes)))))))
    ;; One change of a page, as hours and commands rise together; none where an
    ;; alert says it already.
    (seq-take (append (nreverse alerts)
                      (seq-uniq (seq-remove (lambda (change) (assq (car change) alerts))
                                            (mapcar #'cdr (sort changes (lambda (a b) (> (car a) (car b))))))
                                (lambda (a b) (eq (car a) (car b)))))
              6)))

;;;; The suggestions of all pages

(defun +overview--hidden (file)
  "The ids dismissed (or applied) on a page, from its FILE."
  (let ((data (and file (file-readable-p file)
                   (ignore-errors (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))))
    (if (keywordp (car-safe data)) (append (plist-get data :dismissed) (plist-get data :applied)) data)))

(defun +overview--suggestions ()
  "The suggestions of every page as one list, the most worth it first.
Without those dismissed on their page; of one page a few at most, else the
page that finds most would hide the others."
  (let ((dismissed (let ((+analytics-suggest-file +overview-dismissed-file)) (+analytics-suggest--dismissed))) all)
    (pcase-dolist (`(,page . ,plist) +analytics-pages)
      (let* ((record (+overview--record page)) (hidden (+overview--hidden (plist-get record :dismissed))) (n 0))
        (dolist (s (+analytics-suggest-sort (plist-get record :suggestions)))
          (let ((id (format "%s/%s" page (plist-get s :id))))
            (unless (member (plist-get s :id) hidden)
              ;; Those dismissed here go along: the list counts them.
              (when (or (member id dismissed) (<= (cl-incf n) +overview-suggestions-per-page))
                (push (list :id id :impact (plist-get s :impact)
                            :title (format "%s: %s" (plist-get plist :name) (plist-get s :title))
                            :why (seq-take (plist-get s :why) 2)
                            :do (lambda () (+overview--go-to page s)) :does "go to it")
                      all)))))))
    (let ((sorted (+analytics-suggest-sort (nreverse all))) (n 0))
      (seq-filter (lambda (s) (or (member (plist-get s :id) dismissed) (<= (cl-incf n) +overview-suggestions-shown))) sorted))))

(defun +overview--find-suggestion (suggestion)
  "The place of SUGGESTION in this buffer, or nil."
  (save-excursion
    (goto-char (point-min))
    (or (catch 'found
          (dolist (property '(+analytics-suggestion +usage-analytics-suggestion +perf-analytics-suggestion +claude-md-suggestion))
            (goto-char (point-min))
            (while (not (eobp))
              (when (equal (format "%s" (plist-get (get-text-property (point) property) :id)) (plist-get suggestion :id))
                (throw 'found (point)))
              (goto-char (or (next-single-property-change (point) property) (point-max))))))
        (and (search-forward (plist-get suggestion :title) nil t) (line-beginning-position)))))

(defun +overview--open-page (page)
  "Open PAGE on what the overview says of it.
By its key a page may ask which file, or show the text you came from."
  (let ((file (plist-get (+overview--record page) :file)))
    (pcase page
      ((and 'claude-md (guard file)) (+claude-md/analytics nil file))
      ((and 'session (guard (and file (file-exists-p file)))) (+session/analytics file))
      ('prose (+prose/analytics 'vault))
      (_ (+analytics/go page)))))

(defun +overview--go-to (page suggestion)
  "Open PAGE and go to SUGGESTION there.
Some pages are drawn when their data is read: they are looked at again for
a while, until it is there or you have gone on yourself."
  (+overview--open-page page)
  (let* ((window (selected-window)) (buffer (window-buffer window)) (tries 40) (start (window-point window)) try)
    (setq try (lambda ()
                (when (and (window-live-p window) (eq (window-buffer window) buffer))
                  (with-current-buffer buffer
                    (if-let* ((place (+overview--find-suggestion suggestion)))
                        (progn (goto-char place) (set-window-point window place)
                               (with-selected-window window (recenter 3)))
                      (when (and (> (cl-decf tries) 0) (memql (window-point window) (list start (point-min))))
                        (run-with-timer 0.25 nil try)))))))
    (funcall try)))

;;;; Drawing

(defface +overview-page '((t :inherit (bold font-lock-function-name-face))) "A page's name on the overview." :group 'convenience)

(defun +overview--age (time)
  "How long ago TIME is, in words."
  (let ((seconds (- (float-time) time)))
    (cond ((< seconds 90) "now") ((< seconds 5400) (format "%.0f min ago" (/ seconds 60)))
          ((< seconds 129600) (format "%.0f h ago" (/ seconds 3600))) (t (format "%.0f days ago" (/ seconds 86400))))))

(defun +overview--link (start page)
  "Make the text from START to point lead to PAGE."
  (add-text-properties start (point) (list '+overview-page page 'help-echo (format "RET: the page %s" (+overview--name page)))))

(defun +overview--cell (text width)
  "TEXT cut or filled to WIDTH columns, and one free."
  (concat (truncate-string-to-width text (1- width) nil ?\s "…") " "))

(defun +overview--insert-page (page plist)
  "Insert the figures of PAGE, described by PLIST in `+analytics-pages'."
  (let* ((record (+overview--record page)) (figures (plist-get record :figures)) (start (point))
         ;; The window's width shared by three, within reason.
         (width (max 22 (min 36 (/ (- (window-width (get-buffer-window nil t)) 20) 3))))
         (as-of (or (plist-get record :as-of) (plist-get record :time)))
         (state (cond ((+overview--working-p page) "reading…")
                      ((plist-get record :as-of) (+overview--age as-of))
                      ((and as-of (> (- (float-time) as-of) +overview-fresh)) (+overview--age as-of)) (t ""))))
    (insert (propertize (format " %s " (plist-get plist :key)) 'face 'shadow)
            (propertize (+overview--cell (plist-get plist :name) 14) 'face '+overview-page))
    (if (null figures)
        (insert (propertize (or (plist-get record :note) (if record "nothing to say" "not read yet")) 'face 'shadow) "\n")
      (dolist (figure figures)
        (let* ((change (+overview--change page figure)) (value (propertize (plist-get figure :text) 'face 'bold)))
          (insert (+overview--cell (if change (concat value "  " (propertize (car change) 'face (nth 1 change))) value) width))))
      (insert "\n" (propertize (concat "   " (+overview--cell state 14)) 'face 'shadow))
      (dolist (figure figures) (insert (propertize (+overview--cell (plist-get figure :label) width) 'face 'shadow)))
      (insert "\n")
      (when-let* ((note (plist-get record :note)))
        (insert (propertize (concat (make-string 17 ?\s) note) 'face 'shadow) "\n")))
    (when-let* ((err (plist-get record :error)))
      (insert (propertize (format "%s%s\n" (make-string 17 ?\s) (truncate-string-to-width err 100 nil nil "…")) 'face 'error)))
    (+overview--link start page)
    (insert "\n")))

(defun +overview--rows ()
  "What there is by day: a list of (PAGE LABEL UNIT ((DAY . VALUE) …))."
  (cl-loop for (page . _) in +analytics-pages
           for record = (+overview--record page)
           append (cl-loop for (_id label unit days) in (plist-get record :rows) collect (list page label unit days))
           append (cl-loop for (id label unit _) in (plist-get record :keep)
                           for days = (+overview--kept page id)
                           ;; One day alone is no course.
                           when (cdr days) collect (list page label unit days))))

(defun +overview--day-list (n)
  "The last N days, oldest first, as strings."
  (let* ((now (decode-time)) (noon (float-time (encode-time (list 0 0 12 (nth 3 now) (nth 4 now) (nth 5 now) nil -1 nil)))))
    (cl-loop for i from (1- n) downto 0 collect (format-time-string "%F" (- noon (* 86400.0 i))))))

(defun +overview--amount (value unit)
  "VALUE with its UNIT, as short as it can be told."
  (let ((text (cond ((or (>= (abs value) 100) (= value (round value))) (+analytics-suggest-number value)) (t (format "%.1f" value)))))
    (cond ((string-empty-p unit) text) ((equal unit "$") (concat "$" text)) (t (concat text " " unit)))))

(defun +overview--insert-days ()
  "Insert a line of blocks for each figure there is by day."
  (let* ((n (max 30 (min 60 (- (window-width (get-buffer-window nil t)) 62)))) (days (+overview--day-list n)) (rows (+overview--rows)))
    (insert (make-string 22 ?\s))
    ;; Every second Monday, as far as they fit.
    (let ((line (make-string n ?\s)) (last -14))
      (cl-loop for day in days for i from 0
               for time = (date-to-time (concat day " 12:00"))
               when (and (equal (format-time-string "%u" time) "1") (< (+ i 5) n) (>= (- i last) 14))
               do (setq last i line (concat (substring line 0 i) (let ((system-time-locale "C")) (format-time-string "%d %b" time)) (substring line (+ i 6)))))
      (insert (propertize (concat (truncate-string-to-width line n) (format "%13s %12s" "today" "usual day")) 'face 'shadow) "\n"))
    ;; What has nothing in these days has no line.
    (pcase-dolist (`(,page ,label ,unit ,values)
                   (seq-filter (lambda (row) (seq-some (lambda (d) (and (member (car d) days) (not (zerop (cdr d))))) (nth 3 row))) rows))
      (let* ((start (point)) (first (caar values)) (known (seq-filter (lambda (d) (member (car d) days)) values))
             (noted (seq-some (lambda (keep) (equal (nth 1 keep) label)) (plist-get (+overview--record page) :keep)))
             (numbers (mapcar #'cdr known)) (high (if numbers (max 1e-9 (apply #'max numbers)) 1))
             ;; A mark that goes from 81 to 84 would be a flat line from 0.
             (low (if (and noted numbers) (min (* 0.9 high) (apply #'min numbers)) 0))
             (usual (sort (seq-filter (lambda (v) (> v 0)) (mapcar #'cdr (seq-remove (lambda (d) (equal (car d) (car (last days)))) known))) #'<))
             (today (cdr (assoc (car (last days)) known))))
        (insert (propertize (format "   %-19s" (truncate-string-to-width label 18 nil nil "…")) 'face 'default))
        (+overview--link start page)
        (dolist (day days)
          (let ((value (cdr (assoc day known))) (from (point))
                (weekend (member (format-time-string "%u" (date-to-time (concat day " 12:00"))) '("6" "7"))))
            (insert (cond (value (propertize (if (and (zerop value) (not noted)) "·" (+analytics-suggest-spark (list value) low high))
                                             'face (cond ((zerop value) 'shadow) ((equal day (car (last days))) 'bold) (weekend 'font-lock-comment-face) (t 'success))))
                          ;; Before the first note there is nothing, after it a day without any.
                          ((or (null first) (string< day first)) " ") (t (propertize "·" 'face 'shadow))))
            (add-text-properties from (point)
                                 (list '+overview-day day '+overview-page page
                                       'help-echo (format "%s: %s" day (if value (+overview--amount value unit) "nothing"))))))
        (insert (propertize (format "%13s %12s" (if today (+overview--amount today unit) "–")
                                    (if usual (+overview--amount (nth (/ (length usual) 2) usual) unit) "–"))
                            'face 'shadow)
                "\n")))
    (insert (propertize "\n   · nothing that day; a usual day is the middle one of those with something.  RET on a day: all of it.\n" 'face 'shadow))))

(defun +overview--tell-day (day)
  "Say everything known of DAY."
  (let ((told (cl-loop for (_page label unit values) in (+overview--rows)
                       for value = (cdr (assoc day values))
                       when (and value (not (zerop value))) collect (format "%s %s" label (+overview--amount value unit)))))
    (message "%s: %s" (let ((system-time-locale "C")) (format-time-string "%a %-d %b" (date-to-time (concat day " 12:00"))))
             (if told (string-join told " · ") "nothing noted"))))

(defun +overview--render ()
  "Fill the page with what is known."
  (let ((inhibit-read-only t) (notable (+overview--notable)))
    (erase-buffer)
    (insert (propertize "Overview" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (format "the last %d days beside the %d before · r other days · local only%s\n" +overview-days +overview-days
                                (if (+overview--working-p) " · reading…" ""))
                        'face 'shadow))
    (+analytics-suggest-heading "What stands out")
    (if (null notable)
        (insert "   " (if (+overview--working-p) "Still reading." "Nothing out of the ordinary.") "\n")
      (pcase-dolist (`(,page ,face ,text) notable)
        (let ((start (point)))
          (insert "   " (propertize "●" 'face (if (eq face 'default) 'shadow face)) " " text "\n")
          (+overview--link start page))))
    (+analytics-suggest-heading "At a glance (RET: the page)")
    (pcase-dolist (`(,page . ,plist) +analytics-pages)
      (unless (eq page 'overview) (+overview--insert-page page plist)))
    (+analytics-suggest-heading "Day by day")
    (+overview--insert-days)
    (+analytics-suggest-heading "Suggestions of all pages, the most worth it first")
    (+analytics-suggest-insert (+overview--suggestions))))

(defun +overview--anchor ()
  "What the line of point is about, to find it again: (KIND THING LINES COLUMN)."
  (let ((column (current-column)) (lines 0) (position (line-beginning-position)) thing)
    (save-excursion
      (goto-char position)
      (while (and (not (setq thing (or (when-let* ((s (+analytics-suggest-at-point))) (cons 'suggestion (plist-get s :id)))
                                       (when-let* ((page (get-text-property (point) '+overview-page))) (cons 'page page)))))
                  (zerop (forward-line -1)))
        (cl-incf lines))
      ;; The first line about it.
      (while (and thing (not (bobp)) (equal thing (save-excursion (forward-line -1) (+overview--thing))))
        (forward-line -1) (cl-incf lines))
      ;; A page is named in several places: which of them.
      (list thing (cl-loop with here = (point) with n = 0 with last = nil
                           initially (goto-char (point-min))
                           while (< (point) here)
                           do (let ((now (+overview--thing))) (when (and (equal now thing) (not (equal last now))) (cl-incf n)) (setq last now))
                           do (forward-line 1) finally return n)
            lines column))))

(defun +overview--thing ()
  "The suggestion or page of this line, as (KIND . ID)."
  (or (when-let* ((s (+analytics-suggest-at-point))) (cons 'suggestion (plist-get s :id)))
      (when-let* ((page (get-text-property (point) '+overview-page))) (cons 'page page))))

(defun +overview--to-anchor (anchor)
  "Go to the line ANCHOR (`+overview--anchor') tells."
  (pcase-let ((`(,thing ,nth ,lines ,column) anchor))
    (goto-char (point-min))
    (when thing
      (let ((n -1) last)
        (while (and (not (eobp))
                    (let ((now (+overview--thing)))
                      (when (and (equal now thing) (not (equal last now))) (cl-incf n))
                      (setq last now)
                      (< n nth)))
          (forward-line 1))
        ;; What was there is gone.
        (when (eobp) (goto-char (point-min)))))
    (forward-line lines)
    (move-to-column column)))

(defun +overview--redraw ()
  "Draw the page again if it is there; every window stays on its line."
  (when-let* ((buffer (get-buffer "*overview*")))
    (with-current-buffer buffer
      (let* ((windows (get-buffer-window-list buffer nil t))
             (places (mapcar (lambda (w) (list w (save-excursion (goto-char (window-point w)) (+overview--anchor))
                                               (count-screen-lines (window-start w) (window-point w) nil w)))
                             windows))
             (here (+overview--anchor)))
        (+overview--render)
        (+overview--to-anchor here)
        (pcase-dolist (`(,window ,anchor ,row) places)
          (save-excursion
            (+overview--to-anchor anchor)
            (set-window-point window (point))
            ;; As far from the window's top as before.
            (forward-line (- (max 0 (1- row))))
            (set-window-start window (point) t)))))))

;;;; The page

(defvar-keymap +overview-mode-map
  :parent special-mode-map)

(define-derived-mode +overview-mode special-mode "Overview"
  "What the analytics pages say, at a glance."
  :interactive nil
  (setq truncate-lines t
        +analytics-suggest-file +overview-dismissed-file
        +analytics-suggest-refresh #'+overview--redraw))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+overview-mode 'normal)))

(defun +overview-refresh ()
  "Work every page's figures out again."
  (interactive)
  (+overview--update)
  (+overview--redraw))

(defun +overview-range (days)
  "Show the figures of the last DAYS days, beside as many before."
  (interactive
   (list (let ((choices '(("the last day" . 1) ("a week" . 7) ("two weeks" . 14) ("30 days" . 30))))
           (cdr (assoc (completing-read "Figures of: " choices nil t) choices)))))
  (unless (eql days +overview-days)
    (setq +overview-days days)
    ;; Those shown are of other days: gone, before they are taken for these.
    (setq +overview--state (plist-put +overview--state :records nil))
    (+overview-refresh)))

(defun +overview-open ()
  "On a day: say what it was like.  On a suggestion: go to it.  Else: the page."
  (interactive)
  (if-let* ((day (get-text-property (point) '+overview-day))) (+overview--tell-day day)
    (if (+analytics-suggest-at-point) (+analytics-suggest/open)
      (+overview--open-page (or (get-text-property (point) '+overview-page) (user-error "Nothing to open on this line"))))))

(defun +overview-tables ()
  "The overview's data for `+analytics-export'."
  (+overview--load)
  (list (list "figures" '("page" "figure" "value" "text" "before" "as_of")
              (cl-loop for (page . _) in +analytics-pages for record = (+overview--record page)
                       append (cl-loop for f in (plist-get record :figures)
                                       collect (list (+overview--name page) (plist-get f :label) (or (plist-get f :value) "") (plist-get f :text)
                                                     (or (+overview--before page f) "")
                                                     (format-time-string "%F %T" (or (plist-get record :as-of) (plist-get record :time)))))))
        (list "days" '("day" "page" "figure" "value" "unit")
              (cl-loop for (page label unit days) in (+overview--rows)
                       append (cl-loop for (day . value) in days collect (list day (+overview--name page) label value unit))))
        (list "suggestions" '("page" "worth" "suggestion" "evidence")
              (cl-loop for (page . _) in +analytics-pages
                       append (cl-loop for s in (plist-get (+overview--record page) :suggestions)
                                       collect (list (+overview--name page) (plist-get s :impact) (plist-get s :title)
                                                     (string-join (plist-get s :why) " ")))))))

;;;###autoload
(defun +overview/analytics ()
  "What all analytics pages say, at a glance, and what stands out."
  (interactive)
  (+overview--load)
  (with-current-buffer (get-buffer-create "*overview*")
    (unless (derived-mode-p '+overview-mode) (+overview-mode))
    (pop-to-buffer-same-window (current-buffer))
    (let ((oldest (cl-loop for page in (apply #'append +overview-work)
                           minimize (or (plist-get (+overview--record page) :time) 0))))
      (when (and (not (+overview--working-p)) (> (- (float-time) oldest) +overview-fresh))
        (+overview--update)))
    (if (zerop (buffer-size))
        (progn (+overview--render) (goto-char (point-min)))
      (+overview--redraw))))

(provide '+analytics-overview)
;;; +analytics-overview.el ends here
