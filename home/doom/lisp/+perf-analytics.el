;;; lisp/+perf-analytics.el --- How Emacs itself is doing -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics page about Emacs's own performance (M-x +perf/analytics,
;; key 6 on the other pages).  It reads what this configuration already
;; records and what Emacs can say about itself, all local and cheap:
;;
;;   figures      uptime, time in garbage collection, freezes, memory
;;   suggestions  what to do about it, the most worth it first
;;   watch        memory, buffers and timers over time (only while watching)
;;   garbage      collections, their share of the time, the idle collector
;;   freezes      the freeze recorder's files (lisp/+perf.el), per day
;;   slow         commands of 0.25 s and more in the last 7 days
;;   buffers      how many, how large, the largest; HTTP leftovers
;;   timers       which functions have the most timers, which fire often
;;   processes    Emacs's subprocesses and the memory they hold
;;   memory       Emacs's own, and the machine's swap
;;   lisp         what the in-memory compiler has done
;;
;; RET on a suggestion or a freeze opens what it names (the slow-command
;; table, a freeze's report, a buffer, …); x dismisses a suggestion and U
;; brings the dismissed back; a asks an agent about the page; e exports
;; it; g r reads everything again.  L and P start the two measurements of
;; lisp/+attention.el (30 s of the keystroke path, 30 s of profiling),
;; whose result goes to an agent.
;;
;; Watching (m on the page, or `+perf-analytics-watch-mode') is optional:
;; once a minute it notes memory, buffers, timers and garbage collection.
;; One note costs well under a millisecond.  With half an hour or more of
;; notes the page can tell steady growth, which is what a leak looks like,
;; from a level that is merely high.  The notes are kept in memory only:
;; they describe this Emacs and go with it.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar +perf-freeze-dir)
(defvar +perf-idle-gc-counts)
(defvar +perf-compile-counts)
(defvar +perf-slow-file)
(defvar +org-roam--pending)
(declare-function +perf-slow-rows "+perf" (days))
(declare-function +http-leftovers "+http-leftovers" ())
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))

(defvar +perf-analytics-dismissed-file
  (expand-file-name "perf-suggestions.eld"
                    (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the ids of dismissed suggestions are kept.")

;;;; Watching

(defvar +perf-analytics-watch-interval 60
  "Seconds between two notes of `+perf-analytics-watch-mode'.")

(defvar +perf-analytics-watch-keep 1440
  "How many notes are kept (a day's, at one a minute).")

(defvar +perf-analytics--notes nil
  "The notes taken while watching, newest first.
Each is (TIME RSS-KB BUFFERS BUFFER-BYTES TIMERS PROCESSES GCS GC-SECONDS).")

(defvar +perf-analytics--watch-timer nil "The timer of `+perf-analytics-watch-mode'.")

(defun +perf-analytics--note ()
  "Take one note of how Emacs stands."
  (let ((bytes 0) (count 0))
    (dolist (buffer (buffer-list))
      (cl-incf count)
      (cl-incf bytes (buffer-size buffer)))
    (push (list (float-time)
                (or (alist-get 'rss (ignore-errors (process-attributes (emacs-pid)))) 0)
                count bytes
                (+ (length timer-list) (length timer-idle-list))
                (length (process-list))
                gcs-done gc-elapsed)
          +perf-analytics--notes)
    (when-let* ((rest (nthcdr (1- +perf-analytics-watch-keep) +perf-analytics--notes)))
      (setcdr rest nil))))

;;;###autoload
(define-minor-mode +perf-analytics-watch-mode
  "Note once a minute how much memory, how many buffers and timers Emacs has.
The page `+perf/analytics' draws the notes and tells growth from them."
  :global t :group 'convenience
  (when (timerp +perf-analytics--watch-timer)
    (cancel-timer +perf-analytics--watch-timer))
  (setq +perf-analytics--watch-timer
        (and +perf-analytics-watch-mode
             (run-with-timer 0 +perf-analytics-watch-interval #'+perf-analytics--note))))

(defun +perf-analytics-growth (notes index)
  "How the figure at INDEX of NOTES grew: (PER-HOUR FIRST LAST HOURS STEADY).
STEADY is the share of steps between quarters of the time that went up; a
leak climbs in all of them, a level that only wobbles does not.  Nil with
less than half an hour of notes."
  (let* ((notes (reverse notes))
         (n (length notes))
         (first (car notes)) (last (car (last notes)))
         (hours (and first (/ (- (car last) (car first)) 3600.0))))
    (when (and hours (>= hours 0.5) (>= n 8))
      (let* ((quarter (/ n 4))
             (means (mapcar (lambda (q)
                              (let ((part (seq-subseq notes (* q quarter)
                                                      (if (= q 3) n (* (1+ q) quarter)))))
                                (/ (apply #'+ 0.0 (mapcar (lambda (note) (nth index note)) part))
                                   (length part))))
                            '(0 1 2 3)))
             (ups (cl-loop for (a b) on means while b count (> b a))))
        (list (/ (- (nth index last) (nth index first)) hours)
              (nth index first) (nth index last) hours (/ ups 3.0))))))

;;;; Data

(defun +perf-analytics-freezes (&optional directory)
  "The freezes recorded in DIRECTORY (`+perf-freeze-dir'), newest first.
Each is (TIME SECONDS CULPRITS FILE): when Emacs came back, how long it had
been frozen, the line naming this configuration's code in it (or nil), and
the report's file."
  (let ((directory (or directory (bound-and-true-p +perf-freeze-dir))) out)
    (when (and directory (file-directory-p directory))
      (dolist (file (directory-files directory t "\\`freeze-[0-9]+-[0-9]+\\.txt\\'"))
        (with-temp-buffer
          (insert-file-contents file nil 0 2000)
          (goto-char (point-min))
          (when (looking-at "Frozen for \\([0-9]+\\) s, recovered \\([-0-9]+ [:0-9]+\\)")
            (let ((seconds (string-to-number (match-string 1)))
                  (time (ignore-errors (date-to-time (match-string 2)))))
              (when time
                (push (list time seconds
                            (and (re-search-forward "^Your code in it: \\(.*\\)$" nil t)
                                 (match-string 1))
                            file)
                      out)))))))
    (sort out (lambda (a b) (time-less-p (car b) (car a))))))

(defun +perf-analytics--swapped ()
  "How many KB of Emacs itself are swapped out, or nil when unknown."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents "/proc/self/status")
      (and (re-search-forward "^VmSwap:[ \t]+\\([0-9]+\\) kB" nil t)
           (string-to-number (match-string 1))))))

(defun +perf-analytics--memory ()
  "Emacs's and the machine's memory in KB: a plist :rss :swapped :total :free
:swap-total :swap-free, each nil when it cannot be told."
  (let ((machine (ignore-errors (memory-info)))
        (own (ignore-errors (process-attributes (emacs-pid)))))
    (list :rss (alist-get 'rss own)
          :swapped (+perf-analytics--swapped)
          :total (nth 0 machine) :free (nth 1 machine)
          :swap-total (nth 2 machine) :swap-free (nth 3 machine))))

(defun +perf-analytics--buffers ()
  "The buffers as a plist: :count, :bytes, :largest ((NAME . BYTES) …, the
eight largest) and :http, the leftover HTTP buffers."
  (let* ((sizes (mapcar (lambda (buffer) (cons (buffer-name buffer) (buffer-size buffer)))
                        (buffer-list))))
    (list :count (length sizes)
          :bytes (apply #'+ 0 (mapcar #'cdr sizes))
          :largest (seq-take (sort sizes (lambda (a b) (> (cdr a) (cdr b)))) 8)
          :http (if (fboundp '+http-leftovers) (length (+http-leftovers)) 0))))

(defun +perf-analytics--timers ()
  "The timers by function: ((NAME . COUNT) …), most first.
A function without a name counts as \"(a closure)\"."
  (let ((counts (make-hash-table :test #'equal)) out)
    (dolist (timer (append timer-list timer-idle-list))
      (let ((function (timer--function timer)))
        (cl-incf (gethash (if (and function (symbolp function))
                              (symbol-name function)
                            "(a closure)")
                          counts 0))))
    (maphash (lambda (name count) (push (cons name count) out)) counts)
    (sort out (lambda (a b) (> (cdr a) (cdr b))))))

(defun +perf-analytics--frequent-timers ()
  "Timers that fire every 2 s or more often: ((NAME SECONDS IDLE) …).
IDLE is non-nil for one that runs after that long without input, each time
Emacs falls idle.  The most frequent first."
  (let (out)
    (dolist (timer timer-list)
      (when-let* ((every (timer--repeat-delay timer))
                  ((numberp every))
                  ((<= every 2)))
        (push (list (timer--function timer) every nil) out)))
    (dolist (timer timer-idle-list)
      (let ((after (float-time (timer--time timer))))
        (when (and (timer--repeat-delay timer) (<= after 0.5))
          (push (list (timer--function timer) after t) out))))
    (sort (mapcar (pcase-lambda (`(,function ,seconds ,idle))
                    (list (if (and function (symbolp function)) (symbol-name function) "(a closure)")
                          seconds idle))
                  out)
          (lambda (a b) (< (nth 1 a) (nth 1 b))))))

(defun +perf-analytics--processes ()
  "Emacs's subprocesses with the memory they hold: ((NAME KB COMMAND) …).
KB is nil for one without a process of its own (a network connection).
The largest first."
  (sort (mapcar (lambda (process)
                  (let ((pid (process-id process)))
                    (list (process-name process)
                          (and (integerp pid)
                               (alist-get 'rss (ignore-errors (process-attributes pid))))
                          (let ((command (process-command process)))
                            (and (consp command) (file-name-nondirectory (car command)))))))
                (process-list))
        (lambda (a b) (> (or (nth 1 a) 0) (or (nth 1 b) 0)))))

(defun +perf-analytics-data ()
  "Everything the page shows, as a plist (see the code for the keys)."
  (list :uptime (float-time (time-subtract nil before-init-time))
        :gc-count gcs-done :gc-seconds gc-elapsed
        :gc-idle (bound-and-true-p +perf-idle-gc-counts)
        :gc-threshold gc-cons-threshold
        :freezes (+perf-analytics-freezes)
        :slow (and (fboundp '+perf-slow-rows) (+perf-slow-rows 7))
        :buffers (+perf-analytics--buffers)
        :memory (+perf-analytics--memory)
        :compiled (bound-and-true-p +perf-compile-counts)
        :roam-pending (length (bound-and-true-p +org-roam--pending))
        :timers (+perf-analytics--timers)
        :frequent-timers (+perf-analytics--frequent-timers)
        :processes (length (process-list))
        :process-list (+perf-analytics--processes)
        :notes +perf-analytics--notes))

;;;; Suggestions

(defun +perf-analytics--worth (amount half)
  "AMOUNT as a worth from 0 to 100; HALF is the amount worth 50."
  (round (* 100 (/ (float amount) (+ amount half)))))

(defun +perf-analytics-suggestions (data)
  "What DATA (`+perf-analytics-data') suggests, the most worth it first.
Each is a plist :id :impact (0 to 100) :title :why (lines of evidence) and
what RET does: :command (a command), :file (a file to visit) or :buffer (a
buffer to show)."
  (let* ((week (time-subtract nil (* 7 86400)))
         (freezes (seq-filter (lambda (f) (time-less-p week (car f))) (plist-get data :freezes)))
         (uptime (max 1.0 (plist-get data :uptime)))
         (gc-per-hour (* 3600 (/ (plist-get data :gc-seconds) uptime)))
         (buffers (plist-get data :buffers))
         (memory (plist-get data :memory))
         (compiled (plist-get data :compiled))
         (notes (plist-get data :notes))
         out)
    (cl-flet ((add (id impact title action &rest why)
                (push (append (list :id id :impact impact :title title :why (delq nil why))
                              action)
                      out)))
      (when freezes
        (let* ((total (apply #'+ (mapcar #'cadr freezes)))
               (worst (car (sort (copy-sequence freezes) (lambda (a b) (> (cadr a) (cadr b)))))))
          (add "freezes" (+perf-analytics--worth total 60)
               (format "%d freeze%s in the last 7 days, %d s in all"
                       (length freezes) (if (cdr freezes) "s" "") total)
               (list :file (nth 3 worst))
               (format "The longest: %d s on %s." (cadr worst)
                       (format-time-string "%F at %R" (car worst)))
               (and (nth 2 worst) (format "This configuration's code in it: %s" (nth 2 worst)))
               "RET opens its report; the profile beside it opens with M-x profiler-find-profile.")))
      (pcase-dolist (`(,command ,n ,total ,worst ,culprits) (seq-take (plist-get data :slow) 5))
        (when (>= total 2.0)
          (add (format "slow:%s" command) (+perf-analytics--worth total 60)
               (format "%s cost %.1f s this week" command total)
               (list :command '+perf/slow-commands)
               (format "Slow %d time%s, %.1f s at worst." n (if (= n 1) "" "s") worst)
               (and (eq (car culprits) 'garbage-collect)
                    "Mostly the garbage collector, which ran inside it: the command itself is not the cause.")
               (when-let* ((own (remq 'garbage-collect culprits)))
                 (format "This configuration's code in it: %s"
                         (mapconcat (lambda (c) (format "%s" c)) (seq-take own 3) ", "))))))
      (when (>= gc-per-hour 20)
        (add "gc" (+perf-analytics--worth gc-per-hour 120)
             (format "Garbage collection takes %.0f s of every hour" gc-per-hour)
             nil
             (format "%d collections, %.0f s in %.1f h (%.1f%% of the time)."
                     (plist-get data :gc-count) (plist-get data :gc-seconds)
                     (/ uptime 3600) (/ gc-per-hour 36.0))
             (when-let* ((idle (plist-get data :gc-idle)))
               (format "The idle collector ran %d times and was put off %d times."
                       (car idle) (cdr idle)))
             "Less to collect helps most: the large buffers and leftovers below."))
      (pcase-dolist (`(,name . ,bytes) (plist-get buffers :largest))
        (when (>= bytes 2000000)
          (add (format "buffer:%s" name) (+perf-analytics--worth (/ bytes 1e6) 8)
               (format "The buffer %s holds %.1f MB" (string-trim name) (/ bytes 1e6))
               (list :buffer name)
               "A buffer of that size makes searches in it and every collection slower."
               (if (and (get-buffer name) (buffer-file-name (get-buffer name)))
                   "It visits a file: kill it when you are done with it."
                 "If it is a transcript: a new session starts small again."))))
      (when (>= (plist-get buffers :http) 20)
        (add "http" (+perf-analytics--worth (plist-get buffers :http) 100)
             (format "%d leftover HTTP buffers" (plist-get buffers :http))
             (list :command '+http-leftovers/sweep)
             "Requests that ended and left their buffer behind; RET kills them."))
      (when-let* ((top (car (plist-get data :timers)))
                  ((>= (cdr top) 12))
                  ((not (equal (car top) "(a closure)"))))
        (add (format "timers:%s" (car top)) (+perf-analytics--worth (cdr top) 40)
             (format "%d timers run %s" (cdr top) (car top))
             (list :command 'list-timers)
             "That many of one kind are seldom meant: something starts one and never cancels it."))
      (when-let* ((frequent (seq-filter (lambda (timer) (and (not (nth 2 timer)) (<= (nth 1 timer) 0.5)))
                                        (plist-get data :frequent-timers))))
        (add "frequent-timers" (+perf-analytics--worth (length frequent) 6)
             (format "%d timer%s fire%s twice a second or more often" (length frequent)
                     (if (cdr frequent) "s" "") (if (cdr frequent) "" "s"))
             (list :command 'list-timers)
             (mapconcat (lambda (timer) (format "%s every %.2g s" (nth 0 timer) (nth 1 timer)))
                        (seq-take frequent 4) ", ")
             "Each wakes Emacs up whether or not there is anything to do, on battery too."))
      (let* ((processes (plist-get data :process-list))
             (total (apply #'+ 0 (mapcar (lambda (p) (or (nth 1 p) 0)) processes)))
             (largest (car processes)))
        (when (>= total 400000)
          (add "processes" (+perf-analytics--worth (/ total 1024.0) 1500)
               (format "Emacs's subprocesses hold %s" (+perf-analytics--gb total))
               (list :command 'list-processes)
               (format "%d of them; the largest is %s with %s." (length processes)
                       (nth 0 largest) (+perf-analytics--gb (nth 1 largest)))
               "One that waits for nothing can be stopped: RET lists them, d there deletes one.")))
      ;; Steady growth while watching: what a leak looks like.
      (pcase-dolist (`(,index ,id ,what ,unit ,scale ,least)
                     '((1 "rss" "Emacs's memory" "MB" 1024.0 20)
                       (2 "buffers" "The number of buffers" "" 1.0 10)
                       (4 "timers" "The number of timers" "" 1.0 5)))
        (pcase (+perf-analytics-growth notes index)
          (`(,per-hour ,first ,last ,hours ,steady)
           (when (and (>= steady 0.99) (>= (/ per-hour scale) least))
             (add (format "grows:%s" id)
                  (+perf-analytics--worth (/ per-hour scale) (* 4 least))
                  (format "%s grows by %.0f%s an hour" what (/ per-hour scale)
                          (if (string-empty-p unit) "" (concat " " unit)))
                  nil
                  (format "From %.0f to %.0f%s in %.1f h of watching, upwards all the way."
                          (/ first scale) (/ last scale)
                          (if (string-empty-p unit) "" (concat " " unit)) hours)
                  "Growth that never turns back is what a leak looks like; a asks an agent to look for it.")))))
      (when-let* ((swapped (plist-get memory :swapped))
                  ((>= swapped 200000)))
        (add "swapped" (+perf-analytics--worth (/ swapped 1024.0) 1000)
             (format "%.1f GB of Emacs are swapped out" (/ swapped 1048576.0))
             nil
             "What is swapped out comes back slowly: the first keys after a pause wait for it."
             (when-let* ((total (plist-get memory :swap-total))
                         (free (plist-get memory :swap-free))
                         ((> total 0)))
               (format "The machine uses %.1f of %.1f GB of swap."
                       (/ (- total free) 1048576.0) (/ total 1048576.0)))))
      (when (and compiled (> (nth 2 compiled) 0))
        (add "compile" 10
             (format "%d functions could not be compiled" (nth 2 compiled))
             (list :buffer " *+perf-compile-log*")
             "They run interpreted, which is slower.  RET shows the compiler's reasons."))
      (when (and (null notes) (>= uptime 3600))
        (add "watch" 5
             "Watch for a while to tell growth from a high level"
             (list :command '+perf-analytics/watch)
             "m (or RET here) notes memory, buffers and timers once a minute; after half an hour the page can tell a leak.")))
    (sort out (lambda (a b) (> (plist-get a :impact) (plist-get b :impact))))))

(defun +perf-analytics--dismissed ()
  "The ids of the suggestions dismissed."
  (and (file-readable-p +perf-analytics-dismissed-file)
       (ignore-errors (with-temp-buffer
                        (insert-file-contents +perf-analytics-dismissed-file)
                        (read (current-buffer))))))

(defun +perf-analytics--dismissed-put (ids)
  "Keep IDS as the dismissed suggestions."
  (let ((print-length nil) (print-level nil))
    (make-directory (file-name-directory +perf-analytics-dismissed-file) t)
    (with-temp-file +perf-analytics-dismissed-file (prin1 ids (current-buffer)))))

;;;; The page

(defvar-local +perf-analytics--data nil "What the page shows (`+perf-analytics-data').")

(defface +perf-analytics-heading '((t :inherit bold :height 1.2))
  "Section headings of `+perf/analytics'."
  :group 'convenience)

(defun +perf-analytics--heading (title)
  "Insert TITLE as the heading of a section."
  (insert "\n" (propertize title 'face '+perf-analytics-heading) "\n\n"))

(defun +perf-analytics--bar (fraction width face)
  "A bar of WIDTH characters filled to FRACTION, in FACE."
  (let* ((eighths (round (* 8 width (max 0.0 (min 1.0 fraction)))))
         (full (/ eighths 8)) (part (% eighths 8)))
    (propertize (concat (make-string full ?█)
                        (if (> part 0) (string (aref " ▏▎▍▌▋▊▉" part)) "")
                        (make-string (max 0 (- width full (if (> part 0) 1 0))) ?\s))
                'face face)))

(defun +perf-analytics--bars (rows format-value)
  "Insert ROWS ((LABEL VALUE NOTE) …) as bars; FORMAT-VALUE formats a VALUE."
  (let ((most (float (max 1e-9 (apply #'max 0 (mapcar #'cadr rows))))))
    (pcase-dolist (`(,label ,value ,note) rows)
      (insert (format "  %-44s " (truncate-string-to-width (string-trim (format "%s" label))
                                                          44 nil nil "…"))
              (+perf-analytics--bar (/ value most) 24 'success)
              (format " %9s" (funcall format-value value))
              (if note (propertize (concat "   " note) 'face 'shadow) "")
              "\n"))))

(defun +perf-analytics--sparkline (values width)
  "VALUES, oldest first, as a line of at most WIDTH block characters.
The lowest value is the lowest block, so a rise shows even when small."
  (let* ((n (length values))
         (columns (min width n))
         (low (apply #'min values)) (high (apply #'max values))
         (span (max 1e-9 (- high low))))
    (mapconcat (lambda (column)
                 (let ((value (nth (min (1- n) (/ (* column n) columns)) values)))
                   (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 8 (/ (float (- value low)) span))))))))
               (number-sequence 0 (1- columns)) "")))

(defun +perf-analytics--hours (seconds)
  "SECONDS as hours, or as minutes when less than one."
  (if (>= seconds 3600) (format "%.1f h" (/ seconds 3600.0)) (format "%.0f min" (/ seconds 60.0))))

(defun +perf-analytics--gb (kb)
  "KB as GB, or as MB when less than one; \"?\" when nil."
  (cond ((null kb) "?")
        ((>= kb 1048576) (format "%.1f GB" (/ kb 1048576.0)))
        (t (format "%.0f MB" (/ kb 1024.0)))))

(defun +perf-analytics--wrap (text width)
  "TEXT as lines of at most WIDTH characters, broken between words."
  (with-temp-buffer
    (insert text)
    (let ((fill-column width) (sentence-end-double-space nil)
          (fill-prefix nil) (adaptive-fill-mode nil))
      (fill-region (point-min) (point-max)))
    (split-string (buffer-string) "\n" t)))

(defun +perf-analytics--action-word (suggestion)
  "What RET does on SUGGESTION, in a few words, or nil."
  (cond ((plist-get suggestion :command) (format "RET: %s" (plist-get suggestion :command)))
        ((plist-get suggestion :file) "RET: its report")
        ((plist-get suggestion :buffer) "RET: the buffer")))

(defun +perf-analytics--insert-suggestions (suggestions)
  "Insert SUGGESTIONS, without the dismissed ones, as a numbered list."
  (let* ((dismissed (+perf-analytics--dismissed))
         (shown (seq-remove (lambda (s) (member (plist-get s :id) dismissed)) suggestions))
         (hidden (- (length suggestions) (length shown)))
         (n 0))
    (when (null shown)
      (insert "  Nothing stands out.  a asks an agent for a second look.\n"))
    (dolist (s shown)
      (cl-incf n)
      (let ((start (point)) (impact (plist-get s :impact)))
        (insert (format " %2d " n)
                (+perf-analytics--bar (/ impact 100.0) 6
                                      (cond ((>= impact 60) 'error) ((>= impact 35) 'warning)
                                            (t 'shadow)))
                " " (propertize (plist-get s :title) 'face 'bold)
                (if-let* ((word (+perf-analytics--action-word s)))
                    (propertize (format "   [%s]" word) 'face 'shadow)
                  "")
                "\n")
        (dolist (why (plist-get s :why))
          (dolist (line (+perf-analytics--wrap why 96))
            (insert "            " (propertize line 'face 'shadow) "\n")))
        (put-text-property start (point) '+perf-analytics-suggestion s)))
    (when (> hidden 0)
      (insert (propertize (format "\n  %d dismissed are not shown (U: show them again).\n" hidden)
                          'face 'shadow)))))

(defun +perf-analytics--insert-watch (notes)
  "Insert what NOTES, the notes taken while watching, show."
  (if (null notes)
      (insert "  Not watching.  m starts it: a note a minute of memory, buffers and timers,\n"
              "  to tell steady growth (a leak) from a level that is merely high.\n")
    (let* ((oldest-first (reverse notes))
           (span (- (caar notes) (car (car oldest-first)))))
      (insert (propertize (format "  %d notes over %s%s\n\n" (length notes) (+perf-analytics--hours span)
                                  (if +perf-analytics-watch-mode "; m stops" " (stopped; m goes on)"))
                          'face 'shadow))
      (pcase-dolist (`(,index ,label ,scale ,unit) '((1 "memory" 1024.0 " MB") (2 "buffers" 1.0 "")
                                                     (3 "text in buffers" 1e6 " MB")
                                                     (4 "timers" 1.0 "") (5 "processes" 1.0 "")))
        (let ((values (mapcar (lambda (note) (/ (nth index note) scale)) oldest-first)))
          (insert (format "  %-16s " label)
                  (propertize (format "%-48s" (+perf-analytics--sparkline values 48)) 'face 'success)
                  (format "  %.0f → %.0f%s" (car values) (car (last values)) unit)
                  (pcase (+perf-analytics-growth notes index)
                    (`(,per-hour . ,_)
                     (propertize (format "   %+.1f%s an hour" (/ per-hour scale) unit) 'face 'shadow))
                    (_ ""))
                  "\n")))
      (when (cdr notes)
        (let* ((first (car oldest-first)) (last (car notes))
               (seconds (- (nth 7 last) (nth 7 first))))
          (insert (format "  %-16s %d collections, %.1f s (%.1f%% of the time watched)\n"
                          "garbage" (- (nth 6 last) (nth 6 first)) seconds
                          (* 100 (/ seconds (max 1.0 span))))))))))

(defun +perf-analytics--render ()
  "Fill the page."
  (let* ((inhibit-read-only t)
         (data (+perf-analytics-data))
         (uptime (plist-get data :uptime))
         (month (time-subtract nil (* 30 86400)))
         (recent (seq-filter (lambda (f) (time-less-p month (car f))) (plist-get data :freezes)))
         (buffers (plist-get data :buffers))
         (memory (plist-get data :memory))
         (compiled (plist-get data :compiled))
         (timers (plist-get data :timers))
         (figure (lambda (value label)
                   (insert (propertize (format "%10s" value) 'face '(:inherit bold :height 1.3))
                           "  " (propertize label 'face 'shadow) "\n"))))
    (setq +perf-analytics--data data)
    (erase-buffer)
    (insert (propertize "Emacs analytics" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (format "this Emacs since %s · local only\n"
                                (format-time-string "%F %R" before-init-time))
                        'face 'shadow))
    (+perf-analytics--heading "Figures")
    (funcall figure (+perf-analytics--hours uptime) "running")
    (funcall figure (format "%.1f%%" (* 100 (/ (plist-get data :gc-seconds) (max 1.0 uptime))))
             (format "of that time collecting garbage (%d collections, %.0f s)"
                     (plist-get data :gc-count) (plist-get data :gc-seconds)))
    (funcall figure (format "%d" (length recent))
             (format "freezes in the last 30 days (%d s in all)" (apply #'+ 0 (mapcar #'cadr recent))))
    (funcall figure (+perf-analytics--gb (plist-get memory :rss))
             (format "of memory held by Emacs, %s more swapped out"
                     (+perf-analytics--gb (plist-get memory :swapped))))
    (funcall figure (format "%d" (plist-get buffers :count))
             (format "buffers, %.1f MB of text" (/ (plist-get buffers :bytes) 1e6)))
    (funcall figure (format "%d" (apply #'+ 0 (mapcar #'cdr timers)))
             (format "timers, %d processes" (plist-get data :processes)))
    (+perf-analytics--heading "Suggestions")
    (+perf-analytics--insert-suggestions (+perf-analytics-suggestions data))
    (+perf-analytics--heading "Watching")
    (+perf-analytics--insert-watch (plist-get data :notes))
    (+perf-analytics--heading "Garbage collection")
    (insert (format "  A collection takes %.2f s on average; the threshold is %.0f MB.\n"
                    (/ (plist-get data :gc-seconds) (max 1 (plist-get data :gc-count)))
                    (/ (plist-get data :gc-threshold) 1048576.0)))
    (when-let* ((idle (plist-get data :gc-idle)))
      (insert (format "  While idle: %d collections run, %d put off as not worth it yet.\n"
                      (car idle) (cdr idle))))
    (+perf-analytics--heading "Freezes (30 days)")
    (if (null recent)
        (insert "  None.\n")
      (let ((days (make-hash-table :test #'equal)) rows)
        (dolist (f recent)
          (cl-incf (gethash (format-time-string "%F" (car f)) days 0) (cadr f)))
        (maphash (lambda (day seconds) (push (list day seconds nil) rows)) days)
        (+perf-analytics--bars (sort rows (lambda (a b) (string> (car a) (car b))))
                               (lambda (v) (format "%d s" v))))
      (insert "\n" (propertize "  The latest (RET opens the report):\n" 'face 'shadow))
      (dolist (f (seq-take recent 5))
        (let ((start (point)))
          (insert (format "  %s  %4d s  %s\n" (format-time-string "%F %R" (car f)) (cadr f)
                          (truncate-string-to-width
                           (or (nth 2 f) "no code of this configuration named") 90 nil nil "…")))
          (put-text-property start (point) '+perf-analytics-file (nth 3 f)))))
    (+perf-analytics--heading "Slow commands (7 days)")
    (if-let* ((slow (seq-take (plist-get data :slow) 10)))
        (+perf-analytics--bars
         (mapcar (pcase-lambda (`(,command ,n ,total ,worst ,_))
                   (list command total (format "%d× · worst %.1f s" n worst)))
                 slow)
         (lambda (v) (format "%.1f s" v)))
      (insert "  None.\n"))
    (+perf-analytics--heading "Largest buffers")
    (+perf-analytics--bars (mapcar (lambda (b) (list (car b) (cdr b) nil)) (plist-get buffers :largest))
                           (lambda (v) (format "%.1f MB" (/ v 1e6))))
    (insert (format "\n  %d leftover HTTP buffers; %d saved notes wait to be indexed.\n"
                    (plist-get buffers :http) (plist-get data :roam-pending)))
    (+perf-analytics--heading "Timers")
    (+perf-analytics--bars (mapcar (lambda (timer) (list (car timer) (cdr timer) nil))
                                   (seq-take timers 6))
                           (lambda (v) (format "%d" v)))
    (when-let* ((frequent (plist-get data :frequent-timers)))
      (insert "\n" (propertize "  Firing often:\n" 'face 'shadow))
      (pcase-dolist (`(,name ,seconds ,idle) (seq-take frequent 8))
        (insert (format "  %-44s %s\n" (truncate-string-to-width name 44 nil nil "…")
                        (if idle
                            (format "%.2g s after the last input, every time" seconds)
                          (format "every %.2g s" seconds))))))
    (+perf-analytics--heading "Processes")
    (if-let* ((processes (seq-filter #'cadr (plist-get data :process-list))))
        (progn
          (+perf-analytics--bars
           (mapcar (pcase-lambda (`(,name ,kb ,command)) (list name kb command))
                   (seq-take processes 8))
           #'+perf-analytics--gb)
          (insert (format "\n  %s in %d subprocesses with a process of their own.\n"
                          (+perf-analytics--gb (apply #'+ 0 (mapcar #'cadr processes)))
                          (length processes))))
      (insert "  None.\n"))
    (+perf-analytics--heading "Memory")
    (insert (format "  Emacs holds %s, with %s more swapped out.\n  The machine: %s of %s free, %s of %s swap in use.\n"
                    (+perf-analytics--gb (plist-get memory :rss))
                    (+perf-analytics--gb (plist-get memory :swapped))
                    (+perf-analytics--gb (plist-get memory :free))
                    (+perf-analytics--gb (plist-get memory :total))
                    (+perf-analytics--gb (and (plist-get memory :swap-total)
                                              (- (plist-get memory :swap-total)
                                                 (or (plist-get memory :swap-free) 0))))
                    (+perf-analytics--gb (plist-get memory :swap-total))))
    (when compiled
      (+perf-analytics--heading "This configuration's Lisp")
      (insert (format "  Compiled in memory: %d functions; %d wait for a package to load; %d refused.\n"
                      (nth 0 compiled) (nth 1 compiled) (nth 2 compiled))))
    (goto-char (point-min))))

(defvar-keymap +perf-analytics-mode-map
  :parent special-mode-map)

(define-derived-mode +perf-analytics-mode special-mode "Emacs Analytics"
  "Figures and suggestions about how Emacs itself is doing."
  :interactive nil)

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+perf-analytics-mode 'normal)))

(defun +perf-analytics-refresh ()
  "Read everything again and redraw, staying on the line."
  (interactive)
  (let ((line (line-number-at-pos)))
    (+perf-analytics--render)
    (forward-line (1- line))))

(defun +perf-analytics--suggestion-at-point ()
  "The suggestion at point, or an error."
  (or (get-text-property (point) '+perf-analytics-suggestion)
      (user-error "No suggestion on this line")))

(defun +perf-analytics/open ()
  "Open what the line names: a suggestion's command, report or buffer, or
a freeze's report."
  (interactive)
  (if-let* ((file (get-text-property (point) '+perf-analytics-file)))
      (find-file-other-window file)
    (let* ((suggestion (+perf-analytics--suggestion-at-point))
           (command (plist-get suggestion :command))
           (file (plist-get suggestion :file))
           (buffer (plist-get suggestion :buffer))
           (page (current-buffer)))
      (cond ((commandp command)
             (call-interactively command)
             (when (buffer-live-p page)
               (with-current-buffer page (+perf-analytics-refresh))))
            (file (find-file-other-window file))
            ((and buffer (get-buffer buffer)) (pop-to-buffer buffer))
            (buffer (user-error "The buffer %s is gone" (string-trim buffer)))
            (t (user-error "This suggestion has nothing to open"))))))

(defun +perf-analytics/dismiss ()
  "Hide the suggestion at point, for good (U brings all back)."
  (interactive)
  (let ((id (plist-get (+perf-analytics--suggestion-at-point) :id)))
    (+perf-analytics--dismissed-put (cons id (delete id (+perf-analytics--dismissed))))
    (+perf-analytics-refresh)))

(defun +perf-analytics/undismiss ()
  "Show every dismissed suggestion again."
  (interactive)
  (+perf-analytics--dismissed-put nil)
  (+perf-analytics-refresh))

(defun +perf-analytics--move (direction)
  "Go to the next (DIRECTION 1) or previous (-1) suggestion."
  (let ((pos (point)) found)
    (while (and (not found)
                (setq pos (if (> direction 0)
                              (next-single-property-change pos '+perf-analytics-suggestion)
                            (previous-single-property-change pos '+perf-analytics-suggestion))))
      (when (and (get-text-property pos '+perf-analytics-suggestion)
                 (or (= pos (point-min))
                     (not (eq (get-text-property (1- pos) '+perf-analytics-suggestion)
                              (get-text-property pos '+perf-analytics-suggestion)))))
        (setq found pos)))
    (if found (goto-char found) (message "No more suggestions"))))

(defun +perf-analytics/next-suggestion ()
  "Go to the next suggestion."
  (interactive)
  (+perf-analytics--move 1))

(defun +perf-analytics/previous-suggestion ()
  "Go to the previous suggestion."
  (interactive)
  (+perf-analytics--move -1))

(defun +perf-analytics/watch ()
  "Start or stop watching (`+perf-analytics-watch-mode') and redraw."
  (interactive)
  (+perf-analytics-watch-mode 'toggle)
  (message (if +perf-analytics-watch-mode
               "Watching: a note a minute.  Look again in half an hour (g r)."
             "Stopped watching; the notes stay until Emacs ends."))
  (when (derived-mode-p '+perf-analytics-mode) (+perf-analytics-refresh)))

(defun +perf-analytics/measure-lag ()
  "Measure the keystroke path for 30 s; an agent gets the result.
This is `+attention/lag': type where it lags while it measures."
  (interactive)
  (if (fboundp '+attention/lag) (call-interactively '+attention/lag)
    (user-error "The measurement (lisp/+attention.el) isn't loaded")))

(defun +perf-analytics/profile ()
  "Profile Emacs for 30 s; an agent gets the result.
This is `+attention/slow': do what is slow while it measures."
  (interactive)
  (if (fboundp '+attention/slow) (call-interactively '+attention/slow)
    (user-error "The measurement (lisp/+attention.el) isn't loaded")))

(defun +perf-analytics--digest ()
  "The page's figures and suggestions as plain text, for a question."
  (let ((data (or +perf-analytics--data (+perf-analytics-data))))
    (with-temp-buffer
      (insert (format "Emacs %s, running %s, %d collections taking %.0f s; %s held, %s swapped out; %d buffers; %d timers.\n\nSuggestions:\n"
                      emacs-version (+perf-analytics--hours (plist-get data :uptime))
                      (plist-get data :gc-count) (plist-get data :gc-seconds)
                      (+perf-analytics--gb (plist-get (plist-get data :memory) :rss))
                      (+perf-analytics--gb (plist-get (plist-get data :memory) :swapped))
                      (plist-get (plist-get data :buffers) :count)
                      (apply #'+ 0 (mapcar #'cdr (plist-get data :timers)))))
      (dolist (s (+perf-analytics-suggestions data))
        (insert (format "- (%d) %s  %s\n" (plist-get s :impact) (plist-get s :title)
                        (mapconcat #'identity (plist-get s :why) " "))))
      (buffer-string))))

(defun +perf-analytics/ask (question)
  "Ask an agent QUESTION about these figures; it may use its tools.
It is told where the freeze reports and the slow-command records are and
which Lisp gives the data, and to look for itself."
  (interactive (list (progn (autoload-do-load (symbol-function '+analytics-ask))
                            (+analytics-ask-read "Ask about how Emacs is doing: "))))
  (+analytics-ask
   :title "how the user's running Emacs is doing (garbage collection, freezes, slow commands, memory, buffers, timers)"
   :question question
   :buffer (current-buffer)
   :digest (+perf-analytics--digest)
   :sources (delq nil
                  (list (and (bound-and-true-p +perf-freeze-dir)
                             (cons "the freeze reports (freeze-DATE-TIME.txt: how long, what Emacs computed, this configuration's code in it, the backtraces)"
                                   (concat (file-name-as-directory +perf-freeze-dir) "freeze-*.txt")))
                        (and (bound-and-true-p +perf-slow-file)
                             (cons "the slow commands by day (Lisp data)" +perf-slow-file))
                        (and (bound-and-true-p doom-user-dir)
                             (cons "the code that records and suggests"
                                   (expand-file-name "lisp/+perf.el" doom-user-dir)))))
   :elisp '(("(+perf-analytics-data)" . "everything the page shows as a plist (large: take single keys with plist-get, such as :timers, :buffers, :memory, :notes)")
            ("(+perf-slow-rows 7)" . "the slow commands of 7 days: (COMMAND COUNT TOTAL WORST CULPRITS)")
            ("(+perf-analytics-suggestions (+perf-analytics-data))" . "the suggestions with their evidence"))))

;;;###autoload
(defun +perf/analytics ()
  "How Emacs itself is doing: garbage collection, freezes, slow commands,
buffers, timers and memory, with what to do about it, the most worth it
first."
  (interactive)
  (with-current-buffer (get-buffer-create "*emacs analytics*")
    (unless (derived-mode-p '+perf-analytics-mode) (+perf-analytics-mode))
    (pop-to-buffer (current-buffer))
    (+perf-analytics--render)))

(provide '+perf-analytics)
;;; +perf-analytics.el ends here
