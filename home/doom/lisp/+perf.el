;;; lisp/+perf.el --- Performance fixes, each found by measurement -*- lexical-binding: t; -*-
;;
;; Opening a remote /etc file on a NixOS host (e.g. /ssh:inari:/etc/hosts)
;; froze Emacs at 100% CPU.  /etc files there are symlinks into /nix/store,
;; and on `find-file-hook' doom-modeline asks projectile for the project root,
;; which lists every directory up the tree, so all of remote /nix/store
;; (~80k entries).  TRAMP's `file-name-all-completions' skeleton then merges
;; that listing with `seq-union', which is quadratic: 2.0 s for 8k entries,
;; 4x per doubling, minutes for the store.  Measured 2026-10-30 in `emacs -Q'
;; (seq 2.24 and Emacs 32's built-in seq alike); see JOURNAL.org.
;;
;; Two independent fixes:
;;  1. The store is immutable and never a project: projectile stops looking
;;     for a root inside it, so the listing never happens.
;;  2. `seq-union' on two lists with `equal' semantics runs in linear time,
;;     same result and order, so big remote directories complete quickly.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)

(defun +perf-nix-store-p (path)
  "Non-nil if PATH, local or remote, lies in /nix/store.  Never connects."
  (and path
       (string-prefix-p "/nix/store/"
                        (or (file-remote-p path 'localname) path))))

(defun +perf-projectile-skip-store-a (fn &optional dir)
  "Around `projectile-project-root' (FN): no root for DIR in the store.
DIR defaults to `default-directory'."
  (unless (+perf-nix-store-p (or dir default-directory))
    (funcall fn dir)))

(with-eval-after-load 'projectile
  (advice-add 'projectile-project-root :around #'+perf-projectile-skip-store-a))

(defconst +perf-seq-union-threshold 64
  "Below this combined length the generic `seq-union' is fast enough.")

(cl-defmethod seq-union ((sequence1 list) (sequence2 list) &optional testfn)
  "Linear-time `seq-union' for lists compared with `equal'.
Same result and order as the generic method: SEQUENCE1's elements without
duplicates, then SEQUENCE2's that are new."
  (if (or (not (memq testfn '(nil equal)))
          (< (+ (length sequence1) (length sequence2)) +perf-seq-union-threshold))
      (cl-call-next-method)
    (let ((seen (make-hash-table :test #'equal
                                 :size (+ (length sequence1) (length sequence2))))
          result)
      (dolist (seq (list sequence1 sequence2))
        (dolist (elt seq)
          (unless (gethash elt seen)
            (puthash elt t seen)
            (push elt result))))
      (nreverse result))))


;;;; eldoc's command list, in one pass

;; Loading eldoc registers its default commands with one
;; `eldoc-add-command-completions' call over ~34 prefixes, each scanning the
;; whole obarray (120k symbols here): 898 ms of every daemon start (measured
;; 2026-10-30).  One pass testing all prefixes gives the same set, ~11x
;; faster.  Falls back to the original for few names or when
;; `completion-regexp-list' would change `all-completions' results.

(declare-function eldoc-add-command "eldoc" (&rest cmds))

(defun +perf-eldoc-add-command-completions-a (fn &rest names)
  "Around `eldoc-add-command-completions' (FN): one obarray pass for NAMES."
  (if (or completion-regexp-list (< (length names) 3))
      (apply fn names)
    (let ((re (concat "\\`" (regexp-opt names)))
          (case-fold-search completion-ignore-case)
          cmds)
      (mapatoms (lambda (s)
                  (when (and (commandp s) (string-match-p re (symbol-name s)))
                    (push (symbol-name s) cmds))))
      (apply #'eldoc-add-command cmds))))

(advice-add 'eldoc-add-command-completions :around
            #'+perf-eldoc-add-command-completions-a)


;;;; Fewer, not shorter, garbage collections

;; One collection takes ~0.35 s (2026-12-04; 30 MB strings, 4.4 M vector
;; slots, 218 MB live heap), proportional to live data, not garbage.  gcmh
;; collects at idle after `gcmh-auto-idle-delay-factor' × last-GC-time
;; (factor 10 → 3.5 s), so every thinking pause freezes for 0.35 s.
;; Bigger thresholds = fewer collections: 256 MB during commands (was 64),
;; 128 MB at idle (was 16).  Peak RSS rises by ~300 MB; each GC is no
;; slower (mark phase walks only the fixed live set).
(defvar gcmh-low-cons-threshold)
(defvar gcmh-high-cons-threshold)
(with-eval-after-load 'gcmh
  (setq gcmh-low-cons-threshold  (* 128 1024 1024)
        gcmh-high-cons-threshold (* 256 1024 1024)))

;; That left the pause itself: gcmh collects a few seconds after *every*
;; command, however little was allocated since the last collection, so a
;; thinking pause of 4 s still ended in a freeze of 0.4 s (2026-12-24: 2178
;; collections in 17 h, one per 28 s, 20 % of the CPU samples).  A
;; collection costs the same whether it frees 2 MB or 200, and it only
;; hurts when the next key comes during it.  So: none at all while the
;; threshold is mostly unused, and the emptier it is, the longer Emacs must
;; have been idle (a long pause is less likely to end in the next half
;; second than a short one).  Nearly full, it collects after a short pause
;; as before, because the collection that comes at the threshold is in the
;; middle of a command for certain.
(defcustom +perf-idle-gc-min-fill 0.25
  "Share of `gcmh-high-cons-threshold' below which idle time collects nothing.
What was allocated since the last collection, as a part of the threshold."
  :type 'number :group 'convenience)

(defcustom +perf-idle-gc-wait '(60 . 4)
  "Seconds Emacs must be idle before it collects garbage: (EMPTY . FULL).
EMPTY holds when just `+perf-idle-gc-min-fill' of the threshold is used,
FULL from nine tenths on; between them the wait falls evenly."
  :type '(cons number number) :group 'convenience)

(defvar +perf--gc-base 0
  "`+perf-allocated' at the end of the last collection.")

(defvar +perf-idle-gc-counts (cons 0 0)
  "Idle collections since start: (DONE . PUT-OFF).")

(defun +perf-allocated ()
  "Bytes of Lisp data allocated since Emacs started, estimated.
From `memory-use-counts' and the size of each kind of object.  Within a
few percent of what the collector itself counts, except for very small
vectors (a quarter too low: their headers are not in the counts)."
  (pcase-let ((`(,conses ,floats ,cells ,symbols ,chars ,intervals ,strings)
               (memory-use-counts)))
    (+ (* 16 conses) (* 8 floats) (* 8 cells) (* 48 symbols)
       chars (* 56 intervals) (* 48 strings))))

(defun +perf--gc-note ()
  "Remember how much had been allocated when a collection ended."
  (setq +perf--gc-base (+perf-allocated)))
(add-hook 'post-gc-hook #'+perf--gc-note)

(defun +perf-allocated-since-gc ()
  "Bytes allocated since the last garbage collection, estimated."
  (max 0 (- (+perf-allocated) +perf--gc-base)))

(defun +perf-idle-gc-wait (fill)
  "Seconds of idleness an idle collection needs at FILL, or nil for none.
FILL is the used share of the threshold, see `+perf-idle-gc-min-fill'."
  (when (>= fill +perf-idle-gc-min-fill)
    (let* ((full 0.9)
           (way (if (>= +perf-idle-gc-min-fill full) 1.0
                  (min 1.0 (/ (- fill +perf-idle-gc-min-fill)
                              (- full +perf-idle-gc-min-fill))))))
      (+ (car +perf-idle-gc-wait)
         (* way (- (cdr +perf-idle-gc-wait) (car +perf-idle-gc-wait)))))))

(defvar gcmh-idle-timer)
(declare-function gcmh-idle-garbage-collect "ext:gcmh" ())

(defun +perf-idle-gc-when-worth-it-a (fn)
  "Around `gcmh-idle-garbage-collect' (FN): collect only when it is worth it.
Otherwise look again later.  The timer is gcmh's own, so the next command
cancels it and the count starts anew."
  (let* ((fill (/ (float (+perf-allocated-since-gc)) gcmh-high-cons-threshold))
         (wait (+perf-idle-gc-wait fill))
         (idle (float-time (or (current-idle-time) 0))))
    (if (and wait (>= idle wait))
        (progn (cl-incf (car +perf-idle-gc-counts))
               (funcall fn))
      (cl-incf (cdr +perf-idle-gc-counts))
      (when (timerp gcmh-idle-timer) (cancel-timer gcmh-idle-timer))
      (setq gcmh-idle-timer
            (run-with-timer (if wait (max 1 (min 10 (- wait idle))) 30)
                            nil #'gcmh-idle-garbage-collect)))))

(with-eval-after-load 'gcmh
  (advice-add 'gcmh-idle-garbage-collect :around #'+perf-idle-gc-when-worth-it-a))


;;;; Freeze recorder: the next long freeze diagnoses itself

;; Twice the session froze at 100% CPU for minutes (2026-10-30), with no way
;; to look inside while it lasted, and a later profiler report had already
;; consumed the evidence.  This keeps the CPU profiler sampling, resets its
;; log every minute while all is well, and when a 2 s timer finds it was
;; held up for more than `+perf-freeze-threshold' seconds, writes the log
;; (the freeze plus at most a minute before it) to `+perf-freeze-dir' and
;; says so.  Open a recording with M-x profiler-find-profile.

(require 'profiler)
(require 'ring)

(defvar +perf-freeze-threshold 20
  "Seconds without the timer running that count as a freeze.")

(defvar +perf-freeze-dir (expand-file-name "freezes/" (bound-and-true-p doom-cache-dir))
  "Where freeze profiles are written.")

(defvar +perf--freeze-last nil "When the freeze timer last ran.")
(defvar +perf--freeze-ticks 0)
(defvar +perf--freeze-timer nil)

(defun +perf-freeze-gap (now last)
  "Seconds NOW lags behind LAST beyond the 2 s period, if a freeze; else nil."
  (and last (> (- now last 2) +perf-freeze-threshold) (- now last 2)))

;; A CPU profile is blind to waits: the 07:37 freeze of 2026-10-30 held
;; Emacs for over 20 s with 1.8 s of samples, so it was blocked on a
;; process, the network or a file.  Each recording gets a .txt beside it:
;; the last commands (names only, never keys), the live subprocesses and
;; the echo area, which is what the wait was most likely about.

(defvar +perf--freeze-commands (make-ring 20)
  "Recent (TIME . COMMAND) pairs, newest first.")

(defun +perf--freeze-note-command-h ()
  (when (symbolp this-command)
    (ring-insert +perf--freeze-commands (cons (float-time) this-command))))

;; Which of the two it was took detective work every time: the 81 s freeze
;; of 2026-11-05 08:49 had 6.5 s of samples (waiting: ~150 sequential `gh'
;; calls listing /github/), the 37 s one at 18:55 was an emacsclient eval
;; sent by an agent.  So each report now says how much of the gap Emacs
;; spent computing (and collecting garbage), and which client evals ran
;; through it.

(defvar +perf--freeze-run nil "Emacs's CPU time and `gc-elapsed' at the last tick.")

(defvar +perf--client-evals (make-ring 10)
  "Recent emacsclient evals that took a second or more: (START END EXPR).")

(defvar +perf--client-eval-running nil "The client eval in progress: (START . EXPR).")

(defun +perf--client-eval-a (fn expr proc)
  "Note emacsclient evals that take a second or more (`server-eval-and-print')."
  (let ((start (float-time)))
    (setq +perf--client-eval-running (cons start expr))
    (unwind-protect (funcall fn expr proc)
      (setq +perf--client-eval-running nil)
      (when (>= (- (float-time) start) 1)
        (ring-insert +perf--client-evals (list start (float-time) expr))))))

(with-eval-after-load 'server
  (advice-add 'server-eval-and-print :around #'+perf--client-eval-a))

(defun +perf-freeze-verdict (gap cpu gc)
  "What a freeze of GAP seconds with CPU seconds of Emacs's time (GC of
them collecting garbage) was, as a line."
  (format "Emacs computed %.1f s of it (%.1f s collecting garbage): %s\n"
          cpu gc
          (if (< cpu (* 0.5 gap))
              "mostly waiting (a subprocess, the network, a file, a client)"
            "mostly computing (see the profile)")))

;; The /ssh: freeze of 2026-11-06 (132 s in TRAMP) had its cause, a sort in
;; lisp/+completion.el, cut off: profiles keep 16 frames, TRAMP filled them.
;; Deeper stacks, and the report names the functions of this config that
;; the samples ran through, the likeliest place to fix.

(defvar +perf-freeze-stack-depth 48
  "Frames kept per sample by the freeze recorder (Emacs's default is 16).")

(defvar +perf-own-code-regexp "/doom/lisp/\\|/home/doom/"
  "File names (`symbol-file') of the code `+perf-freeze-culprits' names.")

;; Which functions are this configuration's is asked for every symbol in
;; the samples.  `symbol-file' answers by walking all of `load-history'
;; (6 ms for a symbol defined in no file, such as `while', with 1900 files
;; loaded), and a minute of samples names hundreds of symbols: the lookup
;; took 0.4 to several seconds, after every slow command, and on
;; 2026-12-04 it was itself the freeze (21 and 36 s).  The set is now
;; read once from the entries of this configuration's files and kept
;; until another file is loaded.

(defvar +perf--own-functions nil
  "(HISTORY-HEAD REGEXP . TABLE): the functions defined in files matching
REGEXP, as of the `load-history' that began with HISTORY-HEAD.")

(defun +perf--own-functions ()
  "Hash table of the functions this configuration's files define."
  (if (and (eq (car +perf--own-functions) (car load-history))
           (equal (cadr +perf--own-functions) +perf-own-code-regexp))
      (cddr +perf--own-functions)
    (let ((table (make-hash-table :test #'eq)))
      (pcase-dolist (`(,file . ,elems) load-history)
        (when (and (stringp file) (string-match-p +perf-own-code-regexp file))
          (dolist (e elems)
            (when (eq (car-safe e) 'defun) (puthash (cdr e) t table)))))
      (setq +perf--own-functions
            (cons (car load-history) (cons +perf-own-code-regexp table)))
      table)))

(defun +perf-freeze-culprits (log &optional n)
  "This config's functions in LOG's samples, most first: up to N (3) of
\(FUNCTION . PERCENT), the share of samples running through it (5% or more)."
  (let ((total 0) (by (make-hash-table :test #'eq)) (own (+perf--own-functions)))
    (maphash
     (lambda (bt count)
       (cl-incf total count)
       (let (seen)
         (seq-doseq (f bt)
           (when (and (symbolp f) f (gethash f own) (not (memq f seen)))
             (push f seen)
             (cl-incf (gethash f by 0) count)))))
     log)
    (let (rows)
      (maphash (lambda (f c) (let ((pct (/ (* 100.0 c) (max total 1))))
                               (when (>= pct 5) (push (cons f pct) rows))))
               by)
      (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) (or n 3)))))

(defun +perf-freeze-context (gap &optional cpu gc culprits)
  "What Emacs was doing around a freeze of GAP seconds, as text.
CPU and GC: Emacs's processor and garbage collection seconds during it;
CULPRITS: this config's functions in the samples (`+perf-freeze-culprits')."
  (let* ((now (float-time))
         (from (- now gap 2))
         (evals (seq-filter (lambda (e) (> (nth 1 e) from))
                            (ring-elements +perf--client-evals))))
    (concat
     (format "Frozen for %.0f s, recovered %s\n" gap (format-time-string "%F %T"))
     (if cpu (+perf-freeze-verdict gap cpu (or gc 0)) "")
     (if culprits
         (concat "Your code in it: "
                 (mapconcat (lambda (c) (format "%s (%.0f%%)" (car c) (cdr c))) culprits ", ")
                 "\n")
       "")
     (if evals
         (concat "\nClient evals during it (emacsclient):\n"
                 (mapconcat (lambda (e)
                              (format "  %4.0f s  %s" (- (nth 1 e) (nth 0 e))
                                      (truncate-string-to-width
                                       (replace-regexp-in-string "[\n\t ]+" " " (nth 2 e)) 200 nil nil "…")))
                            evals "\n")
                 "\n")
       "")
     "\nLast commands (seconds ago):\n"
     (mapconcat (lambda (c) (format "  %6.0f  %s" (- now (car c)) (cdr c)))
                (ring-elements +perf--freeze-commands) "\n")
     "\n\nLive processes:\n"
     (mapconcat (lambda (p)
                  (format "  %s [%s] %s" (process-name p) (process-status p)
                          (string-join (ensure-list (process-command p)) " ")))
                (process-list) "\n")
     (format "\n\nEcho area: %s\n" (or (current-message) "")))))

;; A suspended laptop looks like a freeze to a wall-clock timer: on
;; 2026-11-03 the recorder reported "frozen for 208409 s" after a 58-hour
;; sleep.  The kernel counts completed suspends; a gap during which the
;; count changed was sleep, not Emacs.

(defvar +perf-suspend-count-file "/sys/power/suspend_stats/success"
  "Kernel counter of completed suspends; nil to treat every gap as a freeze.")

(defvar +perf--suspend-count nil "The suspend count at the last tick.")

(defun +perf--suspend-count ()
  "Completed suspends so far, or nil when unknown."
  (and +perf-suspend-count-file
       (ignore-errors
         (with-temp-buffer
           (insert-file-contents +perf-suspend-count-file)
           (string-to-number (buffer-string))))))

(defun +perf--cpu-log ()
  "The CPU profiler's samples so far (the profiler starts a new log), or nil.
Exporting them can fail (\"Stack overflow in equal\" on some object in a
sampled backtrace; seen on Emacs 32.0.50).  The C log is then never freed,
so every later export fails too: the recorder turns itself off, once, and
says so, instead of an error every 30 seconds.  A restart clears it."
  (condition-case err
      (profiler-cpu-log)
    (error
     (+perf-freeze-recorder-mode -1)
     (profiler-cpu-stop)
     (message "Freeze recorder off: Emacs can't read its CPU profile any more (%s); restarting Emacs clears it"
              (error-message-string err))
     nil)))

;; An open native menu stops everything but the menu (PGTK runs no timers
;; then), and looks like a freeze from here.  The echo area still shows the
;; unfinished click: "header-line mouse-1- (C-h for help)".

(defun +perf--freeze-menu-p (gap cpu echo)
  "Whether a gap of GAP seconds with CPU seconds of work was an open menu.
ECHO is what the echo area says."
  (and echo cpu (< cpu (* 0.2 gap))
       (string-match-p "\\(?:\\`\\| \\)\\(?:down-\\)?mouse-[0-9]-" echo)))

(defun +perf--freeze-tick ()
  (let* ((now (float-time))
         (run (cons (float-time (get-internal-run-time)) gc-elapsed))
         (suspends (+perf--suspend-count))
         (gap (and (or (null suspends) (eql suspends +perf--suspend-count))
                   (+perf-freeze-gap now +perf--freeze-last)))
         (last-run +perf--freeze-run))
    (setq +perf--freeze-last now
          +perf--freeze-run run
          +perf--suspend-count suspends
          +perf--freeze-ticks (1+ +perf--freeze-ticks))
    (unless (profiler-cpu-running-p) (profiler-cpu-start profiler-sampling-interval))
    (cond
     ((and gap (+perf--freeze-menu-p gap (and last-run (- (car run) (car last-run))) (current-message)))
      (message "A menu was open for %.0f s; nothing else runs in Emacs meanwhile" gap))
     (gap
      (let ((file (expand-file-name (format-time-string "freeze-%Y%m%d-%H%M%S.prof")
                                    +perf-freeze-dir)))
        (make-directory +perf-freeze-dir t)
        ;; `profiler-cpu-profile' wraps the variable that `profiler-stop' fills;
        ;; the live samples come from the function `profiler-cpu-log'.
        (let* ((log (+perf--cpu-log))
               (culprits (and log (ignore-errors (+perf-freeze-culprits log)))))
          ;; Before our own message replaces the echo area.
          (write-region (+perf-freeze-context gap
                                              (and last-run (- (car run) (car last-run)))
                                              (and last-run (- (cdr run) (cdr last-run)))
                                              culprits)
                        nil
                        (concat (file-name-sans-extension file) ".txt") nil 'silent)
          (when log
            (profiler-write-profile
             (profiler-make-profile :type 'cpu :timestamp (current-time) :log log)
             file))
          (message "Emacs was frozen for %.0f s%s; profile: %s" gap
                   (if culprits (format " in %s" (caar culprits)) "") file)
          (when (executable-find "notify-send")
            (call-process "notify-send" nil 0 nil "-a" "Emacs" "-u" "critical"
                          (format "Emacs was frozen for %.0f s" gap)
                          (format "%sProfile and context saved: %s (.txt)\nM-x profiler-find-profile"
                                  (if culprits (format "Your code in it: %s\n" (caar culprits)) "")
                                  (abbreviate-file-name file)))))))
     ;; Keep only the last minute or so, so a recording shows the freeze.
     ((zerop (% +perf--freeze-ticks 30))
      (+perf--cpu-log)))))

(define-minor-mode +perf-freeze-recorder-mode
  "Record a CPU profile of every freeze longer than `+perf-freeze-threshold'."
  :global t
  :group 'convenience
  (when +perf--freeze-timer (cancel-timer +perf--freeze-timer))
  (setq +perf--freeze-timer nil +perf--freeze-last nil)
  (remove-hook 'pre-command-hook #'+perf--freeze-note-command-h)
  (when +perf-freeze-recorder-mode
    (add-hook 'pre-command-hook #'+perf--freeze-note-command-h)
    ;; The depth is read when sampling starts: restart it if it was shallower.
    (when (< profiler-max-stack-depth +perf-freeze-stack-depth)
      (setq profiler-max-stack-depth +perf-freeze-stack-depth)
      (when (profiler-cpu-running-p)
        (profiler-cpu-stop)
        (ignore-errors (profiler-cpu-log))))   ; the old log keeps its depth until read
    (unless (profiler-cpu-running-p) (profiler-cpu-start profiler-sampling-interval))
    (setq +perf--freeze-timer (run-with-timer 2 2 #'+perf--freeze-tick))))

(unless noninteractive (+perf-freeze-recorder-mode 1))


;;;; Slow keystrokes: below a freeze, still felt

;; A command that takes 0.3 s is felt on every press but never reaches the
;; freeze threshold.  Each command taking `+perf-slow-threshold' or more
;; (and less than a freeze) is counted per day, with the config's functions
;; its CPU samples ran through (the freeze recorder's profiler, read right
;; after the command).  Commands that read more input (a prompt, y/n) are
;; left out: their time is yours, not Emacs's.  M-x +perf/slow-commands,
;; SPC h ! k: today's and the week's worst, by the time they cost.

(defvar +perf-slow-threshold 0.25 "Seconds a command takes to count as slow.")

(defvar +perf-slow-file (expand-file-name "slow-commands.eld" (bound-and-true-p doom-cache-dir))
  "Where slow commands are kept (30 days).")

(defvar +perf--slow nil
  "Hash (DAY . COMMAND) → (COUNT TOTAL WORST CULPRITS), CULPRITS an alist
FUNCTION → times named.")
(defvar +perf--slow-dirty nil)
(defvar +perf--command-start nil "(TIME . INPUT-EVENTS) when this command began.")
(defvar +perf--command-start-gc 0 "`gc-elapsed' when this command began.")

(defun +perf--slow-table ()
  (or +perf--slow
      (setq +perf--slow
            (let ((table (make-hash-table :test #'equal))
                  (cutoff (format-time-string "%F" (time-subtract nil (* 30 86400)))))
              (when (file-readable-p +perf-slow-file)
                (pcase-dolist (`(,key . ,val) (ignore-errors
                                                (with-temp-buffer
                                                  (insert-file-contents +perf-slow-file)
                                                  (read (current-buffer)))))
                  (unless (string< (car key) cutoff) (puthash key val table))))
              table))))

(defun +perf--slow-save ()
  (when +perf--slow-dirty
    (let (rows (print-length nil) (print-level nil))
      (maphash (lambda (k v) (push (cons k v) rows)) (+perf--slow-table))
      (make-directory (file-name-directory +perf-slow-file) t)
      (with-temp-file +perf-slow-file (prin1 rows (current-buffer))))
    (setq +perf--slow-dirty nil)))

(defun +perf-note-slow (command secs &optional culprits)
  "Count COMMAND as having taken SECS today, CULPRITS (functions) in it."
  (let* ((key (cons (format-time-string "%F") command))
         (e (or (gethash key (+perf--slow-table)) (list 0 0.0 0.0 nil))))
    (dolist (c culprits)
      (cl-incf (alist-get c (nth 3 e) 0)))
    (puthash key (list (1+ (nth 0 e)) (+ (nth 1 e) secs) (max (nth 2 e) secs) (nth 3 e))
             (+perf--slow-table))
    (setq +perf--slow-dirty t)))

;; The samples read at a slow command's end must be that command's.  They
;; used to be whatever had run since the recorder's last look, up to a
;; minute: a slow `find-file' was put down to the sorting of an earlier
;; completion, and most rows named the recorder itself.  So the samples
;; taken before a command are dropped when it starts (0.13 ms and about
;; 200 bytes with a short log).  A freeze loses nothing by it: its samples
;; come after the start of the command it happens in or follows.

(defun +perf--command-start-h ()
  (when (and +perf-freeze-recorder-mode (profiler-cpu-running-p))
    (+perf--cpu-log))
  (setq +perf--command-start (cons (float-time) num-nonmacro-input-events)
        +perf--command-start-gc gc-elapsed))

;; A garbage collection falls into whatever command is running when the
;; threshold is reached, and with a large heap it alone takes longer than
;; the slow threshold (0.3 to 0.6 s measured): a typed letter then stands in
;; the table as a slow command.  So the collector's part of the time is
;; looked at.  Where the command would not have been slow without it, the
;; collector is named in place of this configuration's functions (whatever
;; the samples say then is chance); where it took at least half, it is named
;; first.

(defun +perf--slow-culprits (secs gc sampled)
  "What a slow command of SECS is put down to: GC seconds of it were the
collector's, SAMPLED is a function returning this configuration's
functions in its CPU samples."
  (cond ((< (- secs gc) +perf-slow-threshold) (list 'garbage-collect))
        ((>= gc (/ secs 2.0)) (cons 'garbage-collect (funcall sampled)))
        (t (funcall sampled))))

(defun +perf--command-end-h ()
  (when-let* ((start +perf--command-start))
    (setq +perf--command-start nil)
    (let ((secs (- (float-time) (car start))))
      (when (and (>= secs +perf-slow-threshold)
                 (< secs +perf-freeze-threshold)
                 (symbolp this-command) this-command
                 (not executing-kbd-macro)
                 ;; It read no more input: the time was Emacs's.
                 (= num-nonmacro-input-events (cdr start)))
        (+perf-note-slow
         this-command secs
         (+perf--slow-culprits
          secs (max 0.0 (- gc-elapsed +perf--command-start-gc))
          (lambda ()
            (and +perf-freeze-recorder-mode
                 (when-let* ((log (+perf--cpu-log)))
                   (mapcar #'car (ignore-errors (+perf-freeze-culprits log 2))))))))))))

(defun +perf-slow-rows (days)
  "Slow commands of the last DAYS days, costliest first:
\(COMMAND COUNT TOTAL WORST CULPRITS), CULPRITS most named first."
  (let ((cutoff (format-time-string "%F" (time-subtract nil (* (1- days) 86400))))
        (by (make-hash-table :test #'eq)) rows)
    (maphash (lambda (k v)
               (unless (string< (car k) cutoff)
                 (let ((e (or (gethash (cdr k) by) (list 0 0.0 0.0 nil))))
                   (dolist (c (nth 3 v)) (cl-incf (alist-get (car c) (nth 3 e) 0) (cdr c)))
                   (puthash (cdr k) (list (+ (nth 0 e) (nth 0 v)) (+ (nth 1 e) (nth 1 v))
                                          (max (nth 2 e) (nth 2 v)) (nth 3 e))
                            by))))
             (+perf--slow-table))
    (maphash (lambda (cmd e)
               (push (list cmd (nth 0 e) (nth 1 e) (nth 2 e)
                           (mapcar #'car (sort (nth 3 e) (lambda (a b) (> (cdr a) (cdr b))))))
                     rows))
             by)
    (sort rows (lambda (a b) (> (nth 2 a) (nth 2 b))))))

;;;###autoload
(defun +perf/slow-commands ()
  "Commands that were slow (not frozen), today and this week, by the time
they cost; with the config's functions found in their CPU samples, or
`garbage-collect' where the time was the collector's."
  (interactive)
  (with-current-buffer (get-buffer-create "*slow commands*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (format "Commands taking %.2f s or more (and under a freeze), by the time they cost.\n"
                      +perf-slow-threshold))
      (pcase-dolist (`(,title . ,days) '(("Today" . 1) ("Last 7 days" . 7)))
        (insert "\n* " title "\n| cost | times | worst | command | in it |\n|-\n")
        (let ((rows (seq-take (+perf-slow-rows days) 15)))
          (if (null rows) (insert "| | | | nothing slow | |\n")
            (pcase-dolist (`(,cmd ,n ,total ,worst ,culprits) rows)
              (insert (format "| %.1f s | %d | %.2f s | %s | %s |\n" total n worst cmd
                              (mapconcat #'symbol-name (seq-take culprits 2) ", ")))))))
      (org-mode)
      (org-table-map-tables #'org-table-align t)
      (goto-char (point-min))
      (setq buffer-read-only t))
    (pop-to-buffer (current-buffer))))

(defvar +perf--slow-save-timer nil)

(define-minor-mode +perf-slow-recorder-mode
  "Count commands taking `+perf-slow-threshold' or more (M-x +perf/slow-commands)."
  :global t
  :group 'convenience
  (remove-hook 'pre-command-hook #'+perf--command-start-h)
  (remove-hook 'post-command-hook #'+perf--command-end-h)
  (remove-hook 'kill-emacs-hook #'+perf--slow-save)
  (when (timerp +perf--slow-save-timer) (cancel-timer +perf--slow-save-timer))
  (setq +perf--slow-save-timer nil)
  (when +perf-slow-recorder-mode
    (add-hook 'pre-command-hook #'+perf--command-start-h)
    (add-hook 'post-command-hook #'+perf--command-end-h)
    (add-hook 'kill-emacs-hook #'+perf--slow-save)
    (setq +perf--slow-save-timer (run-with-idle-timer 600 t #'+perf--slow-save))))

(unless noninteractive (+perf-slow-recorder-mode 1))

(declare-function org-table-map-tables "org-table" (fn &optional quietly))
(declare-function org-table-align "org-table" ())
(declare-function transient-get-suffix "transient" (prefix loc))

(with-eval-after-load '+attention
  (unless (ignore-errors (transient-get-suffix '+attention/menu "k"))
    (transient-append-suffix '+attention/menu "a"
      '("k" "slow keystrokes (today, this week)" +perf/slow-commands))))


;;;; pulsar resolves its command aliases once, not per buffer

;; `pulsar-mode' is buffer-local and turned on in every new buffer and after
;; every major-mode change; each time it calls
;; `pulsar-resolve-function-aliases', which scans the whole obarray twice
;; for aliases of ~110 commands: 50 ms in a fresh daemon, 209 ms after some
;; hours (freeze profile of 2026-10-30, opening *familiar*).  The result
;; only changes when code loads (new aliases) or the lists are replaced, so
;; it's computed again only then.

(defvar pulsar-pulse-functions)
(defvar pulsar-pulse-region-functions)

(defvar +perf--pulsar-resolved nil
  "(LOAD-HISTORY-LENGTH PULSE-FUNCTIONS REGION-FUNCTIONS) after the last run.")

(defun +perf-pulsar-resolve-once-a (fn)
  "Around `pulsar-resolve-function-aliases' (FN): skip when nothing changed."
  (unless (and +perf--pulsar-resolved
               (= (car +perf--pulsar-resolved) (length load-history))
               (eq (nth 1 +perf--pulsar-resolved) pulsar-pulse-functions)
               (eq (nth 2 +perf--pulsar-resolved) pulsar-pulse-region-functions))
    (funcall fn)
    (setq +perf--pulsar-resolved (list (length load-history)
                                       pulsar-pulse-functions
                                       pulsar-pulse-region-functions))))

(with-eval-after-load 'pulsar
  (advice-add 'pulsar-resolve-function-aliases :around #'+perf-pulsar-resolve-once-a))


;;;; What savehist writes of the kill ring

;; kill-ring-max is unlimited on purpose (config.el), and Doom persists the
;; kill ring.  On 2026-10-30 that made savehist 11.5 MB (doom doctor: "may
;; cause ... odd startup delays"): 8,950 entries, 109 of them over 10 k chars
;; holding 9.3 MB, the largest 3.2 MB; and 8 Claude API keys in plain text.
;; Only the saved copy is filtered; the live kill ring keeps everything.

(defvar +perf-savehist-max-kill 65536
  "Kill-ring entries longer than this many characters are not persisted.")

(defvar +perf-secret-regexp
  (concat "sk-ant-[a-z0-9]+-[A-Za-z0-9_-]\\{20,\\}"   ; Anthropic
          "\\|gh[pousr]_[A-Za-z0-9]\\{30,\\}\\|github_pat_[A-Za-z0-9_]\\{30,\\}"
          "\\|AKIA[0-9A-Z]\\{16\\}"                     ; AWS access key id
          "\\|xox[abprs]-[A-Za-z0-9-]\\{10,\\}"         ; Slack
          "\\|-----BEGIN [A-Z ]*PRIVATE KEY-----")
  "Kill-ring entries matching this are never written to disk.")

(defun +perf-persistable-kills (kills)
  "KILLS without entries too long or containing secrets."
  (seq-remove (lambda (s)
                (or (not (stringp s))
                    (> (length s) +perf-savehist-max-kill)
                    (let ((case-fold-search nil))
                      (string-match-p +perf-secret-regexp s))))
              kills))

(defvar savehist-minibuffer-history-variables)
(defvar savehist-additional-variables)

(defun +perf--without-secrets (items)
  "ITEMS without elements whose printed form contains a secret."
  (let ((case-fold-search nil))
    (seq-remove (lambda (x)
                  (string-match-p +perf-secret-regexp
                                  (if (stringp x) x (prin1-to-string x))))
                items)))

(defun +perf-savehist-filter-a (fn &rest args)
  "Around `savehist-save' (FN): persist filtered copies, never the live values.
Every list savehist writes (minibuffer histories, registers, ...) loses
elements containing secrets; the kill ring also loses huge entries."
  ;; `seq-uniq', not `delete-dups': `append' shares its last list, the live
  ;; `savehist-additional-variables', and `delete-dups' once dropped kill-ring
  ;; from it.  Entries may be (VAR . MAX-LENGTH).
  (let* ((vars (seq-filter (lambda (v) (and (not (eq v 'kill-ring))
                                           (boundp v) (listp (symbol-value v))))
                           (seq-uniq (mapcar (lambda (v) (if (consp v) (car v) v))
                                             (append (bound-and-true-p savehist-minibuffer-history-variables)
                                                     (bound-and-true-p savehist-additional-variables))))))
         (vals (mapcar (lambda (v)
                         (+perf--without-secrets (symbol-value v)))
                       vars)))
    ;; The kill ring also loses entries too long to persist.
    (let ((kill-ring (+perf-kills-to-persist (+perf--without-secrets (+perf-persistable-kills kill-ring)))))
      (cl-progv vars vals (apply fn args)))))
(advice-add 'savehist-save :around #'+perf-savehist-filter-a)



;;;; The kill ring's archive: never discarded, not loaded at startup

;; savehist reads the whole kill ring at startup (9,759 kills: 76 ms on
;; 2026-11-05, growing with every kill).  The newest `+perf-kill-keep' stay
;; there; older ones go, once each, into an append-only archive that only
;; SPC i Y reads (the live ring, then the archive, newest first).  Nothing
;; is discarded; M-y stays quick.

(defvar +perf-kill-keep 10000
  "Kills persisted in savehist; older ones go to `+perf-kill-archive-file'.")

(defvar +perf-kill-archive-file
  (expand-file-name "kill-archive.eld" (or (bound-and-true-p doom-data-dir) user-emacs-directory))
  "Kills too old for savehist, one printed string per line, oldest first.")

(defvar +perf--kill-archived nil "md5s of archived kills (loaded on first use).")

(defun +perf--kill-archive-read ()
  "Every archived kill, oldest first."
  (when (file-readable-p +perf-kill-archive-file)
    (with-temp-buffer
      (insert-file-contents +perf-kill-archive-file)
      (let (out)
        (goto-char (point-min))
        (condition-case nil (while t (push (read (current-buffer)) out)) (end-of-file nil))
        (nreverse out)))))

(defun +perf-kill-archive (kills)
  "Append KILLS (newest first) not yet archived to the archive."
  (unless +perf--kill-archived
    (setq +perf--kill-archived (make-hash-table :test #'equal))
    (dolist (k (+perf--kill-archive-read)) (puthash (md5 k) t +perf--kill-archived)))
  (let ((new (seq-remove (lambda (k) (gethash (md5 k) +perf--kill-archived)) (reverse kills))))
    (when new
      (make-directory (file-name-directory +perf-kill-archive-file) t)
      (with-temp-buffer
        (dolist (k new) (puthash (md5 k) t +perf--kill-archived) (prin1 (substring-no-properties k) (current-buffer)) (insert "\n"))
        (let ((coding-system-for-write 'utf-8-emacs)) (write-region nil nil +perf-kill-archive-file 'append 'silent))))
    (length new)))

(defun +perf-kills-to-persist (kills)
  "The newest `+perf-kill-keep' of KILLS; the rest archived on the way."
  (when (> (length kills) +perf-kill-keep)
    (+perf-kill-archive (nthcdr +perf-kill-keep kills)))
  (seq-take kills +perf-kill-keep))

(defun +kill/yank-archived ()
  "Yank any kill ever: the live ring, then the archive (newest first)."
  (interactive)
  (let* ((all (delete-dups (append (mapcar #'substring-no-properties kill-ring)
                                   (nreverse (+perf--kill-archive-read)))))
         (pick (completing-read (format "Yank (%d kills): " (length all))
                                (lambda (s p a) (if (eq a 'metadata) '(metadata (display-sort-function . identity))
                                                  (complete-with-action a all s p)))
                                nil t)))
    (insert pick)))

(map! :leader :desc "Yank from every kill (archive too)" "i Y" #'+kill/yank-archived)
;;;; doom-modeline in git worktrees: a glyph no font has

;; In a git worktree doom-modeline's vcs segment shows nf-cod-worktree,
;; U+EC7E: nerd-icons knows it, no released Nerd Font (3.4.0 included) has
;; it.  doom-modeline measures the right half with `string-pixel-width' on
;; every redisplay, and a glyph without a font sends Emacs through every
;; font each time: 175 ms per measure, ~4 a second idle in the Turm worktree
;; buffers (measured 2026-11-04; reported as input lag).  A codicon that
;; exists says the same: nf-cod-repo_forked, U+EA63, 0.04 ms.
(defvar +perf-modeline-icon-substitutes
  '(("nf-cod-worktree" . "nf-cod-repo_forked"))
  "Icon names doom-modeline asks for that no installed font has → stand-ins.")

(defun +perf-modeline-icon-a (args)
  "Swap icon names in ARGS of `doom-modeline-vcs-icon' for ones fonts have."
  (if-let* ((sub (cdr (assoc (car args) +perf-modeline-icon-substitutes))))
      (cons sub (cdr args))
    args))

(with-eval-after-load 'doom-modeline
  (advice-add 'doom-modeline-vcs-icon :filter-args #'+perf-modeline-icon-a))


;;;; Org inline images: cap width so the scaled surface is cached

;; Inline screenshots (1900×1016 PNGs) in a 915 px window cost 70.1%
;; self-time in redisplay_internal (11 k samples / 20 s, 2026-12-04):
;; the C display engine scales and composites the full-resolution image
;; on every scroll step.  With :width in the image spec, Emacs caches
;; the scaled surface; without it, the full image is re-scaled each
;; time.  (N) uses #+ATTR :width when set, else N pixels.

(defvar org-image-actual-width)
(with-eval-after-load 'org
  (setq org-image-actual-width '(800)))

;; The cap is no target: a small image (the screenshot of a notification,
;; 378 px wide) was blown up to 800, blurred, and on this Emacs (32.0.50,
;; pgtk) drawn wrong on top of it: only its own 378×267 px of the enlarged
;; picture appear, in a space of 800×566 that is not cleared.  That is
;; Emacs' fault and shows in emacs -Q too, with
;; (insert-image (create-image FILE nil nil :width 800)).  Here an image is
;; made smaller, never larger.

;; An Emacs built without a display (CI's) has no `image-size' at all.
(declare-function image-size "image.c" (spec &optional pixels frame))

(defun +perf-image-natural-width (file-or-data &optional data-p)
  "The width in pixels of the image FILE-OR-DATA as it is, or nil.
DATA-P: it is the image's data, not its file's name."
  (ignore-errors
    (car (image-size (create-image file-or-data nil data-p :scale 1) t))))

(defun +perf-image-no-upscale (width file-or-data &optional data-p)
  "WIDTH, or the image's own width when that is smaller.
WIDTH may be nil (no width asked for) and stays so."
  (if-let* (((numberp width))
            (natural (+perf-image-natural-width file-or-data data-p))
            ((< natural width)))
      natural
    width))

(defun +perf-org-inline-image-no-upscale-a (args)
  "Filter for `org--create-inline-image' ARGS (FILE WIDTH): never larger."
  (pcase-let ((`(,file ,width) args))
    (list file (if (and (stringp file) (not (file-remote-p file)) (file-readable-p file))
                   (+perf-image-no-upscale width file)
                 width))))

(with-eval-after-load 'ol
  (advice-add 'org--create-inline-image :filter-args #'+perf-org-inline-image-no-upscale-a))


;;;; agent-shell heartbeat: 2 Hz, not 10

;; The heartbeat timer (default 10 beats/s) animates the busy indicator
;; in the agent-shell header line.  Each tick the animation frame changes,
;; so `agent-shell--update-header-and-mode-line' sets `header-line-format'
;; to a new value, dirtying the window and triggering `redisplay_internal'
;; over all visible windows.  With 3 frames, mixed-pitch, ligatures,
;; org-indent and line numbers, each cycle costs tens of ms: measured
;; 72.9% self-time in redisplay_internal (14 k samples in 20 s while an
;; agent-shell buffer was visible and busy, 2026-12-04).
;;
;; 2 Hz keeps the animation visible and costs 5× fewer redraws.

(defun +perf-heartbeat-slower-a (fn &rest args)
  "Around `agent-shell-heartbeat-make' (FN, ARGS): 2 beats/s, not 10."
  (apply fn :beats-per-second 2 args))

(defvar +perf-heartbeat-beats-per-second 2
  "Beats per second for agent-shell heartbeats (default 10 is too fast).")

(with-eval-after-load 'agent-shell-heartbeat
  (advice-add 'agent-shell-heartbeat-make :around #'+perf-heartbeat-slower-a)
  ;; Patch heartbeat states already created before the advice: change both
  ;; the timer interval and the :beats-per-second the state stores (which
  ;; agent-shell-heartbeat-start reads when recreating the timer on each turn).
  ;; The heartbeat is an alist; setcdr its :beats-per-second cell directly.
  ;; agent-shell.el requires this file before its `defvar-local' of
  ;; `agent-shell--state', so on first load the variable is void: read it
  ;; only in buffers that hold it locally.
  (dolist (buf (buffer-list))
    (when-let* (((local-variable-p 'agent-shell--state buf))
                (state (buffer-local-value 'agent-shell--state buf))
                (hb (cdr (assq :heartbeat state)))
                (bps-cell (assq :beats-per-second hb)))
      (setcdr bps-cell +perf-heartbeat-beats-per-second)
      (when-let* ((tmr (cdr (assq :heartbeat-timer hb)))
                  ((timerp tmr)))
        (aset tmr 4 (/ 1.0 +perf-heartbeat-beats-per-second))))))


;;;; The first frame of the daemon

;; Profiled 2026-11-04 in a throwaway daemon: the first frame took 0.76 s
;; (a second one 0.43 s).  Of that, 104 ms were garbage collection while
;; the frame was built, and 57 ms Doom's dashboard looking up the keys of
;; its seven menu entries with `where-is-internal' over every keymap, on
;; every draw.  The theme (78 ms) and the display connection (93 ms) stay:
;; a daemon can't load a theme before it has a display.

(defvar gcmh-mode)
(defvar gcmh-high-cons-threshold)
(defvar +perf--gc-restore nil "The GC threshold to restore once idle after a new frame.")
(defun +perf-frame-without-gc-a (fn &rest args)
  "Build and show a frame (FN) before collecting garbage: at idle, after.
Binding the threshold around FN only moved the GC (104 ms grew to 254)
to just after, still before the frame was drawn."
  ;; Two frames within the second: the first one's value is the one to restore.
  (unless +perf--gc-restore
    (setq +perf--gc-restore (if (bound-and-true-p gcmh-mode) gcmh-high-cons-threshold gc-cons-threshold)
          gc-cons-threshold most-positive-fixnum)
    (run-with-idle-timer 1 nil (lambda ()
                                 (setq gc-cons-threshold +perf--gc-restore
                                       +perf--gc-restore nil))))
  (apply fn args))
(advice-add 'server-create-window-system-frame :around #'+perf-frame-without-gc-a)

(defvar +perf--where-is-cache (make-hash-table :test #'eq)
  "COMMAND → its first global key, for the dashboard menu.")

(defun +perf-dashboard-keys-once-a (fn &rest args)
  "Run the dashboard menu (FN) with its key lookups remembered."
  (let ((where-is (symbol-function 'where-is-internal)))
    (cl-letf (((symbol-function 'where-is-internal)
               (lambda (cmd &optional maps firstonly &rest rest)
                 ;; Only the slow one: all keymaps (MAPS nil).  The dashboard's
                 ;; own maps are small, and keymaps make poor hash keys.
                 (if (and firstonly (null maps) (symbolp cmd))
                     (with-memoization (gethash cmd +perf--where-is-cache)
                       (apply where-is cmd maps firstonly rest))
                   (apply where-is cmd maps firstonly rest)))))
      (apply fn args))))
(advice-add '+dashboard-widget-shortmenu :around #'+perf-dashboard-keys-once-a)
;; Bindings changed: look again.
(add-hook 'doom-after-reload-hook (lambda () (clrhash +perf--where-is-cache)))

(defvar +dashboard-menu-sections)
(defun +perf-dashboard-warm-h ()
  "Look the dashboard's keys up while the daemon waits for its first frame."
  (when (and (daemonp) (boundp '+dashboard-menu-sections))
    (run-with-idle-timer
     1 nil (lambda ()
             (dolist (section +dashboard-menu-sections)
               (let ((action (plist-get (cdr section) :action)))
                 (when (fboundp action)
                   (puthash action (where-is-internal action nil t) +perf--where-is-cache))))))))
(add-hook 'doom-after-init-hook #'+perf-dashboard-warm-h)


;;;; M-S-x (execute-extended-command-for-buffer) without the freeze

;; M-X offers the commands relevant to the buffer: marked for its modes, or
;; bound in its keymaps.  Emacs asks `where-is-internal' once per command
;; (11,099 of them): 7.7–9.9 s for one pass in an Org buffer, and vertico
;; filters again as you type, so the UI froze and the fans spun up.  Here
;; the keymaps are walked once per M-X into a table: 0.09 s, and the same
;; commands plus those bound through remaps (`[remap fill-paragraph]').

(defun +perf--bound-commands (map table seen &optional remap)
  "Put every command bound in keymap MAP (prefix maps too) into TABLE.
Under a remap, the remapped commands count as well."
  (when (and map (not (gethash map seen)))
    (puthash map t seen)
    (map-keymap
     (lambda (event def)
       (when (and remap (symbolp event) (commandp event)) (puthash event t table))
       (let ((def (pcase def
                    (`(menu-item ,_ ,cmd . ,_) cmd)
                    ((and `(,(pred stringp) . ,cmd) (guard (not (keymapp def)))) cmd)
                    (_ def))))
         (cond ((keymapp def)
                (+perf--bound-commands (if (symbolp def) (symbol-function def) def)
                                       table seen (eq event 'remap)))
               ((and (symbolp def) (commandp def)) (puthash def t table)))))
     map)))

(defun +perf-command-for-buffer-a ()
  "Override `command-completion--command-for-this-buffer-function'."
  (let ((bound (make-hash-table :test #'eq))
        (seen (make-hash-table :test #'eq)))
    (dolist (map (nconc (and (current-local-map) (list (current-local-map)))
                        (mapcar #'cdr (seq-filter (lambda (e) (symbol-value (car e)))
                                                  minor-mode-map-alist))))
      (+perf--bound-commands map bound seen))
    (lambda (symbol buffer)
      (or (command-completion-using-modes-p symbol buffer)
          (and (gethash symbol bound)
               (or (null (get symbol 'completion-predicate))
                   (funcall (get symbol 'completion-predicate) symbol buffer)))))))
(advice-add 'command-completion--command-for-this-buffer-function
            :override #'+perf-command-for-buffer-a)

;;;; Undo history: written when idle, not inside every save
;;
;; Saving vault/backlog.org (90 KB) took 0.6 s.  The disk write was 3 ms;
;; undo-tree rewriting the file's whole undo history (360 KB of zstd,
;; through a zstd process) took 0.2 s of it, at every save, and
;; well-formed checking again what it had just checked most of the rest
;; (fixed in well-formed.el).  Here the history is written a second after
;; the save, once Emacs is idle, and only if the buffer still matches the
;; file: undo-tree stores a hash of the text and drops a history whose
;; hash doesn't match the file when it is loaded.  Changed again before
;; then: the next save writes it.  Killing the buffer or Emacs writes a
;; pending one at once.
(declare-function undo-tree-save-history-from-hook "ext:undo-tree" ())

(defvar-local +perf--undo-save-timer nil "This buffer's pending history write.")
(defvar +perf--undo-save-direct nil "Non-nil: write the history now.")

(defun +perf--undo-save-now (buffer)
  "Write BUFFER's undo history if it still matches its file."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (when (timerp +perf--undo-save-timer) (cancel-timer +perf--undo-save-timer))
      (setq +perf--undo-save-timer nil)
      (unless (buffer-modified-p)
        (let ((+perf--undo-save-direct t))
          (undo-tree-save-history-from-hook))))))


(defun +perf-undo-save-later-a (fn)
  "Around `undo-tree-save-history-from-hook' (FN): write it when idle.
Returns nil like FN, so the file itself is still written."
  (if +perf--undo-save-direct
      (funcall fn)
    (when (timerp +perf--undo-save-timer) (cancel-timer +perf--undo-save-timer))
    (setq +perf--undo-save-timer
          (run-with-idle-timer 1 nil #'+perf--undo-save-now (current-buffer)))
    nil))

(defun +perf-undo-save-pending-h ()
  "Write this buffer's pending undo history (it is being killed)."
  (when (timerp +perf--undo-save-timer)
    (+perf--undo-save-now (current-buffer))))

(defun +perf-undo-save-all-pending-h ()
  "Write every pending undo history (Emacs is exiting)."
  (dolist (buffer (buffer-list))
    (when (timerp (buffer-local-value '+perf--undo-save-timer buffer))
      (+perf--undo-save-now buffer))))

(with-eval-after-load 'undo-tree
  (advice-add 'undo-tree-save-history-from-hook :around #'+perf-undo-save-later-a)
  (add-hook 'kill-buffer-hook #'+perf-undo-save-pending-h)
  (add-hook 'kill-emacs-hook #'+perf-undo-save-all-pending-h))


;;;; This configuration's Lisp, compiled in memory

;; The files under lisp/ are loaded as source (`load!' from the checkout),
;; so every function in them ran interpreted: the prompts page took 10.6 s
;; where the same code compiled takes 2.3 s (2026-12-24, 90 of its 91
;; functions interpreted).  Compiled files beside the sources would be the
;; usual answer and the wrong one here: the sources are edited and loaded
;; into the running Emacs all day, and a stale .elc silently wins at the
;; next start.  So nothing is written: when Emacs is idle, the interpreted
;; functions that came from these files are compiled where they are.  One
;; evaluated again later (a live patch) is interpreted again, and compiled
;; again at the next pause.
;;
;; A function is left as it is when it calls something not defined yet: that
;; may be a macro of a package not loaded so far, which the interpreter
;; expands when the call is reached and the compiler would turn into a call
;; of a function.  It is tried again when more has been loaded.  Functions
;; instrumented for edebug are left alone, and advised ones (what the
;; symbol holds then is the advice).

(require 'bytecomp)

(defcustom +perf-compile-interpreted t
  "Whether this configuration's interpreted functions are compiled at idle."
  :type 'boolean :group 'convenience)

(defcustom +perf-compile-roots nil
  "Directories whose Lisp is compiled in memory, besides the Doom user directory.
A function counts when the file that defined it (`load-history') lies in
one of them; the directory `lisp' is also taken by its true name, since
files loaded into the running Emacs come from the checkout."
  :type '(repeat directory) :group 'convenience)

(defvar +perf-compile-counts (list 0 0 0)
  "Since start: functions (COMPILED PUT-OFF FAILED) by `+perf-compile-some'.")

(defvar +perf-compile--refused (make-hash-table :test #'eq)
  "Symbol → (DEFINITION . LOADS): not compiled as that definition.
LOADS is how long `load-history' was then; nil when compiling failed for
good.  Tried again once more has been loaded or it is defined anew.")

(defvar +perf-compile--timer nil "The idle timer of `+perf-compile-idle'.")

(defvar doom-user-dir)

(defun +perf-compile--roots ()
  "The directories whose functions are compiled in memory, as true names."
  (let ((user (and (boundp 'doom-user-dir) doom-user-dir)))
    (delete-dups
     (mapcar (lambda (dir) (file-name-as-directory (file-truename dir)))
             (append (and user (list user (expand-file-name "lisp" user)))
                     +perf-compile-roots)))))

(defun +perf-compile--definition (symbol)
  "SYMBOL's interpreted function, if it has one and may be compiled.
Of a macro, the function that expands it."
  (and (fboundp 'interpreted-function-p)
       (fboundp symbol)
       (not (get symbol 'edebug))
       (let* ((def (symbol-function symbol))
              (fn (if (eq (car-safe def) 'macro) (cdr def) def)))
         (and (interpreted-function-p fn) fn))))

(defvar +perf-compile--dirs (make-hash-table :test #'equal)
  "Directory of a loaded file → whether it lies in one of the roots.
Kept between scans: finding it out is a system call per directory.")

(defvar +perf-compile--queue nil
  "The symbols still to look at in this round of `+perf-compile-some'.")

(defun +perf-compile--candidates ()
  "The symbols with an interpreted function from one of the roots."
  (let ((roots (+perf-compile--roots))
        (names +perf-compile--dirs)
        found)
    (dolist (entry load-history)
      (when (and (stringp (car entry))
                 (let ((known (gethash (file-name-directory (car entry)) names 'unknown)))
                   (when (eq known 'unknown)
                     ;; The true name of a directory, once: a file name per
                     ;; entry would be a system call for each of thousands.
                     (let ((dir (file-name-as-directory
                                 (file-truename (file-name-directory (car entry))))))
                       (setq known (and (seq-some (lambda (root) (string-prefix-p root dir))
                                                  roots)
                                        t))
                       (puthash (file-name-directory (car entry)) known names)))
                   known))
        (dolist (item (cdr entry))
          (when (and (memq (car-safe item) '(defun macro))
                     (+perf-compile--definition (cdr item)))
            (push (cdr item) found)))))
    (delete-dups found)))

(defun +perf-compile--try (symbol)
  "Compile SYMBOL's interpreted function in memory.
Return `compiled'; `put-off' when it calls something not defined yet;
`failed' when the compiler gave up; nil when there is nothing to do."
  (when-let* ((fn (+perf-compile--definition symbol)))
    (let ((refused (gethash symbol +perf-compile--refused)))
      (unless (and refused (eq (car refused) fn)
                   (or (null (cdr refused))
                       (= (cdr refused) (length load-history))))
        (let* ((byte-compile-unresolved-functions nil)
               (byte-compile-warnings '(callargs unresolved))
               (byte-compile-log-warning-function #'ignore)
               ;; What the compiler refuses outright it reports in its log
               ;; and shows that: a hidden log, and no window for it.
               (byte-compile-log-buffer " *+perf-compile-log*")
               (display-buffer-overriding-action
                '(display-buffer-no-window (allow-no-window . t)))
               (byte-compile-verbose nil)
               (inhibit-message t)
               (compiled (condition-case nil (byte-compile fn) (error nil))))
          (cond
           ((not (compiled-function-p compiled))
            (puthash symbol (cons fn nil) +perf-compile--refused)
            (cl-incf (nth 2 +perf-compile-counts))
            'failed)
           (byte-compile-unresolved-functions
            (puthash symbol (cons fn (length load-history)) +perf-compile--refused)
            (cl-incf (nth 1 +perf-compile-counts))
            'put-off)
           ;; Defined anew while it was compiled (a timer, a process filter)?
           ((not (eq fn (+perf-compile--definition symbol))) nil)
           (t
            (remhash symbol +perf-compile--refused)
            (fset symbol (if (eq (car-safe (symbol-function symbol)) 'macro)
                             (cons 'macro compiled)
                           compiled))
            (cl-incf (car +perf-compile-counts))
            'compiled)))))))

(defun +perf-compile-some (&optional seconds)
  "Compile interpreted functions of this configuration for SECONDS (0.05).
Return how many of this round are still to look at."
  ;; The list is made once a round and worked off over the slices: making
  ;; it takes longer than a slice in a long-lived Emacs, and a slice that
  ;; started with it never got to compile anything.
  (unless +perf-compile--queue
    (setq +perf-compile--queue (+perf-compile--candidates)))
  (let ((until (+ (float-time) (or seconds 0.05)))
        (worked nil))
    (while (and +perf-compile--queue
                (or (not worked) (< (float-time) until)))
      (setq worked t)
      (+perf-compile--try (pop +perf-compile--queue)))
    (length +perf-compile--queue)))

(defun +perf-compile-idle ()
  "At idle: compile what is interpreted, a slice at a time while Emacs stays idle."
  (when (and +perf-compile-interpreted (not (input-pending-p)))
    (when (> (+perf-compile-some) 0)
      (run-with-idle-timer 0.2 nil #'+perf-compile-idle))))

(defun +perf/compile-now ()
  "Compile this configuration's interpreted functions now; say what was done."
  (interactive)
  (let ((before (copy-sequence +perf-compile-counts)))
    (while (> (+perf-compile-some 1.0) 0))
    (message "%d compiled, %d wait for something not loaded yet, %d the compiler gave up on"
             (- (car +perf-compile-counts) (car before))
             (- (nth 1 +perf-compile-counts) (nth 1 before))
             (- (nth 2 +perf-compile-counts) (nth 2 before)))))

(when (and (not noninteractive) (fboundp 'interpreted-function-p))
  (when (timerp +perf-compile--timer) (cancel-timer +perf-compile--timer))
  ;; After a pause of 3 s: a slice is 50 ms and gives way to a key, and
  ;; someone at work is rarely idle for much longer than that.
  (setq +perf-compile--timer (run-with-idle-timer 3 t #'+perf-compile-idle)))

;; The page that puts all of this side by side, with what to do about it.
(when (bound-and-true-p doom-user-dir)
  (autoload '+perf/analytics (expand-file-name "lisp/+perf-analytics" doom-user-dir) nil t)
  (autoload '+perf-analytics-watch-mode (expand-file-name "lisp/+perf-analytics" doom-user-dir) nil t))

(provide '+perf)
;;; +perf.el ends here
