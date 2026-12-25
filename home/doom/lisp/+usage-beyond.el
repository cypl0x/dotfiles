;;; lisp/+usage-beyond.el --- What you do outside Emacs, for suggestions -*- lexical-binding: t; -*-
;;
;; +usage counts what you do in Emacs.  This reads what you do around it,
;; from what already records it, and records what nothing did (Hyprland):
;;
;;   shell     Atuin's history (read only): programs, repeated long
;;             commands, what fails, directories, nix and git
;;   desktop   Hyprland: which window has focus, for how long, which
;;             switches you repeat, workspace changes; recorded here from
;;             Hyprland's event socket while +usage-mode is on
;;   browser   Firefox's history: visits per site (domains only, never
;;             addresses or titles)
;;   AI        your prompts: to Claude Code (typed ones, of every machine:
;;             the prompts page's), Codex (~/.codex) and familiar (Emacs):
;;             how many, where, how they start, the ones you repeat
;;   tmux      its sessions and windows, when it runs
;;
;;   M-x +usage/beyond               the page: `b' on the usage page
;;                                   (drawn by +usage-beyond-view.el)
;;   M-x +usage/suggest-everywhere   suggestions per category, and
;;                                   workflows across tools
;;   +usage/suggest and +usage/tip   see the same summary
;;
;; Read on demand, local.  Only what a report or a suggestion shows leaves
;; Emacs, and only when you ask the model (the summary, not the data), with
;; what looks like a password, token or key in it replaced (`+redact').
;; The summary is read in a child Emacs, never in the one you work in.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar +usage-mode)
(defvar +usage-evidence-functions)
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +usage/analytics "+usage-analytics" (&optional view))
(unless (fboundp '+analytics-ask)
  (autoload '+analytics-ask
    (expand-file-name "+analytics-ask"
                      (file-name-directory (or load-file-name buffer-file-name default-directory)))))

(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+redact (expand-file-name "+redact" directory))
    (require '+prompt-sessions (expand-file-name "+prompt-sessions" directory))))

(defvar +usage-beyond-days 30 "Days read back.")

(defconst +usage-beyond-all-days 36500 "`+usage-beyond-days' for everything there is.")

(defvar +usage-beyond-sources '(shell desktop browser ai tmux)
  "Categories read; drop one to leave it out of reports and suggestions.")

(defun +usage-beyond--since ()
  "When the range `+usage-beyond-days' begins, in seconds."
  (max 0 (- (float-time) (* 86400 +usage-beyond-days))))

(defun +usage-beyond--range ()
  "The range in words."
  (if (>= +usage-beyond-days +usage-beyond-all-days) "all time" (format "last %d days" +usage-beyond-days)))

;;;###autoload
(defun +usage/beyond ()
  "What you do outside Emacs, on the usage page (b there: Emacs again)."
  (interactive)
  (+usage/analytics 'outside))

(defun +usage-beyond--top (table n)
  "The N largest entries of hash TABLE: ((KEY . COUNT) …)."
  (let (rows)
    (maphash (lambda (k v) (push (cons k v) rows)) table)
    (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) n)))

;;;; Shell: Atuin

(defvar +usage-beyond-atuin-db (expand-file-name "~/.local/share/atuin/history.db"))

(defun +usage-beyond--atuin-rows ()
  "Atuin's commands of the last `+usage-beyond-days' days.
Each is (COMMAND EXIT SECONDS CWD TIME)."
  (when (and (file-readable-p +usage-beyond-atuin-db) (sqlite-available-p))
    (let ((db (sqlite-open +usage-beyond-atuin-db)))
      (unwind-protect
          (sqlite-select db "SELECT command, exit, duration / 1e9, cwd, timestamp / 1e9 FROM history
                             WHERE deleted_at IS NULL AND timestamp > ? ORDER BY timestamp"
                         (list (* (+usage-beyond--since) 1e9)))
        (sqlite-close db)))))

(defun +usage-beyond--program (command)
  "The program COMMAND runs (after sudo, env assignments, command)."
  (let ((words (split-string command)))
    (while (and words (or (member (car words) '("sudo" "command" "time" "nohup" "exec"))
                          (string-match-p "\\`[A-Z_]+=" (car words))))
      (pop words))
    (and words (file-name-nondirectory (car words)))))

(defun +usage-beyond--command-key (command)
  "COMMAND as counted: home as ~, `\\#' as `#', runs of space as one.
So \"/home/me/bin/x  sync\" and \"~/bin/x sync\" count as one command."
  (let ((home (regexp-quote (directory-file-name (expand-file-name "~")))))
    (string-trim
     (replace-regexp-in-string
      "[ \t\n]+" " "
      (string-replace "\\#" "#"
                      (replace-regexp-in-string
                       (concat "\\(?:\\`\\|[ =:]\\)\\(" home "\\)\\(?:/\\| \\|\\'\\)")
                       "~" command nil nil 1))))))

(defun +usage-beyond--listed (table n &optional least)
  "The N largest entries of TABLE that have LEAST or more: ((KEY . COUNT) …)."
  (seq-filter (lambda (row) (>= (cdr row) (or least 1))) (+usage-beyond--top table n)))

(defun +usage-beyond--count-time (time days grid)
  "Count TIME in DAYS, a hash of day to count, and in GRID, 168 weekday hours."
  (let ((decoded (decode-time time)))
    (cl-incf (gethash (format-time-string "%F" time) days 0))
    (cl-incf (aref grid (+ (* 24 (mod (1- (nth 6 decoded)) 7)) (nth 2 decoded))))))

(defun +usage-beyond--by-day (days)
  "The hash DAYS as ((DAY . VALUE) …), the oldest first."
  (sort (+usage-beyond--top days most-positive-fixnum) (lambda (a b) (string< (car a) (car b)))))

(defun +usage-beyond-shell-data (&optional rows)
  "What ROWS (default: Atuin's) say about the shell, a plist, or nil."
  (when-let* ((rows (or rows (+usage-beyond--atuin-rows))))
    (cl-flet ((table () (make-hash-table :test #'equal)))
      (let ((programs (table)) (fails (table)) (failed (table)) (long (table)) (dirs (table)) (git (table))
            (nix (table)) (by-day (table)) (grid (make-vector 168 0)) (nix-time 0.0) (cds 0)
            (days (max 1 (/ (- (float-time) (nth 4 (car rows))) 86400.0))))
        (pcase-dolist (`(,cmd ,exit ,secs ,cwd ,time) rows)
          (let ((prog (+usage-beyond--program cmd))
                (key (+usage-beyond--command-key cmd)))
            (+usage-beyond--count-time time by-day grid)
            (when prog
              ;; Leaving a shell isn't using a program.
              (unless (member prog '("exit" "logout"))
                (cl-incf (gethash prog programs 0)))
              ;; 130: C-c.  A session (ssh, a shell, an editor) ends with the status of
              ;; whatever ran last in it: not a failure of its own.
              (when (and (integerp exit) (/= exit 0) (/= exit 130)
                         (not (member prog '("exit" "logout" "ssh" "mosh" "tmux" "emacs" "nvim" "vim" "zsh" "bash" "claude")))
                         (not (string-match-p "\\`nix \\(?:develop\\|shell\\|run\\)" cmd)))
                (cl-incf (gethash prog fails 0))
                (cl-incf (gethash key failed 0)))
              (when (>= (length key) 25) (cl-incf (gethash key long 0)))
              (cl-incf (gethash (abbreviate-file-name (or cwd "?")) dirs 0))
              (when (member prog '("cd" "z" "zi")) (cl-incf cds))
              (when (equal prog "git")
                (cl-incf (gethash (or (cadr (split-string cmd)) "") git 0)))
              ;; Without the assignments before it (NIXPKGS_ALLOW_UNFREE=1 nix run …).
              (setq cmd (replace-regexp-in-string "\\`\\(?:[A-Z_]+=[^ ]* +\\|sudo +\\|time +\\)+" "" cmd))
              (when (member prog '("nix" "nrs" "nrsi" "nixos-rebuild" "home-manager" "nix-shell" "nix-build"))
                (let ((sub (string-join (seq-take (split-string cmd) (if (equal prog "nix") 2 1)) " ")))
                  (cl-incf (gethash sub nix 0))
                  ;; Waiting: builds and switches, not the shells nix opens.
                  (unless (string-match-p "\\`nix \\(?:develop\\|shell\\|run\\)" cmd)
                    (cl-incf nix-time (max 0 (or secs 0)))))))))
        (list :count (length rows) :days days
              :failed (apply #'+ (hash-table-values fails))
              :programs (mapcar (lambda (p) (list (car p) (cdr p) (gethash (car p) fails 0)))
                                (+usage-beyond--top programs 15))
              :long (+usage-beyond--listed long 10 3) :failing (+usage-beyond--top failed 8)
              :cds cds :dirs (+usage-beyond--top dirs 8) :git (+usage-beyond--top git 10)
              :nix (+usage-beyond--top nix 8) :nix-seconds nix-time
              :by-day (+usage-beyond--by-day by-day) :grid grid)))))

(defun +usage-beyond-shell (&optional rows)
  "The shell summary (Org), from ROWS (default: Atuin's)."
  (+usage-beyond--shell-text (+usage-beyond-shell-data rows)))

(defun +usage-beyond--shell-text (data)
  "DATA, see `+usage-beyond-shell-data', as Org; nil without any."
  (when data
    (cl-flet ((commands (rows)
                (mapconcat (lambda (c) (format "- ×%d  %s" (cdr c) (truncate-string-to-width (car c) 110 nil nil "…")))
                           rows "\n"))
              (inline (rows) (mapconcat (lambda (r) (format "%s ×%d" (car r) (cdr r))) rows ", ")))
      (concat
       (format "* Shell (Atuin, %d commands in %d days, %.0f a day)\n" (plist-get data :count)
               (round (plist-get data :days)) (/ (plist-get data :count) (plist-get data :days)))
       "Programs, most used (failures: exit ≠ 0, not C-c):\n"
       (mapconcat (pcase-lambda (`(,program ,n ,failed))
                    (format "- %s ×%d%s" program n
                            (if (> failed 0) (format ", failed ×%d (%d%%)" failed (/ (* 100 failed) n)) "")))
                  (plist-get data :programs) "\n")
       "\nLong commands typed again and again (alias or script candidates):\n" (commands (plist-get data :long))
       "\nCommands that failed most:\n" (commands (plist-get data :failing))
       (format "\nDirectories worked in most (cd/z ×%d):\n" (plist-get data :cds))
       (mapconcat (lambda (d) (format "- %s ×%d" (car d) (cdr d))) (plist-get data :dirs) "\n")
       "\ngit: " (inline (plist-get data :git))
       (format "\nnix (%.0f min waited for builds and switches): " (/ (plist-get data :nix-seconds) 60))
       (inline (plist-get data :nix)) "\n"))))

;;;; Desktop: Hyprland's events, recorded

(defvar +usage-beyond-desktop-directory (locate-user-emacs-file "usage-desktop/")
  "Where the desktop is recorded, one file a day.")

(defvar +usage-beyond--desktop (list :focus nil :time nil :switch nil :workspace 0 :back 0)
  "Today's desktop counts not yet saved (alists, merged into the day's file).")
(defvar +usage-beyond--current nil "The focused window's class, and since when: (CLASS . TIME).")
(defvar +usage-beyond--previous nil "The class before it, and when it lost focus: (CLASS . TIME).")
(defvar +usage-beyond--hypr nil "The connection to Hyprland's event socket.")
(defvar +usage-beyond--partial "" "An event line not complete yet.")

(defconst +usage-beyond-away 7200
  "Seconds a window counts at most without a change to another one.
More is a night or a walk, with the screen locked or the lid closed.")

(defun +usage-beyond--bump (key item n)
  "Add N to ITEM under KEY in today's counts."
  (let ((alist (plist-get +usage-beyond--desktop key)))
    (setf (alist-get item alist 0 nil #'equal) (+ n (alist-get item alist 0 nil #'equal)))
    (setq +usage-beyond--desktop (plist-put +usage-beyond--desktop key alist))))

(defun +usage-beyond-desktop-event (line &optional now)
  "Count Hyprland event LINE (at NOW)."
  (let ((now (or now (float-time))))
    (cond
     ((string-match "\\`activewindow>>\\([^,]*\\)," line)
      (let ((class (match-string 1 line)))
        (unless (or (string-empty-p class) (equal class (car +usage-beyond--current)))
          (when-let* ((cur +usage-beyond--current))
            (+usage-beyond--bump :time (car cur) (min +usage-beyond-away (- now (cdr cur))))
            (+usage-beyond--bump :switch (cons (car cur) class) 1)
            ;; Back within 10 s to where you were: a glance, often a lookup.
            (when (and +usage-beyond--previous (equal (car +usage-beyond--previous) class)
                       (< (- now (cdr cur)) 10))
              (setq +usage-beyond--desktop
                    (plist-put +usage-beyond--desktop :back (1+ (plist-get +usage-beyond--desktop :back)))))
            (setq +usage-beyond--previous (cons (car cur) now)))
          (+usage-beyond--bump :focus class 1)
          (setq +usage-beyond--current (cons class now)))))
     ((string-match-p "\\`workspace>>" line)
      (setq +usage-beyond--desktop
            (plist-put +usage-beyond--desktop :workspace (1+ (plist-get +usage-beyond--desktop :workspace))))))))

(defun +usage-beyond--hypr-filter (_proc text)
  (let ((lines (split-string (concat +usage-beyond--partial text) "\n")))
    (setq +usage-beyond--partial (car (last lines)))
    (mapc #'+usage-beyond-desktop-event (butlast lines))))

(defun +usage-beyond--merge (a b)
  "Desktop counts A and B added up."
  (let ((out (copy-sequence a)))
    (dolist (key '(:focus :time :switch))
      (let ((alist (copy-alist (plist-get out key))))
        (pcase-dolist (`(,k . ,v) (plist-get b key))
          (setf (alist-get k alist 0 nil #'equal) (+ v (alist-get k alist 0 nil #'equal))))
        (setq out (plist-put out key alist))))
    (dolist (key '(:workspace :back))
      (setq out (plist-put out key (+ (or (plist-get out key) 0) (or (plist-get b key) 0)))))
    out))

(defun +usage-beyond--desktop-read (file)
  (when (file-readable-p file)
    (with-temp-buffer (insert-file-contents file) (ignore-errors (read (current-buffer))))))

(defun +usage-beyond-desktop-save ()
  "Add the counts not saved yet to today's file."
  (when (or (plist-get +usage-beyond--desktop :focus) (> (plist-get +usage-beyond--desktop :workspace) 0))
    (make-directory +usage-beyond-desktop-directory t)
    (let ((file (expand-file-name (format-time-string "%F.eld") +usage-beyond-desktop-directory))
          (print-length nil) (print-level nil))
      (let ((merged (+usage-beyond--merge (or (+usage-beyond--desktop-read file)
                                              (list :focus nil :time nil :switch nil :workspace 0 :back 0))
                                          +usage-beyond--desktop)))
        (with-temp-file file (prin1 merged (current-buffer))))
      (setq +usage-beyond--desktop (list :focus nil :time nil :switch nil :workspace 0 :back 0)))))

(declare-function +hyprland-ensure-env "+hyprland" ())

(defun +usage-beyond--hypr-socket ()
  "The event socket of the Hyprland that runs now, or nil."
  ;; This Emacs may have been started under another one.
  (when (fboundp '+hyprland-ensure-env) (+hyprland-ensure-env))
  (when-let* ((sig (getenv "HYPRLAND_INSTANCE_SIGNATURE")))
    (let ((path (expand-file-name (format "hypr/%s/.socket2.sock" sig)
                                  (or (getenv "XDG_RUNTIME_DIR") (format "/run/user/%d" (user-uid))))))
      (and (file-exists-p path) path))))

(defvar +usage-beyond--timer nil "Saves the counts when Emacs is idle.")
(defvar +usage-beyond--watch nil "Connects again when Hyprland was started anew.")

(defun +usage-beyond--hypr-gone (process _)
  "When Hyprland closed the connection PROCESS, no window has focus any more."
  (unless (process-live-p process)
    (setq +usage-beyond--current nil +usage-beyond--previous nil +usage-beyond--partial "")))

(defun +usage-beyond-desktop-start ()
  "Record Hyprland's focus and workspace events.
Looked after every five minutes: Emacs may be there before Hyprland, and
outlives it."
  (unless +usage-beyond--watch
    (setq +usage-beyond--watch
          (run-with-timer 300 300 (lambda () (ignore-errors (+usage-beyond-desktop-start))))))
  (when-let* (((not (process-live-p +usage-beyond--hypr)))
              (socket (+usage-beyond--hypr-socket)))
    (setq +usage-beyond--hypr
          (make-network-process :name "+usage-hyprland" :family 'local :service socket
                                :noquery t :coding 'utf-8 :filter #'+usage-beyond--hypr-filter
                                :sentinel #'+usage-beyond--hypr-gone))
    (unless +usage-beyond--timer
      (setq +usage-beyond--timer (run-with-idle-timer 300 t #'+usage-beyond-desktop-save)))
    (add-hook 'kill-emacs-hook #'+usage-beyond-desktop-save)))

(defun +usage-beyond-desktop-stop ()
  "Stop recording, and save what was recorded."
  (when +usage-beyond--watch (cancel-timer +usage-beyond--watch) (setq +usage-beyond--watch nil))
  (when (process-live-p +usage-beyond--hypr) (delete-process +usage-beyond--hypr))
  (when +usage-beyond--timer (cancel-timer +usage-beyond--timer) (setq +usage-beyond--timer nil))
  (+usage-beyond-desktop-save))

(defun +usage-beyond--desktop-setup-h ()
  ;; The main daemon only: a second Emacs would count every event twice.
  (if (and (bound-and-true-p +usage-mode) (daemonp)
           (equal (bound-and-true-p server-name) "server"))  ; also after SPC q R (--daemon=server)
      (ignore-errors (+usage-beyond-desktop-start))
    (+usage-beyond-desktop-stop)))
(add-hook '+usage-mode-hook #'+usage-beyond--desktop-setup-h)
(when (bound-and-true-p +usage-mode) (+usage-beyond--desktop-setup-h))

(defun +usage-beyond-desktop-data ()
  "What the recorded days say about the desktop, a plist, or nil."
  (let ((total (list :focus nil :time nil :switch nil :workspace 0 :back 0))
        (from (format-time-string "%F" (+usage-beyond--since))) by-day)
    (dolist (file (and (file-directory-p +usage-beyond-desktop-directory)
                       (directory-files +usage-beyond-desktop-directory t "\\`[0-9-]+\\.eld\\'")))
      (when-let* ((day (file-name-base file)) ((string> day from)) (counts (+usage-beyond--desktop-read file)))
        (push (cons day (apply #'+ 0 (mapcar #'cdr (plist-get counts :time)))) by-day)
        (setq total (+usage-beyond--merge total counts))))
    (setq total (+usage-beyond--merge total +usage-beyond--desktop))
    (when (plist-get total :focus)
      (cl-flet ((most (alist) (sort (copy-sequence alist) (lambda (a b) (> (cdr a) (cdr b))))))
        (list :days (length by-day) :seconds (apply #'+ 0 (mapcar #'cdr (plist-get total :time)))
              :time (seq-take (most (plist-get total :time)) 8)
              :switch (seq-take (most (plist-get total :switch)) 8)
              :workspace (plist-get total :workspace) :back (plist-get total :back)
              :by-day (nreverse by-day))))))

(defun +usage-beyond-desktop ()
  "The desktop summary (Org), from the recorded days."
  (+usage-beyond--desktop-text (+usage-beyond-desktop-data)))

(defun +usage-beyond--desktop-text (data)
  "DATA, see `+usage-beyond-desktop-data', as Org; nil without any."
  (when data
    (let ((days (max 1 (plist-get data :days))))
      (concat
       (format "* Desktop (Hyprland, %d day%s recorded)\n" days (if (> days 1) "s" ""))
       "Time with focus:\n"
       (mapconcat (lambda (c) (format "- %s %s" (car c) (+usage-beyond--duration (cdr c)))) (plist-get data :time) "\n")
       "\nSwitches you repeat (from → to):\n"
       (mapconcat (lambda (s) (format "- %s → %s ×%d" (caar s) (cdar s) (cdr s))) (plist-get data :switch) "\n")
       (format "\nWorkspace changes: %d.  Back within 10 s to the window before (a glance): ×%d\n"
               (plist-get data :workspace) (plist-get data :back))))))

(defun +usage-beyond--duration (secs)
  (cond ((< secs 120) (format "%ds" (round secs)))
        ((< secs 7200) (format "%dmin" (round secs 60)))
        (t (format "%.1fh" (/ secs 3600.0)))))

;;;; Browser: Firefox, sites only

(defun +usage-beyond--firefox-db ()
  "The most recently used Firefox profile's places.sqlite."
  (car (sort (file-expand-wildcards (expand-file-name "~/.mozilla/firefox/*/places.sqlite"))
             (lambda (a b) (time-less-p (file-attribute-modification-time (file-attributes b))
                                        (file-attribute-modification-time (file-attributes a)))))))

(defun +usage-beyond--firefox-hosts ()
  "Visits per site since `+usage-beyond-days' ago: ((HOST . VISITS) …).
Firefox locks its database while it runs: a copy is read."
  (when-let* ((db (+usage-beyond--firefox-db))
              ((sqlite-available-p)))
    (let ((dir (make-temp-file "places" t)))
      (unwind-protect
          (progn
            (copy-file db (expand-file-name "places.sqlite" dir))
            (when (file-exists-p (concat db "-wal"))
              (copy-file (concat db "-wal") (expand-file-name "places.sqlite-wal" dir)))
            (let ((h (sqlite-open (expand-file-name "places.sqlite" dir))))
              (unwind-protect
                  (mapcar (lambda (r) (cons (car r) (cadr r)))
                          (sqlite-select h "SELECT p.rev_host, count(*) n FROM moz_historyvisits v
                                            JOIN moz_places p ON p.id = v.place_id
                                            WHERE v.visit_date > ? AND p.rev_host IS NOT NULL
                                            GROUP BY p.rev_host ORDER BY n DESC"
                                         (list (* (+usage-beyond--since) 1e6))))
                (sqlite-close h))))
        (delete-directory dir t)))))

(defun +usage-beyond-browser-data (&optional hosts)
  "What HOSTS (default: Firefox's) say about the browser, a plist, or nil."
  (when-let* ((hosts (seq-remove (lambda (h) (member (car h) '("." ""))) (or hosts (+usage-beyond--firefox-hosts)))))
    (list :visits (apply #'+ (mapcar #'cdr hosts)) :count (length hosts)
          :sites (mapcar (lambda (h)
                           ;; rev_host is the host reversed with a trailing dot: "gro.sexin."
                           (cons (string-remove-prefix "www." (string-trim (reverse (car h)) "\\." "\\.")) (cdr h)))
                         (seq-take hosts 15)))))

(defun +usage-beyond-browser (&optional hosts)
  "The browser summary (Org), from HOSTS (default: Firefox's)."
  (+usage-beyond--browser-text (+usage-beyond-browser-data hosts)))

(defun +usage-beyond--browser-text (data)
  "DATA, see `+usage-beyond-browser-data', as Org; nil without any."
  (when data
    (concat (format "* Browser (Firefox, %s; sites only)\n" (+usage-beyond--range))
            (mapconcat (lambda (h) (format "- %s ×%d" (car h) (cdr h))) (plist-get data :sites) "\n")
            "\n")))

;;;; AI prompts

(defconst +usage-beyond--jq-codex
  (concat "select(.type==\"response_item\" and .payload.role==\"user\") "
          "| [.timestamp, ([.payload.content[]? | select(.type==\"input_text\") | .text] | join(\" \"))] | @json")
  "The user's own prompts in a Codex transcript line.")

(defun +usage-beyond--prompt-p (text)
  "Non-nil when TEXT is something typed, not a harness message."
  (and (stringp text) (not (string-empty-p (string-trim text)))
       (not (string-match-p "\\`[ \n]*\\(?:<\\|Stop hook feedback\\|\\[Request interrupted\\|Caveat:\\|A session-scoped Stop hook\\|This session is being continued\\|[Uu]nknown skill:\\)" text))))

(defun +usage-beyond--codex-prompts (file)
  "The prompts in Codex's transcript FILE: ((codex TIME \"codex\" TEXT) …)."
  (with-temp-buffer
    (when (eql 0 (call-process "jq" nil '(t nil) nil "-r" +usage-beyond--jq-codex file))
      (goto-char (point-min))
      (cl-loop until (eobp)
               for row = (ignore-errors (json-parse-string (buffer-substring (point) (line-end-position)) :array-type 'list))
               when (and row (+usage-beyond--prompt-p (nth 1 row)))
               collect (list 'codex (float-time (date-to-time (nth 0 row))) "codex" (string-trim (nth 1 row)))
               do (forward-line 1)))))

(defun +usage-beyond--agent-prompts ()
  "Prompts to Claude Code and Codex since `+usage-beyond--since':
\(TOOL TIME PROJECT TEXT).  Claude Code's are those of the prompts page, of
every machine; what is new since that was read is read here and not kept:
two Emacsen writing the index could lose it."
  (when (executable-find "jq")
    (let ((since (+usage-beyond--since)) (index (+prompt-sessions--index)))
      (dolist (file (+prompt-sessions--stale index))
        (ignore-errors (puthash file (+prompt-sessions--record file) index)))
      (append
       (mapcar (lambda (p) (list 'claude (plist-get p :time) (plist-get p :project) (plist-get p :text)))
               (+prompt-sessions-prompts since))
       (cl-loop for file in (file-expand-wildcards (expand-file-name "~/.codex/sessions/*/*/*/*.jsonl"))
                when (> (float-time (file-attribute-modification-time (file-attributes file))) since)
                ;; A transcript written today may have begun months ago.
                append (seq-filter (lambda (p) (> (nth 1 p) since)) (+usage-beyond--codex-prompts file)))))))

(defvar familiar-history-directory)

(defun +usage-beyond--familiar-count ()
  "Turns in familiar's history (Emacs) this month and last: ((TASK . N) …)."
  (when (and (boundp 'familiar-history-directory) (stringp familiar-history-directory)
             (file-directory-p familiar-history-directory))
    (let ((tasks (make-hash-table :test #'equal)))
      (dolist (file (seq-take (reverse (directory-files familiar-history-directory t "\\.org\\'")) 2))
        (with-temp-buffer
          (insert-file-contents file)
          (while (re-search-forward "^:TASK: +\\(.+\\)$" nil t)
            (cl-incf (gethash (match-string 1) tasks 0)))))
      (+usage-beyond--top tasks 10))))

(defun +usage-beyond-ai-data (&optional prompts)
  "What PROMPTS (default: the agents') say, a plist, or nil."
  (let ((prompts (or prompts (+usage-beyond--agent-prompts))) (familiar (+usage-beyond--familiar-count)))
    (when (or prompts familiar)
      (cl-flet ((table () (make-hash-table :test #'equal)))
        (let ((projects (table)) (openers (table)) (same (table)) (tools (table)) (by-day (table))
              (grid (make-vector 168 0)) (chars 0))
          (pcase-dolist (`(,tool ,time ,project ,text) prompts)
            (when (numberp time) (+usage-beyond--count-time time by-day grid))
            (cl-incf (gethash (symbol-name tool) tools 0))
            (cl-incf (gethash project projects 0))
            (cl-incf chars (length text))
            (let ((words (split-string (downcase text) "[^[:alnum:]'-]+" t)))
              (when words (cl-incf (gethash (string-join (seq-take words 2) " ") openers 0))))
            (cl-incf (gethash (truncate-string-to-width
                               (replace-regexp-in-string "[ \t\n]+" " " (downcase (string-trim text))) 70 nil nil "…")
                              same 0)))
          (list :count (length prompts) :chars (/ chars (max 1 (length prompts)))
                :tools (+usage-beyond--top tools 3) :projects (+usage-beyond--top projects 8)
                :openers (+usage-beyond--top openers 10) :same (+usage-beyond--listed same 10 2)
                :familiar familiar :by-day (+usage-beyond--by-day by-day) :grid grid))))))

(defun +usage-beyond-ai (&optional prompts)
  "The AI summary (Org), from PROMPTS (default: the agents')."
  (+usage-beyond--ai-text (+usage-beyond-ai-data prompts)))

(defun +usage-beyond--ai-text (data)
  "DATA, see `+usage-beyond-ai-data', as Org; nil without any."
  (when data
    (cl-flet ((inline (rows &optional quoted)
                (mapconcat (lambda (r) (format (if quoted "\"%s\" ×%d" "%s ×%d") (car r) (cdr r))) rows ", ")))
      (concat
       (format "* AI prompts (%s)\n" (+usage-beyond--range))
       (if (zerop (plist-get data :count)) ""
         (concat
          (format "To coding agents: %s; %d characters on average.\n" (inline (plist-get data :tools)) (plist-get data :chars))
          "Per project: " (inline (plist-get data :projects))
          "\nHow they start: " (inline (plist-get data :openers) t)
          "\nTyped more than once (a command or skill candidate):\n"
          (mapconcat (lambda (s) (format "- ×%d  %s" (cdr s) (car s))) (plist-get data :same) "\n")
          "\n"))
       (if-let* ((familiar (plist-get data :familiar)))
           (concat "In Emacs (familiar, this month and last): " (inline familiar) "\n")
         "")))))

;;;; tmux

(defun +usage-beyond-tmux-data ()
  "tmux's windows, \"SESSION · WINDOW · PROGRAM\" each, when it runs.
It keeps no history."
  (when (executable-find "tmux")
    (with-temp-buffer
      (when (eql 0 (call-process "tmux" nil t nil "list-windows" "-a" "-F" "#{session_name}\t#{window_name}\t#{pane_current_command}"))
        (mapcar (lambda (line) (string-replace "\t" " · " line)) (split-string (buffer-string) "\n" t))))))

(defun +usage-beyond--tmux-text (windows)
  "WINDOWS, see `+usage-beyond-tmux-data', as Org; nil without any."
  (when windows
    (concat (format "* tmux (now: %d windows)\n" (length windows))
            (mapconcat (lambda (w) (concat "- " w)) windows "\n") "\n")))

;;;; All of it

(defun +usage-beyond--redact (data)
  "DATA, lists and strings, with what looks like a secret taken out."
  (cond ((stringp data) (+redact data))
        ((consp data) (cons (+usage-beyond--redact (car data)) (+usage-beyond--redact (cdr data))))
        (t data)))

(defun +usage-beyond-data ()
  "Everything outside Emacs: ((SOURCE . DATA) …), without those that have none.
DATA is a plist, for a source that failed (:error MESSAGE); for tmux a list."
  (cl-loop for source in '(shell desktop browser ai tmux)
           for data = (and (memq source +usage-beyond-sources)
                           (condition-case err (funcall (intern (format "+usage-beyond-%s-data" source)))
                             (error (list :error (error-message-string err)))))
           when data collect (cons source (+usage-beyond--redact data))))

(defun +usage-beyond-summary (&optional data)
  "DATA (default: read now, which takes seconds) as Org, a section for each source."
  (mapconcat (pcase-lambda (`(,source . ,data))
               (if (eq (car-safe data) :error) (format "* %s: not read (%s)\n" source (plist-get data :error))
                 (funcall (intern (format "+usage-beyond--%s-text" source)) data)))
             (or data (+usage-beyond-data)) "\n"))

(defun +usage-beyond-batch ()
  "Print what `+usage-beyond-refresh' reads; runs in a child Emacs."
  (let ((data (+usage-beyond-data)) (print-length nil) (print-level nil))
    (prin1 (cons (+usage-beyond-summary data) data))))

;;;; Reading it in the background

(defvar +usage-beyond--cache nil
  "What was read last, by range: ((DAYS TIME SUMMARY . DATA) …).")
(defvar +usage-beyond--running nil
  "The child Emacsen that read: ((DAYS PROCESS . FUNCTIONS) …).
FUNCTIONS are called when it is done.")
(defconst +usage-beyond--file (or load-file-name buffer-file-name))

(defun +usage-beyond-refresh (&optional then days)
  "Read the last DAYS (default `+usage-beyond-days') anew in a child Emacs.
THEN is called with the summary and the data, or with nil when they could
not be read.  The databases and transcripts take seconds, not in this Emacs."
  (let* ((days (or days +usage-beyond-days)) (running (assq days +usage-beyond--running)))
    (if (and running (process-live-p (cadr running)))
        (when then (setcdr (cdr running) (append (cddr running) (list then))))
      (when (memq 'desktop +usage-beyond-sources) (ignore-errors (+usage-beyond-desktop-save)))
      (setf (alist-get days +usage-beyond--running)
            (cons (+usage-beyond--start days) (and then (list then)))))))

(defun +usage-beyond--start (days)
  "Start the child Emacs that reads the last DAYS; return the process."
  (let ((out (generate-new-buffer " *usage-beyond refresh*"))
        (err (generate-new-buffer " *usage-beyond refresh errors*"))
        (setup `(setq +usage-beyond-days ,days
                      +usage-beyond-sources ',+usage-beyond-sources
                      +usage-beyond-desktop-directory ,+usage-beyond-desktop-directory
                      +prompt-sessions-file ,+prompt-sessions-file
                      familiar-history-directory ,(bound-and-true-p familiar-history-directory))))
    (make-process
     :name "usage-beyond" :buffer out :stderr err :noquery t :connection-type 'pipe
     :command (list (expand-file-name invocation-name invocation-directory) "--batch" "-Q"
                    "-l" +usage-beyond--file "--eval" (prin1-to-string setup) "-f" "+usage-beyond-batch")
     :sentinel (lambda (process _)
                 (unless (process-live-p process)
                   (let ((read (and (eql 0 (process-exit-status process))
                                    (ignore-errors (with-current-buffer out
                                                     (goto-char (point-min))
                                                     (read (current-buffer))))))
                         (functions (cddr (assq days +usage-beyond--running))))
                     (setq +usage-beyond--running (assq-delete-all days +usage-beyond--running))
                     (if read (setf (alist-get days +usage-beyond--cache) (cons (float-time) read))
                       (message "+usage-beyond: %s" (with-current-buffer err (string-trim (buffer-string)))))
                     (kill-buffer out)
                     (kill-buffer err)
                     (dolist (fn functions) (funcall fn (car read) (cdr read)))))))))

;;;; Asking a model

;;;###autoload
(defun +usage/suggest-everywhere ()
  "Suggestions per category (shell, desktop, browser, AI, Emacs), then
workflows across tools: do X in tool Y, with Z's integration, to skip W.
The conversation opens when what it is about has been read, in the background."
  (interactive)
  (message "Reading the shell, desktop, browser and AI histories…")
  (+usage-beyond-refresh
   (lambda (summary _)
     (if summary (+usage-beyond--ask summary)
       (message "The histories could not be read; *Messages* says why")))))

(defun +usage-beyond--ask (summary)
  "Ask for suggestions from SUMMARY and from what Emacs counts itself."
  (+analytics-ask
   :title (concat "how I work, from local records: my Emacs use and, outside Emacs, my shell (Atuin), "
                  "desktop (Hyprland), browser (sites only), AI prompts and tmux")
   :question (concat "For each category, the two or three changes with the most effect, concrete (the "
                     "alias, key, bind, script, setting, with what it saves by the counts).  Then up to "
                     "three workflows across tools: \"do X in tool Y with Z's integration, to skip W\" "
                     "(I use Doom Emacs, zsh with Atuin, kitty, Hyprland, Firefox, Claude Code, NixOS "
                     "with flakes).  Only what the data supports.")
   :digest (concat (let ((+usage-evidence-functions
                          (remq #'+usage-beyond--evidence +usage-evidence-functions)))
                     (if (fboundp '+usage-evidence) (+usage-evidence) ""))
                   "\n\n" summary)
   :buffer (get-buffer "*usage analytics*")
   :elisp '(("(nth 2 (assq +usage-beyond-days +usage-beyond--cache))" . "the summary outside Emacs")
            ("(+usage--merged)" . "every Emacs command with its counts by how it was invoked")
            ("(key-binding (kbd \"SPC x y\"))" . "what a key runs here (nil: free)"))))

(defun +usage-beyond--evidence ()
  "For +usage/suggest and +usage/tip: the summary of what happens outside Emacs.
Never waits: a summary older than ten minutes is read anew in the
background, and this gives the last one meanwhile (none at first)."
  (pcase-let ((`(,time ,summary . ,_) (alist-get +usage-beyond-days +usage-beyond--cache)))
    (unless (and time (< (- (float-time) time) 600))
      (+usage-beyond-refresh))
    (unless (string-empty-p (or summary ""))
      (concat "Outside Emacs:\n\n" summary))))

;; The first tip of the day finds a summary ready.
(when (and (daemonp) (not noninteractive))
  (run-with-idle-timer 120 nil #'+usage-beyond-refresh))

(with-eval-after-load '+usage
  (add-to-list '+usage-evidence-functions #'+usage-beyond--evidence t))
(when (boundp '+usage-evidence-functions)
  (add-to-list '+usage-evidence-functions #'+usage-beyond--evidence t))

(provide '+usage-beyond)
;;; +usage-beyond.el ends here
