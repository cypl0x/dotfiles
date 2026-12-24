;;; lisp/+agent-procs.el --- What the agents are running right now -*- lexical-binding: t; -*-
;;
;; Claude Code's terminal shows "2 background tasks" and lists them; in
;; agent-shell a `npm run dev' started with run_in_background, or a build
;; that hangs, is invisible: the tool call reads "completed" as soon as the
;; command is handed off, and the protocol says nothing more (the adapter
;; reports task states only to clients of one IDE's private extension).
;;
;; The operating system knows, though.  Every command of a session is a
;; shell below that session's `claude' process, so the list is read from
;; the process table:
;;
;;   SPC A B    the shells the agent-shell sessions are running: session,
;;              how long, in the background or part of the running turn,
;;              the command, and what it is running at this moment
;;     RET      go to the session
;;     x        stop the shell at point and what it started (asks first)
;;     g r      again (g in Emacs state); it also refreshes itself every
;;              `+agent-procs-refresh-seconds' while it is on screen
;;
;; A shell counts as background when its session is idle, or when the
;; turn's running tool calls do not name its command.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'map)
(require 'seq)

(defvar agent-shell--state)
(declare-function shell-maker-busy "ext:shell-maker" ())

(defvar +agent-procs-refresh-seconds 5
  "Seconds between refreshes of the list while a window shows it; nil: never.")

(defvar +agent-procs-table-function #'+agent-procs--system-table
  "Returns the process table: a list of (PID . ATTRIBUTES), ATTRIBUTES as
`process-attributes' gives them (ppid, args, etime, comm).")

(defvar +agent-procs-sessions-function #'+agent-procs--sessions
  "Returns the sessions to look at: a list of plists
\(:buffer B :name S :pid AGENT-PROCESS-PID :busy BOOL :running COMMANDS).")

(defun +agent-procs--unescape (args)
  "ARGS as typed: `process-attributes' puts a backslash before each space
and backslash inside an argument."
  (and args (replace-regexp-in-string "\\\\\\(\\(?:.\\|\n\\)\\)" "\\1" args t)))

(defun +agent-procs--system-table ()
  (delq nil (mapcar (lambda (pid)
                      (when-let* ((attributes (process-attributes pid)))
                        (when-let* ((cell (assq 'args attributes)))
                          (setcdr cell (+agent-procs--unescape (cdr cell))))
                        (cons pid attributes)))
                    (list-system-processes))))

(defun +agent-procs--sessions ()
  "The live agent-shell sessions, see `+agent-procs-sessions-function'."
  (let (sessions)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (derived-mode-p 'agent-shell-mode) (boundp 'agent-shell--state))
          (when-let* ((process (map-nested-elt agent-shell--state '(:client :process)))
                      ((processp process))
                      ((process-live-p process))
                      (pid (process-id process)))
            (push (list :buffer buffer :name (buffer-name) :pid pid
                        :busy (and (fboundp 'shell-maker-busy) (shell-maker-busy) t)
                        :running
                        (delq nil
                              (mapcar (lambda (call)
                                        (and (member (map-elt (cdr call) :status)
                                                     '("pending" "in_progress"))
                                             (map-elt (cdr call) :command)))
                                      (map-elt agent-shell--state :tool-calls))))
                  sessions)))))
    (nreverse sessions)))

(defun +agent-procs--command (args)
  "The command the agent asked for, out of ARGS, a tool shell's command line.
Claude Code wraps it: … && eval \\='COMMAND\\=' < /dev/null && pwd -P >| FILE.
nil when ARGS is no such shell."
  (when (and args (string-match-p "/shell-snapshots/" args))
    (if (string-match
         "&& eval '\\(\\(?:.\\|\n\\)*\\)'\\(?: < /dev/null\\)? && pwd -P >| [^ \n]+\\'" args)
        (string-replace "'\"'\"'" "'" (match-string 1 args))
      "")))

(defun +agent-procs--children (table)
  "Hash of PID to the list of its children in TABLE."
  (let ((children (make-hash-table)))
    (pcase-dolist (`(,pid . ,attributes) table)
      (when-let* ((parent (alist-get 'ppid attributes)))
        (push pid (gethash parent children))))
    children))

(defun +agent-procs--descendants (pid children)
  "PID's descendants (not PID itself), nearest first, from CHILDREN."
  (let ((queue (copy-sequence (gethash pid children))) out)
    (while queue
      (let ((next (pop queue)))
        (push next out)
        (setq queue (append queue (gethash next children)))))
    (nreverse out)))

(defun +agent-procs--seconds (etime)
  "ETIME, a Lisp time or nil, as seconds."
  (if etime (floor (float-time etime)) 0))

(defun +agent-procs--age (seconds)
  (cond ((< seconds 60) (format "%ds" seconds))
        ((< seconds 3600) (format "%dm %02ds" (/ seconds 60) (% seconds 60)))
        (t (format "%dh %02dm" (/ seconds 3600) (/ (% seconds 3600) 60)))))

(defun +agent-procs-shells ()
  "The shells the sessions run now: a list of plists
\(:session NAME :buffer B :pid N :seconds N :background BOOL :command S :now S),
longest running first."
  (let* ((table (funcall +agent-procs-table-function))
         (children (+agent-procs--children table))
         rows)
    (dolist (session (funcall +agent-procs-sessions-function))
      (dolist (pid (+agent-procs--descendants (plist-get session :pid) children))
        (when-let* ((attributes (alist-get pid table))
                    (command (+agent-procs--command (alist-get 'args attributes))))
          (let* ((below (+agent-procs--descendants pid children))
                 (now (mapconcat
                       (lambda (child)
                         (let ((attrs (alist-get child table)))
                           (or (alist-get 'args attrs) (alist-get 'comm attrs) "?")))
                       ;; What it started itself; their own children say little.
                       (gethash pid children) " | ")))
            (push (list :session (plist-get session :name) :buffer (plist-get session :buffer)
                        :pid pid :below below
                        :seconds (+agent-procs--seconds (alist-get 'etime attributes))
                        :background
                        (not (and (plist-get session :busy)
                                  (seq-some (lambda (running)
                                              (equal (string-trim running) (string-trim command)))
                                            (plist-get session :running))))
                        :command command :now now)
                  rows)))))
    (sort rows (lambda (a b) (> (plist-get a :seconds) (plist-get b :seconds))))))

;;;; The list ────────────────────────────────────────────────────────────────

(defvar-local +agent-procs--timer nil)

(defun +agent-procs--one-line (string width)
  (truncate-string-to-width (replace-regexp-in-string "[ \t]*\n[ \t]*" " ⏎ " (string-trim string))
                            width nil nil t))

(defun +agent-procs--entries ()
  (mapcar
   (lambda (row)
     (list row
           (vector (+agent-procs--one-line
                    (replace-regexp-in-string "\\`[^@]*@ " "" (plist-get row :session)) 28)
                   (number-to-string (plist-get row :pid))
                   (+agent-procs--age (plist-get row :seconds))
                   (if (plist-get row :background)
                       (propertize "background" 'face 'warning)
                     (propertize "this turn" 'face 'shadow))
                   (+agent-procs--one-line (plist-get row :command) 70)
                   (propertize (+agent-procs--one-line (plist-get row :now) 200) 'face 'shadow))))
   (+agent-procs-shells)))

(defun +agent-procs--row ()
  (or (tabulated-list-get-id) (user-error "No shell on this line")))

(defun +agent-procs/visit ()
  "Go to the session that runs the shell at point."
  (interactive)
  (let ((buffer (plist-get (+agent-procs--row) :buffer)))
    (unless (buffer-live-p buffer) (user-error "That session is gone"))
    (pop-to-buffer buffer)))

(defun +agent-procs/stop ()
  "Stop the shell at point and everything it started (SIGTERM), after asking."
  (interactive)
  (let ((row (+agent-procs--row)))
    (when (y-or-n-p (format "Stop %s (pid %d, running %s)? "
                            (+agent-procs--one-line (plist-get row :command) 50)
                            (plist-get row :pid) (+agent-procs--age (plist-get row :seconds))))
      ;; Children first: a shell that dies before them leaves them running.
      (dolist (pid (append (reverse (plist-get row :below)) (list (plist-get row :pid))))
        (ignore-errors (signal-process pid 'SIGTERM)))
      (run-at-time 0.5 nil (lambda (buffer)
                             (when (buffer-live-p buffer)
                               (with-current-buffer buffer (revert-buffer))))
                   (current-buffer)))))

(defun +agent-procs--tick (buffer)
  (if (not (buffer-live-p buffer))
      nil
    (with-current-buffer buffer
      (when (get-buffer-window buffer t)
        (let ((line (line-number-at-pos)))
          (revert-buffer)
          (goto-char (point-min))
          (forward-line (1- line)))))))

(defun +agent-procs--stop-timer ()
  (when (timerp +agent-procs--timer)
    (cancel-timer +agent-procs--timer)
    (setq +agent-procs--timer nil)))

(defvar-keymap +agent-procs-mode-map
  "RET" #'+agent-procs/visit
  "x" #'+agent-procs/stop)

(define-derived-mode +agent-procs-mode tabulated-list-mode "Agent shells"
  "The shells agent-shell sessions are running."
  (setq tabulated-list-format [("Session" 28 t) ("PID" 8 nil) ("Running for" 12 nil)
                               ("" 11 t) ("Command" 70 nil) ("Now" 0 nil)]
        tabulated-list-padding 1
        tabulated-list-entries #'+agent-procs--entries)
  (tabulated-list-init-header)
  (add-hook 'kill-buffer-hook #'+agent-procs--stop-timer nil t)
  (+agent-procs--stop-timer)            ; the mode run again: one timer
  (when +agent-procs-refresh-seconds
    (setq +agent-procs--timer
          (run-at-time +agent-procs-refresh-seconds +agent-procs-refresh-seconds
                       #'+agent-procs--tick (current-buffer)))))

(with-eval-after-load 'evil
  (when (fboundp 'evil-define-key*)
    (evil-define-key* 'normal +agent-procs-mode-map
      (kbd "RET") #'+agent-procs/visit
      "x" #'+agent-procs/stop
      "gr" #'revert-buffer
      "q" #'quit-window)))

;;;###autoload
(defun +agent/shells ()
  "List the shells the agent-shell sessions are running right now."
  (interactive)
  (with-current-buffer (get-buffer-create "*agent shells*")
    (unless (derived-mode-p '+agent-procs-mode) (+agent-procs-mode))
    (tabulated-list-print t)
    (pop-to-buffer (current-buffer))
    (let ((shells (count-lines (point-min) (point-max))))
      (if (= shells 0)
          (message "No agent is running a shell right now")
        (message "%d shell(s); RET: its session, x: stop it" shells)))))

(provide '+agent-procs)
;;; +agent-procs.el ends here
