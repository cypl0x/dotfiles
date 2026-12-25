;;; +agent-logs.el --- Claude Code's transcripts, of every machine -*- lexical-binding: t; -*-

;;; Commentary:

;; What the analytics pages have in common about transcripts: where they are
;; and how to read them without reading gigabytes.
;;
;; Where: `+agent-logs-roots' names a directory for each machine.  This one
;; has ~/.claude/projects; inari's are copied here every hour
;; (home/tallystick.nix).  The projects of another machine carry its name,
;; "inari:dotfiles", so every list, table and filter shows where a session ran.
;;
;; How: nearly all of a transcript is what tools printed and what was sent to
;; the model; one alone can have 3.5 GB.  `+agent-logs-slim' keeps an extract
;; beside the cache with the same lines in the same form, without all that:
;; about two hundredths of the size.  A transcript only grows, so the extract
;; is only added to: after an hour's work a second is enough, not a minute.
;; That still belongs into a batch Emacs, never into the one you work in.
;;
;; The extracts hold what you typed, as the transcripts do; only you can read
;; them, and `+agent-logs-prune' removes those whose transcript is gone.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar +agent-logs-roots
  `((nil . "~/.claude/projects/")
    ("inari" . ,(expand-file-name "transcripts/inari/claude/projects/"
                                  (or (getenv "XDG_DATA_HOME") "~/.local/share"))))
  "Where transcripts are: (MACHINE . DIRECTORY), MACHINE nil for this one.
Each has a directory a project, with SESSION.jsonl and, for subagents,
SESSION/subagents/AGENT.jsonl.")

(defvar +agent-logs-directory
  (expand-file-name "emacs-agent-logs/" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Where the extracts of the transcripts are kept.")

(defvar +agent-logs-chunk (* 256 1024 1024)
  "Bytes of a transcript read in one go; stopped, the next run goes on there.")

(defconst +agent-logs--version 2
  "Changed with `+agent-logs--jq': extracts of another version are made anew.")

(defconst +agent-logs--jq
  "def cut($n): if type==\"string\" then .[0:$n] else (tostring|.[0:$n]) end;
def part:
  if type!=\"object\" then empty
  elif .type==\"text\" then {type,text}
  elif .type==\"tool_result\" then {type,tool_use_id} +
    (if .is_error==true then {is_error,content:(.content|cut(300))} else {} end)
  elif .type==\"tool_use\" then {type,id,name,input:((.input//{}) | if type==\"object\" then
    with_entries(select(.key|IN(\"file_path\",\"description\",\"command\",\"pattern\",\"query\",\"file\",\"skill\"))
                 | .value|=cut(600)) else {} end)}
  else {type} end;
def parts: if type==\"array\" then map(part) else . end;
(fromjson? // empty) | select(type==\"object\") |
if .type==\"user\" or .type==\"assistant\" then
  {type,timestamp,sessionId,cwd,entrypoint,isSidechain,isMeta,isCompactSummary,origin,
   message:((.message//{}) | {id,model,content:(.content|parts),
     usage:(.usage | if type==\"object\" then {input_tokens,output_tokens,cache_creation_input_tokens,
                                             cache_read_input_tokens,cache_creation} else null end)})}
elif .type==\"attachment\" and .attachment.type?==\"queued_command\" then
  {type,timestamp,sessionId,cwd,isSidechain,attachment:(.attachment|{type,commandMode,origin,prompt:(.prompt|parts)})}
elif .type==\"system\" and .subtype==\"compact_boundary\" then
  {type,subtype,timestamp,isSidechain,compactMetadata:{trigger:.compactMetadata.trigger?,preTokens:.compactMetadata.preTokens?}}
elif .type==\"ai-title\" then {type,timestamp,aiTitle}
else empty end
| with_entries(select(.value!=null))"
  "What jq keeps of a line of a transcript, read as text (jq -R).
A line that is no JSON (a copy cut off) is left out and stops nothing.")

(defconst +agent-logs--script
  "umask 077
tail -c +\"$1\" \"$3\" | head -c \"$2\" |
LC_ALL=C grep -avE '^\\{\"type\":\"(api-request|call-started|data-flow|file-history)' |
jq -cR \"$5\" >> \"$4\""
  "Add $2 bytes from the byte $1 of the transcript $3 to the extract $4.
grep drops the largest lines nobody reads before jq has to parse them.")

;;;; Where

(defun +agent-logs--root (file)
  "The entry of `+agent-logs-roots' that FILE is under, its directory expanded.
Of a directory and one inside it, the inner one."
  (let ((file (expand-file-name file)) best)
    (pcase-dolist (`(,machine . ,directory) +agent-logs-roots best)
      (let ((root (file-name-as-directory (expand-file-name directory))))
        (when (and (string-prefix-p root file) (> (length root) (length (cdr best))))
          (setq best (cons machine root)))))))

(defun +agent-logs-machine (file)
  "The machine the transcript FILE is from; nil for this one."
  (car (+agent-logs--root file)))

(defun +agent-logs-machine-name (&optional machine)
  "MACHINE to show, by default this one."
  (or machine (car (split-string (system-name) "\\."))))

(defun +agent-logs-project (file)
  "The project of the transcript FILE: \"dotfiles\", \"~\", \"inari:dotfiles\"."
  (let* ((root (+agent-logs--root file))
         (directory (if root (car (split-string (file-relative-name (expand-file-name file) (cdr root)) "/"))
                      (file-name-nondirectory (directory-file-name (file-name-directory file)))))
         (name (replace-regexp-in-string "\\`-home-[^-]+-?" "" directory)))
    (concat (and (car root) (concat (car root) ":")) (if (string-empty-p name) "~" name))))

(defun +agent-logs-session (file)
  "The session of the transcript FILE; a subagent's is the one it worked for."
  (let ((root (+agent-logs--root file)))
    (file-name-sans-extension
     (or (and root (cadr (split-string (file-relative-name (expand-file-name file) (cdr root)) "/")))
         (file-name-nondirectory file)))))

(defun +agent-logs-files (&optional subagents)
  "The transcripts of all machines; with SUBAGENTS, theirs too."
  (cl-loop for (_ . directory) in +agent-logs-roots
           for root = (expand-file-name directory)
           when (file-directory-p root)
           append (if subagents (directory-files-recursively root "\\.jsonl\\'")
                    (file-expand-wildcards (expand-file-name "*/*.jsonl" root)))))

;;;; The extract

(defun +agent-logs-slim-file (log)
  "Where the extract of the transcript LOG is, whether there is one or not."
  (expand-file-name (concat (secure-hash 'sha1 (expand-file-name log)) ".jsonl") +agent-logs-directory))

(defun +agent-logs--size (file)
  "The size of FILE, 0 without one."
  (or (file-attribute-size (file-attributes file)) 0))

(defun +agent-logs--fingerprint (log offset)
  "A sum of the kilobyte of LOG before OFFSET: another one means a rewritten log."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally log nil (max 0 (- offset 1024)) offset)
    (secure-hash 'md5 (current-buffer))))

(defun +agent-logs--line-end (log from limit size)
  "The place after the last whole line of LOG between FROM and LIMIT.
When a line is longer than that, the end of that line; nil when the log of
SIZE has no whole line after FROM."
  (let ((block (* 1024 1024)) found)
    (while (and (not found) limit)
      (let ((end limit))
        (while (and (not found) (> end from))
          (let ((start (max from (- end block))))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (insert-file-contents-literally log nil start end)
              (goto-char (point-max))
              (when (search-backward "\n" nil t) (setq found (+ start (point)))))
            (setq end start))))
      (setq limit (and (< limit size) (min size (+ limit +agent-logs-chunk)))))
    found))

(defun +agent-logs--with-lock (file fn)
  "Call FN while no other Emacs works on FILE; wait for one that does.
Emacs's own lock: it does not count any more when its owner is gone.  It is
on another name, since writing FILE itself would release it."
  (let ((create-lockfiles t) (file (concat file ".lock")) mine)
    (while (not mine)
      (if (stringp (file-locked-p file)) (sleep-for 0.3)
        (condition-case nil (progn (lock-file file) (setq mine t))
          (file-locked (sleep-for 0.3)))))
    (unwind-protect (funcall fn) (unlock-file file))))

(defun +agent-logs--read-state (file)
  "The state kept in FILE: (VERSION LOG SEEN OFFSET SLIM-SIZE FINGERPRINT) or nil."
  (ignore-errors (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))

(defun +agent-logs-slim (log)
  "Bring the extract of the transcript LOG up to date and return its name.
The first time this reads all of LOG, 50 MB a second: for a batch Emacs."
  (let* ((log (expand-file-name log)) (slim (+agent-logs-slim-file log)) (note (concat slim ".state")))
    (make-directory +agent-logs-directory t)
    (set-file-modes +agent-logs-directory #o700)
    (+agent-logs--with-lock slim (lambda () (+agent-logs--update log slim note)))
    slim))

(defun +agent-logs--update (log slim note)
  "Add to SLIM what LOG has more than the state in the file NOTE says."
  (pcase-let* ((size (+agent-logs--size log))
               (`(,version ,_ ,seen ,offset ,length ,sum) (+agent-logs--read-state note)))
    (unless (and (eql version +agent-logs--version) (>= size seen) (file-exists-p slim)
                 (>= (+agent-logs--size slim) length) (equal sum (+agent-logs--fingerprint log offset)))
      (setq seen 0 offset 0 length 0)
      (with-file-modes #o600 (write-region "" nil slim nil 'silent)))
    ;; What a run that was stopped had added is added again.
    (when (> (+agent-logs--size slim) length)
      (unless (eq 0 (call-process "truncate" nil nil nil "-s" (number-to-string length) slim))
        (error "Cannot shorten %s" slim)))
    (while (< seen size)
      (let* ((limit (min size (+ offset +agent-logs-chunk)))
             (end (+agent-logs--line-end log offset limit size)))
        (if (null end) (setq seen size)
          (unless (eq 0 (call-process "sh" nil nil nil "-c" +agent-logs--script "sh"
                                      (number-to-string (1+ offset)) (number-to-string (- end offset))
                                      log slim +agent-logs--jq))
            (error "Cannot read %s" log))
          (setq offset end length (+agent-logs--size slim) seen (if (>= limit size) size end)))
        (with-file-modes #o600
          (with-temp-file note
            (prin1 (list +agent-logs--version log seen offset length (+agent-logs--fingerprint log offset))
                   (current-buffer))))))))

(defun +agent-logs-jq (log program &optional option)
  "Insert what the jq PROGRAM makes of the transcript LOG, with OPTION or -c."
  (unless (eq 0 (call-process "jq" nil '(t nil) nil (or option "-c") program (+agent-logs-slim log)))
    (error "Cannot read the extract of %s" log)))

(defconst +agent-logs--library
  (expand-file-name "+agent-logs.el"
                    (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file)
                                             buffer-file-name default-directory)))
  "This file, for a batch Emacs.")

(defun +agent-logs-emacs (library function &rest settings)
  "The command that calls FUNCTION of LIBRARY in a batch Emacs.
SETTINGS are variables that shall have the value they have here."
  (let ((print-length nil) (print-level nil))
    (append (and (executable-find "nice") '("nice" "-n" "10"))
            (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch" "-l" library "--eval"
                  (prin1-to-string
                   `(setq ,@(mapcan (lambda (s) (list s (list 'quote (symbol-value s))))
                                    (append '(+agent-logs-roots +agent-logs-directory) settings))))
                  "-f" (symbol-name function)))))

(defun +agent-logs-jq-command (log program)
  "A command that prints what the jq PROGRAM makes of the transcript LOG."
  (append (list "sh" "-c" "log=$1 program=$2; shift 2; \"$@\" \"$log\" && exec jq -c \"$program\" \"$0\""
                (+agent-logs-slim-file log) (expand-file-name log) program)
          (+agent-logs-emacs +agent-logs--library '+agent-logs-batch)))

(defun +agent-logs-batch ()
  "Make the extracts of the transcripts named on the command line."
  (mapc #'+agent-logs-slim command-line-args-left)
  (setq command-line-args-left nil))

(defun +agent-logs-prune ()
  "Delete the extracts of transcripts that are gone.
Nothing is deleted while the directory of their machine is not there."
  (when (file-directory-p +agent-logs-directory)
    (dolist (note (directory-files +agent-logs-directory t "\\.jsonl\\.state\\'"))
      (when-let* ((log (nth 1 (+agent-logs--read-state note)))
                  ((not (file-exists-p log)))
                  (root (+agent-logs--root log))
                  ((file-directory-p (cdr root))))
        (ignore-errors (delete-file (string-remove-suffix ".state" note)))
        (delete-file note)))))

(provide '+agent-logs)
;;; +agent-logs.el ends here
