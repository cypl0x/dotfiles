;;; familiar-mcp.el --- Emacs's code knowledge as MCP tools for agents -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Needs mcp-server-lib (0.5.0 or newer), an optional dependency of familiar.
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Coding agents search with grep.  Emacs knows more: the buffer's xref
;; backend (eglot/LSP when a server runs, else etags or Emacs Lisp) resolves
;; definitions and references semantically, and imenu knows a file's
;; structure.  This exposes that as an MCP server, "familiar", through
;; mcp-server-lib's stdio bridge to the running Emacs.
;;
;; Why not through the IDE connection (monet)?  Claude Code only passes two
;; IDE tools to the model (mcp__ide__executeCode, mcp__ide__getDiagnostics;
;; checked in the 2.1.226 bundle), so extra IDE tools would never be seen.
;;
;; Register once (user scope):
;;   claude mcp add --scope user "emacs" -- \
;;     <mcp-server-lib>/emacs-mcp-stdio.sh --server-id=familiar \
;;     --init-function=familiar-mcp-start --stop-function=familiar-mcp-stop
;;
;; The three code tools are read-only.  Positions are FILE + LINE + SYMBOL,
;; which agents already have from grep output.
;;
;; More, when `familiar-mcp-powers' allows it: `buffers' (buffer_text,
;; messages: what Emacs shows), `eval' (eval_elisp) and `edit' (edit_file:
;; a change made through the file's buffer, next to unsaved edits).  An
;; agent then needs no emacsclient in a shell, whose quoting breaks and
;; whose call hangs on a question in the minibuffer; here a question fails
;; the call instead.  `org' (familiar-mcp-org.el) reads and changes Org
;; headings, a whole step in one call.  `familiar-mcp-menu' shows and
;; changes what is offered.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'xref)
(require 'imenu)
(require 'familiar-mcp-rpc)

(defvar familiar-mcp-org-tools)
(declare-function familiar-trace-seen "familiar-trace" (buffer &optional line))
(declare-function mcp-server-lib-register-server "ext:mcp-server-lib" (&rest properties))
(declare-function mcp-server-lib-unregister-server "ext:mcp-server-lib" (server-id))
(defvar mcp-server-lib--running)
(declare-function mcp-server-lib-tool-throw "ext:mcp-server-lib" (error-message))
(declare-function mcp-server-lib-start "ext:mcp-server-lib-commands" ())

(defvar familiar-mcp-max-results 50 "Cap on locations returned per call.")

(defgroup familiar-mcp nil
  "Emacs as an MCP server for coding agents."
  :group 'familiar)

(defcustom familiar-mcp-powers nil
  "What agents may do through the MCP server besides reading code.
A list of: `buffers' (read any buffer and *Messages*), `eval' (evaluate
Emacs Lisp, load files of it), `edit' (change files through their
buffers), `org' (find, read and change Org headings).  Every agent started
on this machine with the server registered gets them, so the default is
none.  Agents on the socket hear of a change at once, those on
mcp-server-lib's script with their next session."
  :type '(set (const :tag "Read buffers and *Messages*" buffers)
              (const :tag "Evaluate Emacs Lisp" eval)
              (const :tag "Edit files through their buffers" edit)
              (const :tag "Find, read and change Org headings" org)))

(defcustom familiar-mcp-disabled-tools nil
  "Names of tools not offered, whatever `familiar-mcp-powers' allows.
For instance \"messages\".  Each tool offered costs the model its
description, so one no agent uses may go."
  :type '(repeat string))

(defcustom familiar-mcp-max-chars 40000
  "Characters a buffer_text, messages or eval_elisp call returns at most."
  :type 'natnum)

(defcustom familiar-mcp-eval-timeout 10
  "Seconds an eval_elisp call may take.
Only while Emacs waits: a busy loop can't be cut short."
  :type 'number)

(defvar familiar-mcp-edit-function nil
  "A function (FILE FN) that calls FN in FILE's buffer for an edit, or nil.
It returns `saved' or `in-buffer'.  For a buffer that merges what changed
on disk with unsaved edits (for instance Doom's +merge-edit-file).")

(defvar familiar-mcp-stale-files-function nil
  "A function that lists files loaded in this Emacs but edited since, or nil.
`load_files' names them, so that an agent sees which it forgot.")

(defun familiar-mcp--throw (fmt &rest args)
  "Fail the tool call with a message from FMT and ARGS, as `format' does.
The error is mcp-server-lib's when that serves the call (the old stdio
script), else familiar's own; either becomes an `isError' result."
  (let ((text (apply #'format fmt args)))
    (if (featurep 'mcp-server-lib)
        (mcp-server-lib-tool-throw text)
      (signal 'familiar-mcp-tool-error (list text)))))

(defun familiar-mcp--buffer (file)
  "A live buffer visiting FILE as it is on disk, without displaying it.
Agents edit files on disk and quote lines from there, so a buffer left
behind by an earlier call is reverted first; one with unsaved edits is
refused, as its lines may not match."
  (let* ((path (expand-file-name file))
         (buf (find-buffer-visiting path)))
    (unless (file-readable-p path) (familiar-mcp--throw "Cannot read %s" path))
    (when (and buf (not (verify-visited-file-modtime buf)))
      (if (buffer-modified-p buf)
          (familiar-mcp--throw "%s has unsaved changes in Emacs and changed on disk" path)
        (with-current-buffer buf (revert-buffer t t t))))
    (or buf (find-file-noselect path t))))

(defun familiar-mcp--goto (line symbol)
  "Move to LINE (1-based string or number) and onto SYMBOL there."
  (let ((n (if (stringp line) (string-to-number line) line)))
    (unless (and (integerp n) (> n 0)) (familiar-mcp--throw "Bad line: %S" line))
    (goto-char (point-min))
    (forward-line (1- n))
    (when (and symbol (not (string-empty-p symbol)))
      (unless (search-forward symbol (line-end-position) t)
        (familiar-mcp--throw "%s not found on line %d" symbol n))
      (goto-char (match-beginning 0)))))

(defun familiar-mcp--format (xrefs)
  "XREFS as \"file:line: summary\" lines, relative to the project when possible."
  (if (null xrefs) "No results."
    (let ((root (when-let* ((pr (project-current))) (project-root pr))))
      (mapconcat
       (lambda (x)
         (let* ((loc (xref-item-location x))
                (file (xref-location-group loc))
                (line (or (xref-location-line loc)
                          ;; elisp (and some other) locations have no line
                          ;; until resolved to a marker.
                          (ignore-errors
                            (let ((m (xref-location-marker loc)))
                              (with-current-buffer (marker-buffer m)
                                (line-number-at-pos m)))))))
           (format "%s:%s: %s"
                   (if (and root file (file-in-directory-p file root))
                       (file-relative-name file root)
                     file)
                   (or line "?")
                   (string-trim (substring-no-properties (xref-item-summary x))))))
       (seq-take xrefs familiar-mcp-max-results)
       "\n"))))

(defun familiar-mcp--xref (kind file line symbol)
  "Resolve KIND (definitions or references) at FILE LINE SYMBOL."
  (with-current-buffer (familiar-mcp--buffer file)
    (save-excursion
      (familiar-mcp--goto line symbol)
      (let* ((backend (or (xref-find-backend) (familiar-mcp--throw "No xref backend")))
             (id (or (xref-backend-identifier-at-point backend)
                     (familiar-mcp--throw "No identifier at %s:%s" file line))))
        (concat (format "[%s via %s]\n" kind backend)
                (familiar-mcp--format
                 (if (eq kind 'definitions)
                     (xref-backend-definitions backend id)
                   (xref-backend-references backend id))))))))

(defun familiar-mcp-definitions (file line &optional symbol)
  "Find where the symbol at FILE:LINE is defined, using Emacs's xref backend.
SYMBOL names it; without SYMBOL, the one at the line start.

MCP Parameters:
  file - Absolute path of the file containing the use
  line - Line number (1-based) of the use
  symbol - The identifier on that line (recommended; else the line start)"
  (familiar-mcp--xref 'definitions file line symbol))

(defun familiar-mcp-references (file line &optional symbol)
  "Find references to the symbol at FILE:LINE, using Emacs's xref backend.
SYMBOL names it; without SYMBOL, the one at the line start.

MCP Parameters:
  file - Absolute path of the file containing the symbol
  line - Line number (1-based) of the symbol
  symbol - The identifier on that line (recommended; else the line start)"
  (familiar-mcp--xref 'references file line symbol))

(defun familiar-mcp--flatten (index &optional prefix)
  "Flatten an imenu INDEX into (NAME . POSITION), nested names joined by PREFIX."
  (cl-loop for (name . rest) in index
           for full = (if prefix (concat prefix "/" name) name)
           if (imenu--subalist-p (cons name rest))
           append (familiar-mcp--flatten rest full)
           else if (not (string-prefix-p "*" name))
           collect (cons full (if (overlayp rest) (overlay-start rest) rest))))

(defun familiar-mcp-outline (file)
  "List the definitions in FILE with their line numbers, from imenu.

MCP Parameters:
  file - Absolute path of the file"
  (with-current-buffer (familiar-mcp--buffer file)
    (let* ((imenu-auto-rescan t)
           (index (save-excursion (ignore-errors (imenu--make-index-alist t))))
           (items (familiar-mcp--flatten index)))
      (if (null items) "No outline (no imenu support for this mode)."
        (mapconcat (lambda (it)
                     (format "%d: %s" (line-number-at-pos (cdr it)) (car it)))
                   (sort items (lambda (a b) (< (cdr a) (cdr b))))
                   "\n")))))

;;;; Buffers, evaluation, edits (`familiar-mcp-powers')

(defun familiar-mcp--cut (text)
  "TEXT, cut at `familiar-mcp-max-chars', saying so."
  (if (> (length text) familiar-mcp-max-chars)
      (concat (substring text 0 familiar-mcp-max-chars)
              (format "\n[… %d more characters cut]" (- (length text) familiar-mcp-max-chars)))
    text))

(defun familiar-mcp--number (value what)
  "VALUE (a string, number or nil) as a positive integer or nil; WHAT names it."
  (cond ((or (null value) (equal value "")) nil)
        ((and (integerp value) (> value 0)) value)
        ((and (stringp value) (string-match-p "\\`[0-9]+\\'" value)
              (> (string-to-number value) 0))
         (string-to-number value))
        (t (familiar-mcp--throw "Bad %s: %S" what value))))

(defun familiar-mcp--lines (start end)
  "Text of lines START to END (nil: first, last) of the current buffer."
  (save-excursion
    (save-restriction
      (widen)
      (let ((beg (if start (progn (goto-char (point-min)) (forward-line (1- start)) (point))
                   (point-min)))
            (fin (if end (progn (goto-char (point-min)) (forward-line end) (point))
                   (point-max))))
        (buffer-substring-no-properties beg (max beg fin))))))

(defun familiar-mcp-buffer-text (buffer &optional start end)
  "Text of BUFFER (a buffer's name or a file's path), lines START to END.
A file is read through its buffer: what Emacs has, unsaved edits included.

MCP Parameters:
  buffer - A buffer name (e.g. *Messages*, notes.org) or an absolute file path
  start - First line, 1-based (optional)
  end - Last line (optional)"
  (let ((buf (or (get-buffer buffer)
                 (and (file-name-absolute-p buffer) (find-buffer-visiting buffer))
                 (familiar-mcp--throw "No buffer %s (a file not open in Emacs: read it from disk)"
                                      buffer))))
    ;; The reader's cursor, for who watches the buffer (familiar-trace.el).
    (when (fboundp 'familiar-trace-seen)
      (familiar-trace-seen buf (familiar-mcp--number start "start")))
    (with-current-buffer buf
      (familiar-mcp--cut (familiar-mcp--lines (familiar-mcp--number start "start")
                                              (familiar-mcp--number end "end"))))))

(defun familiar-mcp-messages (&optional lines)
  "The last LINES (default 30) lines of *Messages*.

MCP Parameters:
  lines - How many lines from the end (optional, default 30)"
  (with-current-buffer (messages-buffer)
    (save-excursion
      (goto-char (point-max))
      (forward-line (- (or (familiar-mcp--number lines "lines") 30)))
      (familiar-mcp--cut (buffer-substring-no-properties (point) (point-max))))))

(defun familiar-mcp-eval-elisp (code)
  "Evaluate CODE (one or more forms, lexically bound) and print the last value.
A question in the minibuffer fails the call instead of waiting for the user.

MCP Parameters:
  code - Emacs Lisp: one or more forms, evaluated in order"
  (let ((forms (condition-case err
                   (let ((pos 0) forms)
                     (while (string-match-p "[^ \t\n]" (substring code pos))
                       (let ((read (read-from-string code pos)))
                         (push (car read) forms)
                         (setq pos (cdr read))))
                     (nreverse forms))
                 (error (familiar-mcp--throw "Unreadable: %s" (error-message-string err)))))
        value)
    (unless forms (familiar-mcp--throw "No form to evaluate"))
    (condition-case err
        (let ((inhibit-interaction t))
          (with-timeout (familiar-mcp-eval-timeout
                         (familiar-mcp--throw "Timed out after %ss" familiar-mcp-eval-timeout))
            (with-temp-buffer             ; a stray insert lands nowhere
              (dolist (form forms) (setq value (eval form t))))))
      (inhibited-interaction
       (familiar-mcp--throw "It asked a question (%s); not answered"
                            (error-message-string err)))
      (error (familiar-mcp--throw "%s" (error-message-string err))))
    (let ((print-length 200) (print-level 12) (print-escape-newlines nil))
      (familiar-mcp--cut (prin1-to-string value)))))

(defun familiar-mcp-load-files (files)
  "Load the Emacs Lisp FILES, one a line, in order.
The first that fails ends it.

MCP Parameters:
  files - Absolute paths of .el files, one per line"
  (let ((paths (split-string files "\n" t "[ \t]+")) done)
    (unless paths (familiar-mcp--throw "No files"))
    (dolist (path paths)
      (unless (and (file-name-absolute-p path) (file-readable-p path))
        (familiar-mcp--throw "Cannot read %s; nothing loaded" path)))
    (dolist (path paths)
      (condition-case err
          (let ((inhibit-interaction t)) (load path nil t t))
        (error (familiar-mcp--throw "%s: %s%s" path (error-message-string err)
                                    (if done (format " (loaded before: %d)" (length done))
                                      ""))))
      (push path done))
    (concat (format "Loaded %d file%s" (length done) (if (cdr done) "s" ""))
            (when-let* ((stale (and familiar-mcp-stale-files-function
                                    (ignore-errors (funcall familiar-mcp-stale-files-function)))))
              (format "\nStill the old version here, edited since: %s" (string-join stale ", "))))))

(defun familiar-mcp--edit-in-buffer (file fn)
  "Call FN in FILE's buffer; save unless it had unsaved edits.
Return `saved' or `in-buffer'.  A buffer behind the disk is reverted
first; one that is also edited is refused (`familiar-mcp-edit-function'
can merge instead)."
  (let ((buf (or (find-buffer-visiting file) (find-file-noselect file))))
    (with-current-buffer buf
      (unless (verify-visited-file-modtime buf)
        (if (buffer-modified-p)
            (familiar-mcp--throw "%s has unsaved edits and changed on disk" file)
          (revert-buffer t t t)))
      (let ((had-edits (buffer-modified-p)))
        (save-excursion (save-restriction (widen) (goto-char (point-min)) (funcall fn)))
        (if had-edits 'in-buffer (save-buffer) 'saved)))))

(defun familiar-mcp-edit-file (file old new)
  "Replace the one OLD in FILE with NEW, through FILE's buffer in Emacs.
Unsaved edits there are kept: then the change stays in the buffer.

MCP Parameters:
  file - Absolute path of the file
  old - The exact text to replace; it must occur once
  new - What replaces it"
  (let ((path (expand-file-name file)))
    (unless (file-name-absolute-p file) (familiar-mcp--throw "Not an absolute path: %s" file))
    (unless (file-writable-p path) (familiar-mcp--throw "Cannot write %s" path))
    (when (equal old "") (familiar-mcp--throw "old is empty"))
    (let ((result
           (funcall (or familiar-mcp-edit-function #'familiar-mcp--edit-in-buffer)
                    path
                    (lambda ()
                      (let ((case-fold-search nil) (count 0) at)
                        (while (search-forward old nil t)
                          (setq count (1+ count) at (match-beginning 0)))
                        (unless (= count 1)
                          (familiar-mcp--throw (if (zerop count) "old not found in %s"
                                                 "old occurs %d times in %s; give more context")
                                               (if (zerop count) path count) path))
                        ;; Only what differs is changed: what OLD and NEW
                        ;; begin and end with alike stays as it is, whose it
                        ;; was (familiar-trace.el), and undo takes back less.
                        (let* ((same (compare-strings old nil nil new nil nil))
                               (short (min (length old) (length new)))
                               (head (if (eq same t) short (1- (abs same))))
                               (tail 0))
                          (while (and (< (+ head tail) short)
                                      (eq (aref old (- (length old) tail 1))
                                          (aref new (- (length new) tail 1))))
                            (setq tail (1+ tail)))
                          (goto-char (+ at head))
                          (delete-char (- (length old) head tail))
                          (insert (substring new head (- (length new) tail)))))))))
      (format "%s: %s" (abbreviate-file-name path)
              (if (eq result 'saved) "changed and saved"
                "changed in its buffer, not saved (it has unsaved edits)")))))

(defconst familiar-mcp--power-tools
  '((buffers
     (familiar-mcp-buffer-text
      :id "buffer_text" :read-only t
      :description "Text of a buffer in the user's Emacs (any buffer, or a file as Emacs has it, unsaved edits included), optionally some lines.")
     (familiar-mcp-messages
      :id "messages" :read-only t
      :description "The last lines of Emacs's *Messages* buffer: what Emacs reported."))
    (eval
     (familiar-mcp-eval-elisp
      :id "eval_elisp" :read-only nil
      :description "Evaluate Emacs Lisp in the user's running Emacs and get the printed value. Questions in the minibuffer fail instead of waiting. Don't signal or kill Emacs.")
     (familiar-mcp-load-files
      :id "load_files" :read-only nil
      :description "Load Emacs Lisp files into the user's running Emacs, in order, e.g. after editing them."))
    (org . familiar-mcp-org-tools)
    (edit
     (familiar-mcp-edit-file
      :id "edit_file" :read-only nil
      :description "Replace one exact occurrence of text in a file through its buffer in the user's Emacs. Use this, not a disk write, for files the user may have open (Org notes): their unsaved edits are kept.")))
  "Tools of each of `familiar-mcp-powers', or the variable that holds them.")

(defvar familiar-mcp--tools)

(defun familiar-mcp--tools-of (power)
  "The specs of the tools POWER gives; those of `code' are always there."
  (pcase (if (eq power 'code) familiar-mcp--tools
           (alist-get power familiar-mcp--power-tools))
    ((and (pred symbolp) (pred identity) variable)
     ;; Org itself is loaded only when an agent may use it.
     (require 'familiar-mcp-org)
     (symbol-value variable))
    (tools tools)))

(defun familiar-mcp--tool-specs ()
  "Return the tools to register.
The code tools and those of `familiar-mcp-powers', without
`familiar-mcp-disabled-tools'."
  (seq-remove
   (lambda (spec) (member (plist-get (cdr spec) :id) familiar-mcp-disabled-tools))
   (append (familiar-mcp--tools-of 'code)
           (cl-loop for (power . _) in familiar-mcp--power-tools
                    when (memq power familiar-mcp-powers)
                    append (familiar-mcp--tools-of power)))))

(defconst familiar-mcp--tools
  '((familiar-mcp-definitions
     :id "definitions" :read-only t
     :description "Semantic go-to-definition from the user's Emacs (LSP via eglot when running, else etags/elisp). More precise than grep for overloaded or common names.")
    (familiar-mcp-references
     :id "references" :read-only t
     :description "Semantic find-references from the user's Emacs (LSP via eglot when running, else etags/elisp).")
    (familiar-mcp-outline
     :id "outline" :read-only t
     :description "Structural outline of a file (functions, types, headings) with line numbers, from Emacs's imenu."))
  "Tool specs for `mcp-server-lib-register-server'.")

;;;; The tools for familiar's own protocol engine (`familiar-mcp-rpc')

(defconst familiar-mcp--param-types
  '((line . integer) (start . integer) (end . integer) (lines . integer)
    (limit . integer))
  "The JSON type of each parameter that is not a string.")

(defun familiar-mcp--param-descriptions (fn)
  "Alist PARAM → description from FN's docstring section \"MCP Parameters:\"."
  (let ((doc (or (documentation fn t) "")) result)
    (when (string-match "^MCP Parameters:\n" doc)
      (dolist (line (split-string (substring doc (match-end 0)) "\n"))
        (when (string-match "\\`[ \t]+\\([a-z][a-z0-9-]*\\) - \\(.+\\)\\'" line)
          (push (cons (intern (match-string 1 line)) (match-string 2 line)) result))))
    result))

(defun familiar-mcp--rpc-tool (spec)
  "SPEC, as `familiar-mcp--tools' has it, as a tool of `familiar-mcp-rpc'."
  (pcase-let* ((`(,fn . ,props) spec)
               (descriptions (familiar-mcp--param-descriptions fn))
               (optional nil)
               (params
                (cl-loop for arg in (help-function-arglist fn t)
                         if (eq arg '&optional) do (setq optional t)
                         else unless (eq arg '&rest)
                         collect (list arg (alist-get arg familiar-mcp--param-types 'string)
                                       (or (alist-get arg descriptions) (symbol-name arg))
                                       optional))))
    (list :name (plist-get props :id) :function fn
          :description (plist-get props :description)
          :params params
          :read-only (plist-get props :read-only)
          :destructive (memq fn '(familiar-mcp-eval-elisp)))))

(defun familiar-mcp--instructions ()
  "What the model is told about the tools offered now."
  (concat "Code navigation from the user's running Emacs. Prefer `definitions'/`references' over grep for symbols; pass the absolute file, the 1-based line and the symbol text."
          (when familiar-mcp-powers
            " Use buffer_text, messages, eval_elisp and edit_file (those offered) instead of emacsclient in a shell.")
          (when (memq 'org familiar-mcp-powers)
            " For Org tasks and notes use the org_* tools rather than eval_elisp: each does a whole step (state, tags and dated note together) in one call.")))

(defun familiar-mcp--powers-changed (_symbol _new operation _where)
  "Tell connected agents their tools changed (OPERATION `set' or `makunbound')."
  (when (memq operation '(set makunbound))
    ;; After the change: a watcher runs before the variable is set.
    (run-at-time 0 nil #'familiar-mcp-rpc-tools-changed)))

(defun familiar-mcp-use-rpc ()
  "Serve the tools through `familiar-mcp-rpc' (the socket, the bridge)."
  (require 'familiar-mcp-rpc)
  (setq familiar-mcp-rpc-tools-function
        (lambda () (mapcar #'familiar-mcp--rpc-tool (familiar-mcp--tool-specs)))
        familiar-mcp-rpc-instructions-function #'familiar-mcp--instructions)
  (dolist (variable '(familiar-mcp-powers familiar-mcp-disabled-tools))
    (add-variable-watcher variable #'familiar-mcp--powers-changed)))

;;;###autoload
(defun familiar-mcp-start ()
  "Register the familiar MCP server; used as the stdio script's init function."
  (require 'mcp-server-lib)
  (mcp-server-lib-register-server
   :id "familiar" :name "familiar-emacs"
   :instructions (familiar-mcp--instructions)
   :tools (familiar-mcp--tool-specs))
  ;; Shared with other servers (elisp-dev-mcp) and other Claude sessions;
  ;; starting twice is an error.
  (unless (bound-and-true-p mcp-server-lib--running)
    (mcp-server-lib-start)))

;;;###autoload
(defun familiar-mcp-stop ()
  "Unregister the familiar MCP server; the stdio script's stop function."
  (mcp-server-lib-unregister-server "familiar"))

(provide 'familiar-mcp)
;;; familiar-mcp.el ends here
