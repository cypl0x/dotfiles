;;; familiar-mcp-socket.el --- Emacs's MCP server on a Unix socket -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Emacs listens on a Unix socket beside emacsclient's, in the same
;; private directory (`server-socket-dir', mode 0700):
;;
;;   $XDG_RUNTIME_DIR/emacs/server.mcp      for the server named "server"
;;
;; An agent starts the bridge, `familiar-mcp serve' (a small Lean program,
;; lean/ in this package), as its stdio MCP server; the bridge connects
;; here once and passes the agent's lines through, both ways.  The framing
;; is MCP's stdio framing, which the specification allows on any byte
;; stream: one JSON-RPC message per line, no newline inside one.  So:
;;
;; - one connection per agent session, open as long as it runs: no
;;   emacsclient started for each message, no Lisp string quoting;
;; - Emacs can speak first: tools-list changes reach the agent;
;; - several agents at once, each its own connection (`familiar-mcp-connections').
;;
;; Turn it on with `familiar-mcp-socket-mode' (a global minor mode).
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'familiar-mcp-rpc)

(defvar server-socket-dir)
(defvar server-name)
(declare-function server-ensure-safe-dir "server" (dir))

(defgroup familiar-mcp-socket nil
  "Emacs's MCP server on a Unix socket."
  :group 'familiar)

(defcustom familiar-mcp-socket-file nil
  "The socket's path; nil: SERVER-NAME.mcp in `server-socket-dir'.
The bridge finds the default one by the server's name (its --server)."
  :type '(choice (const :tag "Beside emacsclient's socket" nil) file))

(defcustom familiar-mcp-socket-max-line (* 64 1024 1024)
  "Bytes one message may have; a longer one closes the connection."
  :type 'natnum)

(defvar familiar-mcp-socket--server nil "The listening process.")

(defvar familiar-mcp-socket--count 0 "Connections accepted, for their labels.")

(defun familiar-mcp-socket-file ()
  "The socket's path."
  (or familiar-mcp-socket-file
      (progn (require 'server)
             ;; Started with --daemon=NAME, Emacs sets `server-name' to NAME only after the
             ;; command line and the init files: the daemon's own name comes first.
             (let ((name (if (stringp (daemonp)) (daemonp) server-name)))
               (expand-file-name (concat name ".mcp") server-socket-dir)))))

(defun familiar-mcp-socket--live-p (file)
  "Whether some process listens on the socket FILE."
  (condition-case nil
      (let ((p (make-network-process :name "familiar-mcp-probe" :family 'local
                                     :service file :noquery t)))
        (delete-process p)
        t)
    (file-error nil)))

(defun familiar-mcp-socket--filter (proc chunk)
  "Hand on each complete line in CHUNK, bytes from PROC.
The part of a line not yet complete is kept as a list of pieces, joined
once its newline arrives: linear in the bytes, however they are split."
  (let ((conn (process-get proc :conn))
        (start 0))
    (while-let ((nl (string-search "\n" chunk start)))
      (let* ((pieces (process-get proc :pieces))
             (line (if pieces
                       (apply #'concat (nreverse (cons (substring chunk start nl) pieces)))
                     (substring chunk start nl))))
        (process-put proc :pieces nil)
        (process-put proc :pending 0)
        (unless (string-blank-p line)
          (familiar-mcp-rpc-receive conn line)))
      (setq start (1+ nl)))
    (when (< start (length chunk))
      (let ((size (+ (or (process-get proc :pending) 0) (- (length chunk) start))))
        (if (> size familiar-mcp-socket-max-line)
            (progn (familiar-mcp-rpc--log conn "··" "message too long; closing")
                   (delete-process proc))
          (process-put proc :pieces (cons (substring chunk start) (process-get proc :pieces)))
          (process-put proc :pending size))))))

(defun familiar-mcp-socket--sentinel (proc _event)
  "Forget PROC's connection when it closes."
  (unless (process-live-p proc)
    (when-let* ((conn (process-get proc :conn)))
      (familiar-mcp-rpc-disconnected conn))))

(defun familiar-mcp-socket--accept (_server proc _message)
  "Make a connection for PROC, just accepted."
  (set-process-coding-system proc 'binary 'binary)
  (set-process-query-on-exit-flag proc nil)
  (process-put proc :conn
               (familiar-mcp-rpc-connect
                (lambda (bytes)
                  (when (process-live-p proc)
                    (process-send-string proc (concat bytes "\n"))))
                :close (lambda () (when (process-live-p proc) (delete-process proc)))
                :label (format "#%d" (cl-incf familiar-mcp-socket--count)))))

(defun familiar-mcp-socket-start ()
  "Listen on `familiar-mcp-socket-file'.  Return the path."
  (familiar-mcp-socket-stop)
  (let ((file (familiar-mcp-socket-file)))
    (require 'server)
    (server-ensure-safe-dir (file-name-directory file))
    (when (file-exists-p file)
      (if (familiar-mcp-socket--live-p file)
          (user-error "Another process listens on %s (another Emacs?); set `server-name' or `familiar-mcp-socket-file'"
                      file)
        (delete-file file)))             ; left behind by an Emacs that died
    (setq familiar-mcp-socket--server
          (make-network-process :name "familiar-mcp-socket" :server t :family 'local
                                :service file :coding 'binary :noquery t
                                :filter #'familiar-mcp-socket--filter
                                :sentinel #'familiar-mcp-socket--sentinel
                                :log #'familiar-mcp-socket--accept))
    (set-file-modes file #o600)
    file))

(defun familiar-mcp-socket-stop ()
  "Stop listening and close every connection."
  (when (process-live-p familiar-mcp-socket--server)
    (let ((file (process-contact familiar-mcp-socket--server :service)))
      (delete-process familiar-mcp-socket--server)
      (when (and (stringp file) (file-exists-p file)) (delete-file file))))
  (setq familiar-mcp-socket--server nil)
  (dolist (proc (process-list))
    (when (process-get proc :conn)
      (delete-process proc))))

;;;###autoload
(define-minor-mode familiar-mcp-socket-mode
  "Serve familiar's MCP tools to agents on a Unix socket.
Agents connect through the bridge, `familiar-mcp serve'."
  :global t
  :group 'familiar-mcp-socket
  (if familiar-mcp-socket-mode
      (progn
        (require 'familiar-mcp)
        (familiar-mcp-use-rpc)
        (let ((file (familiar-mcp-socket-start)))
          (add-hook 'kill-emacs-hook #'familiar-mcp-socket-stop)
          (when (called-interactively-p 'interactive)
            (message "MCP on %s" (abbreviate-file-name file)))))
    (remove-hook 'kill-emacs-hook #'familiar-mcp-socket-stop)
    (familiar-mcp-socket-stop)))

(declare-function familiar-mcp-use-rpc "familiar-mcp" ())

(provide 'familiar-mcp-socket)
;;; familiar-mcp-socket.el ends here
