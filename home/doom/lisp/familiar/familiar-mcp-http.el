;;; familiar-mcp-http.el --- familiar's MCP server over HTTP, inside Emacs -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The MCP Streamable HTTP transport, served by Emacs itself: an agent
;; attaches with a URL instead of a stdio program.  The protocol is
;; `familiar-mcp-rpc', the same engine the Unix socket uses
;; (`familiar-mcp-socket'): both eras, asynchronous tools, cancellation,
;; progress, the traffic log and `familiar-mcp-connections'.  This file
;; only carries its messages over HTTP.
;;
;;   M-x familiar-mcp-http-start   serve on 127.0.0.1:`familiar-mcp-http-port'
;;   M-x familiar-mcp-http-stop
;;   claude mcp add --transport http "emacs" http://127.0.0.1:PORT/mcp \
;;     --header "Authorization: Bearer $(cat ~/.local/state/emacs/familiar-mcp-http-token)"
;;
;; How HTTP's requests map onto the engine's connections:
;; - one endpoint, /mcp; each POST carries one JSON-RPC message
;; - legacy era: `initialize' opens a session, a connection of its own; its
;;   id comes back in the Mcp-Session-Id header and the client sends it
;;   with every later request.  An unknown session id: 404 (the client then
;;   starts again).  DELETE with the id ends the session.
;; - modern era (version metadata on every request): no session; each
;;   request gets a connection for as long as it is answered
;; - a request is answered with one application/json object, or with an
;;   event stream when there is more to say first: `subscriptions/listen'
;;   (its notifications, as long as the client listens) and a `tools/call'
;;   that asked for progress
;; - a notification or response: 202, no body
;; - GET: 405 (no stream opened by the server, so a legacy session doesn't
;;   hear that the tools changed; the modern era listens instead)
;; - an unknown MCP-Protocol-Version header: 400
;; - the Origin header is checked (DNS rebinding): only localhost passes
;; - bound to 127.0.0.1; every request needs the bearer token, kept in a
;;   0600 file so a restart doesn't change it
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'familiar-mcp-rpc)

(declare-function familiar-mcp-use-rpc "familiar-mcp" ())

(defgroup familiar-mcp-http nil
  "Familiar's MCP server over HTTP."
  :group 'familiar)

(defcustom familiar-mcp-http-port 39391
  "Port on 127.0.0.1.  Fixed, so an agent's configuration keeps working."
  :type 'natnum)

(defcustom familiar-mcp-http-token-file
  (expand-file-name "emacs/familiar-mcp-http-token"
                    (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Where the bearer token is kept (mode 0600)."
  :type 'file)

(defvar familiar-mcp-http-protocol-versions
  (append familiar-mcp-rpc-modern-versions familiar-mcp-rpc-legacy-versions)
  "MCP-Protocol-Version values accepted; others get 400.")

(defvar familiar-mcp-http--server nil "The listening process.")

(defvar familiar-mcp-http-public-paths nil
  "Paths served without the token (discovery documents, like an A2A agent card).")

(defvar familiar-mcp-http-routes nil
  "Alist PATH-PREFIX → HANDLER for endpoints besides /mcp (same token).
HANDLER is called with METHOD PATH HEADERS BODY and returns
\(STATUS EXTRA-HEADERS BODY), (:async FN) where FN is called with a
function taking those three, or (:sse FN) where FN is called with SEND
\(one event's data, and optionally its name) and CLOSE.  nil passes the
request on.")

(defvar familiar-mcp-http--on-close nil
  "Bound while a handler's (:async FN) or (:sse FN) is called.
Its value is a function taking a function to call when the client's
connection closes.")

(defvar familiar-mcp-http-waiting-p nil
  "While an (:async FN) handler is called: says whether its client still waits.
A function of no arguments, non-nil while the request's connection is
open.  A handler that answers much later (after asking the user) keeps it
to learn whether anyone is left to answer.")

;;;; Token

(defun familiar-mcp-http--random-hex ()
  "64 hex digits from the kernel's random source.
Not from `random': seeded from the clock and the process id, it can be
guessed by who knows when Emacs started."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary))
      (call-process "head" "/dev/urandom" t nil "-c" "32"))
    (unless (= (buffer-size) 32) (error "No random bytes from /dev/urandom"))
    (mapconcat (lambda (byte) (format "%02x" byte)) (buffer-string) "")))

(defun familiar-mcp-http-token ()
  "The bearer token, created on first use."
  (if (file-readable-p familiar-mcp-http-token-file)
      (string-trim (with-temp-buffer
                     (insert-file-contents familiar-mcp-http-token-file)
                     (buffer-string)))
    (let ((token (familiar-mcp-http--random-hex)))
      (make-directory (file-name-directory familiar-mcp-http-token-file) t)
      (with-file-modes #o600
        (with-temp-file familiar-mcp-http-token-file (insert token "\n")))
      token)))

(defun familiar-mcp-http--token-ok-p (header)
  "Whether the Authorization HEADER carries the token."
  (and header
       (string-match "\\`Bearer[ \t]+\\(\\S-+\\)" header)
       ;; Compare digests: the time taken doesn't depend on the token.
       (equal (secure-hash 'sha256 (match-string 1 header))
              (secure-hash 'sha256 (familiar-mcp-http-token)))))

;;;; Requests

(defun familiar-mcp-http--parse (raw)
  "Parse RAW bytes of an HTTP request into (METHOD PATH HEADERS BODY).
Nil if incomplete, `:bad' when it can never become a request.  HEADERS
is an alist with downcased names; BODY is decoded UTF-8."
  (when-let* ((end (string-search "\r\n\r\n" raw)))
    (let* ((lines (split-string (substring raw 0 end) "\r\n"))
           (start (split-string (car lines) " "))
           (headers (delq nil (mapcar (lambda (l)
                                        (when (string-match "\\`\\([^:]+\\):[ \t]*\\(.*\\)\\'" l)
                                          (cons (downcase (match-string 1 l)) (match-string 2 l))))
                                      (cdr lines))))
           (length (string-to-number (or (alist-get "content-length" headers nil nil #'equal) "0")))
           (body-start (+ end 4)))
      (cond ((/= (length start) 3) :bad)
            ((< (- (length raw) body-start) length) nil)   ; body still arriving
            (t (list (nth 0 start) (nth 1 start) headers
                     (decode-coding-string (substring raw body-start (+ body-start length)) 'utf-8)))))))

(defun familiar-mcp-http--origin-ok-p (origin)
  "Whether ORIGIN (or its absence: not a browser) may talk to us."
  (or (null origin)
      (string-match-p "\\`https?://\\(?:localhost\\|127\\.0\\.0\\.1\\|\\[::1\\]\\)\\(?::[0-9]+\\)?\\'" origin)))

;;;; MCP: HTTP requests onto the engine's connections

(cl-defstruct (familiar-mcp-http--link (:constructor familiar-mcp-http--link-make) (:copier nil))
  "What the engine's connection CONN needs to answer over HTTP."
  conn
  session                               ; its Mcp-Session-Id, or nil: one request's
  (waiting (make-hash-table :test 'equal)) ; request id → (SEND . STREAM-P)
  stream)                               ; the newest open event stream: (SEND . CLOSE)

(defvar familiar-mcp-http--sessions (make-hash-table :test 'equal)
  "Mcp-Session-Id → its `familiar-mcp-http--link'.")

(defun familiar-mcp-http--link (session)
  "A new link and engine connection; SESSION is its id, or nil."
  (let ((link (familiar-mcp-http--link-make :session session)))
    (setf (familiar-mcp-http--link-conn link)
          (familiar-mcp-rpc-connect (lambda (bytes) (familiar-mcp-http--deliver link bytes))
                                    :label (if session (format "http %s" (substring session 0 8)) "http")))
    (when session (puthash session link familiar-mcp-http--sessions))
    link))

(defun familiar-mcp-http--end (link)
  "Forget LINK and its connection."
  (when-let* ((session (familiar-mcp-http--link-session link)))
    (remhash session familiar-mcp-http--sessions))
  (when-let* ((stream (familiar-mcp-http--link-stream link)))
    (setf (familiar-mcp-http--link-stream link) nil)
    (funcall (cdr stream)))
  (familiar-mcp-rpc-disconnected (familiar-mcp-http--link-conn link)))

(defun familiar-mcp-http--deliver (link bytes)
  "Send BYTES, one message from LINK's connection, to whoever waits for it.
A response goes to its request; a notification to the newest open event
stream, or nowhere."
  (let* ((message (json-parse-string bytes :object-type 'alist :null-object :null :false-object :false))
         (id (alist-get 'id message))
         (waiter (and (assq 'id message) (not (assq 'method message))
                      (gethash id (familiar-mcp-http--link-waiting link)))))
    (cond
     (waiter
      (remhash id (familiar-mcp-http--link-waiting link))
      (funcall (car waiter) bytes)
      (when (and (null (familiar-mcp-http--link-session link))
                 (zerop (hash-table-count (familiar-mcp-http--link-waiting link))))
        (familiar-mcp-http--end link)))
     ((familiar-mcp-http--link-stream link)
      (funcall (car (familiar-mcp-http--link-stream link)) bytes)))))

(defun familiar-mcp-http--when-gone (link id)
  "Cancel LINK's request ID, whose client is no longer waiting for it.
A tool still running for it is told (`familiar-mcp-rpc-cancelled-p'), a
subscription ends, and a connection made for that request alone closes."
  (when familiar-mcp-http--on-close
    (funcall familiar-mcp-http--on-close
             (lambda ()
               (remhash id (familiar-mcp-http--link-waiting link))
               (familiar-mcp-rpc--cancel (familiar-mcp-http--link-conn link) id)
               (when (and (familiar-mcp-http--link-stream link)
                          (zerop (hash-table-count (familiar-mcp-http--link-waiting link))))
                 (setf (familiar-mcp-http--link-stream link) nil))
               (when (and (null (familiar-mcp-http--link-session link))
                          (zerop (hash-table-count (familiar-mcp-http--link-waiting link))))
                 (familiar-mcp-http--end link))))))

(defun familiar-mcp-http--stream-p (message)
  "Whether MESSAGE (a request) is answered with an event stream."
  (let ((params (alist-get 'params message)))
    (or (equal (alist-get 'method message) "subscriptions/listen")
        (and (equal (alist-get 'method message) "tools/call") (listp params)
             (let ((meta (alist-get '_meta params)))
               (and (listp meta) (alist-get 'progressToken meta)))))))

(defun familiar-mcp-http--mcp (method headers body)
  "Answer a request to /mcp: METHOD, HEADERS, BODY as parsed."
  (let* ((header (lambda (name) (alist-get name headers nil nil #'equal)))
         (session (funcall header "mcp-session-id"))
         (link (and session (gethash session familiar-mcp-http--sessions)))
         (version (funcall header "mcp-protocol-version")))
    (cond
     ((and session (not link)) (list 404 nil "Unknown session"))
     ((equal method "DELETE")
      (if link (progn (familiar-mcp-http--end link) (list 200 nil ""))
        (list 400 nil "No session")))
     ((not (equal method "POST")) (list 405 '(("Allow" . "POST, DELETE")) ""))
     ((and version (not (member version familiar-mcp-http-protocol-versions)))
      (list 400 nil "Unsupported MCP-Protocol-Version"))
     (t
      (let ((message (ignore-errors (json-parse-string body :object-type 'alist))))
        (cond
         ((not (and (consp message) (consp (car message))))
          (list 400 '(("Content-Type" . "application/json"))
                "{\"jsonrpc\":\"2.0\",\"error\":{\"code\":-32700,\"message\":\"Parse error\"}}"))
         ;; A notification or a response: for the session, if any.
         ((not (and (assq 'method message) (assq 'id message)))
          (when link (familiar-mcp-rpc-receive (familiar-mcp-http--link-conn link) body))
          (list 202 nil ""))
         (t
          (let* ((initialize (equal (alist-get 'method message) "initialize"))
                 (link (cond (link)
                             (initialize (familiar-mcp-http--link
                                          (familiar-mcp-http--random-hex)))
                             (t (familiar-mcp-http--link nil))))
                 (id (alist-get 'id message))
                 (extra (when initialize `(("Mcp-Session-Id" . ,(familiar-mcp-http--link-session link)))))
                 (go (lambda () (familiar-mcp-rpc-receive (familiar-mcp-http--link-conn link) body))))
            (if (familiar-mcp-http--stream-p message)
                (list :sse
                      (lambda (send close)
                        (setf (familiar-mcp-http--link-stream link) (cons send close))
                        (puthash id (cons (lambda (bytes)
                                            (funcall send bytes)
                                            (unless (equal (alist-get 'method message) "subscriptions/listen")
                                              (when (eq (car (familiar-mcp-http--link-stream link)) send)
                                                (setf (familiar-mcp-http--link-stream link) nil))
                                              (funcall close)))
                                          t)
                                 (familiar-mcp-http--link-waiting link))
                        (familiar-mcp-http--when-gone link id)
                        (funcall go)))
              (list :async
                    (lambda (respond)
                      (puthash id (cons (lambda (bytes)
                                          (funcall respond 200 (cons '("Content-Type" . "application/json") extra)
                                                   bytes))
                                        nil)
                               (familiar-mcp-http--link-waiting link))
                      (familiar-mcp-http--when-gone link id)
                      (funcall go))))))))))))

(defun familiar-mcp-http-respond (method path headers body)
  "Return the response to an HTTP request.
It is (STATUS EXTRA-HEADERS BODY-STRING), (:async FN) or (:sse FN), as
for `familiar-mcp-http-routes'.
METHOD, PATH, HEADERS and BODY are the request's, as parsed."
  (let ((header (lambda (name) (alist-get name headers nil nil #'equal))))
    (cond
     ((not (familiar-mcp-http--origin-ok-p (funcall header "origin")))
      (list 403 nil "Forbidden origin"))
     ((and (not (member (car (split-string path "?")) familiar-mcp-http-public-paths))
           (not (familiar-mcp-http--token-ok-p (funcall header "authorization"))))
      (list 401 '(("WWW-Authenticate" . "Bearer")) "Unauthorized"))
     ((when-let* ((route (seq-find (lambda (r) (string-prefix-p (car r) path))
                                   familiar-mcp-http-routes)))
        (funcall (cdr route) method path headers body)))
     ((not (equal (car (split-string path "?")) "/mcp"))
      (list 404 nil "Not found"))
     (t (familiar-mcp-http--mcp method headers body)))))

(defun familiar-mcp-http--reason (status)
  "The reason phrase for HTTP STATUS."
  (pcase status (200 "OK") (202 "Accepted") (400 "Bad Request") (401 "Unauthorized")
         (403 "Forbidden") (404 "Not Found") (405 "Method Not Allowed") (_ "Error")))

(defun familiar-mcp-http--bytes (s)
  "S as UTF-8 bytes (`json-serialize' already gives those)."
  (if (multibyte-string-p s) (encode-coding-string s 'utf-8) s))

(defun familiar-mcp-http--write (proc string &optional end)
  "Send STRING, if any, to PROC, and with END close it.
A client may hang up between the check that it is there and the writing
\(an agent that was stopped, a request that ran into its timeout): that is
its good right, not an error in Emacs.  It counts as closed then."
  (condition-case err
      (progn (when string (process-send-string proc string))
             (when end (process-send-eof proc)))
    (error
     (when (process-live-p proc) (signal (car err) (cdr err)))
     (familiar-mcp-http--sentinel proc nil))))

(defun familiar-mcp-http--send (proc status extra body)
  "Answer on PROC with STATUS, EXTRA headers and BODY, then close it."
  (let ((bytes (familiar-mcp-http--bytes (or body ""))))
    (familiar-mcp-http--write
     proc
     (concat (format "HTTP/1.1 %d %s\r\n" status (familiar-mcp-http--reason status))
             (mapconcat (lambda (h) (format "%s: %s\r\n" (car h) (cdr h))) extra "")
             (unless (assoc "Content-Type" extra) "Content-Type: text/plain; charset=utf-8\r\n")
             (format "Content-Length: %d\r\nConnection: close\r\n\r\n" (length bytes))
             bytes)
     t)))

(defun familiar-mcp-http--sentinel (proc _event)
  "When PROC, a client's connection, has closed: run its :on-close."
  (unless (process-live-p proc)
    (when-let* ((f (process-get proc :on-close)))
      (process-put proc :on-close nil)
      (funcall f))))

(defun familiar-mcp-http--filter (proc chunk)
  "Add CHUNK to PROC's request and answer it once it is complete."
  (let ((raw (concat (or (process-get proc :raw) "") chunk)))
    (process-put proc :raw raw)
    (pcase (familiar-mcp-http--parse raw)
      ('nil nil)
      (:bad (familiar-mcp-http--send proc 400 nil "Bad request"))
      (`(,method ,path ,headers ,body)
       (process-put proc :raw nil)
       (pcase (condition-case err (familiar-mcp-http-respond method path headers body)
                (error (list 500 nil (error-message-string err))))
         (`(:async ,fn)
          (let ((familiar-mcp-http-waiting-p (lambda () (process-live-p proc)))
                (familiar-mcp-http--on-close (lambda (f) (process-put proc :on-close f))))
            (funcall fn (lambda (status extra out)
                          (when (process-live-p proc)
                            (familiar-mcp-http--send proc status extra out))))))
         (`(:sse ,fn)
          (familiar-mcp-http--write proc "HTTP/1.1 200 OK\r\nContent-Type: text/event-stream\r\nCache-Control: no-cache\r\nConnection: close\r\n\r\n")
          (let ((familiar-mcp-http--on-close (lambda (f) (process-put proc :on-close f))))
           (funcall fn
                   (lambda (data &optional event)
                     (when (process-live-p proc)
                       (familiar-mcp-http--write
                        proc (concat (if event (format "event: %s\n" event) "")
                                     "data: " (familiar-mcp-http--bytes data) "\n\n"))))
                   (lambda () (when (process-live-p proc) (familiar-mcp-http--write proc nil t))))))
         (`(,status ,extra ,out) (familiar-mcp-http--send proc status extra out)))))))

;;;; Commands

;;;###autoload
(defun familiar-mcp-http-start (&optional port)
  "Serve familiar's MCP tools at http://127.0.0.1:PORT/mcp."
  (interactive)
  (familiar-mcp-http-stop)
  (unless familiar-mcp-rpc-tools-function
    (require 'familiar-mcp)
    (familiar-mcp-use-rpc))
  (familiar-mcp-http-token)
  (setq familiar-mcp-http--server
        (make-network-process :name "familiar-mcp-http" :server t
                              :host "127.0.0.1" :service (or port familiar-mcp-http-port)
                              :family 'ipv4 :coding 'binary :noquery t
                              :filter #'familiar-mcp-http--filter
                              :sentinel #'familiar-mcp-http--sentinel))
  (let ((url (familiar-mcp-http-url)))
    (when (called-interactively-p 'interactive)
      (message "familiar MCP at %s (token in %s)" url
               (abbreviate-file-name familiar-mcp-http-token-file)))
    url))

;;;###autoload
(defun familiar-mcp-http-stop ()
  "Stop serving MCP over HTTP; end its sessions."
  (interactive)
  (when (process-live-p familiar-mcp-http--server)
    (delete-process familiar-mcp-http--server))
  (setq familiar-mcp-http--server nil)
  (dolist (link (hash-table-values familiar-mcp-http--sessions))
    (familiar-mcp-http--end link)))

(defun familiar-mcp-http-url ()
  "The endpoint, while serving."
  (when (process-live-p familiar-mcp-http--server)
    (format "http://127.0.0.1:%d/mcp" (process-contact familiar-mcp-http--server :service))))

(provide 'familiar-mcp-http)
;;; familiar-mcp-http.el ends here
