;;; familiar-mcp-rpc.el --- MCP's messages, both protocol eras, for any transport -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The Model Context Protocol as Emacs serves it to agents, apart from how
;; the bytes travel.  A transport (`familiar-mcp-socket': a Unix socket,
;; one connection per agent) makes a connection with a function that sends
;; one message, then hands it every line it receives; this answers.
;;
;; Both eras of the protocol, as a dual-era server:
;;
;; - modern (2026-07-28): no handshake; every request carries its version
;;   and the client's capabilities in `_meta'.  `server/discover',
;;   `subscriptions/listen' (tools-list changes), `resultType' on every
;;   result, `ttlMs'/`cacheScope' on cacheable ones, the server's identity
;;   in each result's `_meta'.
;; - legacy (2025-11-25 back to 2024-11-05): `initialize', then requests
;;   without version metadata; `ping'; `notifications/tools/list_changed'.
;;
;; A request picks its era by how it is sent: version metadata means
;; modern, anything after `initialize' without it legacy.  Claude Code
;; probes with `server/discover' and stays modern when that answers.
;;
;; The tools are Lisp functions declared in a list (`familiar-mcp' builds
;; it from `familiar-mcp-powers'), each with its parameters' JSON types,
;; read again for every `tools/list': change the powers and every connected
;; agent is told its tools changed.  What this adds to mcp-server-lib:
;;
;; - the native JSON parser and printer (C), not json.el;
;; - calls run after the process filter returns, in order, where C-g
;;   reaches them (a filter runs with quitting inhibited): C-g during an
;;   agent's evaluation fails that call and leaves Emacs alone;
;; - asynchronous tools (one that waits for the user answers later; Emacs
;;   is not blocked meanwhile), cancellation (`notifications/cancelled'),
;;   progress (`familiar-mcp-rpc-progress');
;; - input checked against each tool's schema; failures and tool errors
;;   come back as `isError' results, which the model can act on;
;; - a log of the traffic (`familiar-mcp-rpc-log') and a list of the
;;   connected agents (`familiar-mcp-connections').
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

;;;; Configuration

(defgroup familiar-mcp-rpc nil
  "Familiar's MCP protocol engine."
  :group 'familiar)

(defconst familiar-mcp-rpc-modern-versions '("2026-07-28")
  "Protocol versions served without a handshake, newest first.")

(defconst familiar-mcp-rpc-legacy-versions '("2025-11-25" "2025-06-18" "2025-03-26" "2024-11-05")
  "Protocol versions served after `initialize', newest first.")

(defcustom familiar-mcp-rpc-log nil
  "Whether to log every message in the buffer *familiar-mcp-log*."
  :type 'boolean)

(defcustom familiar-mcp-rpc-log-max-chars 4000
  "Characters of one message the log keeps."
  :type 'natnum)

(defcustom familiar-mcp-rpc-log-max-lines 5000
  "Lines the log keeps; older ones are dropped."
  :type 'natnum)

(defcustom familiar-mcp-rpc-tools-ttl 300000
  "Milliseconds a client may cache the tools list (modern `ttlMs').
Clients that subscribe are told of changes at once anyway."
  :type 'natnum)

(defvar familiar-mcp-rpc-server-info
  '((name . "familiar-emacs") (title . "Emacs (familiar)") (version . "0.1.0"))
  "The server's identity, as MCP's Implementation object.")

(defvar familiar-mcp-rpc-instructions-function nil
  "A function of no arguments returning the instructions for the model, or nil.")

(defvar familiar-mcp-rpc-tools-function nil
  "A function of no arguments returning the tools, in the order listed.
Each tool is a plist:

  :name        the tool's name (string)
  :function    the function called, with the parameters in order
  :title       a short name for people (optional)
  :description what it does, for the model
  :params      ((NAME TYPE DESCRIPTION [optional]) ...), NAME a symbol,
               TYPE `string', `integer', `number' or `boolean'
  :read-only   non-nil when it changes nothing
  :destructive non-nil when it may change things irreversibly
  :async       non-nil: FUNCTION gets a function to call with the result
               as its first argument, and may return before calling it")

(define-error 'familiar-mcp-tool-error "Tool failed" 'user-error)

;;;; Connections

(cl-defstruct (familiar-mcp-rpc-conn
               (:constructor familiar-mcp-rpc--conn-make)
               (:copier nil))
  "One client: an agent's session, through one transport connection."
  send                                  ; (lambda (BYTES)): one message, no newline
  close                                 ; (lambda ()) or nil
  (label "client")                      ; for people: the log, the list
  hello                                 ; what the bridge said of the agent (alist)
  legacy                                ; the legacy version agreed by `initialize'
  initialized                           ; legacy: `notifications/initialized' seen
  client-info                           ; the client's Implementation object (alist)
  (inflight (make-hash-table :test 'equal)) ; id → `familiar-mcp-rpc-call'
  (subscriptions (make-hash-table :test 'equal)) ; listen id → notification filter
  (queue nil)                           ; lines received, not yet handled (reversed)
  timer                                 ; the pending drain
  (since (float-time))
  (requests 0)
  (errors 0)
  last-tool
  closed)

(cl-defstruct (familiar-mcp-rpc-call
               (:constructor familiar-mcp-rpc--call-make)
               (:copier nil))
  "A request being answered."
  conn id method tool modern progress-token (progress -1) cancelled done
  (started (float-time)))

(defvar familiar-mcp-rpc--conns nil "The open connections, newest first.")

(defvar familiar-mcp-rpc--call nil
  "The call whose tool runs now (for `familiar-mcp-rpc-progress').")

;;;; Who an agent is

(defvar familiar-footprint--actor nil
  "What of familiar's changes buffers right now (a tool name, \"@inline\"), or nil.
Changes made meanwhile go in familiar-footprint.el's ledger.")

(defcustom familiar-mcp-rpc-agent-name-functions
  '(familiar-mcp-rpc-claude-session-name)
  "Functions that name the agent on a connection, tried in order.
Each is called with the connection (see `familiar-mcp-rpc-conn-hello' and
`familiar-mcp-rpc-conn-client-info') and returns a name or nil.  With none
the agent is called by its client and its directory."
  :type 'hook :group 'familiar-mcp-rpc)

(defvar familiar-mcp-rpc--names (make-hash-table :test #'eq :weakness 'key)
  "Connection to (TIME . NAME): the agent's name as asked last.")

(defun familiar-mcp-rpc-claude-session-name (conn)
  "The name Claude Code gives the session on CONN, or nil.
Read from the file Claude Code keeps for each of its processes."
  (when-let* ((pid (alist-get 'pid (familiar-mcp-rpc-conn-hello conn)))
              (file (expand-file-name (format "sessions/%s.json" pid)
                                      (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude")))
              ((file-readable-p file))
              (name (ignore-errors
                      (with-temp-buffer
                        (insert-file-contents file)
                        (gethash "name" (json-parse-buffer))))))
    (and (stringp name) (not (string-empty-p name)) name)))

(defun familiar-mcp-rpc-agent-id (conn)
  "Return an id for the agent on CONN alone: its client and its process."
  (let ((hello (familiar-mcp-rpc-conn-hello conn)))
    ;; Without a process to go by (a call from a shell), the client alone.
    (concat (format "%s" (or (alist-get 'name (familiar-mcp-rpc-conn-client-info conn))
                             (alist-get 'client hello) "agent"))
            (when-let* ((pid (alist-get 'pid hello))) (format ":%s" pid)))))

(defun familiar-mcp-rpc-agent-name (conn)
  "What to call the agent on CONN (asked anew at most every half minute)."
  (let ((known (gethash conn familiar-mcp-rpc--names)))
    (if (and known (< (- (float-time) (car known)) 30))
        (cdr known)
      (let* ((hello (familiar-mcp-rpc-conn-hello conn))
             (cwd (alist-get 'cwd hello))
             (client (or (alist-get 'name (familiar-mcp-rpc-conn-client-info conn))
                         (alist-get 'client hello) "agent"))
             (name (or (run-hook-with-args-until-success
                        'familiar-mcp-rpc-agent-name-functions conn)
                       (if (and (stringp cwd) (not (string-empty-p cwd)))
                           (format "%s in %s" client
                                   (file-name-nondirectory (directory-file-name cwd)))
                         (format "%s" client)))))
        (puthash conn (cons (float-time) name) familiar-mcp-rpc--names)
        name))))

(defun familiar-mcp-rpc-connect (send &rest props)
  "A new connection sending each message with SEND, a function of its bytes.
PROPS: :close (a function ending the transport), :label."
  (let ((conn (familiar-mcp-rpc--conn-make :send send :close (plist-get props :close)
                                           :label (or (plist-get props :label) "client"))))
    (push conn familiar-mcp-rpc--conns)
    (familiar-mcp-rpc--log conn "··" "connected")
    (familiar-mcp-rpc--refresh-list)
    conn))

(defun familiar-mcp-rpc-disconnected (conn)
  "Forget CONN after its transport closed; cancel what it asked for."
  (unless (familiar-mcp-rpc-conn-closed conn)
    (setf (familiar-mcp-rpc-conn-closed conn) t)
    (maphash (lambda (_ call) (setf (familiar-mcp-rpc-call-cancelled call) t))
             (familiar-mcp-rpc-conn-inflight conn))
    (clrhash (familiar-mcp-rpc-conn-inflight conn))
    (clrhash (familiar-mcp-rpc-conn-subscriptions conn))
    (when (timerp (familiar-mcp-rpc-conn-timer conn))
      (cancel-timer (familiar-mcp-rpc-conn-timer conn)))
    (setq familiar-mcp-rpc--conns (delq conn familiar-mcp-rpc--conns))
    (familiar-mcp-rpc--log conn "··" "disconnected")
    (familiar-mcp-rpc--refresh-list)))

(defun familiar-mcp-rpc-close (conn)
  "End CONN from this side."
  (when-let* ((close (familiar-mcp-rpc-conn-close conn))) (funcall close))
  (familiar-mcp-rpc-disconnected conn))

;;;; The log

(defvar-local familiar-mcp-rpc--log-lines 0
  "Lines in the log buffer.")

(defun familiar-mcp-rpc--log-buffer ()
  "The log buffer: read-only for people, no undo (it only grows)."
  (or (get-buffer "*familiar-mcp-log*")
      (with-current-buffer (get-buffer-create "*familiar-mcp-log*")
        (buffer-disable-undo)
        (setq buffer-read-only t)
        (current-buffer))))

(defun familiar-mcp-rpc--log (conn direction text)
  "Log TEXT of CONN going DIRECTION (\"->\" in, \"<-\" out, \"··\" an event)."
  (when familiar-mcp-rpc-log
    (with-current-buffer (familiar-mcp-rpc--log-buffer)
      (let* ((inhibit-read-only t)
             (text (if (multibyte-string-p text) text (decode-coding-string text 'utf-8 t)))
             (text (if (> (length text) familiar-mcp-rpc-log-max-chars)
                       (concat (substring text 0 familiar-mcp-rpc-log-max-chars) " […]")
                     text)))
        (save-excursion
          (goto-char (point-max))
          (setq familiar-mcp-rpc--log-lines (1+ familiar-mcp-rpc--log-lines))
          (insert (format-time-string "%T.%3N ") (familiar-mcp-rpc-conn-label conn) " " direction " "
                  text "\n")
          ;; A running count: counting the lines of the whole log for every message made each
          ;; one cost milliseconds once the log was long.
          (let ((i 0))
            (while (setq i (string-search "\n" text i))
              (setq i (1+ i) familiar-mcp-rpc--log-lines (1+ familiar-mcp-rpc--log-lines))))
          (when (> familiar-mcp-rpc--log-lines familiar-mcp-rpc-log-max-lines)
            (goto-char (point-min))
            (forward-line (/ familiar-mcp-rpc-log-max-lines 10))
            (delete-region (point-min) (point))
            (setq familiar-mcp-rpc--log-lines (count-lines (point-min) (point-max)))))))))

;;;; Sending

(defconst familiar-mcp-rpc--meta-version (intern "io.modelcontextprotocol/protocolVersion"))
(defconst familiar-mcp-rpc--meta-caps (intern "io.modelcontextprotocol/clientCapabilities"))
(defconst familiar-mcp-rpc--meta-client (intern "io.modelcontextprotocol/clientInfo"))
(defconst familiar-mcp-rpc--meta-server (intern "io.modelcontextprotocol/serverInfo"))
(defconst familiar-mcp-rpc--meta-subscription (intern "io.modelcontextprotocol/subscriptionId"))

(defun familiar-mcp-rpc--send (conn message)
  "Send MESSAGE (an alist) on CONN, unless it is closed."
  (unless (familiar-mcp-rpc-conn-closed conn)
    (let ((bytes (json-serialize message :null-object :null :false-object :false)))
      (familiar-mcp-rpc--log conn "<-" bytes)
      (condition-case err
          (funcall (familiar-mcp-rpc-conn-send conn) bytes)
        (error (familiar-mcp-rpc--log conn "··" (format "send failed: %s" (error-message-string err)))
               (familiar-mcp-rpc-disconnected conn))))))

(defun familiar-mcp-rpc--respond (conn id result &optional modern)
  "Answer request ID on CONN with RESULT (an alist), MODERN or legacy."
  (familiar-mcp-rpc--send
   conn `((jsonrpc . "2.0") (id . ,id)
          (result . ,(if modern
                         `((resultType . "complete") ,@result
                           (_meta . ((,familiar-mcp-rpc--meta-server . ,familiar-mcp-rpc-server-info))))
                       result)))))

(defun familiar-mcp-rpc--error (conn id code message &optional data)
  "Answer request ID on CONN with error CODE, MESSAGE and DATA."
  (cl-incf (familiar-mcp-rpc-conn-errors conn))
  (familiar-mcp-rpc--send
   conn `((jsonrpc . "2.0") (id . ,(or id :null))
          (error . ((code . ,code) (message . ,message) ,@(and data `((data . ,data))))))))

(defun familiar-mcp-rpc--notify (conn method &optional params)
  "Send notification METHOD with PARAMS (an alist) on CONN."
  (familiar-mcp-rpc--send conn `((jsonrpc . "2.0") (method . ,method)
                                 ,@(and params `((params . ,params))))))

;;;; Receiving

(defvar familiar-mcp-rpc--draining nil
  "Non-nil while received lines are handled: lines arriving meanwhile wait.")

(defun familiar-mcp-rpc-receive (conn line)
  "Take LINE, one message received on CONN (UTF-8 bytes or text).
Messages are handled in the order received, at once when nothing else is
being handled (in the caller, usually a process filter; a tool call can
still be quit, see `familiar-mcp-rpc--run'), else as soon as that is done.
Handling them at once matters: an Emacs that returned to its command loop
first redisplays its frames, a millisecond or more for every message."
  (unless (familiar-mcp-rpc-conn-closed conn)
    (push line (familiar-mcp-rpc-conn-queue conn))
    (if (or familiar-mcp-rpc--draining familiar-mcp-rpc--call)
        (unless (timerp (familiar-mcp-rpc-conn-timer conn))
          (setf (familiar-mcp-rpc-conn-timer conn)
                (run-at-time 0 nil #'familiar-mcp-rpc--drain conn)))
      (familiar-mcp-rpc--drain conn))))

(defun familiar-mcp-rpc--drain (conn)
  "Handle the lines CONN received, oldest first."
  (when (timerp (familiar-mcp-rpc-conn-timer conn))
    (cancel-timer (familiar-mcp-rpc-conn-timer conn)))
  (setf (familiar-mcp-rpc-conn-timer conn) nil)
  (let ((familiar-mcp-rpc--draining t)
        (lines (nreverse (familiar-mcp-rpc-conn-queue conn))))
    (setf (familiar-mcp-rpc-conn-queue conn) nil)
    (while lines
      (let ((line (pop lines)))
        (unless (familiar-mcp-rpc-conn-closed conn)
          (condition-case err
              (familiar-mcp-rpc-handle conn line)
            (error
             (familiar-mcp-rpc--log conn "··" (format "internal error: %s" (error-message-string err)))
             (familiar-mcp-rpc--error conn nil -32603 (format "Internal error: %s"
                                                              (error-message-string err))))))))
    (familiar-mcp-rpc--refresh-list)))

(defun familiar-mcp-rpc--parse (line)
  "LINE parsed: objects as alists (`{}' as nil), arrays as vectors."
  (json-parse-string (if (multibyte-string-p line) line (decode-coding-string line 'utf-8 t))
                     :object-type 'alist :array-type 'array
                     :null-object :null :false-object :false))

(defun familiar-mcp-rpc-handle (conn line)
  "Answer LINE received on CONN, now."
  (familiar-mcp-rpc--log conn "->" line)
  (let ((message (condition-case err (familiar-mcp-rpc--parse line)
                   (json-error (familiar-mcp-rpc--error conn nil -32700
                                                        (format "Parse error: %s" (error-message-string err)))
                               :bad))))
    (cond
     ((eq message :bad))
     ((not (and (listp message) message (consp (car message))))
      ;; An array (a batch, not part of MCP since 2025-06-18) or a scalar.
      (familiar-mcp-rpc--error conn nil -32600 "Invalid Request: one JSON-RPC object per line"))
     (t
      (let* ((id (alist-get 'id message))
             (method (alist-get 'method message))
             (params (alist-get 'params message)))
        (cond
         ((not (equal (alist-get 'jsonrpc message) "2.0"))
          (familiar-mcp-rpc--error conn id -32600 "Invalid Request: not JSON-RPC 2.0"))
         ((and method (not (stringp method)))
          (familiar-mcp-rpc--error conn id -32600 "Invalid Request: method is not a string"))
         ((and method (assq 'id message))
          (if (or (stringp id) (integerp id))
              (familiar-mcp-rpc--request conn id method (if (listp params) params nil))
            (familiar-mcp-rpc--error conn nil -32600 "Invalid Request: id must be a string or an integer")))
         (method (familiar-mcp-rpc--notification conn method (if (listp params) params nil)))
         ((assq 'id message)
          ;; A response: this server sends no requests.
          (familiar-mcp-rpc--log conn "··" "a response to nothing, ignored"))
         (t (familiar-mcp-rpc--error conn id -32600 "Invalid Request")))))))
  nil)

(defun familiar-mcp-rpc--notification (conn method params)
  "Act on notification METHOD with PARAMS from CONN."
  (pcase method
    ("notifications/initialized" (setf (familiar-mcp-rpc-conn-initialized conn) t))
    ("notifications/cancelled" (familiar-mcp-rpc--cancel conn (alist-get 'requestId params)))
    ("$/familiar/hello"
     (setf (familiar-mcp-rpc-conn-hello conn) params)
     (when-let* ((client (alist-get 'client params)))
       (setf (familiar-mcp-rpc-conn-label conn)
             (format "%s[%s]" client (or (alist-get 'pid params) "?")))))
    (_ (familiar-mcp-rpc--log conn "··" (format "notification %s ignored" method)))))

(defun familiar-mcp-rpc--cancel (conn id)
  "Cancel CONN's request ID: an in-flight call or a subscription."
  (when-let* ((call (gethash id (familiar-mcp-rpc-conn-inflight conn))))
    (setf (familiar-mcp-rpc-call-cancelled call) t)
    (remhash id (familiar-mcp-rpc-conn-inflight conn))
    (familiar-mcp-rpc--log conn "··" (format "call %s cancelled" id)))
  (when (gethash id (familiar-mcp-rpc-conn-subscriptions conn))
    (remhash id (familiar-mcp-rpc-conn-subscriptions conn))
    (familiar-mcp-rpc--log conn "··" (format "subscription %s ended" id))))

;;;; Requests

(defun familiar-mcp-rpc--supported ()
  "Every protocol version served, newest first."
  (vconcat familiar-mcp-rpc-modern-versions familiar-mcp-rpc-legacy-versions))

(defun familiar-mcp-rpc--request (conn id method params)
  "Answer CONN's request ID: METHOD with PARAMS."
  (cl-incf (familiar-mcp-rpc-conn-requests conn))
  (let* ((meta (alist-get '_meta params))
         (version (and (listp meta) (alist-get familiar-mcp-rpc--meta-version meta))))
    (cond
     ((equal method "initialize") (familiar-mcp-rpc--initialize conn id params))
     ;; Modern: version metadata on the request itself.
     (version
      (cond
       ((not (member version familiar-mcp-rpc-modern-versions))
        (familiar-mcp-rpc--error conn id -32022 "Unsupported protocol version"
                                 `((supported . ,(familiar-mcp-rpc--supported))
                                   (requested . ,version))))
       ((not (assq familiar-mcp-rpc--meta-caps meta))
        (familiar-mcp-rpc--error conn id -32602
                                 "Invalid params: _meta lacks io.modelcontextprotocol/clientCapabilities"))
       (t
        (when-let* ((client (alist-get familiar-mcp-rpc--meta-client meta)))
          (setf (familiar-mcp-rpc-conn-client-info conn) client))
        (pcase method
          ("server/discover" (familiar-mcp-rpc--discover conn id))
          ("tools/list" (familiar-mcp-rpc--tools-list conn id t))
          ("tools/call" (familiar-mcp-rpc--tools-call conn id params t))
          ("subscriptions/listen" (familiar-mcp-rpc--listen conn id params))
          (_ (familiar-mcp-rpc--error conn id -32601 (format "Method not found: %s" method)))))))
     ((equal method "ping") (familiar-mcp-rpc--respond conn id nil))
     ;; Legacy: after `initialize'.
     ((familiar-mcp-rpc-conn-legacy conn)
      (pcase method
        ("tools/list" (familiar-mcp-rpc--tools-list conn id nil))
        ("tools/call" (familiar-mcp-rpc--tools-call conn id params nil))
        (_ (familiar-mcp-rpc--error conn id -32601 (format "Method not found: %s" method)))))
     (t
      (familiar-mcp-rpc--error
       conn id -32602
       (format "Invalid params: no _meta io.modelcontextprotocol/protocolVersion and no initialize before; this server speaks %s"
               (mapconcat #'identity (familiar-mcp-rpc--supported) ", ")))))))

(defun familiar-mcp-rpc--capabilities ()
  "Return this server's capabilities."
  '((tools . ((listChanged . t)))))

(defun familiar-mcp-rpc--instructions ()
  "The instructions for the model, or nil."
  (and familiar-mcp-rpc-instructions-function
       (funcall familiar-mcp-rpc-instructions-function)))

(defun familiar-mcp-rpc--initialize (conn id params)
  "Answer CONN's legacy handshake ID with PARAMS."
  (let* ((asked (alist-get 'protocolVersion params))
         (version (if (member asked familiar-mcp-rpc-legacy-versions) asked
                    (car familiar-mcp-rpc-legacy-versions)))
         (instructions (familiar-mcp-rpc--instructions)))
    (setf (familiar-mcp-rpc-conn-legacy conn) version
          (familiar-mcp-rpc-conn-initialized conn) nil
          (familiar-mcp-rpc-conn-client-info conn) (alist-get 'clientInfo params))
    (familiar-mcp-rpc--respond
     conn id `((protocolVersion . ,version)
               (capabilities . ,(familiar-mcp-rpc--capabilities))
               (serverInfo . ,familiar-mcp-rpc-server-info)
               ,@(and instructions `((instructions . ,instructions)))))))

(defun familiar-mcp-rpc--discover (conn id)
  "Answer CONN's `server/discover' ID."
  (let ((instructions (familiar-mcp-rpc--instructions)))
    (familiar-mcp-rpc--respond
     conn id `((supportedVersions . ,(familiar-mcp-rpc--supported))
               (capabilities . ,(familiar-mcp-rpc--capabilities))
               ,@(and instructions `((instructions . ,instructions)))
               (ttlMs . ,familiar-mcp-rpc-tools-ttl)
               (cacheScope . "private"))
     t)))

(defun familiar-mcp-rpc--listen (conn id params)
  "Open CONN's subscription ID with the notification filter in PARAMS."
  (let* ((asked (alist-get 'notifications params))
         (granted (and (listp asked) (eq (alist-get 'toolsListChanged asked) t)
                       '((toolsListChanged . t)))))
    (puthash id (or granted '((none . t))) (familiar-mcp-rpc-conn-subscriptions conn))
    ;; The request stays open: its response is the subscription's end.
    (familiar-mcp-rpc--notify conn "notifications/subscriptions/acknowledged"
                              `((_meta . ((,familiar-mcp-rpc--meta-subscription . ,id)))
                                (notifications . ,granted)))))

;;;; Tools

(defun familiar-mcp-rpc-tools ()
  "The tools offered now."
  (and familiar-mcp-rpc-tools-function (funcall familiar-mcp-rpc-tools-function)))

(defun familiar-mcp-rpc--json-type (type)
  "The JSON Schema type name of TYPE."
  (pcase type
    ('integer "integer") ('number "number") ('boolean "boolean") (_ "string")))

(defun familiar-mcp-rpc--input-schema (tool)
  "TOOL's parameters as a JSON Schema object."
  (let ((params (plist-get tool :params)))
    `((type . "object")
      (properties . ,(or (mapcar (pcase-lambda (`(,name ,type ,description . ,_))
                                   `(,name . ((type . ,(familiar-mcp-rpc--json-type type))
                                              (description . ,description))))
                                 params)
                         nil))
      (required . ,(vconcat (cl-loop for (name _ _ optional) in params
                                     unless optional collect (symbol-name name))))
      (additionalProperties . :false))))

(defun familiar-mcp-rpc--tool-entry (tool)
  "TOOL as `tools/list' describes it."
  (let ((read-only (plist-get tool :read-only)))
    `((name . ,(plist-get tool :name))
      ,@(and (plist-get tool :title) `((title . ,(plist-get tool :title))))
      (description . ,(plist-get tool :description))
      (inputSchema . ,(familiar-mcp-rpc--input-schema tool))
      (annotations . ((readOnlyHint . ,(if read-only t :false))
                      (destructiveHint . ,(if (and (not read-only) (plist-get tool :destructive)) t :false))
                      (idempotentHint . ,(if read-only t :false))
                      (openWorldHint . :false))))))

(defun familiar-mcp-rpc--tools-list (conn id modern)
  "Answer CONN's `tools/list' ID, MODERN or legacy."
  (familiar-mcp-rpc--respond
   conn id `((tools . ,(vconcat (mapcar #'familiar-mcp-rpc--tool-entry (familiar-mcp-rpc-tools))))
             ,@(and modern `((ttlMs . ,familiar-mcp-rpc-tools-ttl) (cacheScope . "private"))))
   modern))

(defun familiar-mcp-rpc--check-arguments (tool arguments)
  "TOOL's ARGUMENTS (an alist) in parameter order, or a string saying what's wrong."
  (let ((params (plist-get tool :params)))
    (or (cl-loop for (key . _) in arguments
                 unless (assq key params)
                 return (format "Unexpected parameter: %s (this tool takes %s)" key
                                (if params (mapconcat (lambda (p) (symbol-name (car p))) params ", ")
                                  "none")))
        (cl-loop for (name type _ optional) in params
                 for cell = (assq name arguments)
                 for value = (cdr cell)
                 if (and (not optional) (or (null cell) (eq value :null)))
                 return (format "Missing required parameter: %s" name)
                 else if (and cell (not (eq value :null))
                              (not (pcase type
                                     ('integer (integerp value))
                                     ('number (numberp value))
                                     ('boolean (memq value '(t :false)))
                                     (_ (stringp value)))))
                 return (format "Parameter %s must be %s, not %s" name
                                (pcase type ('integer "an integer") ('number "a number")
                                       ('boolean "true or false") (_ "a string"))
                                (json-serialize value :null-object :null :false-object :false))
                 else collect (pcase value
                                (:null nil) (:false nil)
                                (_ value))))))

(defun familiar-mcp-rpc--content (value)
  "A tool's return VALUE as MCP content items (a vector)."
  (cond ((null value) (vector '((type . "text") (text . ""))))
        ((stringp value) (vector `((type . "text") (text . ,(substring-no-properties value)))))
        ((vectorp value) value)
        ((and (consp value) (consp (car value)) (assq 'type value)) (vector value))
        ((and (consp value) (consp (car value))) (vconcat value))
        (t (vector `((type . "text") (text . ,(prin1-to-string value)))))))

(defvar familiar-mcp-rpc-usage (make-hash-table :test #'equal)
  "Tool name to a plist (:calls :errors :chars) since Emacs started.")

(defun familiar-mcp-rpc--count (tool content error-p)
  "Count a call of TOOL that answered CONTENT, an error if ERROR-P."
  (let ((use (gethash tool familiar-mcp-rpc-usage))
        (chars (cl-loop for item across content
                        for text = (alist-get 'text item)
                        when (stringp text) sum (length text))))
    (puthash tool (list :calls (1+ (or (plist-get use :calls) 0))
                        :errors (+ (or (plist-get use :errors) 0) (if error-p 1 0))
                        :chars (+ (or (plist-get use :chars) 0) chars))
             familiar-mcp-rpc-usage)))

(defun familiar-mcp-rpc--finish (call value &optional error-p)
  "End CALL with VALUE, a tool error when ERROR-P."
  (let ((conn (familiar-mcp-rpc-call-conn call))
        (content (familiar-mcp-rpc--content value)))
    (unless (or (familiar-mcp-rpc-call-done call) (familiar-mcp-rpc-call-cancelled call)
                (familiar-mcp-rpc-conn-closed conn))
      (setf (familiar-mcp-rpc-call-done call) t)
      (remhash (familiar-mcp-rpc-call-id call) (familiar-mcp-rpc-conn-inflight conn))
      (when error-p (cl-incf (familiar-mcp-rpc-conn-errors conn)))
      (familiar-mcp-rpc--count (familiar-mcp-rpc-call-tool call) content error-p)
      (familiar-mcp-rpc--respond conn (familiar-mcp-rpc-call-id call)
                                 `((content . ,content)
                                   (isError . ,(if error-p t :false)))
                                 (familiar-mcp-rpc-call-modern call))
      (familiar-mcp-rpc--refresh-list))))

(defun familiar-mcp-rpc--failure (err)
  "The text of ERR for the model."
  (pcase (car err)
    ('quit "Interrupted in Emacs (C-g)")
    ((or 'familiar-mcp-tool-error 'mcp-server-lib-tool-error) (format "%s" (cadr err)))
    (_ (error-message-string err))))

(defun familiar-mcp-rpc--tools-call (conn id params modern)
  "Answer CONN's `tools/call' ID with PARAMS, MODERN or legacy."
  (let* ((name (alist-get 'name params))
         (tool (and (stringp name)
                    (seq-find (lambda (tl) (equal (plist-get tl :name) name)) (familiar-mcp-rpc-tools))))
         (arguments (let ((a (alist-get 'arguments params))) (if (listp a) a :bad))))
    (cond
     ((not tool) (familiar-mcp-rpc--error conn id -32602 (format "Unknown tool: %s" name)))
     ((eq arguments :bad) (familiar-mcp-rpc--error conn id -32602 "Invalid params: arguments is not an object"))
     (t
      (let* ((meta (alist-get '_meta params))
             (call (familiar-mcp-rpc--call-make
                    :conn conn :id id :method "tools/call" :tool name :modern modern
                    :progress-token (and (listp meta) (alist-get 'progressToken meta))))
             (values (familiar-mcp-rpc--check-arguments tool arguments)))
        (setf (familiar-mcp-rpc-conn-last-tool conn) name)
        (puthash id call (familiar-mcp-rpc-conn-inflight conn))
        (if (stringp values)
            (familiar-mcp-rpc--finish call values t)
          (familiar-mcp-rpc--run call tool values)))))))

(defun familiar-mcp-rpc--run (call tool values)
  "Run TOOL's function for CALL with VALUES; quitting fails only the call.
What it changes in buffers meanwhile is the calling agent's
\(`familiar-footprint--actor')."
  (let ((familiar-mcp-rpc--call call)
        (familiar-footprint--actor
         (familiar-mcp-rpc-agent-name (familiar-mcp-rpc-call-conn call)))
        (fn (plist-get tool :function)))
    (condition-case err
        (let ((inhibit-quit nil))
          (if (plist-get tool :async)
              (apply fn (lambda (value &optional error-p) (familiar-mcp-rpc--finish call value error-p))
                     values)
            (familiar-mcp-rpc--finish call (apply fn values))))
      ((debug quit error) (familiar-mcp-rpc--finish call (familiar-mcp-rpc--failure err) t)))))

;;;###autoload
(defun familiar-mcp-rpc-progress (progress &optional total message)
  "Report PROGRESS (of TOTAL, with MESSAGE) for the tool call running now.
Sent only if the client asked (a progress token) and PROGRESS grew."
  (when-let* ((call familiar-mcp-rpc--call)
              (token (familiar-mcp-rpc-call-progress-token call)))
    (when (and (> progress (familiar-mcp-rpc-call-progress call))
               (not (familiar-mcp-rpc-call-done call))
               (not (familiar-mcp-rpc-call-cancelled call)))
      (setf (familiar-mcp-rpc-call-progress call) progress)
      (familiar-mcp-rpc--notify (familiar-mcp-rpc-call-conn call) "notifications/progress"
                                `((progressToken . ,token) (progress . ,progress)
                                  ,@(and total `((total . ,total)))
                                  ,@(and message `((message . ,message))))))))

(defun familiar-mcp-rpc-cancelled-p ()
  "Whether the tool call running now was cancelled (for a long tool to stop)."
  (and familiar-mcp-rpc--call (familiar-mcp-rpc-call-cancelled familiar-mcp-rpc--call)))

;;;###autoload
(defun familiar-mcp-rpc-tools-changed ()
  "Tell every connected client that wants to know that the tools changed."
  (dolist (conn familiar-mcp-rpc--conns)
    (if (familiar-mcp-rpc-conn-legacy conn)
        (when (familiar-mcp-rpc-conn-initialized conn)
          (familiar-mcp-rpc--notify conn "notifications/tools/list_changed"))
      (maphash (lambda (id filter)
                 (when (eq (alist-get 'toolsListChanged filter) t)
                   (familiar-mcp-rpc--notify
                    conn "notifications/tools/list_changed"
                    `((_meta . ((,familiar-mcp-rpc--meta-subscription . ,id)))))))
               (familiar-mcp-rpc-conn-subscriptions conn)))))

;;;; The connected agents

(defvar familiar-mcp-rpc--list-buffer "*familiar-mcp-connections*")

(defun familiar-mcp-rpc--age (since)
  "How long ago SINCE was, briefly."
  (let ((s (truncate (- (float-time) since))))
    (cond ((< s 60) (format "%ds" s)) ((< s 3600) (format "%dm" (/ s 60)))
          (t (format "%dh%02dm" (/ s 3600) (/ (% s 3600) 60))))))

(defun familiar-mcp-rpc--entries ()
  "The rows of the connections list."
  (mapcar
   (lambda (conn)
     (let ((hello (familiar-mcp-rpc-conn-hello conn))
           (client (familiar-mcp-rpc-conn-client-info conn)))
       (list conn
             (vector (or (alist-get 'name client) (alist-get 'client hello) "?")
                     (format "%s" (or (alist-get 'pid hello) ""))
                     (abbreviate-file-name (or (alist-get 'cwd hello) ""))
                     (or (familiar-mcp-rpc-conn-legacy conn)
                         (if (> (familiar-mcp-rpc-conn-requests conn) 0)
                             (car familiar-mcp-rpc-modern-versions) "–"))
                     (familiar-mcp-rpc--age (familiar-mcp-rpc-conn-since conn))
                     (format "%d" (familiar-mcp-rpc-conn-requests conn))
                     (format "%d" (hash-table-count (familiar-mcp-rpc-conn-inflight conn)))
                     (format "%d" (familiar-mcp-rpc-conn-errors conn))
                     (or (familiar-mcp-rpc-conn-last-tool conn) "")))))
   familiar-mcp-rpc--conns))

(defvar-keymap familiar-mcp-connections-mode-map
  :doc "Keys of the connections list."
  ;; Not k and l: those move the cursor for who uses evil.
  "K" #'familiar-mcp-connections-close
  "L" #'familiar-mcp-connections-log)

(define-derived-mode familiar-mcp-connections-mode tabulated-list-mode "MCP connections"
  "The agents connected to Emacs's MCP server.
\\<familiar-mcp-connections-mode-map>\\[familiar-mcp-connections-close] closes one, \
\\[familiar-mcp-connections-log] shows the traffic log, \\[revert-buffer] refreshes."
  (setq tabulated-list-format [("Client" 14 t) ("PID" 8 t) ("Directory" 30 t) ("Protocol" 11 t)
                               ("Age" 7 nil) ("Calls" 6 nil) ("Open" 5 nil) ("Errors" 7 nil)
                               ("Last tool" 0 t)]
        tabulated-list-entries #'familiar-mcp-rpc--entries)
  (tabulated-list-init-header))

;;;###autoload
(defun familiar-mcp-connections ()
  "List the agents connected to Emacs's MCP server."
  (interactive)
  (with-current-buffer (get-buffer-create familiar-mcp-rpc--list-buffer)
    (familiar-mcp-connections-mode)
    (tabulated-list-print t)
    (pop-to-buffer (current-buffer))))

(defun familiar-mcp-connections-close ()
  "Close the connection at point; its agent's bridge connects again."
  (interactive)
  (when-let* ((conn (tabulated-list-get-id)))
    (familiar-mcp-rpc-close conn)))

(defun familiar-mcp-connections-log ()
  "Show the traffic log, turning logging on."
  (interactive)
  (unless familiar-mcp-rpc-log
    (setq familiar-mcp-rpc-log t)
    (message "Logging MCP traffic from now on (familiar-mcp-rpc-log)"))
  (pop-to-buffer (get-buffer-create "*familiar-mcp-log*")))

(defun familiar-mcp-rpc--refresh-list ()
  "Redraw the connections list, if shown."
  (when-let* ((buf (get-buffer familiar-mcp-rpc--list-buffer)))
    (when (get-buffer-window buf t)
      (with-current-buffer buf (tabulated-list-print t)))))

(provide 'familiar-mcp-rpc)
;;; familiar-mcp-rpc.el ends here
