;;; familiar-agent-tools.el --- Emacs' tools for a coding agent, over MCP -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; gptel's tools are Lisp functions gptel itself calls when the model asks.
;; A coding agent runs outside Emacs and can only call what an MCP server
;; offers.  This file is that server, for any list of gptel tools: the agent
;; of an M-ß conversation gets the same tools the API's model gets
;; (`familiar-ask-tools': eval_elisp, buffer_text, describe, …), with the
;; same question before the ones that change things.
;;
;;   (familiar-agent-tools-offer TOOLS :confirm 'auto)  →  an offer
;;   (familiar-agent-tools-config OFFER)   →  a file for `claude --mcp-config'
;;   (familiar-agent-tools-withdraw OFFER)
;;
;; An offer is one endpoint of familiar's HTTP server (familiar-mcp-http.el:
;; 127.0.0.1 only, bearer token), /agent-tools/KEY, speaking as much of MCP
;; as tools need: initialize, tools/list, tools/call, ping.  The token goes
;; to the agent in a file only you can read, never on a command line.
;;
;; Whether a call waits for you is `familiar-agent-tools-confirm-function''s
;; to say, asked in the minibuffer; the agent's turn waits meanwhile, Emacs
;; doesn't.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'familiar-mcp-http)

(declare-function gptel-tool-name "gptel-request" (tool))
(declare-function gptel-tool-description "gptel-request" (tool))
(declare-function gptel-tool-args "gptel-request" (tool))
(declare-function gptel-tool-function "gptel-request" (tool))
(declare-function gptel-tool-async "gptel-request" (tool))
(declare-function gptel-tool-confirm "gptel-request" (tool))
(declare-function familiar-agent-image "familiar-agent" (file))

(defconst familiar-agent-tools-server-name "emacs"
  "What the agent knows the server as: its tools are mcp__emacs__NAME.")

(defconst familiar-agent-tools--route "/agent-tools/"
  "Path prefix of the offers on familiar's HTTP server.")

(defvar familiar-agent-tools--offers (make-hash-table :test #'equal)
  "KEY → offer, a plist (:key :tools :confirm :allowed :files).
:tools is a list of gptel tools, or a function returning one.")

(defcustom familiar-agent-tools-timeout 600
  "Seconds an agent waits for one of Emacs' tools.
That is for the tool, and before it for your answer when it asks whether
the agent may run it.  A call allowed later than this isn't made: the agent
has gone on without it by then (Claude Code's own limit is shorter, and a
late edit would come out of nowhere).  Nor is one allowed after the agent
was stopped or its turn ended."
  :type 'number
  :group 'familiar)

(defvar familiar-agent-tools-confirm-function #'familiar-agent-tools-confirm
  "Asks whether the agent may run a tool.
Called with NAME, ARGUMENTS (a plist) and a function to call with t or nil.")

;;;; Offers

(defun familiar-agent-tools--listening ()
  "The base URL of familiar's HTTP server, starting it if needed."
  (unless (process-live-p familiar-mcp-http--server)
    ;; `familiar-mcp-http-start' fails without mcp-server-lib (its own MCP
    ;; tools need it; ours don't), or with its port taken by another Emacs:
    ;; then any free port serves, the agent is told which.
    (condition-case nil
        (familiar-mcp-http-start)
      (error
       (familiar-mcp-http-token)
       (setq familiar-mcp-http--server
             (make-network-process :name "familiar-mcp-http" :server t
                                   :host "127.0.0.1" :service t
                                   :family 'ipv4 :coding 'binary :noquery t
                                   :filter #'familiar-mcp-http--filter
                                   :sentinel #'familiar-mcp-http--sentinel)))))
  (format "http://127.0.0.1:%d" (process-contact familiar-mcp-http--server :service)))

(cl-defun familiar-agent-tools-offer (tools &key (confirm 'auto))
  "Offer TOOLS (gptel tools, or a function returning them) to an agent.
CONFIRM says which calls wait for the user: t all, nil none, `auto' those
of tools made with :confirm.  Returns the offer."
  (unless (assoc familiar-agent-tools--route familiar-mcp-http-routes)
    (push (cons familiar-agent-tools--route #'familiar-agent-tools--handle)
          familiar-mcp-http-routes))
  (let* ((key (secure-hash 'sha256 (format "%s%s%s" (random t) (float-time) (emacs-pid))))
         (offer (list :key key :tools tools :confirm confirm :allowed nil :files nil)))
    (puthash key offer familiar-agent-tools--offers)
    offer))

(defun familiar-agent-tools-withdraw (offer)
  "Take OFFER back: its endpoint is gone, its files are deleted."
  (when offer
    (remhash (plist-get offer :key) familiar-agent-tools--offers)
    (dolist (file (plist-get offer :files))
      (ignore-errors (delete-file file)))))

(defun familiar-agent-tools--list (offer)
  "OFFER's tools now."
  (let ((tools (plist-get offer :tools)))
    (if (functionp tools) (funcall tools) tools)))

(defun familiar-agent-tools-names (offer)
  "The names of OFFER's tools, as the agent knows them."
  (mapcar (lambda (tool) (format "mcp__%s__%s" familiar-agent-tools-server-name
                                 (gptel-tool-name tool)))
          (familiar-agent-tools--list offer)))

(defun familiar-agent-tools-config (offer)
  "A file telling an agent where OFFER is, for `claude --mcp-config'.
Readable by you alone: it holds the server's token."
  (let ((file (make-temp-file "familiar-agent-mcp" nil ".json"))
        (url (concat (familiar-agent-tools--listening) familiar-agent-tools--route
                     (plist-get offer :key))))
    (with-file-modes #o600
      (with-temp-file file
        (insert (json-serialize
                 `(:mcpServers
                   (,(intern (concat ":" familiar-agent-tools-server-name))
                    (:type "http" :url ,url
                     ;; Milliseconds; else Claude Code gives up on a call
                     ;; while you still read what it would do.
                     :timeout ,(round (* 1000 familiar-agent-tools-timeout))
                     :headers (:Authorization ,(concat "Bearer " (familiar-mcp-http-token))))))))))
    (set-file-modes file #o600)
    (plist-put offer :files (cons file (plist-get offer :files)))
    file))

(defun familiar-agent-tools-acp-server (offer)
  "OFFER as an MCP server the way ACP describes one (for session/new).
An alist; it holds the server's token, so it goes to the agent's process
only, never into a buffer or a log."
  `((type . "http")
    (name . ,familiar-agent-tools-server-name)
    (url . ,(concat (familiar-agent-tools--listening) familiar-agent-tools--route
                    (plist-get offer :key)))
    (headers . [((name . "Authorization")
                 (value . ,(concat "Bearer " (familiar-mcp-http-token))))])))

(defun familiar-agent-tools-acp-permit (tool-call)
  "Non-nil if TOOL-CALL, of an ACP agent's permission request, is Emacs' own.
One of the tools offered here: those are granted (whether a call waits for
you is asked in Emacs, as for any agent).  The agent's other tools are not.
The tool's own name decides where the agent gives it
\(_meta.claudeCode.toolName, claude-agent-acp): a title is text the model
has a hand in (a shell command is shown as its title), and matched anywhere
in it, \"mcp__emacs__\" inside a command got that command approved.
Without the name, only a title that starts as one of ours counts."
  (let ((name (alist-get 'toolName
                         (alist-get 'claudeCode (alist-get '_meta tool-call))))
        (title (format "%s" (or (alist-get 'title tool-call) "")))
        (server familiar-agent-tools-server-name))
    (if (stringp name)
        (string-prefix-p (format "mcp__%s__" server) name)
      (and (string-match-p (format "\\`\\(?:%s: \\|mcp__%s__\\)"
                                   (regexp-quote server) (regexp-quote server))
                           title)
           t))))

(cl-defgeneric familiar-agent-tools-options (transport offer)
  "The session options that give TRANSPORT's agent OFFER's tools: a plist.
The default is Claude Code's: a file for --mcp-config."
  (ignore transport)
  (list :mcp-config (familiar-agent-tools-config offer)))

(cl-defmethod familiar-agent-tools-options ((_transport (eql 'acp)) offer)
  "OFFER as an MCP server of the ACP session; its tools need no permission."
  (list :mcp-servers (vector (familiar-agent-tools-acp-server offer))
        :permit #'familiar-agent-tools-acp-permit))

(defun familiar-agent-tools-display-name (name)
  "NAME of a tool as the agent has it, without the server's prefix.
Claude Code says mcp__SERVER__NAME, an ACP agent's title SERVER: NAME."
  (string-remove-prefix
   (concat familiar-agent-tools-server-name ": ")
   (string-remove-prefix (format "mcp__%s__" familiar-agent-tools-server-name) name)))

;;;; Tools as MCP describes them

(defun familiar-agent-tools--type (spec)
  "The JSON Schema of one argument SPEC, a plist as `gptel-make-tool' takes."
  (let ((schema (list :type (format "%s" (or (plist-get spec :type) "string")))))
    (when-let* ((description (plist-get spec :description)))
      (setq schema (plist-put schema :description description)))
    (when-let* ((enum (plist-get spec :enum)))
      (setq schema (plist-put schema :enum (vconcat enum))))
    (when-let* ((items (plist-get spec :items)))
      (setq schema (plist-put schema :items items)))
    (when-let* ((properties (plist-get spec :properties)))
      (setq schema (plist-put schema :properties properties)))
    schema))

(defun familiar-agent-tools--describe (tool)
  "TOOL, a gptel tool, as an MCP tool description (a plist)."
  (let* ((args (gptel-tool-args tool))
         (properties (cl-loop for spec in args
                              nconc (list (intern (concat ":" (plist-get spec :name)))
                                          (familiar-agent-tools--type spec))))
         (required (cl-loop for spec in args
                            unless (plist-get spec :optional)
                            collect (plist-get spec :name))))
    (list :name (gptel-tool-name tool)
          :description (or (gptel-tool-description tool) "")
          :inputSchema (list :type "object"
                             ;; An empty plist would serialize as null.
                             :properties (or properties (make-hash-table))
                             :required (vconcat required)))))

;;;; Calling one

(defvar familiar-agent-tools-preview-functions nil
  "Functions showing what a tool call would do, before you allow it.
Each is called with the tool's name and its arguments (a plist) and returns
a buffer to show beside the question (a diff of the edit, the code to be
evaluated), or nil.  The first buffer returned is shown; it is killed once
you answered.")

(defun familiar-agent-tools--preview (name arguments)
  "A buffer showing what the tool NAME would do with ARGUMENTS, or nil."
  (seq-some (lambda (fn)
              (let ((buf (ignore-errors (funcall fn name arguments))))
                (and (bufferp buf) (buffer-live-p buf) buf)))
            familiar-agent-tools-preview-functions))

(defun familiar-agent-tools-confirm (name arguments answer)
  "Ask whether the agent may run the tool NAME with ARGUMENTS; call ANSWER.
With t or nil.  Not while a minibuffer is open: the question waits.  What
the call would do is shown meanwhile, when one of
`familiar-agent-tools-preview-functions' can tell."
  (if (active-minibuffer-window)
      (run-at-time 0.5 nil #'familiar-agent-tools-confirm name arguments answer)
    (let* ((preview (familiar-agent-tools--preview name arguments))
           (window (and preview
                        (display-buffer preview
                                        '((display-buffer-reuse-window
                                           display-buffer-below-selected)
                                          (window-height . fit-window-to-buffer)))))
           (shown (truncate-string-to-width
                   (replace-regexp-in-string "\n" "⏎" (format "%S" arguments))
                   (max 20 (- (frame-width) (length name) 40)) nil nil "…")))
      (funcall answer
               (unwind-protect
                   (condition-case nil
                       (y-or-n-p (if preview
                                     (format "✦ The agent wants to run %s, as shown — allow? " name)
                                   (format "✦ The agent wants to run %s %s — allow? " name shown)))
                     (quit nil))
                 (when preview
                   (when (window-live-p window) (quit-window nil window))
                   (when (buffer-live-p preview) (kill-buffer preview))))))))

(defun familiar-agent-tools--needs-confirm-p (offer tool)
  "Whether a call of TOOL under OFFER waits for the user."
  (pcase (plist-get offer :confirm)
    ('nil nil)
    ('auto (gptel-tool-confirm tool))
    (_ t)))

(defun familiar-agent-tools--result (text &optional error)
  "TEXT as the result of a tool call (an ERROR one if non-nil).
A text whose first character has the property `familiar-image' (a file)
is that image, followed by the text."
  (let ((image (and (stringp text) (not error) (> (length text) 0)
                    (get-text-property 0 'familiar-image text))))
    (list :content
          (vconcat
           (when image
             (pcase-let ((`(,mime . ,data) (familiar-agent-image image)))
               (list (list :type "image" :data data :mimeType mime))))
           (list (list :type "text" :text (substring-no-properties (or text "")))))
          :isError (if error t :false))))

(defun familiar-agent-tools--missing (tool arguments)
  "The names of TOOL's required arguments that ARGUMENTS (a plist) lacks."
  (seq-keep (lambda (spec)
              (and (not (plist-get spec :optional))
                   (not (plist-member arguments (intern (concat ":" (plist-get spec :name)))))
                   (plist-get spec :name)))
            (gptel-tool-args tool)))

(defun familiar-agent-tools--run (tool arguments finish)
  "Call TOOL with ARGUMENTS (a plist from JSON); FINISH gets the MCP result.
A call that lacks a required argument isn't made: the agent is told.  Passed
on as nil it could do anything (`read' of nil asks in the minibuffer)."
  (let ((values (mapcar (lambda (spec)
                          (plist-get arguments (intern (concat ":" (plist-get spec :name)))))
                        (gptel-tool-args tool)))
        (missing (familiar-agent-tools--missing tool arguments))
        (to-text (lambda (value) (if (stringp value) value (format "%S" value)))))
    (condition-case err
        (cond
         (missing
          (funcall finish (familiar-agent-tools--result
                           (format "Error: missing argument%s: %s"
                                   (if (cdr missing) "s" "") (string-join missing ", "))
                           t)))
         ((gptel-tool-async tool)
          (apply (gptel-tool-function tool)
                 (lambda (value)
                   (funcall finish (familiar-agent-tools--result (funcall to-text value))))
                 values))
         (t
          (funcall finish (familiar-agent-tools--result
                           (funcall to-text (apply (gptel-tool-function tool) values))))))
      (error (funcall finish (familiar-agent-tools--result
                              (format "Error: %s" (error-message-string err)) t))))))

(defun familiar-agent-tools--call (offer params finish)
  "Answer a tools/call with PARAMS under OFFER; FINISH gets the MCP result."
  (let* ((name (plist-get params :name))
         (arguments (plist-get params :arguments))
         (tool (seq-find (lambda (tl) (equal (gptel-tool-name tl) name))
                         (familiar-agent-tools--list offer)))
         ;; Whether the agent's request is still open (nil: not known).
         ;; Read now: on the timer below the server no longer says.
         (waiting familiar-mcp-http-waiting-p))
    (cond
     ((null tool)
      (funcall finish (familiar-agent-tools--result (format "No tool named %s" name) t)))
     ((familiar-agent-tools--needs-confirm-p offer tool)
      ;; On a timer: this runs in a process filter, where a question to the
      ;; user has no business.
      (run-at-time
       0 nil
       (lambda ()
         (let ((asked (float-time)))
           (funcall familiar-agent-tools-confirm-function name arguments
                    (lambda (allowed)
                      (cond
                       ((not allowed)
                        (funcall finish (familiar-agent-tools--result
                                         "The user declined this call." t)))
                       ;; Allowed too late: the agent was told the call
                       ;; timed out and has gone on, or was stopped.
                       ((or (> (- (float-time) asked) familiar-agent-tools-timeout)
                            (and waiting (not (funcall waiting))))
                        (message "✦ familiar: %s not run: the agent had stopped waiting"
                                 name)
                        (funcall finish (familiar-agent-tools--result
                                         "The user answered too late; not run." t)))
                       (t (familiar-agent-tools--run tool arguments finish)))))))))
     (t (familiar-agent-tools--run tool arguments finish)))))

;;;; MCP over the HTTP server

(defun familiar-agent-tools--reply (id result)
  "A JSON-RPC answer to request ID with RESULT, as an HTTP response."
  (list 200 '(("Content-Type" . "application/json"))
        (json-serialize (list :jsonrpc "2.0" :id id :result result))))

(defun familiar-agent-tools--error (id code message)
  "A JSON-RPC error answer to request ID, as an HTTP response.
CODE and MESSAGE are the error's."
  (list 200 '(("Content-Type" . "application/json"))
        (json-serialize (list :jsonrpc "2.0" :id (or id :null)
                              :error (list :code code :message message)))))

(defun familiar-agent-tools--handle (method path _headers body)
  "Answer the HTTP request METHOD PATH with BODY for the offer PATH names."
  (let* ((key (car (split-string (string-remove-prefix familiar-agent-tools--route path) "[/?]")))
         (offer (gethash key familiar-agent-tools--offers)))
    (cond
     ((null offer) (list 404 nil "No such offer"))
     ((not (equal method "POST")) (list 405 '(("Allow" . "POST")) ""))
     (t
      (let* ((message (ignore-errors
                        (json-parse-string body :object-type 'plist :null-object nil
                                           :false-object :json-false)))
             (id (plist-get message :id))
             (params (plist-get message :params)))
        (cond
         ((not (consp message)) (familiar-agent-tools--error nil -32700 "Parse error"))
         ;; A notification (initialized, cancelled): nothing to say.
         ((not (plist-member message :id)) (list 202 nil ""))
         (t
          (pcase (plist-get message :method)
            ("initialize"
             (familiar-agent-tools--reply
              id (list :protocolVersion
                       (let ((asked (plist-get params :protocolVersion)))
                         (if (member asked familiar-mcp-http-protocol-versions) asked "2025-06-18"))
                       :capabilities (list :tools (make-hash-table))
                       :serverInfo (list :name "familiar" :version "1"))))
            ("ping" (familiar-agent-tools--reply id (make-hash-table)))
            ("tools/list"
             (familiar-agent-tools--reply
              id (list :tools (vconcat (mapcar #'familiar-agent-tools--describe
                                               (familiar-agent-tools--list offer))))))
            ("tools/call"
             (list :async
                   (lambda (respond)
                     (familiar-agent-tools--call
                      offer params
                      (lambda (result)
                        (apply respond (familiar-agent-tools--reply id result)))))))
            (other (familiar-agent-tools--error
                    id -32601 (format "Method not found: %s" other)))))))))))

(provide 'familiar-agent-tools)

;;; familiar-agent-tools.el ends here
