;;; familiar-agent-acp.el --- Any ACP agent as familiar's backend -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The `acp' transport of familiar-agent.el: an agent that speaks the Agent
;; Client Protocol (claude-agent-acp, grok, codex, gemini…), driven with
;; acp.el.  One agent process and one ACP session per familiar session.
;;
;; Set `familiar-agent-transport' to `acp' (or pass :transport) and
;; `familiar-agent-acp-command' to the agent's command.
;;
;; Against the `claude' transport (familiar-agent-claude.el) this one knows
;; less: an ACP agent keeps its own system prompt (familiar's is appended
;; where the agent takes one), reports usage only if it chooses to, and
;; nothing about a subscription's limits.  It is here for the agents that
;; have no headless mode of their own.
;;
;; The session's options: :resume (a session id to take up again),
;; :mcp-servers (a vector of servers as ACP describes them), :meta (an
;; alist sent as the new session's _meta), :permit (which of the agent's
;; requests for permission are granted: nil none, t all, or a function of
;; the request's tool call).
;;
;;; Code:

(require 'cl-lib)
(require 'map)
(require 'familiar-agent)

(declare-function acp-make-client "ext:acp" (&rest args))
(declare-function acp-subscribe-to-notifications "ext:acp" (&rest args))
(declare-function acp-subscribe-to-requests "ext:acp" (&rest args))
(declare-function acp-subscribe-to-errors "ext:acp" (&rest args))
(declare-function acp-send-request "ext:acp" (&rest args))
(declare-function acp-send-notification "ext:acp" (&rest args))
(declare-function acp-send-response "ext:acp" (&rest args))
(declare-function acp-shutdown "ext:acp" (&rest args))
(declare-function acp-make-initialize-request "ext:acp" (&rest args))
(declare-function acp-make-session-new-request "ext:acp" (&rest args))
(declare-function acp-make-session-resume-request "ext:acp" (&rest args))
(declare-function acp-make-session-prompt-request "ext:acp" (&rest args))
(declare-function acp-make-session-set-config-option-request "ext:acp" (&rest args))
(declare-function acp-make-session-cancel-notification "ext:acp" (&rest args))
(declare-function acp-make-session-request-permission-response "ext:acp" (&rest args))

(defcustom familiar-agent-acp-command '("claude-agent-acp")
  "The ACP agent: its command and arguments.
\(\"grok\" \"agent\" \"stdio\"), (\"codex-acp\"), (\"gemini\" \"--acp\")…"
  :type '(repeat string) :group 'familiar-agent)

(defcustom familiar-agent-acp-environment nil
  "Environment variables for the agent, as \"NAME=value\" strings."
  :type '(repeat string) :group 'familiar-agent)

(defcustom familiar-agent-acp-model-option "model"
  "The agent's configuration option that names its model.
A session started with a model sets it (session/set_config_option)."
  :type 'string :group 'familiar-agent)

(cl-defmethod familiar-agent-transport-command ((_transport (eql 'acp)) _session)
  "The ACP agent's command."
  familiar-agent-acp-command)

(defvar familiar-agent-acp-client-function #'acp-make-client
  "Makes the ACP client; called as `acp-make-client' is.  For tests.")

;;;; The session's ACP state
;; Kept in the session's options plist under :acp, an alist:
;; client, pending (a prompt that came before the session was ready),
;; usage (as last reported).

(defun familiar-agent-acp--get (session key)
  "SESSION's ACP state KEY."
  (alist-get key (plist-get (familiar-agent-session-options session) :acp)))

(defun familiar-agent-acp--put (session key value)
  "Set SESSION's ACP state KEY to VALUE."
  (let* ((options (familiar-agent-session-options session))
         (state (plist-get options :acp)))
    (setf (alist-get key state) value)
    (setf (familiar-agent-session-options session) (plist-put options :acp state))
    value))

;;;; Starting

(cl-defmethod familiar-agent-transport-available-p ((_transport (eql 'acp)))
  "Non-nil if acp.el and `familiar-agent-acp-command' are installed."
  (and (require 'acp nil t)
       (executable-find (car familiar-agent-acp-command))
       t))

(defun familiar-agent-acp--failed (session what error)
  "SESSION could not WHAT: ERROR, as acp.el reports one.  The session ends."
  (let ((message (format "Could not %s: %s%s" what
                         (or (map-elt error 'message) (map-elt error :message)
                             (and (stringp error) error) "failed")
                         (if-let* ((stderr (familiar-agent-acp--get session 'stderr)))
                             (format " (%s)" stderr)
                           ""))))
    (ignore-errors (acp-shutdown :client (familiar-agent-acp--get session 'client)))
    (familiar-agent--died session message)))

(defun familiar-agent-acp--request (session request what on-success)
  "Send SESSION's agent REQUEST; ON-SUCCESS gets the result.
A failure ends the session, saying it could not WHAT."
  (acp-send-request
   :client (familiar-agent-acp--get session 'client)
   :request request
   :on-success on-success
   ;; One argument: acp.el looks at the arity to decide what to pass.
   :on-failure (lambda (error) (familiar-agent-acp--failed session what error)))
  ;; acp.el starts the process with the first request.
  (unless (familiar-agent-session-process session)
    (setf (familiar-agent-session-process session)
          (map-elt (familiar-agent-acp--get session 'client) :process))))

(cl-defmethod familiar-agent-transport-start ((_transport (eql 'acp)) session)
  "Start SESSION's ACP agent: initialize, then a new or resumed session."
  (require 'acp)
  (let* ((default-directory (familiar-agent-session-directory session))
         (client (funcall familiar-agent-acp-client-function
                          :command (car familiar-agent-acp-command)
                          :command-params (cdr familiar-agent-acp-command)
                          :environment-variables familiar-agent-acp-environment)))
    (familiar-agent-acp--put session 'client client)
    (acp-subscribe-to-notifications
     :client client
     :on-notification (lambda (notification) (familiar-agent-acp--notification session notification)))
    (acp-subscribe-to-requests
     :client client
     :on-request (lambda (request) (familiar-agent-acp--agent-request session request)))
    ;; What the agent writes to stderr, a line at a time: kept, to say why
    ;; when it dies.  Not an end of anything by itself.
    (acp-subscribe-to-errors
     :client client
     :on-error (lambda (error)
                 (let ((line (string-trim (or (and (stringp error) error)
                                              (map-elt error 'message)
                                              ""))))
                   ;; Not Emacs' own word that the stream ended.
                   (unless (or (string-empty-p line)
                               (string-match-p "\\`Process .* finished\\'" line))
                     (familiar-agent-acp--put session 'stderr line)))))
    (familiar-agent-acp--request
     session
     (acp-make-initialize-request :protocol-version 1)
     "start the agent"
     (lambda (result)
       (familiar-agent-acp--put session 'agent result)
       (familiar-agent-acp--open session)))))

(defun familiar-agent-acp--open (session)
  "Open SESSION's ACP session: the one to resume, or a new one."
  (let* ((options (familiar-agent-session-options session))
         (resume (plist-get options :resume))
         (cwd (familiar-agent-session-directory session))
         (http (eq (map-nested-elt (familiar-agent-acp--get session 'agent)
                                   '(agentCapabilities mcpCapabilities http))
                   t))
         ;; A server over HTTP only for an agent that said it speaks it:
         ;; another would refuse the whole session.
         (servers (vconcat (seq-filter (lambda (server)
                                         (or http (not (equal (map-elt server 'type) "http"))))
                                       (plist-get options :mcp-servers))))
         (system (familiar-agent-session-system session)))
    (when (< (length servers) (length (plist-get options :mcp-servers)))
      (familiar-agent-acp--put session 'stderr
                               "This agent takes no MCP server over HTTP: it has no Emacs tools")
      (message "familiar: this ACP agent takes no MCP server over HTTP; it answers without Emacs' tools"))
    (familiar-agent-acp--request
     session
     (if resume
         (acp-make-session-resume-request :session-id resume :cwd cwd :mcp-servers servers
                                          :meta (plist-get options :meta))
       (acp-make-session-new-request :cwd cwd :mcp-servers servers
                                     :meta (plist-get options :meta)
                                     :system-prompt system))
     (if resume "take the session up again" "open a session")
     (lambda (result)
       (let ((id (or resume (map-elt result 'sessionId))))
         (setf (familiar-agent-session-id session) id)
         (familiar-agent-acp--configure session))))))

(defun familiar-agent-acp--configure (session)
  "Set SESSION's model if it names one, then take what waits."
  (let ((model (familiar-agent-session-model session)))
    (if (and model familiar-agent-acp-model-option)
        (acp-send-request
         :client (familiar-agent-acp--get session 'client)
         :request (acp-make-session-set-config-option-request
                   :session-id (familiar-agent-session-id session)
                   :config-id familiar-agent-acp-model-option
                   :value (format "%s" model))
         :on-success (lambda (_result) (familiar-agent-acp--ready session))
         ;; An agent without that option, or that model: it answers with its own.
         :on-failure (lambda (_error)
                       (setf (familiar-agent-session-model session) nil)
                       (familiar-agent-acp--ready session)))
      (familiar-agent-acp--ready session))))

(defun familiar-agent-acp--ready (session)
  "SESSION's agent is ready for a prompt: say so, send the one that waited."
  (familiar-agent--emit
   session (list :type 'init :session-id (familiar-agent-session-id session)
                 :model (and (familiar-agent-session-model session)
                             (format "%s" (familiar-agent-session-model session)))
                 ;; Not known over ACP: who pays is the agent's business.
                 :billing 'unknown))
  (when-let* ((pending (familiar-agent-acp--get session 'pending)))
    (familiar-agent-acp--put session 'pending nil)
    (familiar-agent-acp--prompt session (car pending) (cdr pending))))

;;;; A turn

(cl-defmethod familiar-agent-transport-send ((_transport (eql 'acp)) session text
                                             &optional images)
  "Give SESSION's agent the prompt TEXT with IMAGES, once its session is open."
  (if (familiar-agent-session-ready session)
      (familiar-agent-acp--prompt session text images)
    (familiar-agent-acp--put session 'pending (cons text images))))

(defun familiar-agent-acp--tokens (usage)
  "USAGE, as an ACP agent reports it, as familiar counts tokens."
  (when usage
    (list :input (or (map-elt usage 'inputTokens) 0)
          :output (or (map-elt usage 'outputTokens) 0)
          :cached (or (map-elt usage 'cachedReadTokens) 0)
          :written (or (map-elt usage 'cachedWriteTokens) 0))))

(defun familiar-agent-acp--blocks (session text attachments)
  "The content blocks of a prompt to SESSION's agent: TEXT and ATTACHMENTS.
Text that goes along is embedded as the file it is of, where the agent takes
that; else a whole file is linked, and the rest written into the text.  The
protocol has no place for a range of lines: the text says it."
  (let ((embeds (eq t (map-nested-elt (familiar-agent-acp--get session 'agent)
                                      '(agentCapabilities promptCapabilities embeddedContext))))
        blocks)
    (dolist (part attachments)
      (if (stringp part)
          (pcase-let ((`(,mime . ,data) (familiar-agent-image part)))
            (push `((type . "image") (mimeType . ,mime) (data . ,data)) blocks))
        (let* ((file (plist-get part :file))
               (uri (and file (plist-get part :text) (not (file-remote-p file))
                         (not (file-directory-p file))
                         (concat "file://" (url-hexify-string file url-path-allowed-chars))))
               (apart (cond ((not uri) nil)
                            (embeds `((type . "resource")
                                      (resource . ((uri . ,uri) (mimeType . "text/plain")
                                                   (text . ,(plist-get part :text))))))
                            ((plist-get part :whole)
                             `((type . "resource_link") (uri . ,uri)
                               (name . ,(file-name-nondirectory file)))))))
          (setq text (concat text "\n\n" (familiar-agent-attachment-text part apart)))
          (when apart (push apart blocks)))))
    (cons `((type . "text") (text . ,text)) (nreverse blocks))))

(defun familiar-agent-acp--prompt (session text &optional images)
  "Send TEXT with IMAGES (attachments) as SESSION's prompt.
Its answer ends the turn."
  (let ((cost-before (or (familiar-agent-acp--get session 'cost) 0)))
    (acp-send-request
     :client (familiar-agent-acp--get session 'client)
     :request (acp-make-session-prompt-request
               :session-id (familiar-agent-session-id session)
               :prompt (familiar-agent-acp--blocks session text images))
     :on-success
     (lambda (result)
       (let* ((reason (map-elt result 'stopReason))
              (cost (- (or (familiar-agent-acp--get session 'cost) 0) cost-before)))
         (when (equal reason "cancelled")
           (setf (familiar-agent-session-cancelled session) t))
         (familiar-agent--emit
          session (list :type 'done :stop-reason reason
                        :tokens (familiar-agent-acp--tokens
                                 (or (map-elt result 'usage)
                                     (familiar-agent-acp--get session 'usage)))
                        ;; What the agent says the turn cost; who is billed
                        ;; it doesn't say.
                        :cost 0 :equivalent (and (> cost 0) cost)
                        :billing 'unknown
                        :model (and (familiar-agent-session-model session)
                                    (format "%s" (familiar-agent-session-model session)))))))
     :on-failure
     (lambda (error)
       (if (process-live-p (familiar-agent-session-process session))
           (familiar-agent--emit
            session (list :type 'error
                          :message (or (map-elt error 'message) (map-elt error :message)
                                       "The agent refused the prompt")))
         ;; Its process is gone, and the session with it.
         (familiar-agent-acp--failed session "finish the answer" error))))))

(defun familiar-agent-acp--content-text (content)
  "The text of CONTENT: one content block, or the list a tool call carries."
  (cond ((stringp content) content)
        ((map-elt content 'text))
        ((map-elt content 'content) (familiar-agent-acp--content-text (map-elt content 'content)))
        ((and (sequencep content) (not (map-elt content 'type)))
         (mapconcat #'familiar-agent-acp--content-text content ""))
        (t "")))

(defun familiar-agent-acp--notification (session notification)
  "Act on NOTIFICATION from SESSION's agent: a piece of its turn."
  (when (equal (map-elt notification 'method) "session/update")
    (let* ((update (map-nested-elt notification '(params update)))
           (kind (map-elt update 'sessionUpdate)))
      (pcase kind
        ("agent_message_chunk"
         (let ((text (familiar-agent-acp--content-text (map-elt update 'content))))
           (unless (string-empty-p text)
             (familiar-agent--emit session (list :type 'text :text text)))))
        ("agent_thought_chunk"
         (let ((text (familiar-agent-acp--content-text (map-elt update 'content))))
           (unless (string-empty-p text)
             (familiar-agent--emit session (list :type 'thought :text text)))))
        ("tool_call"
         (familiar-agent--emit
          session (list :type 'tool :id (map-elt update 'toolCallId)
                        :name (or (map-elt update 'title) (map-elt update 'kind) "tool")
                        :input (map-elt update 'rawInput))))
        ("tool_call_update"
         (when (member (map-elt update 'status) '("completed" "failed"))
           (familiar-agent--emit
            session (list :type 'tool-result :id (map-elt update 'toolCallId)
                          :text (familiar-agent-acp--content-text
                                 (or (map-elt update 'content) (map-elt update 'rawOutput) ""))
                          :error (equal (map-elt update 'status) "failed")))))
        ("usage_update"
         (familiar-agent-acp--put session 'usage (map-elt update 'usage))
         (when-let* ((amount (map-nested-elt update '(cost amount))))
           (familiar-agent-acp--put session 'cost amount)))))))

(defun familiar-agent-acp--permitted-p (session tool-call)
  "Non-nil if SESSION grants the agent's request to run TOOL-CALL."
  (let ((permit (plist-get (familiar-agent-session-options session) :permit)))
    (cond ((functionp permit) (funcall permit tool-call))
          (t permit))))

(defun familiar-agent-acp--agent-request (session request)
  "Answer REQUEST, asked by SESSION's agent of its client.
Permission to run a tool: as the session's :permit says, once.  Anything
else familiar doesn't offer; acp.el answers that for us."
  (when (equal (map-elt request 'method) "session/request_permission")
    (let* ((params (map-elt request 'params))
           (options (append (map-elt params 'options) nil))
           (allowed (familiar-agent-acp--permitted-p session (map-elt params 'toolCall)))
           (option (seq-find (lambda (o)
                               (equal (map-elt o 'kind) (if allowed "allow_once" "reject_once")))
                             options)))
      (acp-send-response
       :client (familiar-agent-acp--get session 'client)
       :response (acp-make-session-request-permission-response
                  :request-id (map-elt request 'id)
                  :option-id (and option (map-elt option 'optionId))
                  :cancelled (not option))))))

(cl-defmethod familiar-agent-transport-cancel ((_transport (eql 'acp)) session)
  "Ask SESSION's agent to stop its turn; the prompt then ends as cancelled."
  (when-let* ((id (familiar-agent-session-id session)))
    (acp-send-notification
     :client (familiar-agent-acp--get session 'client)
     :notification (acp-make-session-cancel-notification :session-id id))))

(cl-defmethod familiar-agent-transport-stop ((_transport (eql 'acp)) session)
  "End SESSION's agent process."
  (when-let* ((client (familiar-agent-acp--get session 'client)))
    (ignore-errors (acp-shutdown :client client)))
  (familiar-agent--died session "stopped"))

(provide 'familiar-agent-acp)
;;; familiar-agent-acp.el ends here
