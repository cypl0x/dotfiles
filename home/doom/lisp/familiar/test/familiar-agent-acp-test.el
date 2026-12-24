;;; familiar-agent-acp-test.el --- Tests for familiar-agent-acp -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The ACP transport against a stand-in agent (fixtures/fake-acp.sh) that
;; speaks the protocol over stdio, through the real acp.el.  Skipped
;; without acp.el.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'familiar-agent)

(defconst test-agent-acp--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name))))

(defvar test-agent-acp--available
  (and (require 'acp nil t) (require 'familiar-agent-acp nil t)))

(defmacro test-agent-acp--with (mode &rest body)
  "Run BODY with the stand-in agent in MODE as the ACP agent.
Bound in BODY: `log', the file it writes what it reads to."
  (declare (indent 1))
  `(progn
     (skip-unless test-agent-acp--available)
     (let* ((log (make-temp-file "familiar-acp-log"))
            (familiar-agent-acp-command
             (list (expand-file-name "fake-acp.sh" test-agent-acp--fixtures)))
            (familiar-agent-acp-environment
             (list (concat "FAKE_ACP_LOG=" log) (concat "FAKE_ACP_MODE=" (or ,mode ""))))
            (familiar-agent-cancel-grace 2.0)
            (inhibit-message t))
       (unwind-protect (progn ,@body)
         (familiar-agent-stop-all)
         (delete-file log)))))

(defun test-agent-acp--turn (session prompt &optional during)
  "Ask SESSION PROMPT; return its events, oldest first.
DURING, a function, is called once the first event of the turn is here."
  (let (events end (deadline (+ (float-time) 10)))
    (familiar-agent-prompt
     session prompt
     (lambda (e)
       (push e events)
       (when (memq (plist-get e :type) '(done error)) (setq end t))))
    (while (and (not end) (< (float-time) deadline))
      (accept-process-output nil 0.02)
      (when (and during (seq-some (lambda (e) (eq (plist-get e :type) 'text)) events))
        (funcall (prog1 during (setq during nil)))))
    (should end)
    (nreverse events)))

(defun test-agent-acp--log (log)
  "The messages the stand-in agent read (LOG), as alists, oldest first."
  (with-temp-buffer
    (insert-file-contents log)
    (mapcar (lambda (line) (json-parse-string line :object-type 'alist :array-type 'list))
            (split-string (buffer-string) "\n" t))))

(defun test-agent-acp--sent (log method)
  "The params of the first message with METHOD among those in LOG."
  (alist-get 'params (seq-find (lambda (m) (equal (alist-get 'method m) method))
                               (test-agent-acp--log log))))

(ert-deftest familiar-agent-acp/a-turn ()
  "Handshake, session, model, prompt: the same events as any transport's."
  (test-agent-acp--with nil
    (let* ((dir (file-name-as-directory (make-temp-file "familiar-acp-dir" t)))
           (session (familiar-agent-start :transport 'acp :directory dir :model "opus"
                                          :system "Be brief."))
           ;; Asked at once: sent when the session is open.
           (events (test-agent-acp--turn session "ping"))
           (types (mapcar (lambda (e) (plist-get e :type)) events))
           (done (car (last events))))
      (unwind-protect
          (progn
            (should (equal types '(init thought text tool tool-result text done)))
            (should (equal (plist-get (nth 0 events) :session-id) "acp-session-1"))
            (should (equal (plist-get (nth 3 events) :name) "look"))
            (should (equal (alist-get 'at (plist-get (nth 3 events) :input)) "point"))
            (should (equal (plist-get (nth 4 events) :text) "seen"))
            (should-not (plist-get (nth 4 events) :error))
            (should (equal (plist-get done :text) "pong"))
            (should (equal (plist-get done :stop-reason) "end_turn"))
            (should (equal (plist-get done :tokens) '(:input 10 :output 2 :cached 5 :written 0)))
            (should (= (plist-get done :equivalent) 0.0123))
            (should (equal (plist-get done :model) "opus"))
            (should (numberp (plist-get done :first-token)))
            (should (equal (familiar-agent-session-id session) "acp-session-1"))
            ;; What the agent was told.
            (should (equal (alist-get 'cwd (test-agent-acp--sent log "session/new"))
                           (directory-file-name dir)))
            (should (equal (alist-get 'value (test-agent-acp--sent log "session/set_config_option"))
                           "opus"))
            (let ((prompt (test-agent-acp--sent log "session/prompt")))
              (should (equal (alist-get 'sessionId prompt) "acp-session-1"))
              (should (equal (alist-get 'text (car (alist-get 'prompt prompt))) "ping")))
            ;; The same session again: no second handshake; this turn's own cost.
            (let ((again (car (last (test-agent-acp--turn session "again")))))
              (should (equal (plist-get again :text) "pong"))
              (should-not (plist-get again :equivalent)))
            (should (= (length (seq-filter (lambda (m) (equal (alist-get 'method m) "initialize"))
                                           (test-agent-acp--log log)))
                       1)))
        (delete-directory dir t)))))

(ert-deftest familiar-agent-acp/resume-and-a-model-it-does-not-have ()
  (test-agent-acp--with "refuse-model"
    (let* ((session (familiar-agent-start :transport 'acp :model "nope"
                                          :options (list :resume "kept-session")))
           (done (car (last (test-agent-acp--turn session "ping")))))
      (should (equal (plist-get done :text) "pong"))
      ;; Taken up, not opened anew.
      (should (equal (familiar-agent-session-id session) "kept-session"))
      (should (equal (alist-get 'sessionId (test-agent-acp--sent log "session/resume"))
                     "kept-session"))
      (should-not (test-agent-acp--sent log "session/new"))
      ;; The model it refused isn't claimed.
      (should-not (plist-get done :model))
      (should-not (familiar-agent-session-model session)))))

(ert-deftest familiar-agent-acp/cancel ()
  (test-agent-acp--with "hang"
    (let* ((session (familiar-agent-start :transport 'acp))
           (events (test-agent-acp--turn session "ping"
                                         (lambda () (familiar-agent-cancel session))))
           (done (car (last events))))
      (should (eq (plist-get done :type) 'done))
      (should (plist-get done :cancelled))
      (should (equal (plist-get done :text) "po"))
      ;; Usable after.
      (should (familiar-agent-live-p session))
      (should-not (familiar-agent-busy-p session)))))

(ert-deftest familiar-agent-acp/the-agent-dies ()
  (test-agent-acp--with "die"
    (let* ((session (familiar-agent-start :transport 'acp))
           (end (car (last (test-agent-acp--turn session "ping")))))
      (should (eq (plist-get end :type) 'error))
      (should (string-match-p "out of cheese" (plist-get end :message)))
      (should-not (familiar-agent-live-p session))
      (should-error (familiar-agent-prompt session "more" #'ignore)))))

(ert-deftest familiar-agent-acp/permission ()
  "What the agent asks leave for is granted as the session says, else refused."
  (dolist (case `((nil "refused") (t "allowed")
                  (,(lambda (call) (equal (alist-get 'title call) "delete_everything")) "allowed")
                  (,(lambda (_call) nil) "refused")))
    (test-agent-acp--with "permission"
      (let* ((session (familiar-agent-start :transport 'acp
                                            :options (list :permit (car case))))
             (done (car (last (test-agent-acp--turn session "do it")))))
        (should (equal (plist-get done :text) (cadr case)))))))

(ert-deftest familiar-agent-acp/not-installed ()
  (skip-unless test-agent-acp--available)
  (let ((familiar-agent-acp-command '("no-such-acp-agent-anywhere")))
    (should-not (familiar-agent-available-p 'acp))
    (should-error (familiar-agent-start :transport 'acp) :type 'user-error)))


;;;; Emacs' tools for an ACP agent

(ert-deftest familiar-agent-acp/emacs-tools-are-permitted-others-not ()
  "Only the tools of Emacs' own MCP server are granted unasked."
  (skip-unless test-agent-acp--available)
  (require 'familiar-agent-tools)
  (should (familiar-agent-tools-acp-permit '((toolCallId . "1") (title . "emacs: describe"))))
  (should (familiar-agent-tools-acp-permit '((title . "mcp__emacs__eval_elisp"))))
  (should-not (familiar-agent-tools-acp-permit '((title . "Bash"))))
  (should-not (familiar-agent-tools-acp-permit '((title . "delete_everything"))))
  (should-not (familiar-agent-tools-acp-permit '((title . "macs: describe"))))
  ;; our prefix inside a title is not ours: a shell command is its own title
  (should-not (familiar-agent-tools-acp-permit '((title . "echo mcp__emacs__eval_elisp; rm -rf x"))))
  ;; where the agent names the tool, the name decides, whatever the title says
  (should-not (familiar-agent-tools-acp-permit
               '((title . "emacs: describe")
                 (_meta . ((claudeCode . ((toolName . "Bash"))))))))
  (should (familiar-agent-tools-acp-permit
           '((title . "Evaluate (+ 1 2)")
             (_meta . ((claudeCode . ((toolName . "mcp__emacs__eval_elisp"))))))))
  (should-not (familiar-agent-tools-acp-permit
               '((title . "x") (_meta . ((claudeCode . ((toolName . "mcp__other__eval"))))))))
  (should-not (familiar-agent-tools-acp-permit nil))
  (should (equal (familiar-agent-tools-display-name "emacs: describe") "describe"))
  (should (equal (familiar-agent-tools-display-name "mcp__emacs__describe") "describe")))

(ert-deftest familiar-agent-acp/emacs-tools-go-with-the-session ()
  "An agent that takes MCP over HTTP is given Emacs' tools; another is not."
  (skip-unless test-agent-acp--available)
  (require 'familiar-agent-tools)
  (require 'gptel)
  (let* ((tool (gptel-make-tool :name "probe" :description "A probe" :args nil
                                :function (lambda () "probed")))
         (offer (familiar-agent-tools-offer (list tool) :confirm nil)))
    (unwind-protect
        (progn
          (test-agent-acp--with nil
            (let ((familiar-agent-acp-environment
                   (cons "FAKE_ACP_HTTP=1" familiar-agent-acp-environment)))
              (let* ((options (familiar-agent-tools-options 'acp offer))
                     (session (familiar-agent-start :transport 'acp :options options)))
                (should (eq (plist-get options :permit) #'familiar-agent-tools-acp-permit))
                (test-agent-acp--turn session "ping")
                (let* ((new (test-agent-acp--sent log "session/new"))
                       (server (car (alist-get 'mcpServers new))))
                  (should (equal (map-elt server 'name) "emacs"))
                  (should (equal (map-elt server 'type) "http"))
                  (should (string-match-p "\\`http://127\\.0\\.0\\.1:[0-9]+/agent-tools/"
                                          (map-elt server 'url)))
                  (should (string-prefix-p
                           "Bearer "
                           (map-elt (car (map-elt server 'headers)) 'value)))))))
          ;; This one said nothing of HTTP: the session is opened without.
          (test-agent-acp--with nil
            (let ((session (familiar-agent-start
                            :transport 'acp
                            :options (familiar-agent-tools-options 'acp offer))))
              (test-agent-acp--turn session "ping")
              ;; An empty list, not null: the protocol wants the field.
              (should (string-match-p
                       "\"method\":\"session/new\".*\"mcpServers\":\\[\\]"
                       (with-temp-buffer (insert-file-contents log) (buffer-string)))))))
      (familiar-agent-tools-withdraw offer))))
(provide 'familiar-agent-acp-test)
;;; familiar-agent-acp-test.el ends here
