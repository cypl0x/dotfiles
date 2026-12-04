;;; familiar-agent-tools-test.el --- Tests for familiar-agent-tools -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; Emacs' tools as an agent gets them.  The MCP messages go through
;; `familiar-mcp-http-respond' (what the HTTP server calls for a request),
;; and once over a real socket.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(unless (fboundp 'test-familiar--with)
  (load (expand-file-name "familiar-test" (file-name-directory (or load-file-name buffer-file-name))) nil t))
(when test-familiar-available
  (require 'gptel)
  (require 'familiar-agent-tools))

(defvar url-request-method)
(defvar url-request-extra-headers)
(defvar url-request-data)

(defvar test-agent-tools--log nil "What the test tools were called with.")

(defun test-agent-tools--tools ()
  "Tools for the tests: plain, confirmed, asynchronous, failing."
  (list
   (gptel-make-tool :name "add" :description "Add two numbers."
                    :args '((:name "a" :type integer :description "First")
                            (:name "b" :type integer :description "Second" :optional t))
                    :function (lambda (a &optional b) (push (list 'add a b) test-agent-tools--log)
                                (+ a (or b 0))))
   (gptel-make-tool :name "change" :description "Change something."
                    :args '((:name "what" :type string :enum ("this" "that")))
                    :function (lambda (what) (push (list 'change what) test-agent-tools--log)
                                (format "changed %s" what))
                    :confirm t)
   (gptel-make-tool :name "later" :description "Answer later." :args nil :async t
                    :function (lambda (callback) (run-at-time 0.01 nil callback "came later")))
   (gptel-make-tool :name "fail" :description "Fail." :args nil
                    :function (lambda () (error "No luck")))))

(defmacro test-agent-tools--with (confirm &rest body)
  "Run BODY with the test tools offered as `offer', asking as CONFIRM says.
`rpc' sends an MCP message (METHOD, PARAMS, and an id unless NOTIFICATION)
and returns the parsed answer, or the HTTP status when there is no body."
  (declare (indent 1))
  `(progn
     (skip-unless test-familiar-available)
     (let* ((familiar-mcp-http-token-file (make-temp-file "familiar-token"))
            (familiar-mcp-http-routes nil)
            (familiar-agent-tools--offers (make-hash-table :test #'equal))
            (test-agent-tools--log nil)
            (offer (familiar-agent-tools-offer (test-agent-tools--tools) :confirm ,confirm)))
       (delete-file familiar-mcp-http-token-file)
       (cl-flet ((rpc (method &optional params notification)
                   (let* ((body (json-serialize
                                 (append (list :jsonrpc "2.0" :method method)
                                         (and params (list :params params))
                                         (unless notification (list :id 7)))))
                          (response (familiar-mcp-http-respond
                                     "POST"
                                     (concat "/agent-tools/" (plist-get offer :key))
                                     `(("authorization" . ,(concat "Bearer " (familiar-mcp-http-token))))
                                     body)))
                     (pcase response
                       (`(:async ,fn)
                        (let (answer)
                          (funcall fn (lambda (_status _headers out) (setq answer out)))
                          (let ((deadline (+ (float-time) 5)))
                            (while (and (not answer) (< (float-time) deadline))
                              (accept-process-output nil 0.01)))
                          (json-parse-string answer :object-type 'plist)))
                       (`(,status ,_ ,out)
                        (if (string-empty-p out) status
                          (json-parse-string out :object-type 'plist)))))))
         (ignore #'rpc)
         (unwind-protect (progn ,@body)
           (familiar-agent-tools-withdraw offer)
           (ignore-errors (delete-file familiar-mcp-http-token-file)))))))

(defun test-agent-tools--text (answer)
  "The text of a tools/call ANSWER."
  (plist-get (aref (plist-get (plist-get answer :result) :content) 0) :text))

(ert-deftest familiar-agent-tools/handshake-and-list ()
  (test-agent-tools--with 'auto
    (let ((init (rpc "initialize" '(:protocolVersion "2025-06-18" :capabilities (:roots (:listChanged t))))))
      (should (equal (plist-get init :id) 7))
      (should (equal (plist-get (plist-get init :result) :protocolVersion) "2025-06-18"))
      (should (plist-member (plist-get (plist-get init :result) :capabilities) :tools)))
    ;; A version we don't know: answered with one we do.
    (should (equal (plist-get (plist-get (rpc "initialize" '(:protocolVersion "1999-01-01")) :result)
                              :protocolVersion)
                   "2025-06-18"))
    (should (equal (rpc "notifications/initialized" nil t) 202))
    (should (plist-member (rpc "ping") :result))
    (let* ((tools (plist-get (plist-get (rpc "tools/list") :result) :tools))
           (add (aref tools 0))
           (schema (plist-get add :inputSchema)))
      (should (equal (mapcar (lambda (tl) (plist-get tl :name)) tools)
                     '("add" "change" "later" "fail")))
      (should (equal (plist-get add :description) "Add two numbers."))
      (should (equal (plist-get schema :type) "object"))
      (should (equal (plist-get (plist-get (plist-get schema :properties) :a) :type) "integer"))
      (should (equal (plist-get (plist-get (plist-get schema :properties) :a) :description) "First"))
      ;; Optional arguments aren't required.
      (should (equal (plist-get schema :required) ["a"]))
      (should (equal (plist-get (plist-get (plist-get (plist-get (aref tools 1) :inputSchema)
                                                      :properties)
                                           :what)
                                :enum)
                     ["this" "that"]))
      ;; No arguments: an object with no properties, not null.
      (should (equal (plist-get (plist-get (aref tools 2) :inputSchema) :required) [])))
    (should (equal (plist-get (plist-get (rpc "resources/list") :error) :code) -32601))
    (should (equal (familiar-agent-tools-names offer)
                   '("mcp__emacs__add" "mcp__emacs__change" "mcp__emacs__later" "mcp__emacs__fail")))
    (should (equal (familiar-agent-tools-display-name "mcp__emacs__add") "add"))
    (should (equal (familiar-agent-tools-display-name "Read") "Read"))))

(ert-deftest familiar-agent-tools/calls ()
  (test-agent-tools--with 'auto
    ;; Arguments by name, in the tool's order; a missing optional one is nil.
    (let ((answer (rpc "tools/call" '(:name "add" :arguments (:b 2 :a 40)))))
      (should (equal (test-agent-tools--text answer) "42"))
      (should (eq (plist-get (plist-get answer :result) :isError) :false)))
    (should (equal (test-agent-tools--text (rpc "tools/call" '(:name "add" :arguments (:a 1)))) "1"))
    (should (equal test-agent-tools--log '((add 1 nil) (add 40 2))))
    ;; A tool that answers later.
    (should (equal (test-agent-tools--text (rpc "tools/call" '(:name "later"))) "came later"))
    ;; One that fails, one that isn't there: errors the agent can read.
    (let ((answer (rpc "tools/call" '(:name "fail"))))
      (should (equal (test-agent-tools--text answer) "Error: No luck"))
      (should (eq (plist-get (plist-get answer :result) :isError) t)))
    (let ((answer (rpc "tools/call" '(:name "nope"))))
      (should (string-match-p "No tool named nope" (test-agent-tools--text answer)))
      (should (eq (plist-get (plist-get answer :result) :isError) t)))
    ;; A required argument left out: the tool isn't called with nil for it.
    (setq test-agent-tools--log nil)
    (dolist (params '((:name "add" :arguments (:b 2)) (:name "add")))
      (let ((answer (rpc "tools/call" params)))
        (should (equal (test-agent-tools--text answer) "Error: missing argument: a"))
        (should (eq (plist-get (plist-get answer :result) :isError) t))))
    (should-not test-agent-tools--log)))

(ert-deftest familiar-agent-tools/confirmation ()
  "Calls that change things wait for the user; a refusal reaches the agent."
  (let (asked answer-with)
    (cl-letf ((familiar-agent-tools-confirm-function
               (lambda (name arguments answer)
                 (push (list name arguments) asked)
                 (funcall answer answer-with))))
      ;; auto: only tools made with :confirm ask.
      (test-agent-tools--with 'auto
        (setq answer-with t)
        (should (equal (test-agent-tools--text
                        (rpc "tools/call" '(:name "change" :arguments (:what "this"))))
                       "changed this"))
        (should (equal asked '(("change" (:what "this")))))
        (rpc "tools/call" '(:name "add" :arguments (:a 1)))
        (should (= (length asked) 1))
        (setq answer-with nil)
        (let ((answer (rpc "tools/call" '(:name "change" :arguments (:what "that")))))
          (should (equal (test-agent-tools--text answer) "The user declined this call."))
          (should (eq (plist-get (plist-get answer :result) :isError) t)))
        ;; Declined: the tool didn't run.
        (should (equal (seq-filter (lambda (e) (eq (car e) 'change)) test-agent-tools--log)
                       '((change "this"))))
        ;; Allowed after the agent stopped waiting: not run either (the
        ;; edit would arrive after the agent was told the call timed out).
        (setq answer-with t)
        (let* ((familiar-agent-tools-timeout -1)
               (answer (rpc "tools/call" '(:name "change" :arguments (:what "late")))))
          (should (equal (test-agent-tools--text answer) "The user answered too late; not run."))
          (should (eq (plist-get (plist-get answer :result) :isError) t)))
        ;; Nor after the agent was stopped (its request is closed).
        (let* ((familiar-mcp-http-waiting-p #'ignore)
               (answer (rpc "tools/call" '(:name "change" :arguments (:what "gone")))))
          (should (equal (test-agent-tools--text answer) "The user answered too late; not run.")))
        (should (equal (seq-filter (lambda (e) (eq (car e) 'change)) test-agent-tools--log)
                       '((change "this")))))
      ;; t: every call asks.  nil: none does.
      (setq asked nil answer-with t)
      (test-agent-tools--with t
        (rpc "tools/call" '(:name "add" :arguments (:a 1)))
        (should (= (length asked) 1)))
      (setq asked nil)
      (test-agent-tools--with nil
        (rpc "tools/call" '(:name "change" :arguments (:what "this")))
        (should-not asked)))))

(ert-deftest familiar-agent-tools/offers-are-separate-and-end ()
  (test-agent-tools--with 'auto
    (let* ((other (familiar-agent-tools-offer (lambda () (list (car (test-agent-tools--tools))))))
           (auth `(("authorization" . ,(concat "Bearer " (familiar-mcp-http-token)))))
           (list-body "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/list\"}")
           (ask (lambda (key &optional headers)
                  (familiar-mcp-http-respond "POST" (concat "/agent-tools/" key) (or headers auth)
                                             list-body))))
      ;; A function as the tools: asked each time.
      (should (equal (familiar-agent-tools-names other) '("mcp__emacs__add")))
      (should (= (car (funcall ask (plist-get other :key))) 200))
      ;; No token, no tools; an unknown key, nothing.
      (should (= (car (funcall ask (plist-get other :key) '(("authorization" . "Bearer wrong")))) 401))
      (should (= (car (funcall ask "0000")) 404))
      (should (= (car (familiar-mcp-http-respond "GET" (concat "/agent-tools/" (plist-get other :key))
                                                 auth ""))
                 405))
      (familiar-agent-tools-withdraw other)
      (should (= (car (funcall ask (plist-get other :key))) 404))
      ;; The first offer is untouched.
      (should (= (car (funcall ask (plist-get offer :key))) 200)))))

(ert-deftest familiar-agent-tools/config-file-keeps-the-token-private ()
  "The agent learns the address and token from a file only the user can read."
  (test-agent-tools--with 'auto
    (let ((familiar-mcp-http--server nil)
          (familiar-mcp-http-port 0))
      (unwind-protect
          (let* ((file (familiar-agent-tools-config offer))
                 (config (with-temp-buffer (insert-file-contents file)
                                           (json-parse-buffer :object-type 'plist)))
                 (server (plist-get (plist-get config :mcpServers) :emacs)))
            (should (= (logand (file-modes file) #o077) 0))
            (should (equal (plist-get server :type) "http"))
            ;; Milliseconds the agent waits for a call (and your answer).
            (should (= (plist-get server :timeout) (* 1000 familiar-agent-tools-timeout)))
            (should (string-match-p
                     (format "\\`http://127\\.0\\.0\\.1:[0-9]+/agent-tools/%s\\'" (plist-get offer :key))
                     (plist-get server :url)))
            (should (equal (plist-get (plist-get server :headers) :Authorization)
                           (concat "Bearer " (familiar-mcp-http-token))))
            ;; Over a real socket, as the agent would.
            (let* ((url-request-method "POST")
                   (url-request-extra-headers
                    `(("Authorization" . ,(plist-get (plist-get server :headers) :Authorization))
                      ("Content-Type" . "application/json")))
                   (url-request-data
                    "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"add\",\"arguments\":{\"a\":20,\"b\":22}}}")
                   (buffer (url-retrieve-synchronously (plist-get server :url) t t 5)))
              (should buffer)
              (with-current-buffer buffer
                (goto-char (point-min))
                (should (looking-at "HTTP/1.1 200"))
                (re-search-forward "\r?\n\r?\n")
                (should (equal (test-agent-tools--text (json-parse-buffer :object-type 'plist)) "42"))
                (kill-buffer)))
            ;; Withdrawn: the file is gone with the offer.
            (familiar-agent-tools-withdraw offer)
            (should-not (file-exists-p file)))
        (familiar-mcp-http-stop)))))


;;;; What a call would do, shown with the question

(ert-deftest familiar-agent-tools/preview-is-shown-and-put-away ()
  "A preview buffer is shown while the question is open, and killed after."
  (skip-unless test-familiar-available)
  (let* ((preview nil) (seen nil) (asked nil) (answer 'unset)
         (familiar-agent-tools-preview-functions
          (list (lambda (name arguments)
                  (when (equal name "edit")
                    (setq preview (generate-new-buffer "*test preview*"))
                    (with-current-buffer preview (insert (plist-get arguments :new)))
                    preview)))))
    (cl-letf (((symbol-function 'y-or-n-p)
               (lambda (prompt)
                 (setq asked prompt
                       seen (and (buffer-live-p preview) (get-buffer-window preview) t))
                 t)))
      (save-window-excursion
        (familiar-agent-tools-confirm "edit" '(:new "the new text") (lambda (ok) (setq answer ok)))))
    (should (eq answer t))
    (should seen)
    (should (string-match-p "as shown" asked))
    (should-not (buffer-live-p preview))
    ;; No preview: the arguments are in the question, as before.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (prompt) (setq asked prompt) nil)))
      (familiar-agent-tools-confirm "other" '(:x "why") (lambda (ok) (setq answer ok))))
    (should (eq answer nil))
    (should (string-match-p "why" asked))
    ;; C-g declines, and the preview still goes away.
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (_) (signal 'quit nil))))
      (save-window-excursion
        (familiar-agent-tools-confirm "edit" '(:new "x") (lambda (ok) (setq answer ok)))))
    (should (eq answer nil))
    (should-not (buffer-live-p preview))))
(provide 'familiar-agent-tools-test)
;;; familiar-agent-tools-test.el ends here
