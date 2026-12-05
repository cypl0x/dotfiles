;;; familiar-mcp-rpc-test.el --- Tests for familiar's MCP engine and socket -*- lexical-binding: t; -*-

;;; Commentary:
;; The protocol engine (`familiar-mcp-rpc'): both eras, the tools' input
;; checks, asynchronous calls, cancellation, progress, subscriptions; and
;; the Unix socket (`familiar-mcp-socket') with a real client connection.

;;; Code:

(require 'ert)
(require 'familiar-mcp-rpc)
(require 'familiar-mcp-socket)

(defun familiar-mcp-rpc-test--add (a b) (number-to-string (+ a b)))
(defun familiar-mcp-rpc-test--fail () (signal 'familiar-mcp-tool-error '("no such thing")))
(defun familiar-mcp-rpc-test--quit () (signal 'quit nil))
(defvar familiar-mcp-rpc-test--later nil)
(defun familiar-mcp-rpc-test--async (respond) (setq familiar-mcp-rpc-test--later respond) nil)
(defun familiar-mcp-rpc-test--steps () (familiar-mcp-rpc-progress 1 2 "half") (familiar-mcp-rpc-progress 1 2)
       (familiar-mcp-rpc-progress 2 2) "done")

(defvar familiar-mcp-rpc-test--tools
  '((:name "add" :function familiar-mcp-rpc-test--add :description "Add."
     :params ((a integer "first") (b integer "second")) :read-only t)
    (:name "fail" :function familiar-mcp-rpc-test--fail :description "Fails.")
    (:name "quit" :function familiar-mcp-rpc-test--quit :description "C-g.")
    (:name "later" :function familiar-mcp-rpc-test--async :description "Async." :async t)
    (:name "steps" :function familiar-mcp-rpc-test--steps :description "Progress.")))

(defmacro familiar-mcp-rpc-test--with (&rest body)
  "Run BODY with `conn', a connection whose output is `sent' (parsed, oldest first)."
  (declare (indent 0))
  `(let* ((out nil)
          (familiar-mcp-rpc--conns nil)
          (familiar-mcp-rpc-tools-function (lambda () familiar-mcp-rpc-test--tools))
          (familiar-mcp-rpc-instructions-function (lambda () "Be nice."))
          (conn (familiar-mcp-rpc-connect (lambda (bytes) (push bytes out)))))
     (cl-flet ((send (json) (familiar-mcp-rpc-handle conn json))
               (sent () (mapcar #'familiar-mcp-rpc--parse (reverse out)))
               (last () (familiar-mcp-rpc--parse (car out)))
               (clear () (setq out nil)))
       ,@body)))

(defconst familiar-mcp-rpc-test--meta
  "\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{},\"io.modelcontextprotocol/clientInfo\":{\"name\":\"test\",\"version\":\"1\"}}")

(defun familiar-mcp-rpc-test--modern (id method &optional params)
  "A modern request ID for METHOD with PARAMS (JSON members, without braces)."
  (format "{\"jsonrpc\":\"2.0\",\"id\":%s,\"method\":\"%s\",\"params\":{%s%s}}"
          id method familiar-mcp-rpc-test--meta (if params (concat "," params) "")))

(defun familiar-mcp-rpc-test--get (json &rest path)
  "The value at PATH (symbols, or strings for interned keys) in JSON."
  (dolist (key path json)
    (setq json (alist-get (if (stringp key) (intern key) key) json))))

(ert-deftest familiar-mcp-rpc-test-legacy-handshake ()
  "Initialize, then list and call, without version metadata."
  (familiar-mcp-rpc-test--with
    (send "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{},\"clientInfo\":{\"name\":\"claude-code\",\"version\":\"2\"}}}")
    (let ((r (last)))
      (should (equal (familiar-mcp-rpc-test--get r 'result 'protocolVersion) "2025-06-18"))
      (should (eq (familiar-mcp-rpc-test--get r 'result 'capabilities 'tools 'listChanged) t))
      (should (equal (familiar-mcp-rpc-test--get r 'result 'instructions) "Be nice."))
      (should-not (familiar-mcp-rpc-test--get r 'result 'resultType)))
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
    (should (familiar-mcp-rpc-conn-initialized conn))
    (send "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/list\"}")
    (let ((tools (familiar-mcp-rpc-test--get (last) 'result 'tools)))
      (should (equal (mapcar (lambda (tl) (alist-get 'name tl)) tools) '("add" "fail" "quit" "later" "steps")))
      (should (equal (familiar-mcp-rpc-test--get (aref tools 0) 'inputSchema 'required) ["a" "b"]))
      (should (eq (familiar-mcp-rpc-test--get (aref tools 0) 'annotations 'readOnlyHint) t)))
    (send "{\"jsonrpc\":\"2.0\",\"id\":3,\"method\":\"tools/call\",\"params\":{\"name\":\"add\",\"arguments\":{\"a\":2,\"b\":40}}}")
    (should (equal (familiar-mcp-rpc-test--get (last) 'result 'content) [((type . "text") (text . "42"))]))
    (should (eq (familiar-mcp-rpc-test--get (last) 'result 'isError) :false))
    (send "{\"jsonrpc\":\"2.0\",\"id\":\"p\",\"method\":\"ping\"}")
    (should (equal (last) '((jsonrpc . "2.0") (id . "p") (result))))
    ;; An unknown version asked for: the newest legacy one.
    (send "{\"jsonrpc\":\"2.0\",\"id\":9,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"1999-01-01\"}}")
    (should (equal (familiar-mcp-rpc-test--get (last) 'result 'protocolVersion) "2025-11-25"))))

(ert-deftest familiar-mcp-rpc-test-modern ()
  "Discover, list and call with version metadata on each request."
  (familiar-mcp-rpc-test--with
    (send (familiar-mcp-rpc-test--modern 1 "server/discover"))
    (let ((r (familiar-mcp-rpc-test--get (last) 'result)))
      (should (equal (alist-get 'resultType r) "complete"))
      (should (equal (aref (alist-get 'supportedVersions r) 0) "2026-07-28"))
      (should (member "2025-11-25" (append (alist-get 'supportedVersions r) nil)))
      (should (equal (familiar-mcp-rpc-test--get r '_meta "io.modelcontextprotocol/serverInfo" 'name) "familiar-emacs"))
      (should (alist-get 'ttlMs r))
      (should (equal (alist-get 'cacheScope r) "private")))
    (should (equal (alist-get 'name (familiar-mcp-rpc-conn-client-info conn)) "test"))
    (send (familiar-mcp-rpc-test--modern 2 "tools/list"))
    (should (= (length (familiar-mcp-rpc-test--get (last) 'result 'tools)) 5))
    (send (familiar-mcp-rpc-test--modern 3 "tools/call" "\"name\":\"add\",\"arguments\":{\"a\":1,\"b\":1}"))
    (should (equal (familiar-mcp-rpc-test--get (last) 'result 'resultType) "complete"))
    (should (equal (familiar-mcp-rpc-test--get (last) 'result 'content) [((type . "text") (text . "2"))]))
    ;; No handshake happened, and no request without metadata is taken.
    (send "{\"jsonrpc\":\"2.0\",\"id\":4,\"method\":\"tools/list\"}")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32602))
    (send "{\"jsonrpc\":\"2.0\",\"id\":5,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2099-01-01\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32022))
    (should (equal (familiar-mcp-rpc-test--get (last) 'error 'data 'requested) "2099-01-01"))
    (send "{\"jsonrpc\":\"2.0\",\"id\":6,\"method\":\"tools/list\",\"params\":{\"_meta\":{\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\"}}}")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32602))
    (send (familiar-mcp-rpc-test--modern 7 "resources/list"))
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32601))))

(ert-deftest familiar-mcp-rpc-test-bad-messages ()
  "Parse errors, batches, wrong versions and ids, notifications unanswered."
  (familiar-mcp-rpc-test--with
    (send "{nope")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32700))
    (should (eq (familiar-mcp-rpc-test--get (last) 'id) :null))
    (send "[{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"ping\"}]")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32600))
    (send "{\"jsonrpc\":\"1.0\",\"id\":1,\"method\":\"ping\"}")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32600))
    (send "{\"jsonrpc\":\"2.0\",\"id\":null,\"method\":\"ping\"}")
    (should (= (familiar-mcp-rpc-test--get (last) 'error 'code) -32600))
    (clear)
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/whatever\"}")
    (send "{\"jsonrpc\":\"2.0\",\"id\":5,\"result\":{}}")
    (should-not (sent))))

(ert-deftest familiar-mcp-rpc-test-tool-errors ()
  "Unknown tools are protocol errors; bad input and failures are tool errors."
  (familiar-mcp-rpc-test--with
    (cl-flet ((call (args) (send (familiar-mcp-rpc-test--modern 1 "tools/call" args))
                    (last)))
      (should (= (familiar-mcp-rpc-test--get (call "\"name\":\"nope\"") 'error 'code) -32602))
      (dolist (case '(("\"name\":\"add\",\"arguments\":{\"a\":1}" . "Missing required parameter: b")
                      ("\"name\":\"add\",\"arguments\":{\"a\":1,\"b\":\"2\"}" . "Parameter b must be an integer, not \"2\"")
                      ("\"name\":\"add\",\"arguments\":{\"a\":1,\"b\":2,\"c\":3}" . "Unexpected parameter: c (this tool takes a, b)")
                      ("\"name\":\"fail\"" . "no such thing")
                      ("\"name\":\"quit\"" . "Interrupted in Emacs (C-g)")))
        (let ((r (call (car case))))
          (should (eq (familiar-mcp-rpc-test--get r 'result 'isError) t))
          (should (equal (alist-get 'text (aref (familiar-mcp-rpc-test--get r 'result 'content) 0))
                         (cdr case)))))
      (should (= (hash-table-count (familiar-mcp-rpc-conn-inflight conn)) 0)))))

(ert-deftest familiar-mcp-rpc-test-async-and-cancel ()
  "An asynchronous tool answers later; a cancelled one never."
  (familiar-mcp-rpc-test--with
    (send (familiar-mcp-rpc-test--modern 1 "tools/call" "\"name\":\"later\""))
    (should-not (sent))
    (should (= (hash-table-count (familiar-mcp-rpc-conn-inflight conn)) 1))
    (funcall familiar-mcp-rpc-test--later "at last")
    (should (equal (familiar-mcp-rpc-test--get (last) 'result 'content) [((type . "text") (text . "at last"))]))
    (should (= (hash-table-count (familiar-mcp-rpc-conn-inflight conn)) 0))
    (funcall familiar-mcp-rpc-test--later "twice")
    (should (= (length (sent)) 1))
    (clear)
    (send (familiar-mcp-rpc-test--modern 2 "tools/call" "\"name\":\"later\""))
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":2,\"reason\":\"user\"}}")
    (funcall familiar-mcp-rpc-test--later "too late")
    (should-not (sent))))

(defun familiar-mcp-rpc-test--nested ()
  "A tool that receives another message on its own connection while it runs."
  (familiar-mcp-rpc-receive familiar-mcp-rpc-test--conn
                            (familiar-mcp-rpc-test--modern 9 "tools/list"))
  "outer")

(defvar familiar-mcp-rpc-test--conn nil)

(ert-deftest familiar-mcp-rpc-test-receive-at-once ()
  "Received while idle: answered before `familiar-mcp-rpc-receive' returns.
Received while a call runs: answered after it, in order."
  (familiar-mcp-rpc-test--with
    (familiar-mcp-rpc-receive conn (familiar-mcp-rpc-test--modern 1 "tools/call"
                                                                   "\"name\":\"add\",\"arguments\":{\"a\":1,\"b\":2}"))
    (should (equal (familiar-mcp-rpc-test--get (last) 'id) 1))
    (should-not (familiar-mcp-rpc-conn-timer conn))
    (clear)
    (let ((familiar-mcp-rpc-test--conn conn)
          (familiar-mcp-rpc-tools-function
           (lambda () (cons '(:name "nested" :function familiar-mcp-rpc-test--nested :description "N.")
                            familiar-mcp-rpc-test--tools))))
      (familiar-mcp-rpc-receive conn (familiar-mcp-rpc-test--modern 2 "tools/call" "\"name\":\"nested\""))
      (should (equal (mapcar (lambda (m) (alist-get 'id m)) (sent)) '(2)))
      (should (timerp (familiar-mcp-rpc-conn-timer conn)))
      (familiar-mcp-rpc--drain conn)
      (should (equal (mapcar (lambda (m) (alist-get 'id m)) (sent)) '(2 9))))))

(ert-deftest familiar-mcp-rpc-test-progress ()
  "Progress goes out only with a token and only growing."
  (familiar-mcp-rpc-test--with
    (send (familiar-mcp-rpc-test--modern 1 "tools/call" "\"name\":\"steps\""))
    (should (= (length (sent)) 1))
    (clear)
    (send "{\"jsonrpc\":\"2.0\",\"id\":2,\"method\":\"tools/call\",\"params\":{\"name\":\"steps\",\"_meta\":{\"progressToken\":\"t\",\"io.modelcontextprotocol/protocolVersion\":\"2026-07-28\",\"io.modelcontextprotocol/clientCapabilities\":{}}}}")
    (let ((all (sent)))
      (should (equal (mapcar (lambda (m) (or (alist-get 'method m) "response")) all)
                     '("notifications/progress" "notifications/progress" "response")))
      (should (equal (familiar-mcp-rpc-test--get (car all) 'params 'message) "half"))
      (should (= (familiar-mcp-rpc-test--get (cadr all) 'params 'progress) 2)))))

(ert-deftest familiar-mcp-rpc-test-tools-changed ()
  "Subscribed modern clients and initialized legacy ones hear of changes."
  (familiar-mcp-rpc-test--with
    (send (familiar-mcp-rpc-test--modern 7 "subscriptions/listen" "\"notifications\":{\"toolsListChanged\":true,\"promptsListChanged\":true}"))
    (let ((ack (last)))
      (should (equal (alist-get 'method ack) "notifications/subscriptions/acknowledged"))
      (should (= (familiar-mcp-rpc-test--get ack 'params '_meta "io.modelcontextprotocol/subscriptionId") 7))
      (should (equal (familiar-mcp-rpc-test--get ack 'params 'notifications) '((toolsListChanged . t)))))
    (clear)
    (familiar-mcp-rpc-tools-changed)
    (should (equal (familiar-mcp-rpc-test--get (last) 'params '_meta "io.modelcontextprotocol/subscriptionId") 7))
    (clear)
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/cancelled\",\"params\":{\"requestId\":7}}")
    (familiar-mcp-rpc-tools-changed)
    (should-not (sent))
    ;; A legacy client, once initialized.
    (send "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-11-25\"}}")
    (clear)
    (familiar-mcp-rpc-tools-changed)
    (should-not (sent))
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
    (familiar-mcp-rpc-tools-changed)
    (should (equal (last) '((jsonrpc . "2.0") (method . "notifications/tools/list_changed"))))))

(ert-deftest familiar-mcp-rpc-test-hello-and-disconnect ()
  "The bridge's hello names the connection; closing cancels its calls."
  (familiar-mcp-rpc-test--with
    (send "{\"jsonrpc\":\"2.0\",\"method\":\"$/familiar/hello\",\"params\":{\"client\":\"claude\",\"pid\":42,\"cwd\":\"/tmp\"}}")
    (should (equal (familiar-mcp-rpc-conn-label conn) "claude[42]"))
    (send (familiar-mcp-rpc-test--modern 1 "tools/call" "\"name\":\"later\""))
    (should (= (length (familiar-mcp-rpc--entries)) 1))
    (familiar-mcp-rpc-disconnected conn)
    (should-not familiar-mcp-rpc--conns)
    (funcall familiar-mcp-rpc-test--later "nobody listens")
    (should-not (sent))))

(ert-deftest familiar-mcp-rpc-test-socket ()
  "Lines split anywhere, even inside a character, arrive whole; several clients."
  (let* ((dir (make-temp-file "familiar-mcp" t))
         (familiar-mcp-socket-file (expand-file-name "test.mcp" dir))
         (familiar-mcp-rpc--conns nil)
         (familiar-mcp-rpc-tools-function (lambda () familiar-mcp-rpc-test--tools))
         (got (list nil nil))
         (clients nil))
    (unwind-protect
        (progn
          (familiar-mcp-socket-start)
          (should (= (file-modes familiar-mcp-socket-file) #o600))
          (dotimes (i 2)
            (push (make-network-process
                   :name "familiar-mcp-test" :family 'local :service familiar-mcp-socket-file
                   :coding 'binary :noquery t
                   :filter (let ((i i)) (lambda (_ s) (setf (nth i got) (concat (nth i got) s)))))
                  clients))
          (setq clients (nreverse clients))
          (let* ((msg (encode-coding-string
                       (concat (familiar-mcp-rpc-test--modern 1 "tools/call" "\"name\":\"fail\"") "\n"
                               (familiar-mcp-rpc-test--modern 2 "server/discover") "\n\n")
                       'utf-8))
                 (cut 40))
            (process-send-string (car clients) (substring msg 0 cut))
            (accept-process-output nil 0.05)
            (process-send-string (car clients) (substring msg cut))
            (process-send-string (cadr clients) (concat (familiar-mcp-rpc-test--modern "\"ä\"" "server/discover") "\n")))
          (with-timeout (5 (ert-fail "no answer"))
            (while (not (and (= (cl-count ?\n (or (nth 0 got) "")) 2) (nth 1 got)))
              (accept-process-output nil 0.05)))
          (let ((first (mapcar #'familiar-mcp-rpc--parse (split-string (nth 0 got) "\n" t)))
                (second (familiar-mcp-rpc--parse (car (split-string (nth 1 got) "\n" t)))))
            (should (equal (mapcar (lambda (m) (alist-get 'id m)) first) '(1 2)))
            (should (equal (alist-get 'id second) "ä")))
          (should (= (length familiar-mcp-rpc--conns) 2))
          (delete-process (car clients))
          (with-timeout (5 (ert-fail "not disconnected"))
            (while (/= (length familiar-mcp-rpc--conns) 1) (accept-process-output nil 0.05))))
      (mapc #'delete-process clients)
      (familiar-mcp-socket-stop)
      (should-not (file-exists-p familiar-mcp-socket-file))
      (delete-directory dir t))))

(ert-deftest familiar-mcp-rpc-test-socket-refuses-a-live-one ()
  "A socket another process listens on is not taken over; a stale one is."
  (let* ((dir (make-temp-file "familiar-mcp" t))
         (familiar-mcp-socket-file (expand-file-name "test.mcp" dir)))
    (unwind-protect
        (let ((other (make-network-process :name "other" :server t :family 'local
                                           :service familiar-mcp-socket-file :noquery t)))
          (should-error (familiar-mcp-socket-start) :type 'user-error)
          (delete-process other)
          (should (file-exists-p familiar-mcp-socket-file)) ; stale now
          (should (equal (familiar-mcp-socket-start) familiar-mcp-socket-file)))
      (familiar-mcp-socket-stop)
      (delete-directory dir t))))

(ert-deftest familiar-mcp-rpc-test-socket-file ()
  "The socket is named after the daemon, even before `server-name' is set from it."
  (let ((familiar-mcp-socket-file nil)
        (server-socket-dir "/run/user/1000/emacs")
        (server-name "server"))
    (cl-letf (((symbol-function 'daemonp) (lambda () "work")))
      (should (equal (familiar-mcp-socket-file) "/run/user/1000/emacs/work.mcp")))
    (cl-letf (((symbol-function 'daemonp) (lambda () t)))
      (should (equal (familiar-mcp-socket-file) "/run/user/1000/emacs/server.mcp")))
    (let ((familiar-mcp-socket-file "/tmp/x.mcp"))
      (should (equal (familiar-mcp-socket-file) "/tmp/x.mcp")))))

(ert-deftest familiar-mcp-rpc-test-familiar-tools ()
  "familiar's tools: parameters from the arglist and docstring, powers decide."
  (require 'familiar-mcp)
  (let ((familiar-mcp-powers nil)
        (familiar-mcp-rpc-tools-function nil))
    (familiar-mcp-use-rpc)
    (should (equal (mapcar (lambda (tl) (plist-get tl :name)) (familiar-mcp-rpc-tools))
                   '("definitions" "references" "outline")))
    (should (equal (plist-get (car (familiar-mcp-rpc-tools)) :params)
                   '((file string "Absolute path of the file containing the use" nil)
                     (line integer "Line number (1-based) of the use" nil)
                     (symbol string "The identifier on that line (recommended; else the line start)" t))))
    (setq familiar-mcp-powers '(eval edit))
    (let ((tools (familiar-mcp-rpc-tools)))
      (should (equal (mapcar (lambda (tl) (plist-get tl :name)) tools)
                     '("definitions" "references" "outline" "eval_elisp" "edit_file")))
      (should (plist-get (nth 3 tools) :destructive)))
    (should (string-match-p "eval_elisp" (funcall familiar-mcp-rpc-instructions-function)))
    ;; A tool's error is an isError result, mcp-server-lib loaded or not.
    (let ((out nil) (familiar-mcp-rpc--conns nil))
      (familiar-mcp-rpc-handle (familiar-mcp-rpc-connect (lambda (b) (push b out)))
                               (familiar-mcp-rpc-test--modern 1 "tools/call" "\"name\":\"eval_elisp\",\"arguments\":{\"code\":\"\"}"))
      (let ((r (familiar-mcp-rpc--parse (car out))))
        (should (eq (familiar-mcp-rpc-test--get r 'result 'isError) t))
        (should (equal (alist-get 'text (aref (familiar-mcp-rpc-test--get r 'result 'content) 0))
                       "No form to evaluate"))))))

(provide 'familiar-mcp-rpc-test)
;;; familiar-mcp-rpc-test.el ends here
