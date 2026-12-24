;;; familiar-trace-test.el --- Tests for familiar-trace -*- lexical-binding: t; -*-

;;; Commentary:
;; Whose text is whose (`familiar-trace'): an agent's changes marked, yours
;; not, undo, the marks of a file kept and put back, the view beside the
;; text, the agent's cursor, and the MCP server naming who calls.

;;; Code:

(require 'ert)
(require 'familiar-trace)
(require 'familiar-mcp-rpc)
(require 'familiar-mcp)

(defmacro familiar-trace-test--with (&rest body)
  "Run BODY in a fresh buffer with `familiar-trace-mode' on and no state."
  (declare (indent 0))
  `(let ((familiar-trace--stamp nil)
         (familiar-trace--presences nil)
         (familiar-trace--presence-timer nil)
         (familiar-trace--colours (make-hash-table :test #'equal))
         (buffer (generate-new-buffer "trace-test")))
     (unwind-protect
         (progn
           (familiar-trace-mode 1)
           (with-current-buffer buffer ,@body))
       (familiar-trace-mode -1)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer)))))

(defun familiar-trace-test--owners ()
  "The buffer's text as (NAME-OR-NIL . TEXT) stretches."
  (let ((pos (point-min)) out)
    (while (< pos (point-max))
      (let ((next (next-single-property-change pos 'familiar-trace nil (point-max))))
        (push (cons (plist-get (get-text-property pos 'familiar-trace) :name)
                    (buffer-substring-no-properties pos next))
              out)
        (setq pos next)))
    (nreverse out)))

(ert-deftest familiar-trace/an-agents-text-is-marked-yours-is-not ()
  "What is written while an actor is named is its; what you write is yours."
  (familiar-trace-test--with
    (insert "mine. ")
    (let ((familiar-footprint--actor "session one")) (insert "the agent wrote this."))
    (insert " mine again")
    (should (equal (familiar-trace-test--owners)
                   '((nil . "mine. ") ("session one" . "the agent wrote this.")
                     (nil . " mine again"))))
    ;; Typed into the agent's stretch: yours, and the stretch is two.
    (goto-char 11)
    (insert-and-inherit "X")
    (should (equal (familiar-trace-test--owners)
                   '((nil . "mine. ") ("session one" . "the ") (nil . "X")
                     ("session one" . "agent wrote this.") (nil . " mine again"))))
    (should-not (buffer-modified-p (progn (set-buffer-modified-p nil) (current-buffer))))))

(ert-deftest familiar-trace/marking-leaves-the-buffer-unmodified ()
  "A mark is no edit: only the agent's change itself modifies the buffer."
  (familiar-trace-test--with
    (insert "text")
    (set-buffer-modified-p nil)
    (familiar-trace--mark 1 3 (familiar-trace--make-stamp "a" "A" (float-time)))
    (should-not (buffer-modified-p))
    (familiar-trace--unmark 1 3)
    (should-not (buffer-modified-p))))

(ert-deftest familiar-trace/undo-brings-the-agents-text-back-as-its ()
  "Deleting an agent's text and undoing leaves it the agent's."
  (familiar-trace-test--with
    (buffer-enable-undo)
    (let ((familiar-footprint--actor "session one")) (insert "agent text"))
    (undo-boundary)
    (delete-region 1 6)
    (should (equal (familiar-trace-test--owners) '(("session one" . " text"))))
    (let ((undo-in-progress t))
      (primitive-undo 1 buffer-undo-list))
    (should (equal (familiar-trace-test--owners) '(("session one" . "agent text"))))))

(ert-deftest familiar-trace/one-go-is-one-stretch-two-agents-two-colours ()
  "Changes of one agent in a row share a stamp; each agent has its colour."
  (familiar-trace-test--with
    (let ((familiar-footprint--actor "one")) (insert "a") (insert "b"))
    (should (= (length (familiar-trace--runs)) 1))
    (should-not (eq (familiar-trace--face "x:1") (familiar-trace--face "x:2")))
    (should (eq (familiar-trace--face "x:1") (familiar-trace--face "x:1")))))

(ert-deftest familiar-trace/working-buffers-are-nobodys ()
  "Emacs's own buffers and read-only views are not accounted."
  (familiar-trace-test--with
    (let ((familiar-footprint--actor "one"))
      (with-temp-buffer
        (insert "scratch work")
        (should-not (text-property-not-all (point-min) (point-max) 'familiar-trace nil)))
      (setq buffer-read-only t)
      (let ((inhibit-read-only t)) (insert "a list a program filled"))
      (should-not (familiar-trace--runs)))))

(ert-deftest familiar-trace/the-view-follows-the-marks ()
  "Tinting puts an overlay over each stretch; forgetting takes it away."
  (familiar-trace-test--with
    (insert "mine\n")
    (let ((familiar-footprint--actor "one")) (insert "agent line\n"))
    (insert "mine\n")
    (cl-flet ((shown ()
                (familiar-trace--fontify (point-min) (point-max))
                (cl-loop for ov in (overlays-in (point-min) (point-max))
                         when (and (overlay-get ov 'familiar-trace-display)
                                   (overlay-get ov 'face))
                         collect (buffer-substring-no-properties
                                  (overlay-start ov) (overlay-end ov)))))
      (should-not (shown))
      (familiar-trace-tint)
      (should (equal (shown) '("agent line\n")))
      (goto-char 8)
      (call-interactively #'familiar-trace-forget)
      (should-not (shown))
      (should-not (familiar-trace--runs)))))

(ert-deftest familiar-trace/the-cursors-line-says-who ()
  "The line under the cursor names the agent and the time."
  (familiar-trace-test--with
    (let ((familiar-footprint--actor "A session with a very long name, longer than fits"))
      (insert "agent line"))
    (insert "\nmine")
    (set-window-buffer (selected-window) (current-buffer))
    (goto-char 3)
    ;; Beside the agent's cursor nothing more is said: that names it already.
    (familiar-trace--blame (current-buffer))
    (should-not familiar-trace--blame-overlay)
    (mapc #'familiar-trace--drop-presence familiar-trace--presences)
    (familiar-trace--blame (current-buffer))
    (let ((said (overlay-get familiar-trace--blame-overlay 'after-string)))
      (should (string-match-p "A session with a very long" said))
      (should (string-match-p "just now" said))
      (should (<= (string-width said) (+ familiar-trace-name-width 40))))
    ;; Where lines wrap and there is no room for all of it: less of it.
    (let ((truncate-lines nil))
      (should (equal (familiar-trace--fitting (line-end-position) (selected-window)
                                              (make-string 500 ?x) "short")
                     "short"))
      (should-not (familiar-trace--fitting (line-end-position) (selected-window)
                                           (make-string 500 ?x))))
    ;; The next command takes it away; your own line says nothing.
    (goto-char (point-max))
    (familiar-trace--post-command)
    (should-not familiar-trace--blame-overlay)
    (when familiar-trace--blame-timer (cancel-timer familiar-trace--blame-timer))
    (familiar-trace--blame (current-buffer))
    (should-not familiar-trace--blame-overlay)))

(ert-deftest familiar-trace/an-agent-has-one-cursor-that-goes-away ()
  "Where an agent wrote last there is its cursor, one a buffer, for a while."
  (familiar-trace-test--with
    (insert "one\ntwo\n")
    (let ((familiar-footprint--actor "one"))
      (goto-char 1) (insert "A")
      (goto-char (point-max)) (insert "B"))
    (should (= (length familiar-trace--presences) 1))
    (let ((label (nth 2 (car familiar-trace--presences))))
      (should (string-match-p "one (writing)" (overlay-get label 'after-string)))
      (should (= (overlay-start label) (point-max)))
      (overlay-put label 'familiar-trace-until (- (float-time) 1)))
    (familiar-trace--sweep)
    (should-not familiar-trace--presences)
    (should-not familiar-trace--presence-timer)
    (should-not (cl-remove-if (lambda (ov) (overlay-get ov 'familiar-trace-display))
                              (overlays-in (point-min) (point-max))))))

(ert-deftest familiar-trace/next-and-previous-go-through-the-stretches ()
  "The stretches can be walked both ways."
  (familiar-trace-test--with
    (insert "mine ")
    (let ((familiar-footprint--actor "one")) (insert "first"))
    (insert " mine ")
    (let ((familiar-footprint--actor "one")) (insert "second"))
    (insert " mine")
    (goto-char (point-min))
    (familiar-trace-next) (should (looking-at "first"))
    (familiar-trace-next) (should (looking-at "second"))
    (should-error (familiar-trace-next) :type 'user-error)
    (familiar-trace-previous) (should (looking-at "first"))
    (should-error (familiar-trace-previous) :type 'user-error)
    (goto-char (point-max))
    (familiar-trace-previous) (should (looking-at "second"))))

(ert-deftest familiar-trace/a-files-marks-are-kept-and-follow-the-text ()
  "Saved with the file, put back on a visit: also where the text moved to,
not where it is no longer the same."
  (let* ((dir (make-temp-file "familiar-trace" t))
         (familiar-trace-directory (expand-file-name "store/" dir))
         (file (expand-file-name "notes.txt" dir))
         (familiar-trace--colours (make-hash-table :test #'equal))
         (familiar-trace--presences nil)
         (familiar-trace--presence-timer nil)
         (familiar-trace-presence-seconds nil))
    (unwind-protect
        (progn
          (familiar-trace-mode 1)
          (with-current-buffer (find-file-noselect file)
            (insert "mine\n")
            (let ((familiar-footprint--actor "one")) (insert "kept agent text\n"))
            (insert "mine\n")
            (let ((familiar-footprint--actor "two")) (insert "text that will change\n"))
            (let ((save-silently t)) (save-buffer))
            (kill-buffer))
          (should (= (length (directory-files familiar-trace-directory nil "\\.eld\\'")) 1))
          ;; The file changes behind Emacs: a line in front, one stretch rewritten.
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min)) (insert "a new first line\n")
            (search-forward "will change") (replace-match "has changed")
            (let ((save-silently t)) (write-region nil nil file nil 'silent)))
          (with-current-buffer (find-file-noselect file)
            (should (equal (mapcar (pcase-lambda (`(,b ,e ,stamp))
                                     (cons (plist-get stamp :name)
                                           (buffer-substring-no-properties b e)))
                                   (familiar-trace--runs))
                           '(("one" . "kept agent text\n"))))
            (should-not (buffer-modified-p))
            ;; All made yours: nothing is kept any more.
            (familiar-trace-forget (point-min) (point-max))
            (goto-char (point-max)) (insert "more\n")
            (let ((save-silently t)) (save-buffer))
            (kill-buffer))
          (should-not (directory-files familiar-trace-directory nil "\\.eld\\'")))
      (familiar-trace-mode -1)
      (delete-directory dir t))))

(ert-deftest familiar-trace/the-mcp-server-names-who-calls ()
  "A tool's changes are the calling session's: its name, and an id of its own."
  (familiar-trace-test--with
    (let* ((out nil)
           (target (current-buffer))
           (familiar-mcp-rpc--conns nil)
           (familiar-mcp-rpc-agent-name-functions (list (lambda (_conn) "The session's title")))
           (familiar-mcp-rpc-tools-function
            (lambda ()
              `((:name "write" :description "Writes."
                 :function ,(lambda () (with-current-buffer target (insert "by a tool")) "ok")))))
           (conn (familiar-mcp-rpc-connect (lambda (bytes) (push bytes out)))))
      (familiar-mcp-rpc-handle
       conn "{\"jsonrpc\":\"2.0\",\"method\":\"$/familiar/hello\",\"params\":{\"client\":\"claude\",\"pid\":4711,\"cwd\":\"/tmp/project\"}}")
      (familiar-mcp-rpc-handle
       conn "{\"jsonrpc\":\"2.0\",\"id\":0,\"method\":\"initialize\",\"params\":{\"protocolVersion\":\"2025-06-18\",\"capabilities\":{},\"clientInfo\":{\"name\":\"claude\",\"version\":\"1\"}}}")
      (familiar-mcp-rpc-handle
       conn "{\"jsonrpc\":\"2.0\",\"method\":\"notifications/initialized\"}")
      (familiar-mcp-rpc-handle
       conn "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"tools/call\",\"params\":{\"name\":\"write\",\"arguments\":{}}}")
      (let ((stamp (nth 2 (car (familiar-trace--runs)))))
        (should (equal (plist-get stamp :name) "The session's title"))
        (should (equal (plist-get stamp :id) "claude:4711")))
      (should-not familiar-footprint--actor)
      ;; With nobody to name it: the client and its directory.
      (let ((familiar-mcp-rpc-agent-name-functions nil))
        (clrhash familiar-mcp-rpc--names)
        (should (equal (familiar-mcp-rpc-agent-name conn) "claude in project"))))))

(ert-deftest familiar-trace/edit-file-marks-only-what-differs ()
  "What the old and the new text share at both ends stays whose it was."
  (let* ((dir (make-temp-file "familiar-trace" t))
         (file (expand-file-name "list.org" dir))
         (familiar-trace-persist nil)
         (familiar-trace-presence-seconds nil)
         (familiar-mcp-edit-function nil))
    (unwind-protect
        (progn
          (familiar-trace-mode 1)
          (with-temp-file file (insert "- bread\n- milk\n- eggs\n"))
          (let ((familiar-footprint--actor "one") (save-silently t))
            (familiar-mcp-edit-file file "- milk\n- eggs" "- milk\n- oats\n- eggs")
            (familiar-mcp-edit-file file "bread" "bread"))
          (with-current-buffer (find-buffer-visiting file)
            (should (equal (buffer-string) "- bread\n- milk\n- oats\n- eggs\n"))
            (should (equal (mapcar (pcase-lambda (`(,b ,e ,_))
                                     (buffer-substring-no-properties b e))
                                   (familiar-trace--runs))
                           '("oats\n- ")))
            (kill-buffer)))
      (familiar-trace-mode -1)
      (delete-directory dir t))))

(defmacro familiar-trace-test--with-file (text &rest body)
  "Run BODY with `file' holding TEXT, the mode on and a store of its own."
  (declare (indent 1))
  `(let* ((dir (make-temp-file "familiar-trace" t))
          (file (expand-file-name "notes.txt" dir))
          (familiar-trace-directory (expand-file-name "store/" dir))
          (familiar-trace--colours (make-hash-table :test #'equal))
          (familiar-trace--stamp nil)
          (familiar-trace--presences nil)
          (familiar-trace--presence-timer nil)
          (familiar-trace-presence-seconds nil))
     (unwind-protect
         (progn
           (familiar-trace-mode 1)
           (let ((save-silently t)) (write-region ,text nil file nil 'silent))
           ,@body)
       (familiar-trace-mode -1)
       (when-let* ((buffer (find-buffer-visiting file)))
         (with-current-buffer buffer (set-buffer-modified-p nil))
         (kill-buffer buffer))
       (delete-directory dir t))))

(defun familiar-trace-test--stretches ()
  "The texts of the current buffer's stretches."
  (mapcar (pcase-lambda (`(,b ,e ,_)) (buffer-substring-no-properties b e))
          (familiar-trace--runs)))

(defconst familiar-trace-test--hunks
  '(((newStart . 1)
     (lines " one" "-two words" "+two other words" " three" "+four" "+five" " six")))
  "What a tool reports after changing a word in line 2 and adding two lines.")

(ert-deftest familiar-trace/written-on-disk-is-marked-in-the-buffer ()
  "A file an agent wrote with its own tools: the buffer is read anew, and
what differs is the agent's, to the word."
  (familiar-trace-test--with-file "one\ntwo words\nthree\nsix\n"
    (with-current-buffer (find-file-noselect file)
      (let ((familiar-footprint--actor "earlier")) (goto-char (point-max)) (insert "seven\n"))
      (let ((save-silently t)) (save-buffer))
      ;; The agent's tool writes the file behind Emacs.
      (let ((save-silently t))
        (write-region "one\ntwo other words\nthree\nfour\nfive\nsix\nseven\n" nil file nil 'silent))
      (set-visited-file-modtime '(0 0))
      (should (familiar-trace-disk-write file "claude-code:1" "A session"
                                         familiar-trace-test--hunks))
      (should (equal (buffer-string) "one\ntwo other words\nthree\nfour\nfive\nsix\nseven\n"))
      (should (equal (familiar-trace-test--stretches) '("other " "four\nfive\n" "seven\n")))
      (should-not (buffer-modified-p))
      ;; With your unsaved edits the lines are not the file's: left alone.
      (goto-char (point-min)) (insert "mine\n")
      (should-not (familiar-trace-disk-write file "claude-code:1" "A session"
                                             familiar-trace-test--hunks)))))

(ert-deftest familiar-trace/written-on-disk-is-kept-for-the-next-visit ()
  "Without a buffer the marks wait in the store; a hunk that is no longer
there marks nothing."
  (familiar-trace-test--with-file "one\ntwo other words\nthree\nfour\nfive\nsix\n"
    (should (familiar-trace-disk-write file "claude-code:1" "A session"
                                       familiar-trace-test--hunks))
    (should-not (find-buffer-visiting file))
    (should-not (familiar-trace-disk-write
                 file "claude-code:1" "A session"
                 '(((newStart . 3) (lines "+a line the file does not have")))))
    ;; A new file is the agent's as a whole, on top of what was kept.
    (with-current-buffer (find-file-noselect file)
      (should (equal (familiar-trace-test--stretches) '("other " "four\nfive\n")))
      (should (equal (plist-get (nth 2 (car (familiar-trace--runs))) :name) "A session"))
      (kill-buffer))
    (should (familiar-trace-disk-write file "claude-code:2" "Another" nil t))
    (with-current-buffer (find-file-noselect file)
      (should (equal (familiar-trace-test--stretches)
                     '("one\ntwo other words\nthree\nfour\nfive\nsix\n"))))))

(ert-deftest familiar-trace/a-change-inside-a-stretch-loses-only-its-line ()
  "Kept line by line: a file the agent wrote, then changed in one line and
grown by one in front, keeps the agent's other lines; a blank line is not
looked for elsewhere."
  (familiar-trace-test--with-file "the first line here\n\nthe second line here\nthe third line here\n"
    (should (familiar-trace-disk-write file "claude-code:1" "A session" nil t))
    (let ((save-silently t))
      (write-region "new in front\nthe first line here\n\nthe 2nd line here\nthe third line here\n"
                    nil file nil 'silent))
    (with-current-buffer (find-file-noselect file)
      (should (equal (familiar-trace-test--stretches)
                     '("the first line here\n\n" "the third line here\n")))
      (kill-buffer))
    ;; A store of the earlier kind (a stretch as a whole) is still read.
    (let ((save-silently t) (text "whole stretch\nof two lines\n"))
      (write-region text nil file nil 'silent)
      (make-directory familiar-trace-directory t)
      (write-region (prin1-to-string
                     (list :file file
                           :marks (list (list 1 (1+ (length text)) "a:1" "Old one" 1.0
                                              (secure-hash 'sha1 text) "whole stretch"))))
                    nil (familiar-trace--store file) nil 'silent)
      (with-current-buffer (find-file-noselect file)
        (should (equal (familiar-trace-test--stretches) (list text)))
        (should (equal (plist-get (nth 2 (car (familiar-trace--runs))) :name) "Old one"))))))

(ert-deftest familiar-trace/claude-codes-hook-names-the-session ()
  "What the hook hands over is read, deleted, and booked on the session:
under the id the MCP server gives the same session."
  (familiar-trace-test--with-file "one\ntwo other words\nthree\nfour\nfive\nsix\n"
    (let* ((process-environment (cons (concat "CLAUDE_CONFIG_DIR=" dir) process-environment))
           (familiar-trace--claude-sessions nil)
           (json (expand-file-name "hook.json" dir)))
      (make-directory (expand-file-name "sessions" dir))
      (with-temp-file (expand-file-name "sessions/4711.json" dir)
        (insert "{\"pid\":4711,\"sessionId\":\"abc-def\",\"name\":\"The session's title\"}"))
      (with-temp-file json
        (insert (json-serialize
                 `((session_id . "abc-def") (cwd . "/tmp/project") (tool_name . "Edit")
                   (tool_response
                    . ((filePath . ,file)
                       (structuredPatch
                        . [((newStart . 1)
                            (lines . [" one" "-two words" "+two other words" " three"
                                      "+four" "+five" " six"]))])))))))
      (should (familiar-trace-claude-hook json))
      (should-not (file-exists-p json))
      (with-current-buffer (find-file-noselect file)
        (let ((stamp (nth 2 (car (familiar-trace--runs)))))
          (should (equal (plist-get stamp :id) "claude-code:4711"))
          (should (equal (plist-get stamp :name) "The session's title"))))
      ;; A session Claude Code keeps no file for: by its directory.
      (should (equal (familiar-trace--claude-session "zzz-unknown-session" "/tmp/project")
                     '("claude-code:zzz-unkn" . "claude-code in project"))))))

(provide 'familiar-trace-test)
;;; familiar-trace-test.el ends here
