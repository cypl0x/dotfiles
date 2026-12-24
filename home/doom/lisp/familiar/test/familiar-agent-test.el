;;; familiar-agent-test.el --- Tests for familiar-agent -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; No network and no Claude Code: recorded streams (test/fixtures/*.jsonl, the
;; first one a real answer of Claude Code 2.1.336) are read by the parser
;; directly, or written by test/fixtures/fake-claude.sh, a real process, so
;; the filter, the sentinel and the queue are the ones used live.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'familiar-agent)
(require 'familiar-agent-claude)

(defconst familiar-agent-test--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name))))

(defun familiar-agent-test--fixture (name)
  "The contents of the fixture NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name name familiar-agent-test--fixtures))
    (buffer-string)))

(defun familiar-agent-test--events (text &optional pieces)
  "The events the claude parser makes of TEXT, fed whole or as PIECES."
  (let* ((session (familiar-agent--make-session :transport 'claude :state 'busy))
         events)
    (setf (familiar-agent-session-handler session) (lambda (e) (push e events))
          (familiar-agent-session-started session) (float-time))
    (dolist (piece (or pieces (list text)))
      (familiar-agent--feed session piece #'familiar-agent-claude--line))
    (list (nreverse events) session)))

(defun familiar-agent-test--of (type events)
  "Those of EVENTS that are of TYPE."
  (seq-filter (lambda (e) (eq (plist-get e :type) type)) events))

(defmacro familiar-agent-test--with-fake (stream mode &rest body)
  "Run BODY with `claude' being the fake, writing the fixture STREAM in MODE."
  (declare (indent 2))
  `(let ((familiar-agent-claude-command
          (list (expand-file-name "fake-claude.sh" familiar-agent-test--fixtures)))
         (familiar-agent-transport 'claude)
         (familiar-agent-cancel-grace 5.0)
         (process-environment
          (append (list (concat "FAKE_CLAUDE_STREAM="
                                (expand-file-name ,stream familiar-agent-test--fixtures))
                        (concat "FAKE_CLAUDE_MODE=" (or ,mode "")))
                  process-environment)))
     (unwind-protect (progn ,@body)
       (familiar-agent-stop-all))))

(defun familiar-agent-test--wait (predicate &optional seconds)
  "Wait until PREDICATE returns non-nil, at most SECONDS (default 10)."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall predicate))))

;;;; Lines

(ert-deftest familiar-agent-test-feed-lines-cut-anywhere ()
  "A stream gives the same events however it is cut into pieces."
  (let* ((text (familiar-agent-test--fixture "claude-tools.jsonl"))
         (whole (car (familiar-agent-test--events text)))
         (strip (lambda (events)
                  (mapcar (lambda (e) (cl-loop for (k v) on e by #'cddr
                                               unless (memq k '(:seconds :first-token))
                                               nconc (list k v)))
                          events))))
    (should (> (length whole) 5))
    ;; Cut in two at every position: every line boundary and every middle.
    (dotimes (i (length text))
      (let ((events (car (familiar-agent-test--events
                          text (list (substring text 0 i) (substring text i))))))
        (should (equal (funcall strip events) (funcall strip whole)))))
    ;; And in many small pieces.
    (dolist (size '(1 2 3 5 13 64))
      (let ((events (car (familiar-agent-test--events
                          text (seq-partition text size)))))
        (should (equal (funcall strip events) (funcall strip whole)))))))

(ert-deftest familiar-agent-test-feed-keeps-an-unfinished-line ()
  "Text without its newline waits; blank lines are nothing."
  (let ((session (familiar-agent--make-session)) lines)
    (familiar-agent--feed session "one\n\n  \ntw" (lambda (_s l) (push l lines)))
    (should (equal lines '("one")))
    (should (equal (familiar-agent-session-partial session) "tw"))
    (familiar-agent--feed session "o\n" (lambda (_s l) (push l lines)))
    (should (equal lines '("two" "one")))
    (should (equal (familiar-agent-session-partial session) ""))))

;;;; The stream

(ert-deftest familiar-agent-test-claude-recorded-answer ()
  "A recorded answer of Claude Code: who answers, the text, what it cost."
  (pcase-let* ((`(,events ,session)
                (familiar-agent-test--events (familiar-agent-test--fixture "claude-pong.jsonl")))
               (init (car (familiar-agent-test--of 'init events)))
               (limit (car (familiar-agent-test--of 'rate-limit events)))
               (done (car (familiar-agent-test--of 'done events))))
    (should (equal (plist-get init :model) "claude-haiku-5-5"))
    (should (eq (plist-get init :billing) 'subscription))
    (should (equal (familiar-agent-session-id session) (plist-get init :session-id)))
    (should (familiar-agent-session-ready session))
    (should (equal (plist-get limit :status) "allowed"))
    (should (equal (plist-get limit :window) "seven_day"))
    (should (= (plist-get limit :utilization) 0.41))
    (should (equal (mapcar (lambda (e) (plist-get e :text)) (familiar-agent-test--of 'text events))
                   '("pong")))
    (should (= (length (familiar-agent-test--of 'done events)) 1))
    (should-not (familiar-agent-test--of 'error events))
    (should (equal (plist-get done :text) "pong"))
    (should (equal (plist-get done :stop-reason) "end_turn"))
    (should (equal (plist-get done :tokens) '(:input 589 :output 4 :cached 0 :written 587)))
    ;; A subscription: nothing billed, the API's price kept beside it.
    (should (= (plist-get done :cost) 0))
    (should (= (plist-get done :equivalent) 0.0002445))
    (should (equal (plist-get done :model) "claude-haiku-5-5"))
    (should (eq (familiar-agent-session-state session) 'idle))
    (should-not (familiar-agent-session-handler session))))

(ert-deftest familiar-agent-test-claude-tools-thoughts-subagents ()
  "Tool calls and results, reasoning, text that wasn't streamed; no subagent text."
  (pcase-let* ((`(,events ,_)
                (familiar-agent-test--events (familiar-agent-test--fixture "claude-tools.jsonl")))
               (tool (car (familiar-agent-test--of 'tool events)))
               (results (familiar-agent-test--of 'tool-result events))
               (done (car (familiar-agent-test--of 'done events))))
    (should (equal (mapcar (lambda (e) (plist-get e :text)) (familiar-agent-test--of 'thought events))
                   '("Let me look.")))
    ;; The streamed text once (not again from the whole message), the
    ;; unstreamed message's text, and nothing a subagent said.
    (should (equal (mapcar (lambda (e) (plist-get e :text)) (familiar-agent-test--of 'text events))
                   '("Grüße ✦ " "whole — nothing streamed")))
    (should (equal (plist-get tool :name) "Read"))
    (should (equal (plist-get tool :id) "toolu_1"))
    (should (equal (alist-get 'file_path (plist-get tool :input)) "/tmp/project/a.txt"))
    (should (equal (mapcar (lambda (e) (plist-get e :text)) results)
                   '("line one\nline two" "no such file")))
    (should (equal (mapcar (lambda (e) (plist-get e :error)) results) '(nil t)))
    ;; Billed to an API key here: the cost counts.
    (should (eq (plist-get done :billing) 'api))
    (should (= (plist-get done :cost) 0.0123))
    (should (equal (plist-get done :tokens) '(:input 110 :output 50 :cached 2000 :written 100)))
    ;; The model that wrote the answer, not the helper beside it.
    (should (equal (plist-get done :model) "claude-sonnet-5-5"))))

(ert-deftest familiar-agent-test-claude-failed-turn ()
  "A result that is an error ends the turn with `error', and no `done'."
  (pcase-let ((`(,events ,session)
               (familiar-agent-test--events (familiar-agent-test--fixture "claude-error.jsonl"))))
    (should-not (familiar-agent-test--of 'done events))
    (should (equal (plist-get (car (familiar-agent-test--of 'error events)) :message)
                   "Not logged in · Please run /login"))
    (should (eq (familiar-agent-session-state session) 'idle))))

(ert-deftest familiar-agent-test-claude-billed-hook ()
  "A session answering from an API key says so."
  (let* (billed
         (familiar-agent-claude-billed-hook (list (lambda (s) (setq billed s)))))
    (pcase-let ((`(,_ ,session)
                 (familiar-agent-test--events (familiar-agent-test--fixture "claude-tools.jsonl"))))
      (should (eq billed session)))
    (setq billed nil)
    (familiar-agent-test--events (familiar-agent-test--fixture "claude-pong.jsonl"))
    (should-not billed)))

;;;; The command

(ert-deftest familiar-agent-test-claude-args ()
  "What a session asks for becomes `claude' arguments."
  (let* ((familiar-agent-claude-command '("nix" "run" "pkg" "--"))
         (familiar-agent-claude-setting-sources "")
         (familiar-agent-claude-extra-args '("--debug"))
         (plain (familiar-agent-claude--args (familiar-agent--make-session)))
         (full (familiar-agent-claude--args
                (familiar-agent--make-session
                 :model 'claude-opus-5-5 :effort 'high :system "Be brief."
                 :options '(:tools ("Read" "Grep") :allowed-tools ("Read" "mcp__familiar__describe")
                            :mcp-config "{\"mcpServers\":{}}" :permission-mode plan
                            :resume "abc" :persist nil :name "familiar: test")))))
    (should (equal (seq-take plain 3) '("run" "pkg" "--")))
    (should (member "-p" plain))
    (should (equal (cadr (member "--input-format" plain)) "stream-json"))
    (should (equal (cadr (member "--output-format" plain)) "stream-json"))
    (should (member "--include-partial-messages" plain))
    ;; No tools unless asked for; no MCP servers but ours; no settings.
    (should (equal (cadr (member "--tools" plain)) ""))
    (should (member "--strict-mcp-config" plain))
    (should (equal (cadr (member "--setting-sources" plain)) ""))
    (should-not (member "--model" plain))
    (should-not (member "--system-prompt" plain))
    (should-not (member "--no-session-persistence" plain))
    (should (equal (car (last plain)) "--debug"))
    (should (equal (cadr (member "--model" full)) "claude-opus-5-5"))
    (should (equal (cadr (member "--effort" full)) "high"))
    (should (equal (cadr (member "--system-prompt" full)) "Be brief."))
    (should (equal (cadr (member "--tools" full)) "Read,Grep"))
    (should (equal (cadr (member "--allowedTools" full)) "Read,mcp__familiar__describe"))
    (should (equal (cadr (member "--mcp-config" full)) "{\"mcpServers\":{}}"))
    (should (equal (cadr (member "--permission-mode" full)) "plan"))
    (should (equal (cadr (member "--resume" full)) "abc"))
    (should (member "--no-session-persistence" full))
    (should (equal (cadr (member "--name" full)) "familiar: test"))
    (let ((familiar-agent-claude-setting-sources nil))
      (should-not (member "--setting-sources"
                          (familiar-agent-claude--args (familiar-agent--make-session)))))
    (should (equal (cadr (member "--tools" (familiar-agent-claude--args
                                            (familiar-agent--make-session :options '(:tools t)))))
                   "default"))
    (should (member "--append-system-prompt"
                    (familiar-agent-claude--args
                     (familiar-agent--make-session :system "x" :options '(:append-system t)))))))

(ert-deftest familiar-agent-test-claude-environment ()
  "No API key reaches the process: the subscription answers."
  (let ((process-environment '("ANTHROPIC_API_KEY=sk-secret" "ANTHROPIC_API_KEY_OTHER=keep"
                               "CLAUDECODE=1" "CLAUDE_CODE_OAUTH_TOKEN=keep" "HOME=/home/u")))
    (should (equal (familiar-agent-claude--environment)
                   '("ANTHROPIC_API_KEY_OTHER=keep" "CLAUDE_CODE_OAUTH_TOKEN=keep" "HOME=/home/u")))))

;;;; A process

(ert-deftest familiar-agent-test-process-turn ()
  "A prompt to a real process: its events arrive, the session is idle again."
  (dolist (mode '(nil "chunked"))
    (familiar-agent-test--with-fake "claude-pong.jsonl" mode
      (let* ((session (familiar-agent-start :system "s" :model "haiku"))
             events)
        (should (familiar-agent-live-p session))
        (familiar-agent-prompt session "ping" (lambda (e) (push e events)))
        (should (familiar-agent-busy-p session))
        (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'done events)))
        (let ((done (car (familiar-agent-test--of 'done events))))
          (should (equal (plist-get done :text) "pong"))
          (should (numberp (plist-get done :seconds)))
          (should (numberp (plist-get done :first-token)))
          (should (<= (plist-get done :first-token) (plist-get done :seconds))))
        (should-not (familiar-agent-busy-p session))
        (should (memq session (familiar-agent-sessions)))))))

(ert-deftest familiar-agent-test-process-unicode-cut-mid-character ()
  "Bytes of one character arriving in two reads are still that character."
  (familiar-agent-test--with-fake "claude-tools.jsonl" "chunked"
    (let ((session (familiar-agent-start)) events)
      (familiar-agent-prompt session "hi" (lambda (e) (push e events)))
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'done events)))
      (should (equal (plist-get (car (familiar-agent-test--of 'done events)) :text)
                     "Grüße ✦ whole — nothing streamed")))))

(ert-deftest familiar-agent-test-process-turns-queue ()
  "A prompt asked during a turn is answered after it, in order."
  (familiar-agent-test--with-fake "claude-pong.jsonl" nil
    (let ((session (familiar-agent-start)) order)
      (familiar-agent-prompt session "one"
                             (lambda (e) (when (eq (plist-get e :type) 'done) (push 'one order))))
      (familiar-agent-prompt session "two"
                             (lambda (e) (when (eq (plist-get e :type) 'done) (push 'two order))))
      (should (= (length (familiar-agent-session-queue session)) 1))
      (familiar-agent-test--wait (lambda () (= (length order) 2)))
      (should (equal (reverse order) '(one two)))
      (should-not (familiar-agent-session-queue session)))))

(ert-deftest familiar-agent-test-process-dies-mid-turn ()
  "The process ending in a turn fails that turn, with what it wrote to stderr."
  (familiar-agent-test--with-fake "claude-pong.jsonl" "die"
    (let ((session (familiar-agent-start)) events waiting)
      (familiar-agent-prompt session "ping" (lambda (e) (push e events)))
      (familiar-agent-prompt session "never" (lambda (e) (push e waiting)))
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'error events)))
      (let ((message (plist-get (car (familiar-agent-test--of 'error events)) :message)))
        (should (string-match-p "status 3" message))
        (should (string-match-p "out of cheese" message)))
      (should-not (familiar-agent-test--of 'done events))
      ;; The turn waiting behind it fails too, instead of waiting forever.
      (should (familiar-agent-test--of 'error waiting))
      (should-not (familiar-agent-live-p session))
      (should-not (memq session (familiar-agent-sessions)))
      (should-error (familiar-agent-prompt session "again" #'ignore)))))

(ert-deftest familiar-agent-test-process-cancel ()
  "A cancelled turn ends with `done', marked cancelled; the session lives on."
  (familiar-agent-test--with-fake "claude-pong.jsonl" "hang"
    (let ((session (familiar-agent-start)) events)
      (familiar-agent-prompt session "ping" (lambda (e) (push e events)))
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'init events)))
      (should (familiar-agent-busy-p session))
      (familiar-agent-cancel session)
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'done events)))
      (let ((done (car (familiar-agent-test--of 'done events))))
        (should (plist-get done :cancelled))
        (should (equal (plist-get done :stop-reason) "cancelled")))
      (should-not (familiar-agent-test--of 'error events))
      (should (familiar-agent-live-p session))
      (should-not (familiar-agent-busy-p session)))))

(ert-deftest familiar-agent-test-process-cancel-unheeded-kills ()
  "An agent that ignores the cancel is killed after the grace period."
  (familiar-agent-test--with-fake "claude-pong.jsonl" "hang"
    (let ((familiar-agent-cancel-grace 0.2)
          (session (familiar-agent-start)) events)
      (familiar-agent-prompt session "ping" (lambda (e) (push e events)))
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'init events)))
      ;; Deaf to the interrupt: nothing is written to it.
      (cl-letf (((symbol-function 'familiar-agent-transport-cancel) #'ignore))
        (familiar-agent-cancel session))
      (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'done events)))
      (should (plist-get (car (familiar-agent-test--of 'done events)) :cancelled))
      (should-not (familiar-agent-live-p session)))))

(ert-deftest familiar-agent-test-start-in-a-directory-that-is-gone ()
  "A deleted `default-directory' doesn't stop a session from starting."
  (familiar-agent-test--with-fake "claude-pong.jsonl" nil
    (let* ((default-directory "/nonexistent/familiar/")
           (session (familiar-agent-start)))
      (should (file-directory-p (familiar-agent-session-directory session)))
      (should (familiar-agent-live-p session)))))

(ert-deftest familiar-agent-test-unavailable-transport ()
  "Without its program a transport says so instead of failing later."
  (let ((familiar-agent-claude-command '("no-such-program-familiar")))
    (should-not (familiar-agent-available-p 'claude))
    (should-error (familiar-agent-start :transport 'claude) :type 'user-error))
  (should-not (familiar-agent-available-p 'no-such-transport)))

;;;; One request

(ert-deftest familiar-agent-test-request-contract ()
  "`familiar-agent-request' calls back the way `gptel-request' does."
  (familiar-agent-test--with-fake "claude-pong.jsonl" nil
    ;; Whole: one call, the answer and what it took.
    (let (calls)
      (familiar-agent-request "ping" :callback (lambda (r i) (push (cons r i) calls)))
      (familiar-agent-test--wait (lambda () calls))
      (should (= (length calls) 1))
      (should (equal (caar calls) "pong"))
      (let ((info (cdar calls)))
        (should (eq (plist-get info :backend) 'agent))
        (should (= (plist-get (plist-get info :tokens) :output) 4))
        (should (= (plist-get info :cost) 0))
        (should (= (plist-get info :equivalent) 0.0002445))
        (should (equal (plist-get info :model) "claude-haiku-5-5"))))
    ;; Streamed: the pieces, then t.
    (let (calls)
      (familiar-agent-request "ping" :stream t :callback (lambda (r _i) (push r calls)))
      (familiar-agent-test--wait (lambda () (memq t calls)))
      (should (equal (reverse calls) '("pong" t))))
    ;; Asked once: the session is gone afterwards.
    (familiar-agent-test--wait (lambda () (null (seq-filter #'familiar-agent-live-p
                                                            familiar-agent--sessions))))))

(ert-deftest familiar-agent-test-request-failure ()
  "A failed request calls back with nil and the reason."
  (familiar-agent-test--with-fake "claude-error.jsonl" nil
    (let (calls)
      (familiar-agent-request "ping" :stream t :callback (lambda (r i) (push (cons r i) calls)))
      (familiar-agent-test--wait (lambda () calls))
      (should (equal (mapcar #'car calls) '(nil)))
      (should (string-match-p "Not logged in" (plist-get (cdar calls) :status))))))

(ert-deftest familiar-agent-test-request-does-not-persist ()
  "A one-off request leaves no session on disk."
  (let ((args (make-temp-file "familiar-agent-args")))
    (unwind-protect
        (familiar-agent-test--with-fake "claude-pong.jsonl" nil
          (let ((process-environment (cons (concat "FAKE_CLAUDE_ARGS=" args) process-environment))
                done)
            (familiar-agent-request "ping" :system "sys" :callback (lambda (&rest _) (setq done t)))
            (familiar-agent-test--wait (lambda () done))
            (let ((written (split-string (with-temp-buffer (insert-file-contents args) (buffer-string))
                                         "\n")))
              (should (member "--no-session-persistence" written))
              (should (member "sys" written)))))
      (delete-file args))))

(ert-deftest familiar-agent-test-a-stopped-session-leaves-no-stderr-buffer ()
  "A session that was stopped while idle is dead before its process ends;
the buffer its stderr went to is removed all the same.  (765 of them had
piled up in a day: every one-shot request stops its session like that.)"
  (dolist (state '(dead idle))
    (let* ((buffer (generate-new-buffer " *familiar-agent stderr*" t))
           (session (familiar-agent--make-session :transport 'claude :state state
                                                  :stderr buffer))
           (familiar-agent--sessions (list session)))
      (unwind-protect
          (progn
            (familiar-agent--died session "finished")
            (should-not (buffer-live-p buffer))
            (should (eq (familiar-agent-session-state session) 'dead)))
        (when (buffer-live-p buffer) (kill-buffer buffer))))))

(ert-deftest familiar-agent-test-processes-nobody-waits-for-are-ended ()
  "Once a minute the sessions are looked at.  One whose buffer is gone is
ended; one that waited unasked for longer than the idle timeout too; one
asked a moment ago, and one started ahead for a prompt, are left alone.
\(Four such processes held 370 MB for up to 15 hours.)"
  (familiar-agent-test--with-fake "claude-pong.jsonl" nil
    (let* ((familiar-agent--sessions nil)
           (familiar-agent--active (make-hash-table :test #'eq :weakness 'key))
           (familiar-agent--reaper nil)
           (familiar-agent-idle-timeout 1800)
           (gone (generate-new-buffer "a conversation"))
           (orphan (familiar-agent-start :owner gone))
           (old (familiar-agent-start :owner (current-buffer)))
           (fresh (familiar-agent-start :owner (current-buffer)))
           (ahead (familiar-agent-start :owner 'prewarm)))
      (unwind-protect
          (progn
            (should (timerp familiar-agent--reaper))
            ;; All just started: nothing to end.
            (should (= (familiar-agent--reap) 0))
            (kill-buffer gone)
            (puthash old (- (float-time) 1801) familiar-agent--active)
            (puthash ahead (- (float-time) 5000) familiar-agent--active)
            (should (= (familiar-agent--reap) 2))
            (should-not (familiar-agent-live-p orphan))
            (should-not (familiar-agent-live-p old))
            (should (familiar-agent-live-p fresh))
            (should (familiar-agent-live-p ahead))
            (familiar-agent-test--wait
             (lambda () (not (process-live-p (familiar-agent-session-process old)))))
            ;; A turn is a sign of life: asked now, not ended.
            (puthash fresh (- (float-time) 1801) familiar-agent--active)
            (let (events)
              (familiar-agent-prompt fresh "ping" (lambda (e) (push e events)))
              (familiar-agent-test--wait (lambda () (familiar-agent-test--of 'done events))))
            (should (= (familiar-agent--reap) 0))
            (should (familiar-agent-live-p fresh))
            ;; Never: nothing is ended for waiting.
            (let ((familiar-agent-idle-timeout nil))
              (puthash fresh (- (float-time) 99999) familiar-agent--active)
              (should (= (familiar-agent--reap) 0)))
            ;; No sessions left: the timer goes.
            (familiar-agent-stop-all)
            (familiar-agent--reap)
            (should-not familiar-agent--reaper))
        (when (buffer-live-p gone) (kill-buffer gone))
        (when (timerp familiar-agent--reaper) (cancel-timer familiar-agent--reaper))))))

(ert-deftest familiar-agent-test-a-request-that-hears-nothing-fails ()
  "A one-off request whose process hangs is told so and ended; one that
is still being answered is not.  (One had hung at its start for 15 hours.)"
  (familiar-agent-test--with-fake "claude-pong.jsonl" "hang"
    (let* ((familiar-agent--sessions nil)
           (familiar-agent--active (make-hash-table :test #'eq :weakness 'key))
           (familiar-agent--reaper nil)
           (familiar-agent-request-timeout 900)
           calls
           (session (familiar-agent-request "ping" :callback (lambda (r i) (push (cons r i) calls)))))
      (unwind-protect
          (progn
            (should (familiar-agent-busy-p session))
            (should (= (familiar-agent--reap) 0))
            (should-not calls)
            (puthash session (- (float-time) 901) familiar-agent--active)
            (should (= (familiar-agent--reap) 1))
            (should (equal (mapcar #'car calls) '(nil)))
            (should (string-match-p "no sign of life for 90[0-9] s"
                                    (plist-get (cdar calls) :status)))
            (should-not (familiar-agent-live-p session)))
        (when (timerp familiar-agent--reaper) (cancel-timer familiar-agent--reaper))))))

(provide 'familiar-agent-test)
;;; familiar-agent-test.el ends here
