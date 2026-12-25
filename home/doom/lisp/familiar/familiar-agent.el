;;; familiar-agent.el --- Coding agents as a backend: sessions and events -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; gptel answers over an HTTP API, billed per token.  A coding agent (Claude
;; Code, or anything speaking ACP) answers from a subscription.  This file
;; makes such an agent a backend familiar can ask the way it asks gptel:
;;
;;   session     one conversation with one agent process: its model, system
;;               prompt, tools, working directory.  Follow-ups go to the same
;;               session, so the agent keeps the conversation; its id resumes
;;               it after Emacs restarts.
;;   turn        one prompt and what comes back, as a stream of events
;;   transport   how a session talks to its agent.  `claude': Claude Code's
;;               headless mode (familiar-agent-claude.el).  Others register
;;               with `cl-defmethod' on the four generics below.
;;
;; Events are plists, the same whatever the transport:
;;
;;   (:type init :session-id ID :model NAME :billing subscription|api)
;;   (:type text :text STRING)             a piece of the answer
;;   (:type thought :text STRING)          a piece of its reasoning
;;   (:type tool :id ID :name NAME :input ALIST)
;;   (:type tool-result :id ID :text STRING :error BOOL)
;;   (:type rate-limit :status S :window W :utilization 0..1 :resets-at TIME)
;;   (:type done :stop-reason S :text ANSWER :tokens (:input :output :cached)
;;          :cost USD-billed :equivalent USD-at-API-prices :seconds N
;;          :first-token N :model NAME)
;;   (:type error :message STRING)         the turn failed; no done follows
;;
;; Every turn ends in exactly one `done' or `error'.
;;
;; Nothing here knows about Org, gptel or familiar-ask: `familiar-agent-request'
;; has `gptel-request''s callback contract, which is all the rest needs.
;;
;; A session familiar starts is familiar's own.  It never writes into an
;; agent-shell buffer or a Claude Code session you are working in.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup familiar-agent nil
  "Coding agents as a familiar backend."
  :group 'familiar
  :prefix "familiar-agent-")

(defcustom familiar-agent-transport 'claude
  "How familiar reaches the agent: a transport's name.
`claude': Claude Code's headless mode (familiar-agent-claude.el)."
  :type 'symbol)

(defcustom familiar-agent-cancel-grace 3.0
  "Seconds a cancelled turn may take to end before its process is killed."
  :type 'number)

(defcustom familiar-agent-idle-timeout 1800
  "Seconds an agent's process may wait unasked before it is ended; nil: never.
A waiting process holds some hundred megabytes.  Ending it loses nothing
where the one who started it can take the session up again: a
`familiar-ask' conversation does, with its next question, at the price of
a start of a few seconds."
  :type '(choice (const :tag "Never" nil) number))

(defcustom familiar-agent-request-timeout 900
  "Seconds `familiar-agent-request' may hear nothing before it fails; nil: wait.
Counted from the last sign of life (a piece of text, a tool call), not
from the start: a long answer is not cut off, a process that hangs is."
  :type '(choice (const :tag "Wait forever" nil) number))

;;;; Sessions

(cl-defstruct (familiar-agent-session (:constructor familiar-agent--make-session)
                                      (:copier nil))
  "One conversation with one agent process."
  transport            ; symbol: which transport methods apply
  id                   ; the agent's own session id, once it said so
  process stderr       ; the process, and the buffer its stderr goes to
  directory            ; where it runs
  model effort system  ; as asked for (strings or nil: the agent's default)
  options              ; plist for the transport (:tools :mcp-config :resume …)
  (state 'idle)        ; idle | busy | dead
  ready                ; non-nil once the agent announced itself
  handler              ; the turn in flight: function of one event
  queue                ; turns waiting: list of (TEXT . HANDLER)
  (partial "")         ; an incomplete line read from the process
  info                 ; plist the agent reported (:billing :model :version …)
  rate-limit           ; the last rate-limit event
  started first-token  ; `float-time' the turn began / its first text came
  text                 ; chunks of the turn's answer, newest first
  streamed             ; non-nil once a piece of the message being written came
  cancelled            ; non-nil while a cancel is pending
  owner)               ; who started it (a buffer, a symbol), for listings

(defvar familiar-agent--sessions nil "Every session not yet dead.")

(defvar familiar-agent-rate-limit nil
  "The subscription's limits as an agent last reported them.
A `rate-limit' event, with :heard, the time it came.  nil until one did.")

(defcustom familiar-agent-limits-file (locate-user-emacs-file "familiar-limits.eld")
  "Where the subscription's limits are noted as agents report them.
One line a change: (TIME WINDOW USED RESETS-AT), times in seconds since the
epoch, USED from 0 to 1.  `familiar-analytics' draws them.  Nil: not kept."
  :type '(choice file (const :tag "Not kept" nil))
  :group 'familiar)

(defvar familiar-agent--limits-noted nil
  "Window name → (USED RESETS-AT) as noted last, an alist.")

(defun familiar-agent--note-limits (event)
  "Keep each window's use from EVENT, a `rate-limit' event, if it changed."
  (when familiar-agent-limits-file
    (pcase-dolist (`(,window ,used ,resets) (plist-get event :windows))
      (when (numberp used)
        (pcase-let ((`(,before ,began) (alist-get window familiar-agent--limits-noted nil nil #'equal)))
          (unless (and before (equal began resets) (< (abs (- used before)) 0.005))
            (setf (alist-get window familiar-agent--limits-noted nil nil #'equal) (list used resets))
            (ignore-errors
              (write-region (format "%S\n" (list (floor (float-time)) window used resets))
                            nil familiar-agent-limits-file t 'silent))))))))

(defvar familiar-agent--active (make-hash-table :test #'eq :weakness 'key)
  "Session → `float-time' of its last sign of life (start, turn, event).")

(defvar familiar-agent--reaper nil
  "The timer of `familiar-agent--reap', while there are sessions.")

(defun familiar-agent--touch (session)
  "Note that SESSION showed a sign of life now."
  (puthash session (float-time) familiar-agent--active))

(defun familiar-agent--quiet-for (session)
  "Seconds since SESSION's last sign of life; 0 for one never noted."
  (if-let* ((last (gethash session familiar-agent--active)))
      (- (float-time) last)
    (familiar-agent--touch session)
    0))

(defun familiar-agent-sessions ()
  "The live sessions, newest first."
  (setq familiar-agent--sessions
        (seq-filter #'familiar-agent-live-p familiar-agent--sessions)))

(defun familiar-agent-live-p (session)
  "Non-nil if SESSION can still take a prompt."
  (and (familiar-agent-session-p session)
       (not (eq (familiar-agent-session-state session) 'dead))))

(defun familiar-agent-adopt (session owner)
  "Make OWNER the one SESSION belongs to.
It was started ahead, for whoever would ask."
  (setf (familiar-agent-session-owner session) owner)
  session)

(defun familiar-agent-busy-p (session)
  "Non-nil while SESSION answers a turn."
  (eq (familiar-agent-session-state session) 'busy))

;;;; What a transport implements

(cl-defgeneric familiar-agent-transport-available-p (transport)
  "Non-nil if TRANSPORT can run here (its program is installed)."
  (ignore transport)
  nil)

(cl-defgeneric familiar-agent-transport-start (transport session)
  "Start SESSION's process for TRANSPORT.  Signal an error if it can't."
  (ignore session)
  (error "No transport named %s" transport))

(cl-defgeneric familiar-agent-transport-send (transport session text &optional images)
  "Give SESSION's agent the prompt TEXT, over TRANSPORT.
IMAGES are files to show it with the text.")

(defconst familiar-agent-image-types
  '(("png" . "image/png") ("jpg" . "image/jpeg") ("jpeg" . "image/jpeg")
    ("gif" . "image/gif") ("webp" . "image/webp"))
  "File extensions of the images an agent can be shown, and their MIME types.")

(defun familiar-agent-image (file)
  "FILE's image as (MIME . BASE64), for a transport to send."
  (cons (or (cdr (assoc (downcase (or (file-name-extension file) ""))
                        familiar-agent-image-types))
            (error "Not an image an agent can be shown: %s" file))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert-file-contents-literally file)
          (base64-encode-region (point-min) (point-max) t)
          (buffer-string))))

(cl-defgeneric familiar-agent-transport-cancel (transport session)
  "Ask SESSION's agent, over TRANSPORT, to stop the turn it is answering.")

(cl-defgeneric familiar-agent-transport-forks-p (transport)
  "Non-nil if TRANSPORT can fork a session.
That is: resume one (the option :resume) as a session of its own (:fork),
leaving the one resumed as it is."
  (ignore transport)
  nil)

(cl-defgeneric familiar-agent-transport-command (transport session)
  "The command line of SESSION's agent over TRANSPORT: a list of strings."
  (ignore transport session)
  nil)

(defun familiar-agent-session-command (session)
  "The command line SESSION's agent is run with, a list of strings, or nil."
  (familiar-agent-transport-command (familiar-agent-session-transport session) session))

(cl-defgeneric familiar-agent-transport-stop (_transport session)
  "End SESSION's process.
The default closes its input, then kills it."
  (when-let* ((proc (familiar-agent-session-process session))
              ((process-live-p proc)))
    (ignore-errors (process-send-eof proc))
    (run-at-time 2 nil (lambda () (when (process-live-p proc) (delete-process proc))))))

(defun familiar-agent--load-transport (transport)
  "Load the file TRANSPORT is defined in, if there is one."
  (require (intern (format "familiar-agent-%s" transport)) nil t))

(defun familiar-agent-available-p (&optional transport)
  "Non-nil if TRANSPORT (default `familiar-agent-transport') can run here."
  (let ((transport (or transport familiar-agent-transport)))
    (familiar-agent--load-transport transport)
    (familiar-agent-transport-available-p transport)))

;;;; Reading the agent: lines

(defun familiar-agent--feed (session chunk line-function)
  "Add CHUNK to what SESSION's process wrote; call LINE-FUNCTION per line.
Output arrives cut anywhere; a line is acted on when its newline is here."
  (let ((data (concat (familiar-agent-session-partial session) chunk))
        (start 0) end)
    (while (setq end (string-search "\n" data start))
      (let ((line (substring data start end)))
        (setq start (1+ end))
        ;; Before the call: a handler may read more output (accept-process-output).
        (setf (familiar-agent-session-partial session) (substring data start))
        (unless (string-blank-p line)
          (funcall line-function session line))
        (setq data (familiar-agent-session-partial session) start 0)))
    (setf (familiar-agent-session-partial session) (substring data start))))

;;;; Events

(defun familiar-agent--emit (session event)
  "Deliver EVENT of SESSION's turn; `done' and `error' end the turn."
  (let ((type (plist-get event :type))
        (handler (familiar-agent-session-handler session)))
    (familiar-agent--touch session)
    (pcase type
      ('init (setf (familiar-agent-session-ready session) t)
             (when-let* ((id (plist-get event :session-id)))
               (setf (familiar-agent-session-id session) id))
             (setf (familiar-agent-session-info session)
                   (append (cl-loop for (k v) on event by #'cddr
                                    unless (eq k :type) nconc (list k v))
                           nil)))
      ('rate-limit (setf (familiar-agent-session-rate-limit session) event)
                   (setq familiar-agent-rate-limit
                         (append event (list :heard (float-time))))
                   (familiar-agent--note-limits event))
      ('text (unless (familiar-agent-session-first-token session)
               (setf (familiar-agent-session-first-token session) (float-time)))
             (push (plist-get event :text) (familiar-agent-session-text session))))
    (when (memq type '(done error))
      (let* ((started (familiar-agent-session-started session))
             (first (familiar-agent-session-first-token session))
             (now (float-time)))
        (setq event (append event
                            (list :text (familiar-agent--answer session)
                                  :seconds (and started (- now started))
                                  :first-token (and started first (- first started))
                                  :cancelled (familiar-agent-session-cancelled session)))))
      (setf (familiar-agent-session-handler session) nil
            (familiar-agent-session-cancelled session) nil
            (familiar-agent-session-text session) nil
            (familiar-agent-session-started session) nil
            (familiar-agent-session-first-token session) nil)
      (unless (eq (familiar-agent-session-state session) 'dead)
        (setf (familiar-agent-session-state session) 'idle)))
    (unwind-protect
        (when handler (funcall handler event))
      (when (memq type '(done error))
        (familiar-agent--next session)))))

(defun familiar-agent--answer (session)
  "The answer of SESSION's turn so far, as one string."
  (apply #'concat (reverse (familiar-agent-session-text session))))

(defun familiar-agent--next (session)
  "Start SESSION's next waiting turn, or fail them all if it died."
  (when-let* ((turn (pop (familiar-agent-session-queue session))))
    (if (familiar-agent-live-p session)
        (apply #'familiar-agent--begin session turn)
      (funcall (cadr turn) (list :type 'error :message "The agent's process ended"))
      (familiar-agent--next session))))

(defun familiar-agent--begin (session text handler &optional images)
  "Send TEXT as SESSION's turn, with IMAGES (files); its events go to HANDLER."
  (familiar-agent--touch session)
  (setf (familiar-agent-session-handler session) handler
        (familiar-agent-session-state session) 'busy
        (familiar-agent-session-started session) (float-time)
        (familiar-agent-session-first-token session) nil
        (familiar-agent-session-text session) nil
        (familiar-agent-session-cancelled session) nil)
  (condition-case err
      (familiar-agent-transport-send (familiar-agent-session-transport session)
                                     session text images)
    (error (familiar-agent--emit session (list :type 'error
                                               :message (error-message-string err))))))

(defun familiar-agent--died (session reason)
  "SESSION's process ended, because of REASON (a string)."
  (unless (eq (familiar-agent-session-state session) 'dead)
    (let ((busy (familiar-agent-busy-p session)))
      (setf (familiar-agent-session-state session) 'dead)
      (setq familiar-agent--sessions (delq session familiar-agent--sessions))
      (if busy
          (familiar-agent--emit
           session (if (familiar-agent-session-cancelled session)
                       (list :type 'done :stop-reason "cancelled")
                     (list :type 'error :message reason)))
        (familiar-agent--next session))))
  ;; The buffer its stderr went to goes in every case: a session that
  ;; `familiar-agent-stop' ended is dead already when its process ends,
  ;; and each request that is one question and one answer ends like that.
  (when-let* ((buf (familiar-agent-session-stderr session))
              ((buffer-live-p buf)))
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buf))))

(defun familiar-agent--stderr-tail (session)
  "The last lines SESSION's process wrote to stderr, or nil."
  (when-let* ((buf (familiar-agent-session-stderr session))
              ((buffer-live-p buf)))
    (with-current-buffer buf
      (let ((text (string-trim (buffer-substring-no-properties
                                (max (point-min) (- (point-max) 600)) (point-max)))))
        (unless (string-empty-p text) text)))))

;;;; The interface

;;;###autoload
(cl-defun familiar-agent-start (&key transport directory model effort system options owner)
  "Start an agent session and return it.
TRANSPORT defaults to `familiar-agent-transport'; DIRECTORY is where the
agent runs (default `default-directory', or home if that is gone); MODEL
and EFFORT name the model and how hard it thinks (nil: the agent's own
default); SYSTEM is its system prompt; OPTIONS a plist for the transport;
OWNER whatever started it.  The process starts at once, so by the time a
prompt is ready the agent usually is."
  (let* ((transport (or transport familiar-agent-transport))
         (directory (file-name-as-directory
                     (expand-file-name
                      (if (and directory (file-directory-p directory)) directory
                        (if (file-directory-p default-directory) default-directory "~/")))))
         (session (familiar-agent--make-session
                   :transport transport :directory directory :model model
                   :effort effort :system system :options options :owner owner)))
    (familiar-agent--load-transport transport)
    (unless (familiar-agent-transport-available-p transport)
      (user-error "The %s transport can't run here (is its program installed?)"
                  transport))
    (familiar-agent-transport-start transport session)
    (push session familiar-agent--sessions)
    (familiar-agent--touch session)
    (familiar-agent--reaper-arm)
    session))

;;;; Processes nobody waits for

(defun familiar-agent--reaper-arm ()
  "Look at the sessions once a minute, for as long as there are some."
  (unless (timerp familiar-agent--reaper)
    (setq familiar-agent--reaper (run-at-time 60 60 #'familiar-agent--reap))))

(defun familiar-agent--orphan-p (session)
  "Non-nil if SESSION was started by a buffer that is gone."
  (let ((owner (familiar-agent-session-owner session)))
    (and (bufferp owner) (not (buffer-live-p owner)))))

(defun familiar-agent--reap ()
  "End the processes nobody waits for; return how many.
One whose buffer is gone; one that waited unasked for
`familiar-agent-idle-timeout'; a request (`familiar-agent-request') that
heard nothing for `familiar-agent-request-timeout', which fails.  One
started ahead for a prompt being typed (owner `prewarm') is left to who
started it."
  (let ((ended 0))
    (dolist (session (familiar-agent-sessions))
      (let ((quiet (familiar-agent--quiet-for session))
            (owner (familiar-agent-session-owner session))
            (busy (familiar-agent-busy-p session)))
        (cond ((familiar-agent--orphan-p session)
               (familiar-agent-stop session)
               (cl-incf ended))
              ((and busy (eq owner 'request)
                    familiar-agent-request-timeout
                    (> quiet familiar-agent-request-timeout))
               ;; Its handler ends the session and tells who asked.
               (familiar-agent--emit
                session (list :type 'error
                              :message (format "The agent gave no sign of life for %d s"
                                               (round quiet))))
               (familiar-agent-stop session)
               (cl-incf ended))
              ((and (not busy) (not (eq owner 'prewarm))
                    familiar-agent-idle-timeout
                    (> quiet familiar-agent-idle-timeout))
               (familiar-agent-stop session)
               (cl-incf ended)))))
    (unless (familiar-agent-sessions)
      (when (timerp familiar-agent--reaper) (cancel-timer familiar-agent--reaper))
      (setq familiar-agent--reaper nil))
    ended))

(defun familiar-agent-images (attachments)
  "The image files among ATTACHMENTS (see `familiar-agent-prompt')."
  (seq-filter #'stringp attachments))

(defun familiar-agent-attachment-text (attachment &optional bare)
  "ATTACHMENT, a plist (see `familiar-agent-prompt'), as Markdown.
BARE: only what it is, for a transport that sends the text apart."
  (let ((text (plist-get attachment :text)) (note (or (plist-get attachment :note) "")))
    (concat
     (format "Named in the question as %s: %s%s"
             (plist-get attachment :mention)
             (or (plist-get attachment :title) "")
             (if-let* ((err (plist-get attachment :error)))
                 (format "not attached (%s)" err)
               (if (string-empty-p note) "" (format " (%s)" note))))
     (when (and text (not bare))
       ;; A fence longer than any in the text.
       (let ((fence "```"))
         (while (string-search fence text) (setq fence (concat fence "`")))
         (format ":\n%s%s\n%s\n%s" fence (or (plist-get attachment :lang) "")
                 (string-trim-right text "\n+") fence))))))

(defun familiar-agent-attachments-text (text attachments)
  "TEXT with those of ATTACHMENTS that aren't images written out after it."
  (string-join (cons text (mapcar #'familiar-agent-attachment-text
                                  (seq-remove #'stringp attachments)))
               "\n\n"))

(defun familiar-agent-prompt (session text handler &optional images)
  "Ask SESSION TEXT; HANDLER gets the turn's events, one call each.
IMAGES are attachments: files of images the agent is shown with TEXT
\(`familiar-agent-image-types'), and plists for text that goes along,
:mention (how TEXT names it), :title, :text, :lang, :note, :file (absolute),
:whole (non-nil if :text is all of the file), or :error, why there is no text.
A turn asked while another runs waits its turn."
  (unless (familiar-agent-live-p session)
    (error "This agent session has ended"))
  (if (familiar-agent-busy-p session)
      (setf (familiar-agent-session-queue session)
            (append (familiar-agent-session-queue session)
                    (list (list text handler images))))
    (familiar-agent--begin session text handler images))
  session)

(defun familiar-agent-cancel (session)
  "Stop the turn SESSION is answering; it ends with a `done' (cancelled).
Turns waiting behind it are dropped."
  (when (and (familiar-agent-live-p session) (familiar-agent-busy-p session))
    (setf (familiar-agent-session-cancelled session) t
          (familiar-agent-session-queue session) nil)
    (ignore-errors
      (familiar-agent-transport-cancel (familiar-agent-session-transport session) session))
    (let ((handler (familiar-agent-session-handler session)))
      (run-at-time familiar-agent-cancel-grace nil
                   (lambda ()
                     ;; Still the same turn: the agent didn't stop when asked.
                     (when (and (familiar-agent-busy-p session)
                                (eq handler (familiar-agent-session-handler session)))
                       (when-let* ((proc (familiar-agent-session-process session)))
                         (when (process-live-p proc) (delete-process proc)))
                       (familiar-agent--died session "cancelled")))))))

(defun familiar-agent-stop (session)
  "End SESSION: nothing more is asked of it; its process exits."
  (when (familiar-agent-live-p session)
    (let ((busy (familiar-agent-busy-p session)))
      (when busy (setf (familiar-agent-session-cancelled session) t))
      (familiar-agent-transport-stop (familiar-agent-session-transport session) session)
      (unless busy
        (setf (familiar-agent-session-state session) 'dead)
        (setq familiar-agent--sessions (delq session familiar-agent--sessions))))))

(defun familiar-agent-stop-all ()
  "End every session familiar started."
  (interactive)
  (mapc #'familiar-agent-stop (familiar-agent-sessions)))

;;;; One request, `gptel-request''s way

;;;###autoload
(cl-defun familiar-agent-request (prompt &key system model effort stream callback
                                         directory options transport)
  "Ask an agent PROMPT once, in a session of its own; return the session.
CALLBACK is called like `gptel-request''s: with the answer and INFO; with
STREAM, with each piece as it arrives and then t; with nil if it failed
\(INFO's :status says why).  INFO has :tokens (:input :output :cached),
:cost (billed: 0 on a subscription), :equivalent (the same at API prices),
:model, :seconds, :first-token, :stop-reason and :backend (`agent').
SYSTEM, MODEL, EFFORT, DIRECTORY, OPTIONS and TRANSPORT as for
`familiar-agent-start'."
  (let ((session (familiar-agent-start
                  :transport transport :directory directory :model model :effort effort
                  :system system :owner 'request
                  ;; Asked once: nothing to resume, so nothing kept on disk.
                  :options (append options (list :persist nil)))))
    (familiar-agent-prompt
     session prompt
     (lambda (event)
       (pcase (plist-get event :type)
         ('text (when stream (funcall callback (plist-get event :text)
                                      (list :backend 'agent))))
         ('done
          (let ((info (familiar-agent-event-info event)))
            (familiar-agent-stop session)
            (cond ((plist-get event :cancelled) (funcall callback nil (plist-put info :status "cancelled")))
                  (stream (funcall callback t info))
                  (t (funcall callback (plist-get event :text) info)))))
         ('error
          (familiar-agent-stop session)
          (funcall callback nil (list :backend 'agent :status (plist-get event :message)))))))
    session))

(defun familiar-agent-event-info (event)
  "A `gptel-request' INFO plist from a `done' EVENT."
  (list :backend 'agent
        :tokens (plist-get event :tokens)
        :cost (plist-get event :cost)
        :equivalent (plist-get event :equivalent)
        :model (plist-get event :model)
        :seconds (plist-get event :seconds)
        :first-token (plist-get event :first-token)
        :stop-reason (plist-get event :stop-reason)
        :billing (plist-get event :billing)
        :text (plist-get event :text)))

(provide 'familiar-agent)

;;; familiar-agent.el ends here
