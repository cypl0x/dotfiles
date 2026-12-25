;;; lisp/+agent-replay.el --- Long agent-shell sessions open at once -*- lexical-binding: t; -*-
;;
;; agent-shell draws a resumed session by handing every notification of its
;; history to the code that draws a live one.  Each looks its block up by
;; walking back through the whole buffer, and a block not drawn yet is found
;; nowhere, so the walk goes to the top: the time grows with the square of
;; the session.  One of 3000 tool calls (8 MB of buffer) froze Emacs for
;; 224 seconds.
;;
;; Two things here:
;;
;; - Only the newest part of a long session is drawn when it's resumed.  The
;;   rest is kept, a line at the top says how much; scrolling up to it (or
;;   RET on it) draws the part before.  A short session is drawn whole.
;; - A block that was never drawn isn't looked for.  That helps live
;;   sessions too: every update of a tool call asks to delete a permission
;;   dialog which nearly always never existed.
;;
;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)

(defvar agent-shell--state)
(defvar agent-shell--transcript-file)
(defvar shell-maker-inhibit-auto-scroll)
(declare-function agent-shell--on-notification "ext:agent-shell" (&rest args))
(declare-function agent-shell--flush-stream-render "ext:agent-shell" (state))
(declare-function agent-shell--collapse-expanded-activity-group "ext:agent-shell" (state))
(declare-function agent-shell--render-deferred-markup "ext:agent-shell" ())
(declare-function agent-shell-ui--group-header-range "ext:agent-shell-ui" (id))

(defgroup +agent-replay nil
  "How the history of a resumed agent-shell session is drawn."
  :group 'tools)

(defcustom +agent-replay-first-size 300000
  "Characters of history drawn when a session is resumed.
A session with less than twice this is drawn whole."
  :type 'natnum)

(defcustom +agent-replay-slice-size 150000
  "Characters of history drawn each time you reach the top."
  :type 'natnum)


;;;; Cutting the history into parts

(defun +agent-replay--kind (notification)
  "What NOTIFICATION updates, e.g. \"tool_call\"."
  (map-nested-elt notification '(params update sessionUpdate)))

(defun +agent-replay--text-size (value)
  "Characters in the strings of VALUE, a notification or a part of one."
  (let ((size 0) (stack (list value)))
    (while stack
      (let ((v (pop stack)))
        (cond ((stringp v) (cl-incf size (length v)))
              ((consp v) (push (cdr v) stack) (push (car v) stack))
              ((vectorp v) (seq-doseq (e v) (push e stack))))))
    size))

(defconst +agent-replay--state-kinds
  '("available_commands_update" "current_mode_update" "config_option_update"
    "usage_update" "session_info_update")
  "Updates that set the session's state; only the last of each matters.")

(defun +agent-replay--split-state (notifications)
  "NOTIFICATIONS as (STATE . REST): the last state update of each kind, the others."
  (let (seen state rest)
    (dolist (n (reverse notifications))
      (let ((kind (+agent-replay--kind n)))
        (cond ((not (member kind +agent-replay--state-kinds)) (push n rest))
              ((not (member kind seen)) (push kind seen) (push n state)))))
    (cons state rest)))

(defun +agent-replay--home-updates (notifications)
  "NOTIFICATIONS with each update of a tool call right behind its last neighbour.
An update that arrives long after its call (a background task) must be in
the same part as the call: alone it would be drawn as a second one.  Only
updates that another message or prompt separates from the call are moved."
  (let ((runs nil) (run nil) (home (make-hash-table :test 'equal)))
    ;; A run is a list (cell of notifications, newest first).
    (dolist (n notifications)
      (let* ((kind (+agent-replay--kind n))
             (id (map-nested-elt n '(params update toolCallId))))
        (when (or (null run)
                  (member kind '("user_message_chunk" "agent_message_chunk")))
          (setq run (list nil))
          (push run runs))
        (cond ((equal kind "tool_call") (puthash id run home) (push n (car run)))
              ((equal kind "tool_call_update") (push n (car (gethash id home run))))
              (t (push n (car run))))))
    (mapcan (lambda (r) (nreverse (car r))) (nreverse runs))))

(defun +agent-replay--cuts (notifications)
  "NOTIFICATIONS as pieces that can be drawn on their own.
A piece starts at a prompt or at a message of the agent, never between a
prompt and its answer or inside a message sent in several chunks."
  (let (pieces piece last-kind last-id)
    (dolist (n notifications)
      (let ((kind (+agent-replay--kind n))
            (id (map-nested-elt n '(params update messageId))))
        (when (and piece
                   (not (equal last-kind "user_message_chunk"))
                   (or (equal kind "user_message_chunk")
                       (and (equal kind "agent_message_chunk")
                            (if id (not (equal id last-id))
                              (not (equal last-kind kind))))))
          (push (nreverse piece) pieces)
          (setq piece nil))
        (push n piece)
        (setq last-kind kind)
        (when (equal kind "agent_message_chunk") (setq last-id id))))
    (when piece (push (nreverse piece) pieces))
    (nreverse pieces)))

(defun +agent-replay--take (pieces size)
  "Split PIECES (newest first) into (TAKEN . LEFT): at least one, about SIZE.
TAKEN is one list of notifications, oldest first."
  (let ((sum 0) (taken nil))
    (while (and pieces (or (null taken) (< sum size)))
      (let ((piece (pop pieces)))
        (cl-incf sum (+agent-replay--text-size piece))
        (setq taken (append piece taken))))
    (cons taken pieces)))


;;;; What is left out

(defvar-local +agent-replay--older nil
  "The pieces of this session not drawn yet, newest first.")
(defvar-local +agent-replay--top nil
  "Marker: where the drawn part of the history starts.")
(defvar-local +agent-replay--line nil
  "Overlay on the line at the top that says what isn't drawn.")
(defvar-local +agent-replay--parts 0
  "How many older parts were drawn in this buffer.")
(defvar +agent-replay--drawing nil
  "Non-nil while an older part is being drawn.")

(defun +agent-replay--trim-a (turns)
  "Keep the newest of TURNS to draw, the rest in `+agent-replay--older'.
Around `agent-shell--pop-pending-restore', whose value TURNS is."
  (setq +agent-replay--older nil +agent-replay--parts 0)
  (if (or (not (eq (bound-and-true-p agent-shell-session-restore-verbosity) 'full))
          (< (+agent-replay--text-size turns) (* 2 +agent-replay-first-size)))
      turns
    (pcase-let* ((`(,state . ,rest) (+agent-replay--split-state (apply #'append turns)))
                 (`(,newest . ,older)
                  (+agent-replay--take
                   (nreverse (+agent-replay--cuts (+agent-replay--home-updates rest)))
                   +agent-replay-first-size)))
      (setq +agent-replay--older older)
      (delq nil (list state newest)))))

(defun +agent-replay--label ()
  "The text of the line at the top."
  (let* ((all (apply #'append +agent-replay--older))
         (calls (seq-count (lambda (n) (equal (+agent-replay--kind n) "tool_call")) all))
         (prompts (seq-count
                   (lambda (piece) (equal (+agent-replay--kind (car piece)) "user_message_chunk"))
                   +agent-replay--older)))
    (format "  ↑ earlier: %d prompt%s, %d tool call%s   scroll up or RET: show more   A: all of it"
            prompts (if (= prompts 1) "" "s") calls (if (= calls 1) "" "s"))))

(defvar +agent-replay-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+agent-replay-more)
    (define-key map [return] #'+agent-replay-more)
    (define-key map [mouse-1] #'+agent-replay-more)
    (define-key map "A" #'+agent-replay-all)
    map)
  "Keys on the line at the top of a session drawn in part.")

(defun +agent-replay--mark-top (&rest _)
  "Before the first notification is drawn: remember where, and put the line there."
  (when (and +agent-replay--older (not +agent-replay--top))
    (save-excursion
      (goto-char (point-max))
      (let ((inhibit-read-only t) (beg (point)))
        (unless (bolp) (insert (propertize "\n" 'read-only t 'field 'output)))
        (setq beg (point))
        (insert (propertize "\n" 'read-only t 'front-sticky '(read-only)
                            'rear-nonsticky t 'field 'output))
        (setq +agent-replay--line (make-overlay beg (point) nil t nil))
        (overlay-put +agent-replay--line 'evaporate t)
        (overlay-put +agent-replay--line 'keymap +agent-replay-line-map)
        (setq +agent-replay--top (copy-marker (point)))
        (+agent-replay--show-label)))))

(defun +agent-replay--show-label ()
  "Bring the line at the top up to date; without older parts it goes."
  (when (overlayp +agent-replay--line)
    (if +agent-replay--older
        (overlay-put +agent-replay--line 'before-string
                     (propertize (+agent-replay--label) 'face 'shadow))
      (let ((inhibit-read-only t) (buffer-undo-list t)
            (beg (overlay-start +agent-replay--line))
            (end (overlay-end +agent-replay--line)))
        (delete-overlay +agent-replay--line)
        (setq +agent-replay--line nil)
        (when beg (delete-region beg end))))))


;;;; Drawing an older part

(defconst +agent-replay--kept-keys
  '(:active-requests :last-entry-type :last-agent-message-id :chunked-group-count
    :activity-group-count :expanded-activity-group :last-activity-time)
  "Parts of the state that describe the live end of the session.")

(defun +agent-replay--draw (notifications)
  "Draw NOTIFICATIONS at the top of the drawn history, the live end untouched."
  (let* ((state agent-shell--state)
         (kept (mapcar (lambda (k) (cons k (map-elt state k))) +agent-replay--kept-keys))
         ;; Numbers of their own, so no group or message is taken for a live one.
         (base (* 1000000 (cl-incf +agent-replay--parts)))
         ;; Text goes in above these: they move along.
         ;; A window showing the line shows afterwards what stood below it,
         ;; so scrolling up goes on where it was.
         (top (marker-position +agent-replay--top))
         (windows (mapcar (lambda (w)
                            (let ((shown (+agent-replay--line-shown-p w)))
                              (list w
                                    (copy-marker (if shown (max top (window-start w)) (window-start w)) t)
                                    (copy-marker (if shown (max top (window-point w)) (window-point w)) t))))
                          (get-buffer-window-list nil nil t)))
         (point (copy-marker (if (+agent-replay--line-shown-p (selected-window))
                                 (max top (point))
                               (point))
                             t))
         (mark (and (mark t) (copy-marker (mark t) t)))
         (active mark-active)
         (buffer-undo-list t)
         (agent-shell--transcript-file nil)
         (shell-maker-inhibit-auto-scroll t)
         (+agent-replay--drawing t)
         (end nil))
    (agent-shell--flush-stream-render state)
    (unwind-protect
        (save-restriction
          (widen)
          (narrow-to-region +agent-replay--top +agent-replay--top)
          (map-put! state :active-requests
                    (cons (list (cons :method "session/load")) (map-elt state :active-requests)))
          (map-put! state :last-entry-type nil)
          (map-put! state :last-agent-message-id nil)
          (map-put! state :expanded-activity-group nil)
          (map-put! state :chunked-group-count base)
          (map-put! state :activity-group-count base)
          ;; History isn't news: nobody is told, the live turn's timer stays,
          ;; and the viewport, which shows one turn, gets nothing.
          (cl-letf (((symbol-function 'agent-shell--emit-event) #'ignore)
                    ((symbol-function 'agent-shell--cancel-idle-timer) #'ignore)
                    ((symbol-function 'agent-shell-viewport--buffer) #'ignore))
            (dolist (n notifications)
              (agent-shell--on-notification :state state :acp-notification n))
            (agent-shell--flush-stream-render state)
            (agent-shell--collapse-expanded-activity-group state)
            (agent-shell--render-deferred-markup))
          (setq end (point-max-marker)))
      (pcase-dolist (`(,k . ,v) kept) (map-put! state k v))
      (goto-char point)
      (when mark (set-marker (mark-marker) mark) (set-marker mark nil))
      (setq mark-active active)
      (pcase-dolist (`(,w ,start ,wpoint) windows)
        (when (window-live-p w)
          (set-window-point w wpoint)
          (set-window-start w start t))
        (set-marker start nil)
        (set-marker wpoint nil))
      (set-marker point nil))
    (+agent-replay--close-seam end)
    (set-marker end nil)))

(defun +agent-replay--close-seam (pos)
  "One empty line at POS, between an older part and what follows it.
Each part starts with its own, as if nothing were above it."
  (save-excursion
    (goto-char pos)
    (let ((inhibit-read-only t)
          (above (- (skip-chars-backward "\n"))))
      (goto-char pos)
      (delete-region pos (min (+ pos above) (+ pos (skip-chars-forward "\n")))))))

(defun +agent-replay--check ()
  "Signal an error unless there is an older part to draw."
  ;; The line went with its text: the buffer was cleared, the past with it.
  (unless (and (overlayp +agent-replay--line) (overlay-start +agent-replay--line))
    (setq +agent-replay--older nil))
  (unless +agent-replay--older
    (user-error "The whole session is shown")))

(defun +agent-replay-more (&optional size)
  "Draw the part of this session before the one at the top.
SIZE is about how many characters (`+agent-replay-slice-size')."
  (interactive)
  (+agent-replay--check)
  (pcase-let ((`(,part . ,left)
               (+agent-replay--take +agent-replay--older (or size +agent-replay-slice-size))))
    ;; First off the list: a part that fails to draw isn't tried forever.
    (setq +agent-replay--older left)
    (unwind-protect (+agent-replay--draw part)
      (+agent-replay--show-label))))

(defun +agent-replay-all ()
  "Draw all of this session's history; a key press stops it.
What was drawn until then stays, the rest can be had later."
  (interactive)
  (+agent-replay--check)
  (let* ((total (length +agent-replay--older))
         (reporter (make-progress-reporter "Drawing the session (any key stops)… " 0 total)))
    (while (and +agent-replay--older (not (input-pending-p)))
      (+agent-replay-more)
      (progress-reporter-update reporter (- total (length +agent-replay--older)))
      (redisplay))
    (if +agent-replay--older
        (message "Stopped; %d parts are left" (length +agent-replay--older))
      (progress-reporter-done reporter))))

(defvar-local +agent-replay--timer nil
  "Timer that draws an older part once the top came into view.")

(defun +agent-replay--scroll-h (window start)
  "WINDOW now starts at START: near the line at the top, draw more, soon.
Not from here: this runs inside redisplay."
  ;; START may be far above the line (the welcome text): whether the line
  ;; itself is on screen is known once the display is done, in the timer.
  (with-current-buffer (window-buffer window)
    (when (and +agent-replay--older +agent-replay--top
               (not +agent-replay--drawing)
               (not (timerp +agent-replay--timer))
               (<= start +agent-replay--top))
      (let ((buffer (current-buffer)))
        (setq +agent-replay--timer
              (run-with-idle-timer
               0.15 nil
               (lambda ()
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (setq +agent-replay--timer nil)
                     (when (and +agent-replay--older
                                (seq-some #'+agent-replay--line-shown-p
                                          (get-buffer-window-list nil nil t)))
                       (+agent-replay-more)))))))))))

(defun +agent-replay--line-shown-p (window)
  "Non-nil when the line at the top of the drawn history is in WINDOW."
  (and (overlayp +agent-replay--line)
       (overlay-start +agent-replay--line)
       (pos-visible-in-window-p (overlay-start +agent-replay--line) window)))

(defun +agent-replay--settle-a (&rest _)
  "After a session was drawn: watch for the top, if a part was left out."
  (setq +agent-replay--top (and +agent-replay--older +agent-replay--top))
  (when +agent-replay--older
    (add-hook 'window-scroll-functions #'+agent-replay--scroll-h nil t)))

(defun +agent-replay--start-a (&rest _)
  "Before a session is drawn: nothing left over from an earlier resume."
  (when (overlayp +agent-replay--line) (delete-overlay +agent-replay--line))
  (setq +agent-replay--line nil +agent-replay--top nil))


;;;; A block never drawn isn't looked for

(defvar-local +agent-replay--drawn nil
  "Hash of the ids of all blocks ever drawn in this buffer, or nil: not known.
Known only for a buffer looked through once and watched since.  An id too
many costs a search, one missing would draw a block twice.")

(defun +agent-replay--known-buffer-h ()
  "A new shell: note the blocks in it, then every one drawn from now on."
  (let ((drawn (make-hash-table :test 'equal)))
    (save-restriction
      (widen)
      (let ((pos (point-min)))
        (while pos
          (when-let* ((id (map-elt (get-text-property pos 'agent-shell-ui-state) :qualified-id)))
            (puthash id t drawn))
          (setq pos (next-single-property-change pos 'agent-shell-ui-state)))))
    (setq +agent-replay--drawn drawn)))

(defun +agent-replay--never-drawn-p (id)
  "Non-nil when the block ID was certainly never drawn in this buffer."
  (and +agent-replay--drawn (not (gethash id +agent-replay--drawn))))

(defun +agent-replay--note-fragment-a (_model id &rest _)
  "Note that the block ID is being drawn."
  (when +agent-replay--drawn (puthash id t +agent-replay--drawn)))

(defun +agent-replay--note-text-a (&rest args)
  "Note that the text entry named in ARGS is being drawn."
  (when +agent-replay--drawn
    (puthash (format "%s-%s" (plist-get args :namespace-id) (plist-get args :block-id))
             t +agent-replay--drawn)))

(defun +agent-replay--update-a (args)
  "ARGS of `agent-shell-ui-update-fragment', :create-new for a block never drawn."
  (if (and (not (plist-get (cdr args) :create-new))
           (+agent-replay--never-drawn-p
            (format "%s-%s" (map-elt (car args) :namespace-id) (map-elt (car args) :block-id))))
      (cons (car args) (plist-put (copy-sequence (cdr args)) :create-new t))
    args))

(defun +agent-replay--wanted-p (&rest args)
  "Nil when the block named in ARGS was never drawn: nothing to delete."
  (not (+agent-replay--never-drawn-p
        (format "%s-%s" (plist-get args :namespace-id) (plist-get args :block-id)))))

(defun +agent-replay--header-wanted-p (id)
  "Nil when the group header ID was never drawn."
  (not (+agent-replay--never-drawn-p id)))

(with-eval-after-load 'agent-shell-ui
  (advice-add 'agent-shell-ui--insert-fragment :before #'+agent-replay--note-fragment-a)
  (advice-add 'agent-shell-ui-update-text :before #'+agent-replay--note-text-a)
  (advice-add 'agent-shell-ui-update-fragment :filter-args #'+agent-replay--update-a)
  (advice-add 'agent-shell-ui-delete-fragment :before-while #'+agent-replay--wanted-p)
  (advice-add 'agent-shell-ui--group-header-range :before-while #'+agent-replay--header-wanted-p))

(with-eval-after-load 'agent-shell
  (add-hook 'agent-shell-mode-hook #'+agent-replay--known-buffer-h)
  (advice-add 'agent-shell--render-pending-restore :before #'+agent-replay--start-a)
  (advice-add 'agent-shell--pop-pending-restore :filter-return #'+agent-replay--trim-a)
  (advice-add 'agent-shell--replay-turn :before #'+agent-replay--mark-top)
  (advice-add 'agent-shell--render-pending-restore :after #'+agent-replay--settle-a))

(provide '+agent-replay)
;;; +agent-replay.el ends here
