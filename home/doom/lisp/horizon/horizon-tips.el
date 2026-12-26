;;; horizon-tips.el --- Tips by an agent that looks around  -*- lexical-binding: t; -*-

;;; Commentary:

;; A tip stands on the home view and on a wait: one thing about Horizon
;; that helps this learner now.  The tips are not a fixed list.  An agent
;; makes them, in one conversation that goes on (so it knows what it said
;; and repeats nothing), and it looks before it speaks: it has tools that
;; say where the learner is, what there is in Horizon and which of it they
;; never used, what this Emacs is made of, and how earlier tips were taken.
;;
;; What it makes goes into a queue, and the queue is its to change: add,
;; drop, replace, put in another order.  While one tip is shown, for as
;; long as the agent said, it thinks about the next ones; when the learner
;; goes elsewhere, it is told, and changes what waits.  With enough tips
;; waiting it is told to take its time for a closer look.
;;
;; Every tip that was shown is written down with how it came to be there:
;; when, where, what was on the screen, why the agent chose it, how long it
;; stayed and what the learner did with it.  strata is given that file
;; where it records.  `horizon-tips-timeline' shows it; the agent reads it
;; too, to see what was useful.
;;
;; A tip can do something: a click on its words, or on the button that
;; stands for it, shows more to read, opens a view, runs a command, sets an
;; option or evaluates Lisp, as its maker said.  What the click does is
;; said under the mouse before it happens, and what changes something asks
;; first (`horizon-tips-confirm').  The menu of a tip is about that tip.
;;
;; What is done with a tip is written down as well, each thing a line: that
;; it was shown, how long the mouse rested on which part of it, what was
;; clicked or chosen, how it left, and the commands used before and after.
;; A score comes of it (taken up, looked at, passed, turned down), which
;; the timeline shows and the agent reads to make the next ones better.
;;
;; Nothing is asked while no tip is in sight, while the learner is away,
;; or more often than `horizon-tips-gap'.  Until the first tips are there,
;; and without the model, those that come with Horizon are shown: each a
;; small program of its own, in horizon-tips-own.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-author)
(require 'horizon-ui-view)

(declare-function horizon-icon-from-json "horizon-icon")
(declare-function horizon-icon-problems "horizon-icon")
(declare-function horizon-icon-names "horizon-icon")
(declare-function horizon-ask-menu "horizon-ask")
(declare-function horizon-ask "horizon-ask")
(declare-function horizon-ask--screen "horizon-ask")
(defvar horizon--overview)
(defvar horizon-ui--tree)
(declare-function horizon-tips-own-next "horizon-tips-own")
(declare-function horizon-settings "horizon-views")
(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-set-initial-state "ext:evil-core")
(declare-function horizon-views--show "horizon-views")
(declare-function horizon--span "horizon-views")
(declare-function horizon-memories-due "horizon-learner")
(declare-function strata-record-file "strata-record")
(declare-function strata-timeline "strata-timeline")
(declare-function familiar-agent-start "familiar-agent")
(declare-function familiar-agent-prompt "familiar-agent")
(declare-function familiar-agent-stop "familiar-agent")
(declare-function familiar-agent-live-p "familiar-agent")
(declare-function familiar-agent-available-p "familiar-agent")
(declare-function familiar-agent-tools-offer "familiar-agent-tools")
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools")
(declare-function familiar-agent-tools-options "familiar-agent-tools")
(declare-function familiar-agent-tools-names "familiar-agent-tools")
(declare-function gptel-make-tool "ext:gptel")
(declare-function gptel-tool-name "ext:gptel")
(defvar familiar-agent-transport)
(defvar familiar-ask-tools)
(defvar horizon-home-buffer)
(defvar horizon--waiting)
(defvar horizon-ui--index)
(defvar horizon-author--icon-system)
(defvar doom-modules)
(defvar horizon-insight-system)
(declare-function horizon-insight--prompt-words "horizon-insight")
(declare-function horizon-insight-tools "horizon-insight")
(declare-function horizon-insight-wanting "horizon-insight")
(declare-function horizon-insights "horizon-insight")

(defcustom horizon-tips-gap 45
  "Seconds at least between two turns of the agent that makes the tips."
  :type 'number :group 'horizon)

(defcustom horizon-tips-a-day 80
  "How many turns a day the agent that makes the tips may take."
  :type 'natnum :group 'horizon)

(defcustom horizon-tips-enough 3
  "With fewer tips than this waiting, the agent is asked for more.
With this many or more it is told to take its time for a closer look."
  :type 'natnum :group 'horizon)

(defcustom horizon-tips-away 240
  "Seconds without a key or the mouse after which no tips are made."
  :type 'number :group 'horizon)

(defconst horizon-tips--node-id "horizon-tip" "The name of the part a tip stands in.")

(defvar horizon-tips--queue nil "The tips that wait to be shown, the next first; each a plist.")
(defvar horizon-tips--current nil "The tip that is shown, a plist with :shown and :context, or nil.")
(defvar horizon-tips--timer nil "The timer that brings the next tip.")
(defvar horizon-tips--count 0 "How many tips were made in this Emacs: their names come of it.")
(defvar horizon-tips--busy nil "Non-nil while the agent takes a turn: when it began.")
(defvar horizon-tips--asked 0.0 "When the agent was last asked.")
(defvar horizon-tips--turns nil "The day and how many turns the agent took on it: (DAY . COUNT).")
(defvar horizon-tips--told nil "What the agent was last told about where the learner is.")
(defvar horizon-tips--reactions nil "What the learner did with tips since the agent's last turn.")
(defvar horizon-tips--session nil "The agent's session, kept: one conversation that goes on.")
(defvar horizon-tips--session-turns 0 "How many turns `horizon-tips--session' took.")
(defvar horizon-tips--offer nil "The tools the session was given.")
(defvar horizon-tips--used nil "How often which command of Horizon was used: a hash table.")

;;;; Whether, and where

(defun horizon-tips-wanted ()
  "Where the learner wants tips: `all' (at home and on a wait), `waits' or `off'."
  (or (horizon-pref :tips) 'all))

(defun horizon-tips-on-p (&optional where)
  "Non-nil if tips are shown; with WHERE, if they are shown there.
WHERE is `home', `wait' or the name of an overview."
  (pcase (horizon-tips-wanted)
    ('off nil)
    ('waits (or (null where) (eq where 'wait)))
    (_ t)))

(defun horizon-tips--where ()
  "Where a tip is in sight now, or nil.
`home', `wait', or the name of the overview that is shown, as
`horizon-tips--views' has it: `progress', `usage', `map'."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              ((get-buffer-window buffer 'visible))
              (index (buffer-local-value 'horizon-ui--index buffer))
              ((gethash horizon-tips--node-id index)))
    (cond ((buffer-local-value 'horizon--waiting buffer) 'wait)
          ((horizon-tips--view-name (buffer-local-value 'horizon--overview buffer)))
          (t 'home))))

(defun horizon-tips--view-name (command)
  "The name of the overview COMMAND shows, a symbol; nil if tips have none.
The view of the tips themselves has none: no tip stands above the tips."
  (when-let* ((command)
              (entry (cl-find command horizon-tips--views :key #'cadr))
              ((not (member (car entry) '("home" "tips")))))
    (intern (car entry))))

(defun horizon-tips--place-words (where &optional short)
  "WHERE a tip is shown, in words: \"on the home view\".
SHORT non-nil: as few words as say it, \"at home\"."
  (pcase where
    ('home (if short "at home" "on the home view"))
    ('wait (if short "on a wait" "waiting for something that is being made"))
    ((or 'nil 'any) (if short "anywhere" "where no tip is in sight"))
    (_ (let ((entry (assoc (symbol-name where) horizon-tips--views)))
         (if short (format "on \"%s\"" where)
           (format "on the view \"%s\" (%s)" where (or (nth 2 entry) "an overview")))))))

(defun horizon-tips--away-p ()
  "Non-nil if the learner did nothing for `horizon-tips-away' seconds."
  (when-let* ((idle (current-idle-time)))
    (> (float-time idle) horizon-tips-away)))

;;;; What was shown, kept

(defun horizon-tips-file ()
  "The file every tip that was shown is written to, one in a line."
  (expand-file-name "tips/shown.eld" horizon-state-directory))

(defun horizon-tips--keep (entry &optional file)
  "Write ENTRY, a plist, as a line of FILE; strata is given the file.
Without FILE it is `horizon-tips-file'."
  (let ((file (or file (horizon-tips-file)))
        ;; One in a line, whatever its words hold.
        (print-escape-newlines t)
        (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (make-directory (file-name-directory file) t)
    (write-region (concat (prin1-to-string entry) "\n") nil file t 'silent)
    (when (fboundp 'strata-record-file)
      (ignore-errors (strata-record-file file '(:author agent :name "horizon"))))
    entry))

(defun horizon-tips-shown (&optional count)
  "The tips that were shown, the newest first; at most COUNT of them."
  (let ((file (horizon-tips-file)) entries)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (while (not (eobp))
          (let ((entry (ignore-errors
                         (car (read-from-string (buffer-substring (point) (line-end-position)))))))
            (when (and (consp entry) (keywordp (car entry))) (push entry entries)))
          (forward-line 1))))
    (if count (seq-take entries count) entries)))

;;;; What is done with a tip, written down

(defun horizon-tips-impressions-file ()
  "The file everything that happens with a tip is written to, one in a line."
  (expand-file-name "tips/impressions.eld" horizon-state-directory))

(defvar horizon-tips--before nil
  "The last commands while tips matter, the newest first: each (COMMAND . TIME).")
(defvar horizon-tips--after nil
  "Tips that left, of which the commands that follow are collected.
Each a plist :tip :shown :left :command (what it was about) :commands.")
(defvar horizon-tips--hover nil "(PART . SINCE) while the mouse is on a part of the tip.")

(defun horizon-tips--note (what &rest more)
  "Write down that WHAT happened with the tip that is shown; MORE is a plist.
With it go the time, how long the tip was there, where, and the commands
before."
  (when-let* ((tip horizon-tips--current))
    (let ((now (float-time)))
      (horizon-tips--keep
       (append (list :time now :tip (plist-get tip :id) :shown (plist-get tip :shown) :what what
                     :since (- now (or (plist-get tip :shown) now)) :at (plist-get tip :at)
                     :before (mapcar #'car (seq-take horizon-tips--before 5)))
               more)
       (horizon-tips-impressions-file)))))

(defun horizon-tips--settle (&optional all)
  "Write down what followed the tips that left six commands or five minutes ago.
With ALL, what followed every tip that left, as far as it is known."
  (let ((now (float-time)))
    (setq horizon-tips--after
          (seq-remove
           (lambda (watch)
             (when (or all (>= (length (plist-get watch :commands)) 6)
                       (> (- now (plist-get watch :left)) 300))
               (let ((commands (reverse (plist-get watch :commands))))
                 (horizon-tips--keep
                  (list :time now :tip (plist-get watch :tip) :shown (plist-get watch :shown) :what 'after
                        :commands commands
                        :followed (and (plist-get watch :command)
                                       (memq (plist-get watch :command) commands) t))
                  (horizon-tips-impressions-file)))
               t))
           horizon-tips--after))))

(defun horizon-tips--over-place (place)
  "Note that the mouse came onto PLACE, or off all.
For `horizon-ui-over-functions'."
  (let* ((node (plist-get place :node))
         (part (and horizon-tips--current (stringp node)
                    (string-prefix-p horizon-tips--node-id node)
                    (if (equal node horizon-tips--node-id) "icon"
                      (string-remove-prefix (concat horizon-tips--node-id "-") node)))))
    (unless (equal part (car horizon-tips--hover))
      (horizon-tips--hover-end)
      (when part (setq horizon-tips--hover (cons part (float-time)))))))

(defun horizon-tips--hover-end ()
  "The mouse left the part of the tip it was on: write down how long it was there."
  (when-let* ((hover horizon-tips--hover))
    (setq horizon-tips--hover nil)
    (let ((for (- (float-time) (cdr hover))))
      ;; Passing over it on the way elsewhere is no look at it.
      (when (>= for 0.3) (horizon-tips--note 'hover :part (car hover) :for for)))))

(defun horizon-tips-impressions (&optional count)
  "What happened with the last COUNT (60) tips: a list, the newest tip first.
Each is (SHOWN . EVENTS): when it was shown, and its events, oldest first."
  (let ((file (horizon-tips-impressions-file))
        (table (make-hash-table :test #'eql)) order)
    (when (file-readable-p file)
      (with-temp-buffer
        ;; The end of the file is enough: it only grows.
        (let ((size (file-attribute-size (file-attributes file))))
          (insert-file-contents file nil (max 0 (- size 600000)) size)
          (goto-char (point-min))
          (when (> size 600000) (forward-line 1)))
        (while (not (eobp))
          (let ((event (ignore-errors
                         (car (read-from-string (buffer-substring (point) (line-end-position)))))))
            (when-let* (((consp event)) (shown (plist-get event :shown)))
              (unless (gethash shown table) (push shown order))
              (push event (gethash shown table))))
          (forward-line 1))))
    (mapcar (lambda (shown) (cons shown (reverse (gethash shown table))))
            (seq-take order (or count 60)))))

(defun horizon-tips--score (events)
  "How a tip was taken, of its EVENTS: (POINTS . WORDS).
Useful, done or followed by what it was about counts for it; a look of two
seconds a little; turned down or passed at once against it."
  (let ((points 0) (looked 0.0))
    (dolist (event events)
      (pcase (plist-get event :what)
        ('said (pcase (plist-get event :value)
                 ('useful (cl-incf points 3))
                 ('not (cl-decf points 3))
                 ('never (cl-decf points 4))
                 ('off (cl-decf points 2))
                 ((or 'stay 'more) (cl-incf points 1))
                 ('next (when (< (or (plist-get event :since) 99) 4) (cl-decf points 1)))))
        ('act (if (eq (plist-get event :answer) 'yes) (cl-incf points 3) (cl-decf points 1)))
        ('after (when (plist-get event :followed) (cl-incf points 2)))
        ('hover (cl-incf looked (or (plist-get event :for) 0)))))
    (when (>= looked 2) (cl-incf points 1))
    (cons points (cond ((>= points 3) "taken up") ((> points 0) "looked at")
                       ((< points 0) "turned down") (t "passed")))))

(defun horizon-tips--event-words (event)
  "EVENT of a tip in a few words, with when in the tip's time it was."
  (let ((at (format "%d s" (round (or (plist-get event :since) 0)))))
    (pcase (plist-get event :what)
      ('shown (format "shown %s for %d s, %d more waiting"
                      (horizon-tips--place-words (or (plist-get event :at) 'home) t)
                      (round (or (plist-get event :seconds) 0)) (or (plist-get event :waiting) 0)))
      ('hover (format "the mouse on its %s for %.1f s (until %s)" (plist-get event :part)
                      (or (plist-get event :for) 0) at))
      ('said (format "%s, by %s (at %s)"
                     (pcase (plist-get event :value)
                       ('useful "said: useful") ('not "said: not for me") ('never "said: never one like this")
                       ('next "asked for the next") ('stay "let it stay longer") ('more "asked for more about it")
                       ('why "asked why it was shown") ('off "switched tips off") ('timeline "opened the timeline")
                       (value (format "%s" value)))
                     (pcase (plist-get event :by) ('menu "its menu") ('mouse "a click") (_ "a key")) at))
      ('act (format "%s: %s %s (at %s)"
                    (if (eq (plist-get event :answer) 'yes) "did what it offers" "declined what it offers")
                    (plist-get event :kind) (plist-get event :target) at))
      ('failed (format "what it offers failed: %s" (plist-get event :error)))
      ('left (format "left after %d s: %s" (round (or (plist-get event :stayed) 0)) (plist-get event :why)))
      ('after (format "then: %s%s"
                      (if (plist-get event :commands)
                          (mapconcat #'symbol-name (plist-get event :commands) ", ")
                        "nothing in five minutes")
                      (if (plist-get event :followed) " (what the tip was about)" "")))
      (what (format "%s" what)))))

(defun horizon-tips--taken (impressions)
  "How the tips of IMPRESSIONS were taken: an alist of the words to how many."
  (let (counts)
    (dolist (one impressions)
      (cl-incf (alist-get (cdr (horizon-tips--score (cdr one))) counts 0 nil #'equal)))
    counts))

(defun horizon-tips-tool-impressions (&optional count)
  "What the agent is told of what was done with the last COUNT (20) tips."
  (let* ((all (horizon-tips-impressions (if (and (integerp count) (> count 0)) (min count 100) 20))))
    (if (null all) "Nothing was written down about a tip yet."
      (let ((taken (horizon-tips--taken all)))
        (concat
         (format "Of the last %d tips: %s.\n" (length all)
                 (mapconcat (lambda (words) (format "%d %s" (alist-get words taken 0 nil #'equal) words))
                            '("taken up" "looked at" "passed" "turned down") ", "))
         (let (lines)
           (dolist (where (delete-dups (delq nil (mapcar (lambda (one) (plist-get (cadr one) :at)) all))))
             (when-let* ((there (seq-filter (lambda (one) (eq where (plist-get (cadr one) :at))) all))
                         (taken (horizon-tips--taken there)))
               (push (format "%s: %d shown, %d taken up, %d turned down"
                             (horizon-ui--sentence (horizon-tips--place-words where t)) (length there)
                             (alist-get "taken up" taken 0 nil #'equal)
                             (alist-get "turned down" taken 0 nil #'equal))
                     lines)))
           (if lines (concat (string-join (nreverse lines) ". ") ".\n") ""))
         "Taken up: said useful, did what it offers, or used what it was about afterwards. Looked at: the mouse rested on it. Passed: nothing. Turned down: not for me, never, or the next one asked for at once.\n"
         "Each tip, newest first, with everything that happened and when in its time:\n"
         (mapconcat
          (lambda (one)
            (let* ((events (cdr one)) (score (horizon-tips--score events))
                   (first (cl-find 'shown events :key (lambda (event) (plist-get event :what)))))
              (format "- %s | %s (%+d) | %s\n    %s"
                      (format-time-string "%F %H:%M" (car one)) (cdr score) (car score)
                      (or (plist-get first :text) "?")
                      (mapconcat #'horizon-tips--event-words events "; "))))
          all "\n"))))))

;;;; Which commands the learner used

(defun horizon-tips--used-file () (expand-file-name "tips/used.eld" horizon-state-directory))

(defun horizon-tips--used ()
  "The table of how often which command of Horizon was used."
  (or horizon-tips--used
      (setq horizon-tips--used
            (let ((table (make-hash-table :test #'eq))
                  (file (horizon-tips--used-file)))
              (when (file-readable-p file)
                (dolist (pair (ignore-errors (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))
                  (when (and (consp pair) (symbolp (car pair)) (integerp (cdr pair)))
                    (puthash (car pair) (cdr pair) table))))
              table))))

(defun horizon-tips--note-command ()
  "Count `this-command' if it is one of Horizon.  For `post-command-hook'.
While a tip is shown, and shortly after one left, the command is kept as
what came before a tip or followed it."
  (when (and this-command (symbolp this-command)
             ;; A view follows the mouse and leaves the command before as
             ;; this one: a movement is not that command once more.
             (not (mouse-movement-p last-input-event)))
    (when (string-prefix-p "horizon" (symbol-name this-command))
      (cl-incf (gethash this-command (horizon-tips--used) 0)))
    (when (or horizon-tips--current horizon-tips--after)
      (push (cons this-command (float-time)) horizon-tips--before)
      (when-let* ((last (nthcdr 7 horizon-tips--before))) (setcdr last nil))
      (when horizon-tips--after
        (dolist (watch horizon-tips--after)
          (plist-put watch :commands (cons this-command (plist-get watch :commands))))
        (horizon-tips--settle)))))

(defun horizon-tips--save-used ()
  "Write down how often which command was used."
  (when horizon-tips--used
    (let ((file (horizon-tips--used-file)) pairs
          (print-length nil) (print-level nil))
      (maphash (lambda (command count) (push (cons command count) pairs)) horizon-tips--used)
      (make-directory (file-name-directory file) t)
      (with-temp-file file (prin1 pairs (current-buffer))))))

;;;; What the agent can look at

(defun horizon-tips--key (command)
  "The key of COMMAND as one says it, or nil."
  (when-let* ((keys (ignore-errors (where-is-internal command nil t))))
    ;; With evil a key is bound in a state: the state is not typed.
    (replace-regexp-in-string "\\`<[a-z]+-state> " "" (key-description keys))))

(defun horizon-tips--commands ()
  "The commands of Horizon: a list of (COMMAND KEY WORDS USED)."
  (let (commands)
    (mapatoms
     (lambda (symbol)
       (when (and (commandp symbol)
                  (string-match-p "\\`horizon\\(?:-\\|\\'\\)" (symbol-name symbol))
                  (not (string-match-p "--\\|-mode\\'" (symbol-name symbol))))
         (push (list symbol (horizon-tips--key symbol)
                     (car (split-string (or (ignore-errors (documentation symbol t)) "") "\n"))
                     (gethash symbol (horizon-tips--used) 0))
               commands))))
    (sort commands (lambda (a b) (string< (symbol-name (car a)) (symbol-name (car b)))))))

(defun horizon-tips-tool-commands (&optional filter)
  "What the agent is told of Horizon's commands; FILTER is words to find."
  (let* ((filter (and (stringp filter) (not (string-blank-p filter)) (downcase filter)))
         (commands (seq-filter (lambda (entry)
                                 (or (null filter)
                                     (string-search filter (downcase (format "%s %s" (car entry) (nth 2 entry))))))
                               (horizon-tips--commands))))
    (if (null commands) "No command of Horizon has that in its name or its words."
      (concat "Command, its key (none: M-x only), what it does, how often this learner used it since tips exist:\n"
              (mapconcat (lambda (entry)
                           (format "%s | %s | %s | %d" (car entry) (or (nth 1 entry) "none") (nth 2 entry) (nth 3 entry)))
                         commands "\n")))))

(defun horizon-tips--context-words (&optional where)
  "Where the learner is and how things stand, in a few lines."
  (let* ((where (or where (horizon-tips--where)))
         (buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
         (waiting (and buffer (car-safe (buffer-local-value 'horizon--waiting buffer))))
         (courses (ignore-errors (horizon-courses)))
         (due (length (ignore-errors (horizon-memories-due)))))
    (string-join
     (delq nil
           (list (let ((system-time-locale "C")) (format-time-string "It is %A, %H:%M."))
                 (pcase where
                   ('wait (format "The learner waits for something that is being made%s."
                                  (if waiting (format ": %s" waiting) "")))
                   ('nil "No tip is in sight at the moment.")
                   (_ (format "The learner is %s." (horizon-tips--place-words where))))
                 (format "Due for review: %d." due)
                 (if courses
                     (concat "Courses: "
                             (mapconcat
                              (lambda (course)
                                (let ((lessons (horizon-course-lessons course)))
                                  (format "\"%s\" (%d of %d lessons done, %d composed)"
                                          (plist-get course :title)
                                          (cl-count-if (lambda (lesson) (horizon-lesson-done-p course lesson)) lessons)
                                          (length lessons)
                                          (cl-count-if #'horizon-lesson-ready-p lessons))))
                              courses "; ")
                             ".")
                   "There is no course yet.")
                 (format "Settings: game %s; mascot %s; tips %s; model %s."
                         (horizon-pref :gamification 'default) (if (horizon-pref :mascot) "on" "off")
                         (horizon-tips-wanted) (horizon-model-id))))
     "\n")))

(defun horizon-tips--screen-words ()
  "The view a tip is in sight on, as the learner has it in front of them.
Without the tip itself.  Nil where no tip is in sight."
  (when-let* (((horizon-tips--where))
              (buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              (tree (buffer-local-value 'horizon-ui--tree buffer))
              ((require 'horizon-ask nil t)))
    (let* ((without (horizon-tips--without tree))
           (words (with-current-buffer buffer (ignore-errors (horizon-ask--screen without)))))
      (when (and words (not (string-blank-p words)))
        (if (> (length words) 2400) (concat (substring words 0 2400) "\n…") words)))))

(defun horizon-tips--without (node)
  "NODE, a tree, without the part a tip stands in."
  (if (not (consp (plist-get node :children))) node
    (let ((copy (copy-sequence node)))
      (plist-put copy :children
                 (delq nil (mapcar (lambda (child)
                                     (unless (equal (plist-get child :id) horizon-tips--node-id)
                                       (horizon-tips--without child)))
                                   (plist-get node :children)))))))

(defun horizon-tips-tool-context ()
  "What the agent is told of where the learner is and how things stand."
  (concat (horizon-tips--context-words)
          (if-let* ((screen (horizon-tips--screen-words)))
              (format "\n\n# The view, as the learner has it in front of them\n%s\n" screen)
            "")
          (let ((never (seq-filter (lambda (entry) (and (nth 1 entry) (zerop (nth 3 entry)))) (horizon-tips--commands))))
            (if never
                (format "\nCommands with a key this learner never used since tips exist: %d (see horizon_commands)." (length never))
              ""))))

(defun horizon-tips-tool-emacs ()
  "What the agent is told of the Emacs Horizon runs in."
  (string-join
   (delq nil
         (list (format "Emacs %s, %s, %s." emacs-version
                       (if (display-graphic-p) "graphical (pictures and the mouse work)" "in a terminal")
                       (if (bound-and-true-p evil-mode) "with evil (vim keys)" "with Emacs' own keys"))
               (when (boundp 'doom-version) (format "Doom Emacs %s." (symbol-value 'doom-version)))
               (when (and (boundp 'doom-modules) (hash-table-p doom-modules))
                 (let (modules)
                   (maphash (lambda (key _value)
                              (when (consp key) (push (format "%s/%s" (car key) (cdr key)) modules)))
                            doom-modules)
                   (format "Doom modules: %s." (string-join (sort modules #'string<) " "))))
               (format "Of what Horizon works with, loaded here: %s."
                       (string-join
                        (cl-loop for feature in '(familiar strata vellumory consult vertico orderless embark
                                                           marginalia transient which-key org evil magit corfu)
                                 when (featurep feature) collect (symbol-name feature))
                        " "))))
   "\n"))

(defun horizon-tips--entry-line (entry)
  "ENTRY of what was shown, in one line for the agent."
  (format "%s | %s%s | stayed %d s of %d | %s | %s | why: %s"
          (format-time-string "%F %H:%M" (plist-get entry :time))
          (or (plist-get entry :where) "?")
          (if (plist-get entry :own) ", Horizon's own" "")
          (round (or (plist-get entry :stayed) 0)) (round (or (plist-get entry :seconds) 0))
          (or (plist-get entry :reaction) "no reaction")
          (plist-get entry :text) (or (plist-get entry :why) "")))

(defun horizon-tips-tool-shown (&optional count)
  "What the agent is told of the tips shown before: the last COUNT (30)."
  (let ((entries (horizon-tips-shown (if (and (integerp count) (> count 0)) (min count 200) 30))))
    (if (null entries) "No tip was shown yet."
      (concat "When | where | how long it stayed of what was asked | what the learner did | the tip | why. Newest first:\n"
              (mapconcat #'horizon-tips--entry-line entries "\n")))))

;;;; The queue, and what the agent does with it

(defun horizon-tips--words (text)
  "The words of TEXT that carry it, as a list without doubles."
  (delete-dups
   (seq-filter (lambda (word)
                 (and (> (length word) 3)
                      (not (member word '("what" "with" "that" "this" "from" "your" "have" "will" "when"
                                          "them" "they" "then" "than" "into" "also" "each" "more" "most"
                                          "such" "only" "about" "there" "their" "which" "while" "where"
                                          "would" "could" "should" "horizon")))))
               (split-string (downcase (replace-regexp-in-string "[^[:alnum:] ]" " " text)) " " t))))

(defun horizon-tips--alike-p (a b)
  "Non-nil if the texts A and B say much the same."
  (let* ((words-a (horizon-tips--words a)) (words-b (horizon-tips--words b))
         (both (length (seq-intersection words-a words-b)))
         (fewer (min (length words-a) (length words-b))))
    (and (> fewer 0) (>= (/ both (float fewer)) 0.7))))

(defun horizon-tips--like-before (text &optional but)
  "A tip that waits, is shown or was shown lately and is much like TEXT.
BUT is the name of one that does not count."
  (or (cl-find-if (lambda (tip) (and (not (equal (plist-get tip :id) but))
                                     (horizon-tips--alike-p text (plist-get tip :text))))
                  (append (and horizon-tips--current (list horizon-tips--current)) horizon-tips--queue))
      (cl-find-if (lambda (entry) (horizon-tips--alike-p text (or (plist-get entry :text) "")))
                  (horizon-tips-shown 60))))

(defun horizon-tips--icon (given)
  "The icon GIVEN names or draws, as (ICON) or (nil . WHAT-IS-WRONG).
GIVEN is the name of an icon of the library, or JSON as for a course's icon."
  (cond ((or (null given) (and (stringp given) (string-blank-p given))) (list nil))
        ((not (stringp given)) (cons nil "The icon is neither a name nor JSON."))
        ((not (string-prefix-p "{" (string-trim given)))
         (let ((name (string-trim given)))
           (if (member name (horizon-icon-names)) (list (list :name name))
             (cons nil (format "The library has no icon \"%s\"; there are: %s. Or draw one, as JSON."
                               name (string-join (horizon-icon-names) " "))))))
        (t (let* ((json (ignore-errors (json-parse-string given :object-type 'alist :array-type 'list)))
                  (json (or (cdr (assq 'icon json)) json))
                  (icon (and json (horizon-icon-from-json json)))
                  (problems (if icon (horizon-icon-problems icon) (list "It is no JSON object."))))
             (if problems (cons nil (concat "The icon: " (string-join problems " ")))
               (list icon))))))

(defun horizon-tips--made (text seconds why details icon where action target &optional but when)
  "A tip of what the agent gave, as (TIP) or (nil . WHAT-IS-WRONG).
ACTION and TARGET say what a click on it does, as `horizon-tips--action'
takes them.  WHEN is a Lisp form as text: the tip is shown only while it
holds.  A tip given no icon gets the lamp, so that every tip has one."
  (let* ((text (and (stringp text) (string-trim text)))
         (icon (horizon-tips--icon icon))
         (icon (if (or (cdr icon) (car icon)) icon
                 (list (list :name (or (cl-find-if (lambda (name) (member name (horizon-icon-names)))
                                                   '("lightbulb" "bulb" "lamp" "spark" "star"))
                                       (car (horizon-icon-names)))))))
         (when (and (stringp when) (not (string-blank-p when)) (string-trim when)))
         (holds (and when (condition-case nil
                              (pcase-let ((`(,form . ,end) (read-from-string when)))
                                (and (= end (length when)) (list form)))
                            (error nil))))
         (where (and where (not (equal where "")) (intern (downcase (format "%s" where)))))
         (places (append '(home wait any)
                         (delq nil (mapcar (lambda (view) (horizon-tips--view-name (cadr view)))
                                           horizon-tips--views))))
         (action (horizon-tips--action action target))
         (like (and text (horizon-tips--like-before text but))))
    (cond ((or (null text) (string-empty-p text)) (cons nil "A tip needs its text."))
          ;; What is read counts, not the marks around keys and code.
          ((> (length (horizon-ui-markup text)) 280)
           (cons nil "The text is longer than 280 characters: one idea, two sentences at most."))
          (like (cons nil (format "Much like one %s: \"%s\". Say something else."
                                  (if (plist-get like :id) "that waits or is shown" "shown before")
                                  (plist-get like :text))))
          ((cdr icon) icon)
          ((and where (not (memq where places)))
           (cons nil (format "`where' is one of: %s." (mapconcat #'symbol-name places ", "))))
          ((cdr action) action)
          ((and when (null holds)) (cons nil "`when` is one Lisp form that reads; this does not."))
          (t (list (list :id (format "t%d" (cl-incf horizon-tips--count))
                         :when (car holds) :when-text (and holds when)
                         :text text
                         :seconds (max 6 (min 120 (if (numberp seconds) seconds 20)))
                         :why (and (stringp why) (string-trim why))
                         :details (and (stringp details) (not (string-blank-p details)) (string-trim details))
                         :icon (car icon)
                         :where (or where 'any)
                         :action (car action)
                         :command (horizon-tips--action-command (car action))
                         :made (float-time)))))))

(defun horizon-tips--queue-words ()
  "The queue as the agent is told it."
  (concat (if horizon-tips--current
              (format "Shown now (%s, for %d s, since %d s): %s\n"
                      (plist-get horizon-tips--current :id) (round (plist-get horizon-tips--current :seconds))
                      (round (- (float-time) (or (plist-get horizon-tips--current :shown) (float-time))))
                      (plist-get horizon-tips--current :text))
            "No tip is shown now.\n")
          (if horizon-tips--queue
              (concat "Waiting, the next first:\n"
                      (cl-loop for tip in horizon-tips--queue for n from 1
                               concat (format "%d. %s (%s, %d s%s): %s\n" n (plist-get tip :id) (plist-get tip :where)
                                              (round (plist-get tip :seconds))
                                              (if-let* ((when (plist-get tip :when-text)))
                                                  (format ", only when %s, which %s now" when
                                                          (if (horizon-tips--holds-p tip) "holds" "does not hold"))
                                                "")
                                              (plist-get tip :text))))
            "Nothing waits.")))

(defun horizon-tips--holds-p (tip)
  "Non-nil if TIP may be shown now: it has no condition, or its condition holds."
  (or (null (plist-get tip :when-text))
      (condition-case nil (eval (plist-get tip :when) t) (error nil))))

(defun horizon-tips-tool-queue () "What the agent is told of the queue." (horizon-tips--queue-words))

(defun horizon-tips-tool-add (text seconds why &optional details icon where action target place when)
  "Put a tip into the queue, as the agent asks; say what came of it.
PLACE is where in the queue (1: the next), at its end without it.  WHEN
is a condition, see `horizon-tips--made'."
  (pcase-let ((`(,tip . ,wrong) (horizon-tips--made text seconds why details icon where action target nil when)))
    (if (null tip) (concat "Not queued. " wrong)
      (let ((at (if (and (integerp place) (>= place 1)) (min (1- place) (length horizon-tips--queue))
                  (length horizon-tips--queue))))
        (setq horizon-tips--queue (append (seq-take horizon-tips--queue at) (list tip)
                                          (nthcdr at horizon-tips--queue)))
        (run-at-time 0 nil #'horizon-tips-look)
        (format "Queued as %s, place %d of %d." (plist-get tip :id) (1+ at) (length horizon-tips--queue))))))

(defun horizon-tips-tool-drop (id)
  "Take the tip called ID out of the queue."
  (if (cl-find id horizon-tips--queue :key (lambda (tip) (plist-get tip :id)) :test #'equal)
      (progn (setq horizon-tips--queue
                   (cl-remove id horizon-tips--queue :key (lambda (tip) (plist-get tip :id)) :test #'equal))
             (format "Dropped %s; %d wait." id (length horizon-tips--queue)))
    (format "No tip called %s waits (one that is shown cannot be dropped)." id)))

(defun horizon-tips-tool-replace (id text seconds why &optional details icon where action target when)
  "Put another tip in the place of the one called ID."
  (let ((at (cl-position id horizon-tips--queue :key (lambda (tip) (plist-get tip :id)) :test #'equal)))
    (if (null at) (format "No tip called %s waits (one that is shown cannot be replaced)." id)
      (pcase-let ((`(,tip . ,wrong) (horizon-tips--made text seconds why details icon where action target id when)))
        (if (null tip) (concat "Not replaced. " wrong)
          (setf (nth at horizon-tips--queue) tip)
          (format "%s is now %s, place %d of %d." id (plist-get tip :id) (1+ at) (length horizon-tips--queue)))))))

(defun horizon-tips-tool-order (ids)
  "Put the queue into the order of IDS, names with commas or spaces between.
Those not named follow in the order they had."
  (let* ((ids (if (stringp ids) (split-string ids "[, ]+" t) (mapcar (lambda (id) (format "%s" id)) ids)))
         (named (delq nil (mapcar (lambda (id) (cl-find id horizon-tips--queue
                                                        :key (lambda (tip) (plist-get tip :id)) :test #'equal))
                                  (delete-dups ids))))
         (rest (seq-remove (lambda (tip) (memq tip named)) horizon-tips--queue)))
    (setq horizon-tips--queue (append named rest))
    (concat "The order now: "
            (mapconcat (lambda (tip) (plist-get tip :id)) horizon-tips--queue ", ") ".")))

;;;; What a click on a tip does

(defcustom horizon-tips-confirm 'changes
  "When a tip asks before it does what a click on it does.
`changes': before it sets something, evaluates Lisp or runs a command that
is not Horizon's.  `always': before every command too.  `never': not at
all.  What the click does is said under the mouse in every case."
  :type '(choice (const :tag "Before what changes something" changes)
                 (const :tag "Before every command" always)
                 (const :tag "Never" never))
  :group 'horizon)

(defvar horizon-tips-confirm-function #'y-or-n-p
  "What asks the learner before a tip does something: called with the question.")

(defconst horizon-tips--views
  '(("home" horizon "the home view")
    ("settings" horizon-settings "the settings")
    ("usage" horizon-usage "what the model took")
    ("timeline" horizon-timeline "what was done, day by day")
    ("map" horizon-map "the map of concepts")
    ("analytics" horizon-analytics "how learning goes")
    ("points" horizon-points "the points and the level")
    ("notebook" horizon-notebook "what Horizon remembers about you")
    ("progress" horizon-progress "what is being made")
    ("footprint" horizon-footprint "with what a course and its lessons were made")
    ("parts" horizon-gallery "the parts lessons are made of")
    ("manual" horizon-info "the manual")
    ("shelves" horizon-shelves "the shelves of courses")
    ("removed" horizon-removed "the courses that were removed")
    ("tips" horizon-tips-timeline "every tip that was shown")
    ("insights" horizon-insights "what your numbers say")
    ("matches" horizon-matches "courses that could suit, one card at a time")
    ("itself" horizon-itself "what Horizon is and where it lies"))
  "The views a tip can lead to: a name, the command that shows it, words.")

(defun horizon-tips--view-there (command)
  "Load what defines COMMAND, a command that shows a view, if it is not there."
  (unless (fboundp command)
    (require (pcase command
               ('horizon-usage 'horizon-usage) ('horizon-points 'horizon-points)
               ('horizon-footprint 'horizon-footprint)
               ('horizon-info 'horizon-manual) ('horizon-shelves 'horizon-shelf)
               ('horizon 'horizon) (_ 'horizon-views))
             nil t))
  (fboundp command))

(defun horizon-tips--action (kind target)
  "What a click does, of the KIND and TARGET given: (ACTION) or (nil . WRONG).
ACTION is nil where nothing was asked for, else a plist :kind :target; for
the kinds see `horizon-tips--system'."
  (let ((kind (and kind (not (equal kind "")) (intern (downcase (string-trim (format "%s" kind))))))
        (target (if (stringp target) (string-trim target) target)))
    (cond
     ((null kind) (list nil))
     ((not (memq kind '(explain go command set lisp)))
      (cons nil "`action' is explain, go, command, set or lisp; leave it out for none."))
     ((or (null target) (equal target ""))
      (cons nil (format "The action %s needs its `target'." kind)))
     (t
      (pcase kind
        ('explain
         (cond ((not (stringp target)) (cons nil "The target of explain is the explanation, as text."))
               ((> (length target) 1500) (cons nil "The explanation is longer than 1500 characters."))
               (t (list (list :kind 'explain :target target)))))
        ('go
         (let ((name (downcase (format "%s" target))))
           (if (assoc name horizon-tips--views) (list (list :kind 'go :target name))
             (cons nil (format "No view is called \"%s\"; there are: %s."
                               name (mapconcat #'car horizon-tips--views " "))))))
        ('command
         (let ((command (if (symbolp target) target (intern-soft target))))
           (if (and command (commandp command)) (list (list :kind 'command :target command))
             (cons nil (format "\"%s\" is no command here. Take one that horizon_commands lists, or check with describe." target)))))
        ('set
         (pcase (condition-case nil
                    (if (consp target) (list (car target) (cdr target))
                      (pcase-let* ((`(,variable . ,end) (read-from-string target))
                                   (`(,value . ,end) (read-from-string target end)))
                        (and (string-blank-p (substring target end)) (list variable value))))
                  (error nil))
           (`(,(and variable (pred symbolp) (pred custom-variable-p)) ,value)
            ;; The value is taken as it stands; a quote before it is what
            ;; one writes in Lisp and means the same here.
            (list (list :kind 'set :target (cons variable (if (eq (car-safe value) 'quote) (cadr value) value)))))
           (`(,variable ,_)
            (cons nil (format "\"%s\" is no user option here (check with describe); the target of set is an option and its new value, as in: horizon-tips-gap 60" variable)))
           (_ (cons nil "The target of set is a user option and its new value as Lisp, as in: horizon-tips-gap 60"))))
        ('lisp
         (pcase (condition-case nil
                    (if (stringp target)
                        (pcase-let ((`(,form . ,end) (read-from-string target)))
                          (and (string-blank-p (substring target end)) (list form)))
                      (list target))
                  (error nil))
           (`(,form) (list (list :kind 'lisp :target form)))
           (_ (cons nil "The target of lisp is one form that reads: wrap several in (progn …).")))))))))

(defun horizon-tips--asks-p (action)
  "Non-nil if the learner is asked before ACTION is done."
  (pcase (plist-get action :kind)
    ((or 'explain 'go) nil)
    ('command (pcase horizon-tips-confirm
                ('never nil)
                ('always t)
                (_ (not (string-prefix-p "horizon" (symbol-name (plist-get action :target)))))))
    (_ (not (eq horizon-tips-confirm 'never)))))

(defun horizon-tips--short (value &optional most)
  "VALUE as it is written in Lisp, in one line of at most MOST (70) characters."
  (let ((print-length 12) (print-level 4) (print-escape-newlines t))
    (truncate-string-to-width (replace-regexp-in-string "[ \n\t]+" " " (prin1-to-string value))
                              (or most 70) nil nil "…")))

(defun horizon-tips--action-words (action)
  "What ACTION is called and does: (LABEL DOES), both for the learner.
DOES is what the click does, said under the mouse before it happens."
  (let* ((target (plist-get action :target))
         (asks (if (horizon-tips--asks-p action) "; asks first" "")))
    (pcase (plist-get action :kind)
      ('explain (list "More about it" "shows more about it, in a window below"))
      ('go (list "Go there" (format "opens %s" (nth 2 (assoc target horizon-tips--views)))))
      ('command
       (let ((key (horizon-tips--key target))
             (words (car (split-string (or (ignore-errors (documentation target t)) "") "\n"))))
         (list (if key (format "Try it (%s)" key) "Try it")
               (format "runs the command %s%s%s" target
                       (if (string-empty-p words) "" (format " (%s)" (string-remove-suffix "." words)))
                       asks))))
      ('set (list "Set it"
                  (format "sets %s to %s for this session (it is %s)%s" (car target)
                          (horizon-tips--short (cdr target) 40)
                          (if (boundp (car target)) (horizon-tips--short (symbol-value (car target)) 40) "not set")
                          asks)))
      ('lisp (list "Run it" (format "evaluates %s%s" (horizon-tips--short target) asks))))))

(defun horizon-tips--action-command (action)
  "The command ACTION comes to, if it comes to one."
  (pcase (plist-get action :kind)
    ('command (plist-get action :target))
    ('go (nth 1 (assoc (plist-get action :target) horizon-tips--views)))))

(defvar horizon-tips-more-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keys where more about a tip is read.")

(define-derived-mode horizon-tips-more-mode horizon-ui-view-mode "Horizon"
  "More about a tip, in a window of its own.
\\{horizon-tips-more-mode-map}")

(with-eval-after-load 'evil
  (evil-set-initial-state 'horizon-tips-more-mode 'normal)
  (evil-make-overriding-map horizon-tips-more-mode-map 'normal))

(defun horizon-tips--popup (title children)
  "Show CHILDREN under TITLE in a window below; the buffer."
  (require 'horizon-ui)
  (let ((buffer (get-buffer-create "*horizon-tip*")))
    (with-current-buffer buffer
      (unless (derived-mode-p 'horizon-tips-more-mode) (horizon-tips-more-mode))
      (setq horizon-ui-host
            (list :bar (lambda () (list (list "q" "close" #'quit-window "close this window")))
                  :menu (and (fboundp 'horizon-ask-menu) #'horizon-ask-menu)))
      (horizon-ui-set-tree
       `(:type stack :props (:gap 1)
         :children ((:type heading :props (:level 2 :text ,title)) ,@children))))
    ;; As high as what it says, and never more than four lines in ten of
    ;; the frame: the tip it is about stays in sight above it.
    (pop-to-buffer buffer
                   `((display-buffer-reuse-window display-buffer-below-selected)
                     (window-height . ,(lambda (window)
                                         (fit-window-to-buffer
                                          window (max 8 (round (* 0.4 (frame-height (window-frame window))))))))))
    buffer))

(defun horizon-tips--more (tip &optional explanation)
  "Show more about TIP in a window below: EXPLANATION first, if there is one."
  (let ((action (plist-get tip :action)))
    (horizon-tips--popup
     "About this tip"
     `((:type callout :props (:tone tip :text ,(plist-get tip :text)))
       ,@(when explanation `((:type text :props (:text ,explanation))))
       ,@(when (plist-get tip :details) `((:type text :props (:text ,(plist-get tip :details)))))
       ,@(when (plist-get tip :why)
           `((:type text :props (:tone dim :text ,(format "Why now: %s" (plist-get tip :why))))))
       ,@(when (and action (not (eq (plist-get action :kind) 'explain)))
           `((:type text :props (:tone dim :text ,(format "A click on it %s."
                                                          (nth 1 (horizon-tips--action-words action)))))))
       (:type text
        :props (:tone dim
                :text ,(if (plist-get tip :own)
                           "It comes with Horizon, and looked at how things stand before it spoke."
                         "The agent that makes the tips wrote it from what its tools showed.")))))))

(defun horizon-tips-act ()
  "Do what a click on the tip that is shown does, asking first where it must."
  (when-let* ((tip horizon-tips--current)
              (action (plist-get tip :action)))
    (pcase-let* ((`(,_label ,does) (horizon-tips--action-words action))
                 (kind (plist-get action :kind))
                 (target (plist-get action :target))
                 (asks (horizon-tips--asks-p action))
                 (yes (or (not asks)
                          (funcall horizon-tips-confirm-function
                                   (format "This tip %s. Do it? " (string-remove-suffix "; asks first" does))))))
      (horizon-tips--note 'act :kind kind :target (horizon-tips--short target 200)
                          :asked (and asks t) :answer (if yes 'yes 'no))
      (cond
       ((not yes) (message "Horizon: left as it is"))
       ((eq kind 'explain)
        ;; It is being read: it does not go away meanwhile.
        (plist-put tip :reaction "read more")
        (horizon-tips--stay)
        (horizon-tips--more tip target))
       ((memq kind '(go command))
        (horizon-tips--leave (if (eq kind 'go) "went there" "tried it"))
        (let ((command (horizon-tips--action-command action)))
          (when (eq kind 'go) (horizon-tips--view-there command))
          (call-interactively command)))
       ((eq kind 'set)
        (let ((before (and (boundp (car target)) (symbol-value (car target)))))
          (customize-set-variable (car target) (cdr target))
          (plist-put tip :reaction "set it")
          (message "Horizon: %s is now %s for this session (it was %s)" (car target)
                   (horizon-tips--short (cdr target) 40) (horizon-tips--short before 40))))
       ((eq kind 'lisp)
        (plist-put tip :reaction "ran it")
        (condition-case err
            (message "Horizon: it gave %s" (horizon-tips--short (eval target t)))
          (error (horizon-tips--note 'failed :error (error-message-string err))
                 (message "Horizon: that did not work: %s" (error-message-string err)))))))))

(defun horizon-tips--stay ()
  "Let the tip that is shown stay for its time once more, from now."
  (when-let* ((tip horizon-tips--current))
    (when horizon-tips--timer (cancel-timer horizon-tips--timer))
    (setq horizon-tips--timer (run-at-time (plist-get tip :seconds) nil #'horizon-tips--over))))

;;;; Showing

(defun horizon-tips--menu (tip)
  "What the menu of TIP offers: entries about this tip, before all others."
  (let ((action (plist-get tip :action)))
    `(,@(unless (eq (plist-get action :kind) 'explain)
          '(("More about it" . (emit tip menu more))))
      ("Why this tip, why now" . (emit tip menu why))
      ("Ask about it…" . (emit tip menu ask))
      "--"
      ("Useful: more like it" . (emit tip menu useful))
      ("Not for me: fewer like it" . (emit tip menu not))
      ("Never one like this" . (emit tip menu never))
      "--"
      ("Let it stay longer" . (emit tip menu stay))
      (,(format "The next tip (%d wait)" (length horizon-tips--queue)) . (emit tip menu next))
      "--"
      ("Every tip that was shown" . (emit tip menu timeline))
      ("Where tips are shown: the settings" . (emit tip menu settings))
      ("No tips any more" . (emit tip menu off)))))

(defun horizon-tips-node (where)
  "The part a tip stands in on a view that is WHERE, or nil.
WHERE is `home', `wait' or the name of an overview.
It is there also while no tip is, so that one can come without the view
being drawn anew."
  (when (horizon-tips-on-p where)
    (let ((tip horizon-tips--current))
      (if (null tip)
          `(:type stack :id ,horizon-tips--node-id :children nil)
        (pcase-let* ((action (plist-get tip :action))
                     (`(,label ,does) (and action (horizon-tips--action-words action)))
                     (menu (horizon-tips--menu tip))
                     (details (string-join
                               (delq nil (list (plist-get tip :details)
                                               (and (plist-get tip :why)
                                                    (format "Why now: %s." (string-remove-suffix "." (plist-get tip :why))))
                                               (format "It stays %d s." (round (plist-get tip :seconds)))))
                               " ")))
          `(:type card :id ,horizon-tips--node-id
            :props (:title "Tip" :tone tip
                    ,@(when-let* ((icon (plist-get tip :icon)))
                        (list :icon (append icon (list :action '(emit tip next) :does "the next tip")))))
            :children
            ;; The words are the tip: a click on them does what it offers,
            ;; said under the mouse before, and their menu is the tip's.
            ((:type text :id "horizon-tip-text"
              :props (:text ,(plist-get tip :text) :info ,details :menu ,menu
                      ,@(when action (list :action '(emit tip act) :does does))))
             (:type row :id "horizon-tip-row" :children
              (,@(when action
                   `((:type button :id "horizon-tip-act"
                      :props (:label ,label :action (emit tip act) :does ,does :menu ,menu
                              :info ,(concat (horizon-ui--sentence does) ".")))))
               (:type button :id "horizon-tip-ask"
                :props (:label "Ask" :tone plain :action (emit tip ask) :menu ,menu
                        :info "Asks the tutor about this tip: explain it, say it more simply, go deeper, show it, or your own question. It is told what the tip says and where you are"))
               (:type button :id "horizon-tip-useful"
                :props (:label "Useful" :tone plain :action (emit tip useful) :menu ,menu
                        :info "Says so to the one who makes the tips: more like it"))
               (:type button :id "horizon-tip-not"
                :props (:label "Not for me" :tone plain :action (emit tip not) :menu ,menu
                        :info "Says so to the one who makes the tips: fewer like it; the next one comes"))
               (:type button :id "horizon-tip-next"
                :props (:label "Next" :tone plain :action (emit tip next) :menu ,menu
                        :info ,(format "The next tip now; %d wait" (length horizon-tips--queue)))))))))))))

(defun horizon-tips--draw ()
  "Show the tip of the moment where the part for it is."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              (index (buffer-local-value 'horizon-ui--index buffer))
              ((gethash horizon-tips--node-id index)))
    (with-current-buffer buffer
      (ignore-errors
        (horizon-ui-put-node horizon-tips--node-id
                             (or (horizon-tips-node (or (horizon-tips--where) 'home))
                                 ;; Switched off meanwhile: the place stays, empty.
                                 `(:type stack :id ,horizon-tips--node-id :children nil)))))))

(defun horizon-tips--leave (&optional reaction why)
  "Take the tip that is shown away and write it down, with REACTION if any.
WHY says in a few words why it goes, where no reaction does."
  (when horizon-tips--timer (cancel-timer horizon-tips--timer) (setq horizon-tips--timer nil))
  (when-let* ((tip horizon-tips--current))
    (horizon-tips--hover-end)
    (let ((reaction (or reaction (plist-get tip :reaction)))
          (stayed (- (float-time) (or (plist-get tip :shown) (float-time)))))
      (horizon-tips--note 'left :stayed stayed :why (or why reaction "its time was over"))
      (setq horizon-tips--current nil)
      ;; What the learner does next belongs to how the tip was taken.
      (horizon-tips--settle)
      (push (list :tip (plist-get tip :id) :shown (plist-get tip :shown) :left (float-time)
                  :command (plist-get tip :command) :commands nil)
            horizon-tips--after)
      (horizon-tips--keep
       (list :time (plist-get tip :shown) :id (plist-get tip :id) :text (plist-get tip :text)
             :details (plist-get tip :details) :why (plist-get tip :why)
             :where (plist-get tip :at) :context (plist-get tip :context)
             :seconds (plist-get tip :seconds)
             :stayed stayed
             :reaction reaction :command (plist-get tip :command)
             :action (when-let* ((action (plist-get tip :action)))
                       (list (plist-get action :kind) (horizon-tips--short (plist-get action :target) 200)))
             :icon (or (plist-get (plist-get tip :icon) :text) (plist-get (plist-get tip :icon) :name))
             :waiting (length horizon-tips--queue) :own (plist-get tip :own)
             :own-name (plist-get tip :own-name)))
      (when (and reaction (not (plist-get tip :own)))
        (push (format "%s (\"%s\"): %s" (plist-get tip :id) (plist-get tip :text) reaction)
              horizon-tips--reactions)))))

(defun horizon-tips--next (where)
  "Show the next tip that fits WHERE, if one waits; non-nil if one is shown then."
  (let ((tip (or
              ;; One of Horizon's own that is pressing goes before the agent's;
              ;; else the agent's come first, and Horizon's own when none waits.
              (horizon-tips-own-next where t)
              (cl-find-if (lambda (tip) (and (memq (plist-get tip :where) (list 'any where))
                                             (horizon-tips--holds-p tip)))
                          horizon-tips--queue)
              (horizon-tips-own-next where)
              ;; Nothing waits and each of Horizon's own had its turn not
              ;; long ago: then one of them again, the one longest not
              ;; shown, so the place is not empty until the agent has more.
              (horizon-tips-own-next where nil t))))
    (when tip
      (setq horizon-tips--queue (delq tip horizon-tips--queue))
      (setq horizon-tips--current
            (append (list :shown (float-time) :at where :context (horizon-tips--context-words where)) tip))
      (horizon-tips--note 'shown :text (plist-get tip :text) :seconds (plist-get tip :seconds)
                          :waiting (length horizon-tips--queue) :own (plist-get tip :own)
                          :action (plist-get (plist-get tip :action) :kind))
      (setq horizon-tips--timer
            (run-at-time (plist-get tip :seconds) nil #'horizon-tips--over))
      t)))

(defun horizon-tips--over ()
  "The time of the tip that is shown is over: the next one, where one is in sight.
A tip the mouse is on stays: nothing goes away under the hand."
  (setq horizon-tips--timer nil)
  (if (and horizon-tips--hover (< (- (float-time) (cdr horizon-tips--hover)) 90))
      (setq horizon-tips--timer (run-at-time 4 nil #'horizon-tips--over))
    (horizon-tips--leave)
    (horizon-tips-look)))

;;;###autoload
(defun horizon-tips-look ()
  "See to the tips: show one where one is in sight, and have more made.
Called when a view is shown, when a tip's time is over and when the agent
changed the queue.  Does nothing where no tip is in sight."
  (let ((where (horizon-tips--where)))
    (cond ((not (and where (horizon-tips-on-p where)))
           ;; Out of sight: the one shown does not use up its time unseen.
           (when horizon-tips--current
             (horizon-tips--leave nil "it went out of sight")))
          (t
           ;; One made for another view does not follow the learner here.
           (when (and horizon-tips--current
                      (not (memq (plist-get horizon-tips--current :where) (list nil 'any where))))
             (horizon-tips--leave nil "the learner went elsewhere"))
           (unless horizon-tips--current
             (unless (horizon-tips--next where)
               ;; Nothing to show now: look again in a while, a tip may
               ;; have come to fit meanwhile.
               (unless horizon-tips--timer
                 (setq horizon-tips--timer
                       (run-at-time 30 nil (lambda () (setq horizon-tips--timer nil) (horizon-tips-look)))))))
           (horizon-tips--draw)
           (horizon-tips--think where)))))

;;;; What the learner does with a tip

(defun horizon-tips-emit (what &optional by)
  "Do WHAT the learner asked of the tip that is shown.
`act' (what a click on it does), `ask', `useful', `not', `never', `next',
`stay', `more', `why', `timeline', `settings', `off', `strata'.  `menu'
before one of them says that it came from the tip's menu; BY says so
otherwise."
  (if (eq what 'menu) (horizon-tips-emit by 'menu)
    (let ((tip horizon-tips--current))
      (unless (memq what '(act strata))
        (horizon-tips--note 'said :value what
                            :by (or by (if (mouse-event-p last-input-event) 'mouse 'key))))
      (pcase what
        ('act (horizon-tips-act))
        ('strata (horizon-tips-strata))
        ('timeline (horizon-tips-timeline))
        ('settings (require 'horizon-views) (horizon-settings))
        ('more (when tip (horizon-tips--stay) (horizon-tips--more tip)))
        ('ask (when tip (horizon-tips-ask tip)))
        ('why (when tip
                (message "Horizon: %s" (or (plist-get tip :why) "nothing was said about why"))))
        ('stay (when tip
                 (horizon-tips--stay)
                 (message "Horizon: it stays for another %d s" (round (plist-get tip :seconds)))))
        ('off (horizon-set-pref :tips 'off) (horizon-save) (horizon-tips--leave "switched tips off")
              (horizon-tips--draw)
              (message "Horizon: no tips any more; the settings bring them back"))
        (_ (when (and (eq what 'never) tip (plist-get tip :own-name))
             (horizon-set-pref :tips-never
                               (cl-adjoin (plist-get tip :own-name) (horizon-pref :tips-never))))
           (horizon-tips--leave (pcase what
                                  ('useful "useful") ('not "not for me")
                                  ('never "never one like this") (_ "asked for the next")))
           (horizon-tips-look)
           (pcase what
             ('useful (message "Horizon: noted, more like it"))
             ('not (message "Horizon: noted, fewer like it"))
             ('never (message "Horizon: noted, none like it any more"))))))))

(defun horizon-tips-ask (tip)
  "Ask the tutor about TIP: what can be asked is offered, the tip is told.
The tip stays meanwhile, and what is asked goes on in the conversation
of the view it stands on."
  (require 'horizon-ask)
  (plist-put tip :reaction "asked about it")
  (horizon-tips--stay)
  (let ((action (plist-get tip :action)))
    (horizon-ask
     (list :node "horizon-tip-text" :title "This tip"
           :info (substring-no-properties (horizon-ui-markup (plist-get tip :text)))
           :text (string-join
                  (delq nil
                        (list (format "A tip Horizon shows the learner %s: %s"
                                      (horizon-tips--place-words (plist-get tip :at)) (plist-get tip :text))
                              (when-let* ((details (plist-get tip :details))) (format "More about it: %s" details))
                              (when-let* ((why (plist-get tip :why))) (format "Why it is shown now: %s" why))
                              (when action
                                (format "A click on it %s." (nth 1 (horizon-tips--action-words action))))
                              (when (eq (plist-get action :kind) 'explain)
                                (format "The longer explanation it offers: %s" (plist-get action :target)))
                              "The question is about what this tip says: Horizon, or Emacs as Horizon uses it."))
                  "\n")))))

;;;; The agent

(defconst horizon-tips--system
  (concat
   "You make the tips of Horizon, a learning environment inside Emacs, for the one learner who uses it. A tip stands on the home view, on the view of a wait (while a course or a lesson is being made) and on the overviews (what is being made, what the model took, the map of concepts, the settings and so on); it is one thing about Horizon, or about Emacs as Horizon uses it, that helps THIS learner NOW.

You do not answer in text: nobody reads it. You work with your tools on a queue of tips. The tip at its head is shown for the seconds you gave it, then the next. While one is shown, you have that time to look around and to think about the following ones.

Look before you write:
- horizon_context: where the learner is, their courses and how far they are, what is due, their settings, and the view they have in front of them, as text. On an overview the best tip is about what that view shows right now: a number in it, a row, a button nobody would find.
- horizon_commands: every command of Horizon with its key, what it does, and how often this learner used it. A tip names only keys and commands this list has, exactly as it has them. Never make up a key.
- horizon_emacs: what this Emacs is made of.
- tips_shown: the tips shown before, with where, why, how long each stayed and what the learner did with it (useful, not for me, tried it, asked for the next, or nothing).
- tips_impressions: everything that happened with each tip, second by second: how long the mouse rested on which part of it, what was clicked or chosen from its menu, whether what it offers was done or declined, how it left, and which commands the learner used right after it. Each tip has a score from it: taken up, looked at, passed, turned down. Learn from it: what was taken up, what was passed, at which moment and in which place, and how long a tip has to stay to be read.
- describe, apropos (where you have them): Emacs' own knowledge of a function, a variable or a key.

What a good tip is:
- Grounded: it follows from something you saw with a tool. A course half done, a review that is due, a command with a key that was never used, a setting left as it came.
- One idea, two sentences at most, under 280 characters. Say what to do and what one gets from it. Name the key as horizon_commands has it.
- New: not what was shown before or waits already (such a tip is refused), and not the same idea in other words.
- Fitting the place: on a wait, something to read or to try in a minute; at home, what to do next; on an overview, what can be read from it or done in it. Give `where` when it fits only one place: such a tip is shown there only, and waits while the learner is elsewhere.
- Plain. No praise, no exclamation marks, no \"Did you know\".

For each tip you give:
- text: the tip. Mark what stands out, sparingly: keys as <kbd>SPC L H</kbd> (they are drawn as keys), a command as `M-x its-name`, the name of an option or a piece of code in `backticks`, a formula in LaTeX between dollars ($2^{10}$, it is set as mathematics), and at most one *word* in bold that carries the tip. Nothing else: no headings, no lists, no links.
- seconds: how long it stays, 6 to 120. Long enough to read it twice and, if it invites one to try, to decide: about 8 plus a third of a second per character; more for what makes one think.
- why: why this one, now, for this learner. It is kept with the tip and shown in its timeline.
- details: one or two sentences more, shown when the mouse is on the tip: the how, a caveat, where it leads. It may be marked like the text.
- icon: a small picture for it; every tip has one. The name of an icon of the library, or one you draw, as JSON {\"frames\": [ … ], \"move\": …, \"hue\": …, \"text\": …}. Draw one where no icon of the library says it; a tip you give none gets a lamp, which says nothing.
- where: home, wait, the name of an overview (settings, usage, timeline, map, analytics, points, notebook, progress, footprint, parts, manual, shelves, removed, insights, itself), or any.
- action and target: what a click on the tip does, if it should do something. The learner gets a button for it too, and what it does is said under the mouse before it happens. action is one of:
  - explain: target is a longer explanation, up to 1500 characters, shown in a window below: the how, an example, what to watch out for. For what does not fit into two sentences. It may be marked like the text, and may have paragraphs and lists (lines that begin with a hyphen).
  - go: target is a view of Horizon: home, settings, usage, timeline, map, analytics, points, notebook, progress, footprint, parts, manual, shelves, removed, tips, insights, itself.
  - command: target is a command, as horizon_commands lists it, or one of Emacs that you checked with describe. One that is not Horizon's asks the learner first.
  - set: target is a user option and its new value as Lisp, as in: horizon-tips-gap 60. Check the option with describe first. It holds for the session and asks the learner first.
  - lisp: target is one Lisp form, for what none of the others can do. Keep it small, say in the text exactly what it does, and never let it delete or send anything. It asks the learner first.
  Give an action wherever the tip invites one to do something: a tip one can act on with one click is taken up more often than one that only tells.
- when: under which condition it is shown, if it fits only then: one Lisp form that reads how things stand and changes nothing, as in (> (horizon-tips-due) 0) or (< (string-to-number (format-time-string \"%H\")) 12). While it does not hold the tip waits and others go first; tips_queue says of each whether its condition holds now. So where, when, for how long and after which other tip a tip is shown is all yours to say, and tips_shown and tips_impressions tell you how your choices were taken.

The queue is yours: tip_add (at its end, or at a place), tip_drop, tip_replace, tips_order, tips_queue. Keep three to six tips waiting. When you are told that the learner went elsewhere, look at what waits: drop or replace what no longer fits, and put first what fits now. When enough wait, use the turn for a closer look instead: read tips_shown and horizon_commands thoroughly, find what this learner has not found yet, and improve what waits.

The learner can also ask the tutor about a tip (a button on it); tips_impressions says when they did, which is a sign that the tip was worth a thought but not clear enough.

Horizon shows tips of its own as well, small programs that look at how things stand (tips_shown marks them \"Horizon's own\"): one when none of yours fits the place, and before yours when something presses, such as reviews that are due. Do not say what they said; say what a program cannot know.

End each turn with one short line; it is not shown.

# How an icon is drawn

"
   (if (boundp 'horizon-author--icon-system) horizon-author--icon-system ""))
  "What the agent that makes the tips is told once.")

(defun horizon-tips--prompt (reason where first)
  "What the agent is told at the beginning of a turn.
REASON is why it is asked, WHERE where the learner is; FIRST is non-nil in
the first turn of a conversation."
  (string-join
   (delq nil
         (list reason
               (concat "# Where the learner is\n" (horizon-tips--context-words where))
               (concat "# The queue\n" (horizon-tips--queue-words))
               (when horizon-tips--reactions
                 (concat "# What the learner did with tips since your last turn\n"
                         (string-join (reverse horizon-tips--reactions) "\n")))
               (horizon-insight--prompt-words)
               (when first
                 (concat "# Shown before this conversation\n" (horizon-tips-tool-shown 25)))))
   "\n\n"))

(defun horizon-tips--tools ()
  "The tools of the agent, as gptel has them; nil where gptel is not there."
  (when (and (require 'gptel nil t) (fboundp 'gptel-make-tool))
    (let ((text '(:name "text" :type string :description "The tip: one idea, two sentences at most"))
          (seconds '(:name "seconds" :type integer :description "How long it stays, 6 to 120"))
          (why '(:name "why" :type string :description "Why this tip, now, for this learner"))
          (more '((:name "details" :type string :description "One or two sentences more, for the hover" :optional t)
                  (:name "icon" :type string :description "The name of an icon of the library, or one drawn, as JSON" :optional t)
                  (:name "where" :type string :description "home, wait, the name of an overview, or any" :optional t)
                  (:name "action" :type string :description "What a click on it does: explain, go, command, set or lisp" :optional t)
                  (:name "target" :type string :description "What the action takes: the explanation, the view, the command, the option and its value, or the form" :optional t)))
          (condition '((:name "when" :type string :description "A condition, one Lisp form: the tip is shown only while it holds" :optional t))))
      (append
       (list
        (gptel-make-tool :name "horizon_context" :category "horizon" :function #'horizon-tips-tool-context
                         :description "Where the learner is, their courses, what is due, their settings, and the view in front of them as text" :args nil)
        (gptel-make-tool :name "horizon_commands" :category "horizon" :function #'horizon-tips-tool-commands
                         :description "Horizon's commands: key, what each does, how often this learner used it"
                         :args '((:name "filter" :type string :description "Words to find in name or description" :optional t)))
        (gptel-make-tool :name "horizon_emacs" :category "horizon" :function #'horizon-tips-tool-emacs
                         :description "What this Emacs is made of: version, Doom modules, what is loaded" :args nil)
        (gptel-make-tool :name "tips_shown" :category "horizon" :function #'horizon-tips-tool-shown
                         :description "The tips shown before: when, where, how long, what the learner did, why"
                         :args '((:name "count" :type integer :description "How many, newest first (30)" :optional t)))
        (gptel-make-tool :name "tips_impressions" :category "horizon" :function #'horizon-tips-tool-impressions
                         :description "What was done with each tip, in detail and with a score: hover, clicks, menu, what followed"
                         :args '((:name "count" :type integer :description "How many tips, newest first (20)" :optional t)))
        (gptel-make-tool :name "tips_queue" :category "horizon" :function #'horizon-tips-tool-queue
                         :description "The tip shown now and those that wait, with their names" :args nil)
        (gptel-make-tool :name "tip_add" :category "horizon" :function #'horizon-tips-tool-add
                         :description "Put a tip into the queue: at its end, or at `place` (1 is the next)"
                         :args (append (list text seconds why) more
                                       '((:name "place" :type integer :description "Where in the queue, 1 the next" :optional t))
                                       condition))
        (gptel-make-tool :name "tip_drop" :category "horizon" :function #'horizon-tips-tool-drop
                         :description "Take a waiting tip out of the queue"
                         :args '((:name "id" :type string :description "Its name, like t7")))
        (gptel-make-tool :name "tip_replace" :category "horizon" :function #'horizon-tips-tool-replace
                         :description "Put another tip in the place of a waiting one"
                         :args (append '((:name "id" :type string :description "The name of the one to replace"))
                                       (list text seconds why) more condition))
        (gptel-make-tool :name "tips_order" :category "horizon" :function #'horizon-tips-tool-order
                         :description "Put the queue into another order; names not given follow as they were"
                         :args '((:name "ids" :type string :description "Names in the order wanted, commas between"))))
       (horizon-insight-tools)
       ;; Emacs' own knowledge, where familiar has tools for it; nothing
       ;; that reads a buffer or changes anything.
       (when (boundp 'familiar-ask-tools)
         (seq-filter (lambda (tool) (member (gptel-tool-name tool) '("describe" "apropos")))
                     familiar-ask-tools))))))

(defun horizon-tips--end-session ()
  "End the agent's conversation; the next turn begins a new one."
  (when (and horizon-tips--session (fboundp 'familiar-agent-stop))
    (ignore-errors (familiar-agent-stop horizon-tips--session)))
  (when (and horizon-tips--offer (fboundp 'familiar-agent-tools-withdraw))
    (ignore-errors (familiar-agent-tools-withdraw horizon-tips--offer)))
  (setq horizon-tips--session nil horizon-tips--offer nil horizon-tips--session-turns 0))

(defun horizon-tips--agent (reason where done)
  "Have the agent take a turn for REASON, the learner being WHERE.
DONE is called with non-nil when the turn ended well.  The conversation is
kept from turn to turn; after forty turns a new one begins, told what was
shown before."
  (unless (and (require 'familiar-agent nil t) (familiar-agent-available-p))
    (error "The agent backend of familiar is not available"))
  (when (or (>= horizon-tips--session-turns 40)
            (and horizon-tips--session (not (familiar-agent-live-p horizon-tips--session))))
    (horizon-tips--end-session))
  (let ((first (null horizon-tips--session))
        (started (float-time)))
    (when first
      (let* ((tools (or (horizon-tips--tools) (error "The tools of the tips need gptel")))
             (offer (progn (require 'familiar-agent-tools)
                           (familiar-agent-tools-offer tools :confirm nil))))
        (setq horizon-tips--offer offer
              horizon-tips--session
              (familiar-agent-start
               :model (format "%s" (horizon-model-id)) :effort horizon-effort
               :system (concat horizon-tips--system horizon-insight-system) :owner 'horizon-tips
               :directory horizon-state-directory
               :options (append (familiar-agent-tools-options familiar-agent-transport offer)
                                (list :allowed-tools (familiar-agent-tools-names offer)
                                      :persist nil :name "Horizon: tips"))))))
    (cl-incf horizon-tips--session-turns)
    (familiar-agent-prompt
     horizon-tips--session (horizon-tips--prompt reason where first)
     (lambda (event)
       (pcase (plist-get event :type)
         ('done
          (let ((tokens (plist-get event :tokens)))
            (horizon-log :what 'request :purpose "tips" :ok (not (plist-get event :cancelled))
                         :model (or (plist-get event :model) (horizon-model-id))
                         :seconds (or (plist-get event :seconds) (- (float-time) started))
                         :input (plist-get tokens :input) :output (plist-get tokens :output)
                         :cached (plist-get tokens :cached) :equivalent (plist-get event :equivalent)
                         :first-token (plist-get event :first-token)))
          (funcall done (not (plist-get event :cancelled))))
         ('error (horizon-tips--end-session) (funcall done nil)))))))

(defvar horizon-tips-agent-function #'horizon-tips--agent
  "What has the agent take a turn: called with REASON, WHERE and DONE.
REASON is words on why it is asked, WHERE where the learner is, DONE a
function to call with non-nil when the turn ended well.")

(defun horizon-tips--may-think-p ()
  "Non-nil if the agent may take a turn now."
  (let ((day (horizon-day)))
    (unless (equal (car horizon-tips--turns) day) (setq horizon-tips--turns (cons day 0)))
    ;; A turn that never came back does not keep every later one away.
    (when (and (numberp horizon-tips--busy) (> (- (float-time) horizon-tips--busy) 600))
      (setq horizon-tips--busy nil))
    (and (not horizon-tips--busy)
         (not (horizon-tips--away-p))
         ;; Tips go on while the view is in sight; new ones are made only
         ;; while the learner is in it, not while they work beside it.
         (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
                     (window (get-buffer-window buffer 'visible)))
           (eq window (frame-selected-window (window-frame window))))
         ;; A batch Emacs asks the model for nothing by itself.
         (or (not noninteractive) (not (eq horizon-tips-agent-function #'horizon-tips--agent)))
         (>= (- (float-time) horizon-tips--asked) horizon-tips-gap)
         (< (cdr horizon-tips--turns) horizon-tips-a-day))))

(defun horizon-tips--think (where)
  "Have the agent take a turn if there is reason for one, the learner being WHERE."
  (let* ((all (length horizon-tips--queue))
         ;; What counts is what can be shown here.
         (waiting (cl-count-if (lambda (tip) (memq (plist-get tip :where) (list 'any where)))
                               horizon-tips--queue))
         (moved (and horizon-tips--told (not (eq where horizon-tips--told)) (> all 0)))
         (reason (cond (moved
                        (format "The learner went elsewhere while tips wait: they were %s, now they are %s. Read horizon_context to see what they have in front of them. Look at what waits: drop, replace or reorder what no longer fits, and add what fits this place now."
                                (horizon-tips--place-words horizon-tips--told)
                                (horizon-tips--place-words where)))
                       ((< waiting horizon-tips-enough)
                        (format "%s Look around, then queue the next tips."
                                (if (zerop waiting) "No tip waits that fits where the learner is."
                                  (format "Only %d tip%s wait%s that fit%s where the learner is." waiting
                                          (if (= waiting 1) "" "s") (if (= waiting 1) "s" "")
                                          (if (= waiting 1) "s" "")))))
                       ((and horizon-tips--reactions
                             (cl-some (lambda (line) (string-match-p "not for me\\'" line)) horizon-tips--reactions))
                        "The learner said of a tip that it is not for them. Enough tips wait, so take your time: see whether what waits is like it, and change that.")
                       (t nil)))
         ;; Tips only where tips are wanted; an insight may be wanted too.
         (reason (and (horizon-tips-on-p where) reason))
         (insight (and (eq where 'home) (horizon-insight-wanting)))
         (reason (cond ((and reason insight) (concat reason "\n\n" insight))
                       (t (or reason insight)))))
    (when (and reason (horizon-tips--may-think-p))
      (setq horizon-tips--busy (float-time) horizon-tips--asked (float-time) horizon-tips--told where)
      (cl-incf (cdr horizon-tips--turns))
      (let ((reactions horizon-tips--reactions))
        (condition-case err
            (progn
              (funcall horizon-tips-agent-function reason where
                       (lambda (ok)
                         (setq horizon-tips--busy nil)
                         (horizon-tips--save-used)
                         (when ok (run-at-time 0 nil #'horizon-tips-look))))
              ;; Told now: not told again.
              (setq horizon-tips--reactions (seq-remove (lambda (line) (member line reactions)) horizon-tips--reactions)))
          (error (setq horizon-tips--busy nil)
                 (message "Horizon: no tips are made: %s" (error-message-string err))))))))

;;;; Every tip that was shown

;;;###autoload
(defun horizon-tips-timeline ()
  "Show every tip that was shown: when, where, why, how long, what came of it.
Also what waits now.  Where strata records, the file behind it has every
state it was in."
  (interactive)
  (require 'horizon-views)
  (let* ((shown (horizon-tips-shown))
         (impressions (horizon-tips-impressions 200))
         (taken (horizon-tips--taken impressions))
         (count (lambda (reaction) (cl-count reaction shown :key (lambda (entry) (plist-get entry :reaction)) :test #'equal))))
    (horizon-views--show
     "Tips, as they were shown" #'horizon-tips-timeline
     `((:type text
        :props (:tone dim
                :text "An agent makes the tips, one after the other in one conversation, from what it finds with its tools: where you are, what Horizon has and what of it you used, how earlier tips were taken. Each is kept here with why it was shown."))
       (:type row :children
        ((:type stat :props (:label "Shown" :value ,(length shown)))
         (:type stat :props (:label "Taken up" :value ,(alist-get "taken up" taken 0 nil #'equal)
                             :note ,(if impressions (format "of the last %d" (length impressions)) "")))
         (:type stat :props (:label "Turned down" :value ,(alist-get "turned down" taken 0 nil #'equal)))
         (:type stat :props (:label "Useful" :value ,(funcall count "useful")))
         (:type stat :props (:label "Tried" :value ,(funcall count "tried it")))
         (:type stat :props (:label "Not for me" :value ,(funcall count "not for me")))
         (:type stat :props (:label "Waiting now" :value ,(length horizon-tips--queue)
                             :note ,(cond (horizon-tips--busy "the agent is thinking")
                                          ((eq (horizon-tips-wanted) 'off) "tips are off")
                                          (t ""))))))
       ,@(when horizon-tips--queue
           `((:type heading :props (:level 2 :text "Waiting to be shown"))
             (:type table
              :props (:columns ("Next" "Tip" "Stays" "Where" "Why")
                      :rows ,(cl-loop for tip in horizon-tips--queue for n from 1
                                      collect (list n (plist-get tip :text)
                                                    (format "%d s" (round (plist-get tip :seconds)))
                                                    (format "%s" (plist-get tip :where))
                                                    (or (plist-get tip :why) "")))))))
       (:type heading :props (:level 2 :text "Shown"))
       ,@(if (null shown)
             '((:type text :props (:tone dim :text "No tip was shown yet. They come on the home view and while something is made.")))
           (mapcar
            (lambda (entry)
              (let* ((events (cdr (assoc (plist-get entry :time) impressions)))
                     (score (and events (horizon-tips--score events))))
              `(:type card
                :props (:title ,(concat (format-time-string "%F %H:%M" (plist-get entry :time))
                                        (if score (format "  ·  %s" (cdr score)) "")
                                        (if-let* ((where (plist-get entry :where)))
                                            (format "  ·  %s" (horizon-tips--place-words where t))
                                          "")
                                        (format "  ·  %d s of %d" (round (or (plist-get entry :stayed) 0))
                                                (round (or (plist-get entry :seconds) 0)))
                                        (if (plist-get entry :reaction) (format "  ·  %s" (plist-get entry :reaction)) ""))
                        :tone ,(pcase (cdr score)
                                 ("taken up" 'good) ("turned down" 'warning)
                                 (_ (pcase (plist-get entry :reaction)
                                      ((or "useful" "tried it") 'good) ("not for me" 'warning) (_ 'plain)))))
                :children
                ((:type text :props (:text ,(or (plist-get entry :text) "")
                                     ,@(when (plist-get entry :details) (list :info (plist-get entry :details)))))
                 ,@(when (plist-get entry :why)
                     `((:type text :props (:tone dim :text ,(format "Why: %s" (plist-get entry :why))))))
                 ,@(when (plist-get entry :action)
                     `((:type text
                        :props (:tone dim
                                :text ,(if (eq (car (plist-get entry :action)) 'explain)
                                           "A click on it: more to read about it"
                                         (format "A click on it: %s %s" (car (plist-get entry :action))
                                                 (cadr (plist-get entry :action))))))))
                 ,@(when events
                     `((:type fold :props (:label ,(format "What was done with it (%d)" (length events)))
                        :children ((:type text
                                    :props (:tone dim
                                            :text ,(mapconcat (lambda (event) (concat "- " (horizon-tips--event-words event)))
                                                              events "\n")))))))
                 ,@(when (plist-get entry :context)
                     `((:type fold :props (:label "How things stood")
                        :children ((:type text :props (:tone dim :text ,(plist-get entry :context)))))))))))
            (seq-take shown 60)))
       (:type row :children
        (,@(when (and (fboundp 'strata-timeline) (file-exists-p (horizon-tips-file)))
             '((:type button :props (:label "In strata's timeline" :action (emit tip strata)
                                     :info "The file the tips are written to, every state it was in"))))
         (:type button :props (:label "Settings" :action (emit settings))))))))
  (horizon-tips-look))

(defun horizon-tips-strata ()
  "Open the file of the tips in strata's timeline."
  (interactive)
  (if (and (fboundp 'strata-timeline) (file-exists-p (horizon-tips-file)))
      (with-current-buffer (find-file-noselect (horizon-tips-file))
        (pop-to-buffer (current-buffer))
        (call-interactively #'strata-timeline))
    (user-error "strata is not there, or no tip was shown yet")))

(defun horizon-tips--at-the-end ()
  "Write down what is still held when Emacs ends."
  (ignore-errors (horizon-tips--settle t))
  (horizon-tips--save-used))

(add-hook 'post-command-hook #'horizon-tips--note-command)
(add-hook 'horizon-ui-over-functions #'horizon-tips--over-place)
(remove-hook 'kill-emacs-hook #'horizon-tips--save-used)
(add-hook 'kill-emacs-hook #'horizon-tips--at-the-end)

(provide 'horizon-tips)

;; The tips that come with Horizon are defined with what is above.
(require 'horizon-tips-own)
;; The insights are made by the same agent, in the same conversation.
(require 'horizon-insight)
;;; horizon-tips.el ends here
