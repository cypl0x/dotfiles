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
;; Nothing is asked while no tip is in sight, while the learner is away,
;; or more often than `horizon-tips-gap'.  Until the first tips are there,
;; and without the model, a few that come with Horizon are shown.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-author)

(declare-function horizon-icon-from-json "horizon-icon")
(declare-function horizon-icon-problems "horizon-icon")
(declare-function horizon-icon-names "horizon-icon")
(declare-function horizon-ui-put-node "horizon-ui-view")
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
  "Non-nil if tips are shown; with WHERE (`home' or `wait'), if they are there."
  (pcase (horizon-tips-wanted)
    ('off nil)
    ('waits (or (null where) (eq where 'wait)))
    (_ t)))

(defun horizon-tips--where ()
  "Where a tip is in sight now: `home', `wait' or nil."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              ((get-buffer-window buffer 'visible))
              (index (buffer-local-value 'horizon-ui--index buffer))
              ((gethash horizon-tips--node-id index)))
    (if (buffer-local-value 'horizon--waiting buffer) 'wait 'home)))

(defun horizon-tips--away-p ()
  "Non-nil if the learner did nothing for `horizon-tips-away' seconds."
  (when-let* ((idle (current-idle-time)))
    (> (float-time idle) horizon-tips-away)))

;;;; What was shown, kept

(defun horizon-tips-file ()
  "The file every tip that was shown is written to, one in a line."
  (expand-file-name "tips/shown.eld" horizon-state-directory))

(defun horizon-tips--keep (entry)
  "Write ENTRY, a tip as it was shown, to `horizon-tips-file'; strata is given it."
  (let ((file (horizon-tips-file))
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
  "Count `this-command' if it is one of Horizon.  For `post-command-hook'."
  (when (and (symbolp this-command) this-command
             (string-prefix-p "horizon" (symbol-name this-command)))
    (cl-incf (gethash this-command (horizon-tips--used) 0))))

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
    (key-description keys)))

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
                   ('home "The learner is on the home view.")
                   (_ "No tip is in sight at the moment."))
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

(defun horizon-tips-tool-context ()
  "What the agent is told of where the learner is and how things stand."
  (concat (horizon-tips--context-words)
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
  (format "%s | %s | stayed %d s of %d | %s | %s | why: %s"
          (format-time-string "%F %H:%M" (plist-get entry :time))
          (or (plist-get entry :where) "?")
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

(defun horizon-tips--made (text seconds why details icon where command &optional but)
  "A tip of what the agent gave, as (TIP) or (nil . WHAT-IS-WRONG)."
  (let* ((text (and (stringp text) (string-trim text)))
         (icon (horizon-tips--icon icon))
         (where (and where (not (equal where "")) (intern (downcase (format "%s" where)))))
         (named (and (stringp command) (not (string-blank-p command))))
         (command (and named (intern-soft (string-trim command))))
         (like (and text (horizon-tips--like-before text but))))
    (cond ((or (null text) (string-empty-p text)) (cons nil "A tip needs its text."))
          ((> (length text) 280) (cons nil "The text is longer than 280 characters: one idea, two sentences at most."))
          (like (cons nil (format "Much like one %s: \"%s\". Say something else."
                                  (if (plist-get like :id) "that waits or is shown" "shown before")
                                  (plist-get like :text))))
          ((cdr icon) icon)
          ((and where (not (memq where '(home wait any)))) (cons nil "`where' is home, wait or any."))
          ((and named
                (not (and command (commandp command) (string-prefix-p "horizon" (symbol-name command)))))
           (cons nil "`command' must be a command of Horizon as horizon_commands lists them; leave it out otherwise."))
          (t (list (list :id (format "t%d" (cl-incf horizon-tips--count))
                         :text text
                         :seconds (max 6 (min 120 (if (numberp seconds) seconds 20)))
                         :why (and (stringp why) (string-trim why))
                         :details (and (stringp details) (not (string-blank-p details)) (string-trim details))
                         :icon (car icon)
                         :where (if (memq where '(home wait)) where 'any)
                         :command command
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
                               concat (format "%d. %s (%s, %d s): %s\n" n (plist-get tip :id) (plist-get tip :where)
                                              (round (plist-get tip :seconds)) (plist-get tip :text))))
            "Nothing waits.")))

(defun horizon-tips-tool-queue () "What the agent is told of the queue." (horizon-tips--queue-words))

(defun horizon-tips-tool-add (text seconds why &optional details icon where command place)
  "Put a tip into the queue, as the agent asks; say what came of it.
PLACE is where in the queue (1: the next), at its end without it."
  (pcase-let ((`(,tip . ,wrong) (horizon-tips--made text seconds why details icon where command)))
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

(defun horizon-tips-tool-replace (id text seconds why &optional details icon where command)
  "Put another tip in the place of the one called ID."
  (let ((at (cl-position id horizon-tips--queue :key (lambda (tip) (plist-get tip :id)) :test #'equal)))
    (if (null at) (format "No tip called %s waits (one that is shown cannot be replaced)." id)
      (pcase-let ((`(,tip . ,wrong) (horizon-tips--made text seconds why details icon where command id)))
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

;;;; Tips that come with Horizon

(defconst horizon-tips--own
  '((horizon-ask "Anything on the screen can be asked about: put the mouse or the cursor on it and ask the tutor."
                 "magnifier" "It knows what you point at and what you did there; you only say what you want to know.")
    (horizon-usage "What the model took for you, and where its time goes, is counted."
                   "chart" "Tokens, time and what it would have cost, by day, by course and by kind of request.")
    (horizon-settings "How much of a game Horizon is, the mascot, the model and more are yours to set."
                      "gear" "Each option says under the mouse what it changes.")
    (horizon-mascot-back "A mascot can keep you company on the home view; twelve come along, drawn already."
                         "star" "Each is shown in its three moods while you choose; any can be customized in your words.")
    (horizon-course-customize "A course can be changed in your own words; what it was before is kept."
                              "pencil" "Say what should be different: shorter, more practice, another order. Every earlier state can be brought back.")
    (horizon-compose-all "All lessons of a course can be composed ahead: then it works without the model."
                         "book" "It goes on beside your work; you are told when it is done.")
    (horizon-tips-timeline "Every tip that was shown is kept, with why it was shown and what you did with it."
                           "clock" "Useful and not for me teach the one who makes the tips."))
  "Tips shown until the agent's first are there, and without it.
Each: a command it is about, the words, an icon of the library, and more
for the hover.")

(defun horizon-tips--own-next ()
  "One of the tips that come with Horizon which was not shown lately, or nil."
  (let ((lately (mapcar (lambda (entry) (plist-get entry :text)) (horizon-tips-shown 20))))
    (when-let* ((own (cl-find-if (lambda (own) (and (fboundp (car own)) (not (member (nth 1 own) lately))))
                                 horizon-tips--own)))
      (list :id (format "t%d" (cl-incf horizon-tips--count)) :text (nth 1 own) :seconds 25
            :why "comes with Horizon; shown until the agent's own tips are there"
            :details (nth 3 own)
            :icon (and (member (nth 2 own) (ignore-errors (horizon-icon-names))) (list :name (nth 2 own)))
            :where 'any :command (car own) :made (float-time) :own t))))

;;;; Showing

(defun horizon-tips-node (where)
  "The part a tip stands in on a view that is WHERE (`home' or `wait'), or nil.
It is there also while no tip is, so that one can come without the view
being drawn anew."
  (when (horizon-tips-on-p where)
    (let ((tip horizon-tips--current))
      (if (null tip)
          `(:type stack :id ,horizon-tips--node-id :children nil)
        (let* ((command (plist-get tip :command))
               (key (and command (horizon-tips--key command)))
               (details (string-join
                         (delq nil (list (plist-get tip :details)
                                         (and (plist-get tip :why) (format "Why now: %s." (string-remove-suffix "." (plist-get tip :why))))
                                         (format "It stays %d s." (round (plist-get tip :seconds)))))
                         " ")))
          `(:type card :id ,horizon-tips--node-id
            :props (:title "Tip" :tone tip
                    ,@(when-let* ((icon (plist-get tip :icon)))
                        (list :icon (append icon (list :action '(emit tip next) :does "the next tip")))))
            :children
            ((:type text :id "horizon-tip-text" :props (:text ,(plist-get tip :text) :info ,details))
             (:type row :id "horizon-tip-row" :children
              (,@(when command
                   `((:type button :id "horizon-tip-try"
                      :props (:label ,(if key (format "Try it (%s)" key) "Try it")
                              :action (emit tip try)
                              :info ,(format "Does it now: %s"
                                             (car (split-string (or (ignore-errors (documentation command t)) "") "\n")))))))
               (:type button :id "horizon-tip-useful"
                :props (:label "Useful" :tone plain :action (emit tip useful)
                        :info "Says so to the one who makes the tips: more like it"))
               (:type button :id "horizon-tip-not"
                :props (:label "Not for me" :tone plain :action (emit tip not)
                        :info "Says so to the one who makes the tips: fewer like it; the next one comes"))
               (:type button :id "horizon-tip-next"
                :props (:label "Next" :tone plain :action (emit tip next)
                        :info ,(format "The next tip now; %d wait" (length horizon-tips--queue))
                        :menu (("Every tip that was shown" . (emit tip timeline))
                               ("No tips any more" . (emit tip off))))))))))))))

(defun horizon-tips--draw ()
  "Show the tip of the moment where the part for it is."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              (index (buffer-local-value 'horizon-ui--index buffer))
              ((gethash horizon-tips--node-id index)))
    (with-current-buffer buffer
      (ignore-errors
        (horizon-ui-put-node horizon-tips--node-id
                             (or (horizon-tips-node (if horizon--waiting 'wait 'home))
                                 ;; Switched off meanwhile: the place stays, empty.
                                 `(:type stack :id ,horizon-tips--node-id :children nil)))))))

(defun horizon-tips--leave (&optional reaction)
  "Take the tip that is shown away and write it down, with REACTION if any."
  (when horizon-tips--timer (cancel-timer horizon-tips--timer) (setq horizon-tips--timer nil))
  (when-let* ((tip horizon-tips--current))
    (setq horizon-tips--current nil)
    (let ((reaction (or reaction (plist-get tip :reaction))))
      (horizon-tips--keep
       (list :time (plist-get tip :shown) :id (plist-get tip :id) :text (plist-get tip :text)
             :details (plist-get tip :details) :why (plist-get tip :why)
             :where (plist-get tip :at) :context (plist-get tip :context)
             :seconds (plist-get tip :seconds)
             :stayed (- (float-time) (or (plist-get tip :shown) (float-time)))
             :reaction reaction :command (plist-get tip :command)
             :icon (or (plist-get (plist-get tip :icon) :text) (plist-get (plist-get tip :icon) :name))
             :waiting (length horizon-tips--queue) :own (plist-get tip :own)))
      (when (and reaction (not (plist-get tip :own)))
        (push (format "%s (\"%s\"): %s" (plist-get tip :id) (plist-get tip :text) reaction)
              horizon-tips--reactions)))))

(defun horizon-tips--next (where)
  "Show the next tip that fits WHERE, if one waits; non-nil if one is shown then."
  (let ((tip (or (cl-find-if (lambda (tip) (memq (plist-get tip :where) (list 'any where))) horizon-tips--queue)
                 (and (null horizon-tips--queue) (horizon-tips--own-next)))))
    (when tip
      (setq horizon-tips--queue (delq tip horizon-tips--queue))
      (setq horizon-tips--current
            (append (list :shown (float-time) :at where :context (horizon-tips--context-words where)) tip))
      (setq horizon-tips--timer
            (run-at-time (plist-get tip :seconds) nil #'horizon-tips--over))
      t)))

(defun horizon-tips--over ()
  "The time of the tip that is shown is over: the next one, where one is in sight."
  (setq horizon-tips--timer nil)
  (horizon-tips--leave)
  (horizon-tips-look))

;;;###autoload
(defun horizon-tips-look ()
  "See to the tips: show one where one is in sight, and have more made.
Called when a view is shown, when a tip's time is over and when the agent
changed the queue.  Does nothing where no tip is in sight."
  (let ((where (horizon-tips--where)))
    (cond ((not (and where (horizon-tips-on-p where)))
           ;; Out of sight: the one shown does not use up its time unseen.
           (when horizon-tips--current
             (horizon-tips--leave)))
          (t
           (unless horizon-tips--current (horizon-tips--next where))
           (horizon-tips--draw)
           (horizon-tips--think where)))))

;;;; What the learner does with a tip

(defun horizon-tips-emit (what)
  "Do WHAT the learner asked of the tip that is shown.
`useful', `not', `next', `try' (do what it is about), `timeline', `off'."
  (pcase what
    ('timeline (horizon-tips-timeline))
    ('off (horizon-set-pref :tips 'off) (horizon-save) (horizon-tips--leave "switched tips off")
          (horizon-tips--draw)
          (message "Horizon: no tips any more; the settings bring them back"))
    ('try (when-let* ((command (plist-get horizon-tips--current :command)))
            (plist-put horizon-tips--current :reaction "tried it")
            (horizon-tips--leave "tried it")
            (call-interactively command)))
    (_ (horizon-tips--leave (pcase what ('useful "useful") ('not "not for me") (_ "asked for the next")))
       (horizon-tips-look)
       (pcase what
         ('useful (message "Horizon: noted, more like it"))
         ('not (message "Horizon: noted, fewer like it"))))))

;;;; The agent

(defconst horizon-tips--system
  (concat
   "You make the tips of Horizon, a learning environment inside Emacs, for the one learner who uses it. A tip stands on the home view and on the view of a wait (while a course or a lesson is being made); it is one thing about Horizon, or about Emacs as Horizon uses it, that helps THIS learner NOW.

You do not answer in text: nobody reads it. You work with your tools on a queue of tips. The tip at its head is shown for the seconds you gave it, then the next. While one is shown, you have that time to look around and to think about the following ones.

Look before you write:
- horizon_context: where the learner is, their courses and how far they are, what is due, their settings.
- horizon_commands: every command of Horizon with its key, what it does, and how often this learner used it. A tip names only keys and commands this list has, exactly as it has them. Never make up a key.
- horizon_emacs: what this Emacs is made of.
- tips_shown: the tips shown before, with where, why, how long each stayed and what the learner did with it (useful, not for me, tried it, asked for the next, or nothing). Learn from it: what was useful, what was skipped, at which moment.
- describe, apropos (where you have them): Emacs' own knowledge of a function, a variable or a key.

What a good tip is:
- Grounded: it follows from something you saw with a tool. A course half done, a review that is due, a command with a key that was never used, a setting left as it came.
- One idea, two sentences at most, under 280 characters. Say what to do and what one gets from it. Name the key as horizon_commands has it.
- New: not what was shown before or waits already (such a tip is refused), and not the same idea in other words.
- Fitting the place: on a wait, something to read or to try in a minute; at home, what to do next. Give `where` when it fits only one of them.
- Plain. No praise, no exclamation marks, no \"Did you know\".

For each tip you give:
- text: the tip.
- seconds: how long it stays, 6 to 120. Long enough to read it twice and, if it invites one to try, to decide: about 8 plus a third of a second per character; more for what makes one think.
- why: why this one, now, for this learner. It is kept with the tip and shown in its timeline.
- details: one or two sentences more, shown when the mouse is on the tip: the how, a caveat, where it leads.
- icon: a small picture for it. The name of an icon of the library, or one you draw, as JSON {\"frames\": [ … ], \"move\": …, \"hue\": …, \"text\": …}. Draw one where no icon of the library says it.
- where: home, wait or any.
- command: the command of Horizon the tip is about, if it is about one: the learner gets a button that does it.

The queue is yours: tip_add (at its end, or at a place), tip_drop, tip_replace, tips_order, tips_queue. Keep three to six tips waiting. When you are told that the learner went elsewhere, look at what waits: drop or replace what no longer fits, and put first what fits now. When enough wait, use the turn for a closer look instead: read tips_shown and horizon_commands thoroughly, find what this learner has not found yet, and improve what waits.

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
                  (:name "where" :type string :description "home, wait or any" :optional t)
                  (:name "command" :type string :description "The command of Horizon it is about, if any" :optional t))))
      (append
       (list
        (gptel-make-tool :name "horizon_context" :category "horizon" :function #'horizon-tips-tool-context
                         :description "Where the learner is, their courses, what is due, their settings" :args nil)
        (gptel-make-tool :name "horizon_commands" :category "horizon" :function #'horizon-tips-tool-commands
                         :description "Horizon's commands: key, what each does, how often this learner used it"
                         :args '((:name "filter" :type string :description "Words to find in name or description" :optional t)))
        (gptel-make-tool :name "horizon_emacs" :category "horizon" :function #'horizon-tips-tool-emacs
                         :description "What this Emacs is made of: version, Doom modules, what is loaded" :args nil)
        (gptel-make-tool :name "tips_shown" :category "horizon" :function #'horizon-tips-tool-shown
                         :description "The tips shown before: when, where, how long, what the learner did, why"
                         :args '((:name "count" :type integer :description "How many, newest first (30)" :optional t)))
        (gptel-make-tool :name "tips_queue" :category "horizon" :function #'horizon-tips-tool-queue
                         :description "The tip shown now and those that wait, with their names" :args nil)
        (gptel-make-tool :name "tip_add" :category "horizon" :function #'horizon-tips-tool-add
                         :description "Put a tip into the queue: at its end, or at `place` (1 is the next)"
                         :args (append (list text seconds why) more
                                       '((:name "place" :type integer :description "Where in the queue, 1 the next" :optional t))))
        (gptel-make-tool :name "tip_drop" :category "horizon" :function #'horizon-tips-tool-drop
                         :description "Take a waiting tip out of the queue"
                         :args '((:name "id" :type string :description "Its name, like t7")))
        (gptel-make-tool :name "tip_replace" :category "horizon" :function #'horizon-tips-tool-replace
                         :description "Put another tip in the place of a waiting one"
                         :args (append '((:name "id" :type string :description "The name of the one to replace"))
                                       (list text seconds why) more))
        (gptel-make-tool :name "tips_order" :category "horizon" :function #'horizon-tips-tool-order
                         :description "Put the queue into another order; names not given follow as they were"
                         :args '((:name "ids" :type string :description "Names in the order wanted, commas between"))))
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
               :system horizon-tips--system :owner 'horizon-tips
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
  (let* ((waiting (length horizon-tips--queue))
         (moved (and horizon-tips--told (not (eq where horizon-tips--told)) (> waiting 0)))
         (reason (cond (moved
                        (format "The learner went elsewhere while tips wait: they were %s, now they are %s. Look at what waits: drop, replace or reorder what no longer fits, and add what fits now."
                                (if (eq horizon-tips--told 'wait) "waiting for something being made" "on the home view")
                                (if (eq where 'wait) "waiting for something being made" "on the home view")))
                       ((< waiting horizon-tips-enough)
                        (format "%s Look around, then queue the next tips."
                                (if (zerop waiting) "No tip waits." (format "Only %d tip%s wait%s." waiting
                                                                              (if (= waiting 1) "" "s") (if (= waiting 1) "s" "")))))
                       ((and horizon-tips--reactions
                             (cl-some (lambda (line) (string-match-p "not for me\\'" line)) horizon-tips--reactions))
                        "The learner said of a tip that it is not for them. Enough tips wait, so take your time: see whether what waits is like it, and change that.")
                       (t nil))))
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
         (count (lambda (reaction) (cl-count reaction shown :key (lambda (entry) (plist-get entry :reaction)) :test #'equal))))
    (horizon-views--show
     "Tips, as they were shown" #'horizon-tips-timeline
     `((:type text
        :props (:tone dim
                :text "An agent makes the tips, one after the other in one conversation, from what it finds with its tools: where you are, what Horizon has and what of it you used, how earlier tips were taken. Each is kept here with why it was shown."))
       (:type row :children
        ((:type stat :props (:label "Shown" :value ,(length shown)))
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
              `(:type card
                :props (:title ,(concat (format-time-string "%F %H:%M" (plist-get entry :time))
                                        (pcase (plist-get entry :where) ('wait "  ·  on a wait") ('home "  ·  at home") (_ ""))
                                        (format "  ·  %d s of %d" (round (or (plist-get entry :stayed) 0))
                                                (round (or (plist-get entry :seconds) 0)))
                                        (if (plist-get entry :reaction) (format "  ·  %s" (plist-get entry :reaction)) ""))
                        :tone ,(pcase (plist-get entry :reaction)
                                 ((or "useful" "tried it") 'good) ("not for me" 'warning) (_ 'plain)))
                :children
                ((:type text :props (:text ,(or (plist-get entry :text) "")
                                     ,@(when (plist-get entry :details) (list :info (plist-get entry :details)))))
                 ,@(when (plist-get entry :why)
                     `((:type text :props (:tone dim :text ,(format "Why: %s" (plist-get entry :why))))))
                 ,@(when (plist-get entry :context)
                     `((:type fold :props (:label "How things stood")
                        :children ((:type text :props (:tone dim :text ,(plist-get entry :context))))))))))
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

(add-hook 'post-command-hook #'horizon-tips--note-command)
(add-hook 'kill-emacs-hook #'horizon-tips--save-used)

(provide 'horizon-tips)
;;; horizon-tips.el ends here
