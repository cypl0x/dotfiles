;;; horizon-match.el --- Courses that could suit you, one card at a time  -*- lexical-binding: t; -*-

;;; Commentary:

;; A match is a course that could suit this learner, shown as one card: an
;; icon, a small scene that moves, a pitch, what it is about and why it is
;; shown.  One card at a time: no (to the left), later (to the right),
;; create it now, create it in your words, ask about it, more about it.
;;
;; The cards wait in a queue an agent keeps: it looks around with tools
;; (what the learner learns, what they use in Emacs and beside it, their
;; projects, what they said they want) and adds, replaces, drops and orders
;; cards; it reads what was decided and how long each card was looked at,
;; and learns from it.  The queue, every decision and every look are files
;; under matches/ in the state directory, given to strata; the cards are
;; there without the model.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-ui)
(require 'horizon-icon)
(require 'horizon-insight)

(declare-function horizon--show "horizon")
(declare-function horizon "horizon")
(declare-function horizon-want "horizon")
(declare-function horizon-new-course "horizon")
(declare-function horizon-place-heading "horizon")
(declare-function horizon-courses "horizon-course")
(declare-function horizon-course-progress "horizon-course")
(declare-function horizon-views--emit "horizon-views")
(declare-function horizon-views-concepts "horizon-views")
(declare-function horizon-notebook-notes "horizon-notebook")
(declare-function horizon-ask "horizon-ask")
(declare-function horizon-ask-menu "horizon-ask")
(declare-function horizon-prompt-read "horizon-prompt")
(declare-function horizon-model-id "horizon-author")
(declare-function horizon-tips--keep "horizon-tips")
(declare-function horizon-tips-node "horizon-tips")
(declare-function horizon-tips-tool-emacs "horizon-tips")
(declare-function gptel-make-tool "gptel")
(declare-function gptel-tool-name "gptel")
(declare-function familiar-agent-available-p "familiar-agent")
(declare-function familiar-agent-live-p "familiar-agent")
(declare-function familiar-agent-start "familiar-agent")
(declare-function familiar-agent-prompt "familiar-agent")
(declare-function familiar-agent-stop "familiar-agent")
(declare-function familiar-agent-tools-offer "familiar-agent-tools")
(declare-function familiar-agent-tools-options "familiar-agent-tools")
(declare-function familiar-agent-tools-names "familiar-agent-tools")
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools")
(declare-function strata-record-file "strata-record")
(declare-function +usage-evidence "+usage")
(declare-function +firefox-history "+firefox")
(declare-function +firefox-tabs "+firefox")
(declare-function +firefox-bookmarks "+firefox")
(defvar familiar-agent-transport)
(defvar horizon-effort)
(defvar horizon-home-buffer)
(defvar horizon--home-shown)
(defvar horizon--overview)
(defvar horizon-views--current)
(defvar horizon--state)
(defvar horizon-home-mode-map)
(defvar projectile-known-projects)
(defvar recentf-list)
(defvar straight--recipe-cache)
(defvar package-alist)

(defcustom horizon-match-low 3
  "With fewer cards than this waiting, the agent is asked for more."
  :type 'integer :group 'horizon)

(defcustom horizon-match-turns-a-day 8
  "How often a day the agent may work on the cards by itself.
What you ask for (find more, new instructions) is not counted."
  :type 'integer :group 'horizon)

(defcustom horizon-match-swipe t
  "Whether a swipe to the side on the touchpad decides the card shown.
To the left: no.  To the right: later.  It takes a swipe of some length;
a slip to the side while scrolling does nothing."
  :type 'boolean :group 'horizon)

(defcustom horizon-match-animate t
  "Whether a card moves aside when it is decided."
  :type 'boolean :group 'horizon)

;;;; Kept

(defun horizon-match-directory () "Where the cards are kept." (expand-file-name "matches/" horizon-state-directory))

(defun horizon-match--file (name) (expand-file-name (concat name ".eld") (horizon-match-directory)))

(defvar horizon-match--queue nil "The cards that wait, as (DIRECTORY . CARDS), once read.")

(defun horizon-match--own ()
  "Cards of what the map of concepts suggested: there before the agent was asked."
  (delq nil
        (mapcar (lambda (entry)
                  (when-let* ((topic (plist-get entry :topic)))
                    (list :id (horizon-match--id topic) :title topic :icon '(:name "compass")
                          :pitch (pcase (plist-get entry :kind)
                                   ("deeper" "Deeper into what you learn already.")
                                   ("wider" "A step to the side of what you learn.")
                                   (_ "Near what you learn already."))
                          :description (or (plist-get entry :why) "")
                          :why "The map of concepts suggested it from the courses you have."
                          :request topic :categories (list (or (plist-get entry :kind) "related"))
                          :added (float-time) :by 'own)))
                (horizon-pref :suggested))))

(defun horizon-match-queue ()
  "The cards that wait, in their order."
  (let ((directory (horizon-match-directory)))
    (unless (equal (car horizon-match--queue) directory)
      (let ((file (horizon-match--file "queue")))
        (setq horizon-match--queue
              (cons directory
                    (if (file-readable-p file)
                        (with-temp-buffer (insert-file-contents file) (ignore-errors (read (current-buffer))))
                      (horizon-match--own))))))
    (cdr horizon-match--queue)))

(defun horizon-match--set-queue (cards)
  "Make CARDS the queue and keep it."
  (let ((file (horizon-match--file "queue"))
        (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (setq horizon-match--queue (cons (horizon-match-directory) cards))
    (make-directory (horizon-match-directory) t)
    (write-region (prin1-to-string cards) nil file nil 'silent)
    (when (fboundp 'strata-record-file)
      (ignore-errors (strata-record-file file '(:author agent :name "horizon"))))
    cards))

(defun horizon-match--lines (name)
  "The entries of the file NAME, one read from each line, oldest first."
  (let ((file (horizon-match--file name)) entries)
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (while (not (eobp))
          (when-let* ((entry (ignore-errors (read (buffer-substring (point) (line-end-position))))))
            (push entry entries))
          (forward-line 1))))
    (nreverse entries)))

(defun horizon-match--record (what &rest properties)
  "Keep that WHAT happened, with PROPERTIES, in the timeline of the cards."
  (require 'horizon-tips)
  (horizon-tips--keep (append (list :time (float-time) :what what) properties)
                      (horizon-match--file "events")))

(defun horizon-match-events () "What happened with the cards, oldest first." (horizon-match--lines "events"))

(defun horizon-match-decided ()
  "The cards that were decided, oldest first, each with its :decision.
A decision that was taken back is not among them."
  (let (cards)
    (dolist (entry (horizon-match--lines "decided"))
      (setq cards (cl-remove (plist-get entry :id) cards :key (lambda (card) (plist-get card :id)) :test #'equal))
      (unless (eq (plist-get entry :decision) 'undone) (push entry cards)))
    (nreverse cards)))

(defun horizon-match--id (title)
  "A name for the card with TITLE."
  (let ((name (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase title)) "-" "-")))
    (if (string-empty-p name) "card" (truncate-string-to-width name 48))))

;;;; A card, from what the agent gives

(defun horizon-match--strings (value &optional most)
  "VALUE as a list of words that say something, at most MOST of them."
  (let ((strings (cl-loop for item in (if (listp value) value (list value))
                          for words = (and (or (stringp item) (numberp item)) (string-trim (format "%s" item)))
                          when (and words (not (string-empty-p words))) collect words)))
    (if most (seq-take strings most) strings)))

(defun horizon-match--scene (json)
  "The scene JSON describes, as (NODE) or (nil . WHAT-IS-WRONG)."
  (condition-case err
      (pcase-let* ((`(,tree . ,problems) (horizon-ui-check (horizon-ui--from-json (horizon-ui--unflatten json))))
                   (type (plist-get tree :type)))
        (cond ((null tree) (cons nil "The scene is no part of the catalog."))
              (problems (cons nil (concat "The scene: "
                                          (mapconcat (lambda (problem) (format "%s: %s" (car problem) (cdr problem)))
                                                     (seq-take problems 8) "; "))))
              ((not (memq type '(drawing scene)))
               (cons nil "The scene is a `drawing' (frames, and frames for the mouse) or a `scene'."))
              ((and (eq type 'drawing)
                    (or (< (length (horizon-ui-prop tree :frames)) 2) (null (horizon-ui-prop tree :hover))))
               (cons nil "A drawing as the scene moves and answers the mouse: at least two `frames', and `hover' frames."))
              (t (list tree))))
    (error (cons nil (format "The scene does not read: %s" (error-message-string err))))))

(defun horizon-match--made (text &optional but)
  "The card TEXT describes as JSON, as (CARD) or (nil . WHAT-IS-WRONG).
A card named as BUT may have the same title: it is the one replaced."
  (condition-case err
      (let* ((json (json-parse-string (let ((start (string-search "{" text)))
                                        (if start (substring text start) text))
                                      :object-type 'alist :array-type 'list
                                      :null-object nil :false-object :false))
             (get (lambda (key) (let ((value (cdr (assq key json)))) (if (eq value :false) nil value))))
             (words (lambda (key) (let ((value (funcall get key)))
                                    (and (stringp value) (not (string-blank-p value)) (string-trim value)))))
             (title (funcall words 'title))
             (id (and title (horizon-match--id title)))
             (icon (let ((given (funcall get 'icon)))
                     (cond ((stringp given)
                            (if (member given (mapcar (lambda (name) (format "%s" name)) (horizon-icon-names)))
                                (list (list :name given))
                              (cons nil (format "The library has no icon \"%s\"; there are: %s. Or draw one: {\"frames\": […]}."
                                                given (mapconcat (lambda (name) (format "%s" name))
                                                                 (horizon-icon-names) " ")))))
                           ((consp given)
                            (let* ((icon (horizon-icon-from-json given))
                                   (problems (horizon-icon-problems icon)))
                              (if problems (cons nil (concat "The icon: " (string-join problems " "))) (list icon))))
                           (t (cons nil "A card needs its icon: a name of the library, or one drawn.")))))
             (scene (if-let* ((given (funcall get 'scene))) (horizon-match--scene given)
                      (cons nil "A card needs its scene: a small drawing that moves and answers the mouse.")))
             (difficulty (funcall get 'difficulty))
             (hours (funcall get 'hours))
             (categories (horizon-match--strings (funcall get 'categories) 4))
             (goals (horizon-match--strings (funcall get 'goals) 6))
             (taken (lambda (cards) (cl-find id cards :key (lambda (card) (plist-get card :id)) :test #'equal))))
        (cond ((null title) (cons nil "A card needs its title."))
              ((> (length title) 60) (cons nil "The title is a name, at most 60 characters."))
              ((and (not (equal id but)) (funcall taken (horizon-match-queue)))
               (cons nil (format "A card \"%s\" waits already; replace it or leave it." title)))
              ((and (not (equal id but)) (funcall taken (horizon-match-decided)))
               (cons nil (format "\"%s\" was decided already (see matches_timeline); bring something else." title)))
              ((null (funcall words 'pitch)) (cons nil "A card needs its pitch: one sentence that makes one want it."))
              ((> (length (funcall words 'pitch)) 160) (cons nil "The pitch is one sentence, at most 160 characters."))
              ((< (length (split-string (or (funcall words 'description) ""))) 25)
               (cons nil "A card needs its description: 25 to 90 words on what the course is about."))
              ((> (length (split-string (funcall words 'description))) 110)
               (cons nil "The description is 25 to 90 words; what is more goes to goals, uses and facts."))
              ((null (funcall words 'why)) (cons nil "A card says why it is shown: what you found that speaks for it."))
              ((null (funcall words 'request)) (cons nil "A card needs its request: the words the course would be made from."))
              ((null categories) (cons nil "A card needs one to four categories."))
              ((< (length goals) 2) (cons nil "A card needs its learning goals: two to six, each what one can do afterwards."))
              ((not (and (integerp difficulty) (<= 1 difficulty 5))) (cons nil "difficulty is a whole number from 1 to 5."))
              ((not (and (numberp hours) (> hours 0))) (cons nil "hours is how long the course takes, a number."))
              ((null (car icon)) icon)
              ((null (car scene)) scene)
              (t (list (list :id id :title title :icon (car icon) :scene (car scene)
                             :pitch (funcall words 'pitch) :description (funcall words 'description)
                             :why (funcall words 'why) :request (funcall words 'request)
                             :categories categories :goals goals
                             :prerequisites (horizon-match--strings (funcall get 'prerequisites) 6)
                             :uses (horizon-match--strings (funcall get 'uses) 6)
                             :related (horizon-match--strings (funcall get 'related) 6)
                             :general (horizon-match--strings (funcall get 'general) 4)
                             :special (horizon-match--strings (funcall get 'special) 6)
                             :inspirations (horizon-match--strings (funcall get 'inspirations) 5)
                             :facts (horizon-match--strings (funcall get 'facts) 4)
                             :difficulty difficulty :hours hours
                             :lessons (let ((lessons (funcall get 'lessons))) (and (integerp lessons) lessons))
                             :added (float-time) :by 'agent)))))
    (error (cons nil (format "It does not read as JSON: %s" (error-message-string err))))))

;;;; What the learner asked of the cards

(defvar horizon-match--wish-now nil "What the learner asked of the cards for now, until Emacs ends.")

(defun horizon-match-filter () "What narrows the cards: a plist :categories :difficulty :hours." (horizon-pref :match-filter))

(defun horizon-match--fits-p (card)
  "Non-nil if CARD passes the filter."
  (let* ((filter (horizon-match-filter))
         (categories (plist-get filter :categories)))
    (and (or (null categories)
             (cl-intersection categories (plist-get card :categories) :test #'string-equal-ignore-case))
         (or (null (plist-get filter :difficulty)) (null (plist-get card :difficulty))
             (<= (plist-get card :difficulty) (plist-get filter :difficulty)))
         (or (null (plist-get filter :hours)) (null (plist-get card :hours))
             (<= (plist-get card :hours) (plist-get filter :hours))))))

(defun horizon-match-deck () "The cards that wait and pass the filter." (seq-filter #'horizon-match--fits-p (horizon-match-queue)))

(defun horizon-match--filter-words ()
  "The filter in words, or nil when there is none."
  (let ((filter (horizon-match-filter)))
    (when-let* ((parts (delq nil (list (when-let* ((categories (plist-get filter :categories)))
                                         (string-join categories ", "))
                                       (when-let* ((difficulty (plist-get filter :difficulty)))
                                         (format "difficulty up to %d of 5" difficulty))
                                       (when-let* ((hours (plist-get filter :hours)))
                                         (format "up to %s h" hours))))))
      (string-join parts "; "))))

;;;; How long a card is looked at

(defvar horizon-match--current nil "The id of the card that is shown.")
(defvar horizon-match--open nil "Non-nil while the card shows all there is about it.")
(defvar horizon-match--clock nil
  "The look at the card shown: (SINCE-LAST STATE FOCUSED UNFOCUSED INTERACTIONS).
STATE is `focused', `unfocused' or nil (not in sight); the two numbers are
seconds.")

(defun horizon-match--in-sight ()
  "How the cards are in sight now: `focused', `unfocused' or nil."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              ((eq (buffer-local-value 'horizon--overview buffer) #'horizon-matches)))
    (cond ((and (eq (window-buffer (selected-window)) buffer) (frame-focus-state)) 'focused)
          ((get-buffer-window buffer 'visible) 'unfocused))))

(defun horizon-match--tick (&rest _)
  "Count the time since the last look to how the card was in sight then."
  (when horizon-match--clock
    (pcase-let ((`(,last ,state ,focused ,unfocused ,interactions) horizon-match--clock))
      ;; Two minutes without anything happening is not looking any more.
      (let ((passed (min 120.0 (max 0.0 (- (float-time) last))))
            (now (horizon-match--in-sight)))
        (pcase state
          ('focused (setq focused (+ focused passed)))
          ('unfocused (setq unfocused (+ unfocused passed))))
        (setq horizon-match--clock (list (float-time) now focused unfocused interactions))
        ;; Gone from sight: what was looked so far is kept.
        (when (and state (null now) (> (+ focused unfocused) 1))
          (horizon-match--record 'looked :id horizon-match--current
                                 :focused (round focused) :unfocused (round unfocused))
          (setq horizon-match--clock (list (float-time) nil 0.0 0.0 interactions)))))))

(defun horizon-match--watch ()
  "Have the time a card is looked at counted from now on."
  (add-hook 'window-selection-change-functions #'horizon-match--tick)
  (add-hook 'window-buffer-change-functions #'horizon-match--tick)
  (unless (advice-function-member-p #'horizon-match--tick after-focus-change-function)
    (add-function :after after-focus-change-function #'horizon-match--tick)))

(defun horizon-match--touch ()
  "Count that the learner did something with the card."
  (horizon-match--tick)
  (when horizon-match--clock (cl-incf (nth 4 horizon-match--clock))))

(defun horizon-match--now-showing (card)
  "Note that CARD is the one in front now."
  (let ((id (plist-get card :id)))
    (horizon-match--tick)
    (unless (equal id horizon-match--current)
      (setq horizon-match--current id horizon-match--open nil
            horizon-match--clock (and card (list (float-time) (horizon-match--in-sight) 0.0 0.0 0)))
      (when card (horizon-match--record 'shown :id id :title (plist-get card :title))))
    ;; Drawn again after having been out of sight: the clock runs on.
    (when (and card horizon-match--clock (null (nth 1 horizon-match--clock)))
      (setq horizon-match--clock (list (float-time) (horizon-match--in-sight)
                                       (nth 2 horizon-match--clock) (nth 3 horizon-match--clock)
                                       (nth 4 horizon-match--clock))))))

(defun horizon-match-current ()
  "The card that is shown, or nil."
  (cl-find horizon-match--current (horizon-match-queue) :key (lambda (card) (plist-get card :id)) :test #'equal))

;;;; Deciding

(defvar horizon-match--since-turn 0 "How many cards were decided since the agent's last turn.")

(defun horizon-match--swipe (direction)
  "Move what is shown aside, to the `left' or the `right'."
  (when-let* ((horizon-match-animate)
              ((not noninteractive))
              (window (get-buffer-window (bound-and-true-p horizon-home-buffer))))
    (with-selected-window window
      (let ((overlay (make-overlay (point-min) (point-max)))
            (auto-hscroll-mode nil))
        (unwind-protect
            (dotimes (step 7)
              (let ((shift (* 3 (1+ step) (1+ step))))
                (if (eq direction 'right)
                    (overlay-put overlay 'line-prefix (propertize " " 'display `(space :width ,shift)))
                  (set-window-hscroll window shift)))
              (redisplay t)
              (sleep-for 0.018))
          (delete-overlay overlay)
          (set-window-hscroll window 0))))))

(defun horizon-match--words (card)
  "Everything about CARD in words: for the tutor, and for the agent."
  (let ((list (lambda (label key)
                (when-let* ((items (plist-get card key)))
                  (format "%s: %s" label (string-join items "; "))))))
    (string-join
     (delq nil
           (list (format "Course suggested: %s" (plist-get card :title))
                 (format "Pitch: %s" (plist-get card :pitch))
                 (format "What it is about: %s" (plist-get card :description))
                 (format "Why it is suggested to this learner: %s" (plist-get card :why))
                 (funcall list "Categories" :categories)
                 (funcall list "Learning goals" :goals)
                 (funcall list "What one should know before" :prerequisites)
                 (funcall list "What it is used for" :uses)
                 (funcall list "Related concepts" :related)
                 (funcall list "More general concepts" :general)
                 (funcall list "More special concepts" :special)
                 (funcall list "Inspirations" :inspirations)
                 (funcall list "Curious facts" :facts)
                 (when (plist-get card :difficulty) (format "Difficulty: %d of 5" (plist-get card :difficulty)))
                 (when (plist-get card :hours) (format "Effort: about %s hours" (plist-get card :hours)))
                 (when (plist-get card :lessons) (format "Lessons: about %d" (plist-get card :lessons)))
                 (format "The words the course would be made from: %s" (plist-get card :request))))
     "\n")))

(defun horizon-match-decide (decision)
  "Decide the card shown: DECISION is `no', `later', `create' or `words'.
`words' asks how the course should be before it is made."
  (let* ((card (or (horizon-match-current) (user-error "No card is shown")))
         (request (or (plist-get card :request) (plist-get card :title)))
         (request (if (eq decision 'words)
                      (progn (require 'horizon-prompt)
                             (horizon-prompt-read "The course, in your words: " request))
                    request)))
    (horizon-match--tick)
    (pcase-let ((`(,_ ,_ ,focused ,unfocused ,interactions) (or horizon-match--clock '(0 nil 0 0 0))))
      (let ((entry (append (list :decision decision :time (float-time)
                                 :focused (round focused) :unfocused (round unfocused)
                                 :interactions interactions :opened (and horizon-match--open t))
                           card)))
        (require 'horizon-tips)
        (horizon-tips--keep entry (horizon-match--file "decided"))
        (horizon-match--record 'decided :id (plist-get card :id) :title (plist-get card :title)
                               :decision decision :categories (plist-get card :categories)
                               :focused (round focused) :unfocused (round unfocused)
                               :interactions interactions :opened (and horizon-match--open t))
        (horizon-log :what 'match :decision decision :title (plist-get card :title)
                     :seconds (round (+ focused unfocused)))))
    (horizon-match--set-queue (remove card (horizon-match-queue)))
    (setq horizon-match--current nil horizon-match--clock nil)
    (cl-incf horizon-match--since-turn)
    (horizon-match--swipe (if (eq decision 'no) 'left 'right))
    (pcase decision
      ('later (horizon-want request) (horizon-matches))
      ((or 'create 'words) (horizon-new-course request))
      (_ (horizon-matches)))
    (when (>= horizon-match--since-turn 5) (horizon-match-think "five cards were decided since your last turn"))))

(defvar horizon-match--swipe nil "The swipe that is going on: (LAST-EVENT COUNT DIRECTION).")

(defun horizon-match-swipe (event)
  "Decide the card shown by the swipe EVENT: to the left no, to the right later.
Where no card is shown, the swipe scrolls to the side as it does elsewhere."
  (interactive "e")
  (if (not (and horizon-match-swipe (eq (bound-and-true-p horizon--overview) #'horizon-matches)
                (horizon-match-current)))
      (when (fboundp 'mwheel-scroll) (ignore-errors (mwheel-scroll event)))
    (let* ((now (float-time))
           (direction (if (eq (event-basic-type event) 'wheel-left) 'left 'right))
           (going (and horizon-match--swipe (< (- now (car horizon-match--swipe)) 0.25)
                       (eq (nth 2 horizon-match--swipe) direction)))
           (count (if going (1+ (nth 1 horizon-match--swipe)) 1)))
      (setq horizon-match--swipe (list now count direction))
      ;; The fifth event of one swipe decides; what follows of it does nothing.
      (when (= count 5)
        (horizon-match-decide (if (eq direction 'left) 'no 'later))))))

(defun horizon-match-undo ()
  "Take the last decision back: the card waits in front again."
  (interactive)
  (let ((last (car (last (horizon-match-decided)))))
    (cond ((null last) (user-error "Nothing was decided yet"))
          ((memq (plist-get last :decision) '(create words))
           (user-error "\"%s\" is being made into a course; remove the course if it is not wanted"
                       (plist-get last :title)))
          (t (let ((card (cl-loop for (key value) on last by #'cddr
                                  unless (memq key '(:decision :time :focused :unfocused :interactions :opened))
                                  append (list key value))))
               (require 'horizon-tips)
               (horizon-tips--keep (list :id (plist-get card :id) :decision 'undone :time (float-time))
                                   (horizon-match--file "decided"))
               (horizon-match--record 'undone :id (plist-get card :id) :title (plist-get card :title))
               (when (eq (plist-get last :decision) 'later)
                 (let ((state (horizon-state)))
                   (setq horizon--state
                         (plist-put state :todo (remove (or (plist-get card :request) (plist-get card :title))
                                                        (plist-get state :todo))))
                   (horizon-save)))
               (horizon-match--set-queue (cons card (horizon-match-queue)))
               ;; It is in front again, not the card that followed it.
               (setq horizon-match--current nil horizon-match--clock nil)
               (horizon-matches))))))

;;;; What the agent looks around with

(defconst horizon-match--secret
  (concat "/\\.\\(?:ssh\\|gnupg\\|aws\\|kube\\|docker\\|password-store\\|mozilla\\|pki\\)\\(?:/\\|\\'\\)"
          "\\|credential\\|secret\\|token\\|passw\\|cookie\\|\\.pem\\'\\|\\.key\\'\\|\\.age\\'\\|\\.gpg\\'"
          "\\|id_\\(?:rsa\\|ed25519\\|ecdsa\\)\\|\\.netrc\\|\\.authinfo\\|\\.env\\(?:\\.\\|\\'\\)\\|sops\\|keyring\\|wallet"
          "\\|[/._-]auth\\(?:[._-]\\|\\'\\)\\|oauth\\|api[-_]?key\\|private\\|\\.kdbx\\'\\|bitwarden\\|1password"
          "\\|_history\\'\\|atuin\\|cachix\\|rclone\\|restic\\|tailscale\\|wireguard\\|openvpn\\|\\.npmrc\\|\\.pypirc"
          "\\|/gh/hosts\\.yml\\|/nix/nix\\.conf\\|/\\.config/\\(?:gcloud\\|op\\|rbw\\|pass\\)\\(?:/\\|\\'\\)")
  "What the name of a file has that the agent is never shown.")

(defconst horizon-match--secret-words
  (concat "-----BEGIN [A-Z ]*PRIVATE KEY\\|\\bgh[pousr]_[A-Za-z0-9]\\{20,\\}\\|\\bsk-[A-Za-z0-9_-]\\{20,\\}"
          "\\|\\bAKIA[0-9A-Z]\\{16\\}\\|\\bxox[abps]-[A-Za-z0-9-]\\{10,\\}"
          "\\|\\(?:passw\\(?:or\\)?d\\|secret\\|token\\|api[-_]?key\\)[\"' \t]*[:=][\"' \t]*[^ \t\n\"']\\{8,\\}")
  "What a text has that the agent is never shown, whatever its file is called.")

(defun horizon-match--path (path)
  "PATH as the agent may look at it: (FILE) or (nil . WHY-NOT)."
  (let* ((file (and (stringp path) (not (string-blank-p path)) (expand-file-name (string-trim path) "~")))
         (true (and file (not (file-remote-p file)) (file-exists-p file) (file-truename file)))
         (home (file-name-as-directory (file-truename "~"))))
    (cond ((null file) (cons nil "Name a file or a directory under the home directory."))
          ((file-remote-p file) (cons nil "Only what is on this machine."))
          ((null true) (cons nil (format "There is no %s." (abbreviate-file-name file))))
          ((not (string-prefix-p home (file-name-as-directory true))) (cons nil "Only under the home directory."))
          ((let ((case-fold-search t)) (string-match-p horizon-match--secret true))
           (cons nil "That may hold something secret; it is not shown."))
          (t (list true)))))

(defun horizon-match-tool-directory (path)
  "What the agent is told lies in the directory PATH."
  (pcase (horizon-match--path path)
    (`(nil . ,why) why)
    (`(,directory)
     (if (not (file-directory-p directory)) "That is a file; read it with read_file."
       (let* ((case-fold-search t)
              (entries (seq-remove (lambda (entry) (string-match-p horizon-match--secret (car entry)))
                                   (directory-files-and-attributes directory nil "\\`[^.]\\|\\`\\.[^.]" t)))
              (entries (sort entries (lambda (a b) (time-less-p (file-attribute-modification-time (cdr b))
                                                                 (file-attribute-modification-time (cdr a)))))))
         (concat (format "%s: %d entries, the newest first (name, kind, size, changed):\n"
                         (abbreviate-file-name directory) (length entries))
                 (mapconcat (lambda (entry)
                              (format "%s | %s | %s | %s" (car entry)
                                      (if (eq t (file-attribute-type (cdr entry))) "directory" "file")
                                      (file-size-human-readable (file-attribute-size (cdr entry)))
                                      (format-time-string "%F" (file-attribute-modification-time (cdr entry)))))
                            (seq-take entries 120) "\n")))))))

(defun horizon-match-tool-file (path &optional from)
  "What the agent is told the file PATH says, 6000 characters from FROM."
  (pcase (horizon-match--path path)
    (`(nil . ,why) why)
    (`(,file)
     (cond ((file-directory-p file) "That is a directory; look into it with look_directory.")
           (t (let ((from (max 0 (if (numberp from) (truncate from) 0)))
                    (size (file-attribute-size (file-attributes file))))
                (with-temp-buffer
                  (insert-file-contents file nil from (min size (+ from 6000)))
                  (cond
                   ((save-excursion (search-forward "\0" nil t)) "That is no text.")
                   ((let ((case-fold-search t)) (save-excursion (re-search-forward horizon-match--secret-words nil t)))
                    "That part holds what looks like a key or a password; it is not shown.")
                   (t (format "%s, bytes %d to %d of %d:\n%s" (abbreviate-file-name file) from
                            (min size (+ from 6000)) size (buffer-string)))))))))))

(defun horizon-match--git (directory &rest arguments)
  "What git says in DIRECTORY to ARGUMENTS, or nil when it fails.
At most 60000 characters of it."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory directory)))
      (when (eql 0 (ignore-errors (apply #'call-process "git" nil t nil arguments)))
        (buffer-substring (point-min) (min (point-max) 60000))))))

(defun horizon-match--projects ()
  "The directories of the projects Emacs knows, the last changed first."
  (let* ((known (delete-dups
                 (mapcar (lambda (path) (file-name-as-directory (expand-file-name path)))
                         (append (and (boundp 'projectile-known-projects) (copy-sequence projectile-known-projects))
                                 (and (fboundp 'project-known-project-roots)
                                      (ignore-errors (project-known-project-roots)))))))
         (known (seq-filter (lambda (path) (and (not (file-remote-p path)) (car (horizon-match--path path))
                                                (file-directory-p path)))
                            known))
         (changed (lambda (path)
                    (file-attribute-modification-time
                     (file-attributes (let ((head (expand-file-name ".git/HEAD" path)))
                                        (if (file-exists-p head) head path)))))))
    (seq-take (sort (mapcar (lambda (path) (cons path (funcall changed path))) known)
                    (lambda (a b) (time-less-p (cdr b) (cdr a))))
              40)))

(defun horizon-match-tool-projects ()
  "What the agent is told of the learner's projects."
  (let ((projects (horizon-match--projects)))
    (if (null projects) "Emacs knows no project here."
      (concat "The projects Emacs knows, the last changed first (directory, last change). Look closer with `project'.\n"
              (mapconcat (lambda (project)
                           (format "%s | %s" (abbreviate-file-name (car project)) (format-time-string "%F" (cdr project))))
                         projects "\n")))))

(defun horizon-match-tool-project (path)
  "What the agent is told of the project in PATH."
  (pcase (horizon-match--path path)
    (`(nil . ,why) why)
    (`(,directory)
     (if (not (file-directory-p directory)) "That is no directory."
       (let* ((files (split-string (or (horizon-match--git directory "ls-files") "") "\n" t))
              (kinds (let (table)
                       (dolist (file files)
                         (when-let* ((extension (file-name-extension file)))
                           (cl-incf (alist-get (downcase extension) table 0 nil #'equal))))
                       (seq-take (sort table (lambda (a b) (> (cdr a) (cdr b)))) 10)))
              (readme (car (directory-files directory t "\\`README" t)))
              (case-fold-search t))
         (string-join
          (delq nil
                (list (format "%s: %d files under version control." (abbreviate-file-name directory) (length files))
                      (when kinds
                        (concat "By ending: " (mapconcat (lambda (kind) (format "%s %d" (car kind) (cdr kind))) kinds ", ")))
                      (concat "At the top: "
                              (string-join (seq-take (seq-remove (lambda (name) (string-match-p horizon-match--secret name))
                                                                 (directory-files directory nil "\\`[^.]" t))
                                                     40)
                                           " "))
                      (when-let* ((log (horizon-match--git directory "log" "-12" "--format=%cs %s")))
                        (concat "The last commits:\n" (string-trim log)))
                      (when (and readme (file-regular-p readme))
                        (concat "Its README begins:\n"
                                (with-temp-buffer (insert-file-contents readme nil 0 1500) (buffer-string))))))
          "\n"))))))

(defun horizon-match-tool-usage ()
  "What the agent is told of how Emacs is used here."
  (cond ((fboundp '+usage-evidence)
         (let ((words (or (ignore-errors (+usage-evidence)) "")))
           (if (string-blank-p words) "Nothing was counted yet."
             (concat "What this learner does in Emacs, counted on this machine: commands with how often and by which keys, then the order they work in.\n"
                     (truncate-string-to-width words 9000 nil nil "\n… (cut)")))))
        (t (concat "No count of commands is kept here. The last commands typed by name, the newest first:\n"
                   (mapconcat (lambda (entry) (format "%s" (car-safe entry)))
                              (seq-take (bound-and-true-p command-history) 60) " ")))))

(defun horizon-match-tool-packages (&optional filter)
  "What the agent is told of the packages of this Emacs; FILTER is a word to find."
  (let* ((names (delete-dups
                 (sort (append (mapcar (lambda (entry) (symbol-name (car entry))) (bound-and-true-p package-alist))
                               (and (boundp 'straight--recipe-cache) (hash-table-p straight--recipe-cache)
                                    (hash-table-keys straight--recipe-cache))
                               (mapcar #'symbol-name features))
                       #'string<)))
         (filter (and (stringp filter) (not (string-blank-p filter)) (downcase (string-trim filter))))
         (names (if filter (seq-filter (lambda (name) (string-search filter name)) names) names)))
    (if (null names) "No package or loaded library has that in its name."
      (format "%d packages and loaded libraries%s:\n%s" (length names)
              (if (> (length names) 500) ", the first 500 (give a word to narrow)" "")
              (string-join (seq-take names 500) " ")))))

(defun horizon-match-tool-recent ()
  "What the agent is told of the files the learner had open lately."
  (let* ((case-fold-search t)
         (files (seq-remove (lambda (file) (or (file-remote-p file) (string-match-p horizon-match--secret file)))
                            (bound-and-true-p recentf-list)))
         (kinds (let (table)
                  (dolist (file files)
                    (cl-incf (alist-get (downcase (or (file-name-extension file) "none")) table 0 nil #'equal)))
                  (seq-take (sort table (lambda (a b) (> (cdr a) (cdr b)))) 12))))
    (if (null files) "Emacs keeps no list of recent files here."
      (concat (format "%d files Emacs remembers. By ending: %s.\nThe last 60, the newest first:\n" (length files)
                      (mapconcat (lambda (kind) (format "%s %d" (car kind) (cdr kind))) kinds ", "))
              (mapconcat #'abbreviate-file-name (seq-take files 60) "\n")))))

(defun horizon-match-tool-shell ()
  "What the agent is told of the commands the learner runs in the shell.
Only the names of the programs are told, never what was given to them."
  (let ((file (seq-find #'file-readable-p
                        (delq nil (list (getenv "HISTFILE") (expand-file-name "~/.zsh_history")
                                        (expand-file-name "~/.bash_history")))))
        (table (make-hash-table :test #'equal)))
    (if (null file) "No history of the shell was found."
      (with-temp-buffer
        (let* ((size (file-attribute-size (file-attributes file)))
               (coding-system-for-read 'utf-8))
          (insert-file-contents file nil (max 0 (- size 600000)) size))
        (goto-char (point-min))
        (while (not (eobp))
          (let* ((line (buffer-substring (point) (line-end-position)))
                 (line (if (string-match "\\`: [0-9]+:[0-9]+;" line) (substring line (match-end 0)) line))
                 (words (seq-remove (lambda (word) (or (string-match-p "=" word) (member word '("sudo" "time" "command" "exec"))))
                                    (split-string line "[ \t]+" t)))
                 (program (and words (file-name-nondirectory (car words)))))
            (when (and program (string-match-p "\\`[A-Za-z][A-Za-z0-9._+-]*\\'" program))
              (cl-incf (gethash (if (and (member program '("git" "nix" "systemctl" "docker" "cargo" "npm" "kubectl" "gh" "just" "make"))
                                         (cadr words) (string-match-p "\\`[a-z][a-z-]*\\'" (cadr words)))
                                    (concat program " " (cadr words))
                                  program)
                                table 0))))
          (forward-line 1))
        (let (rows)
          (maphash (lambda (program count) (push (cons program count) rows)) table)
          (concat "Programs run in the shell, by how often (names only):\n"
                  (mapconcat (lambda (row) (format "%d %s" (cdr row) (car row)))
                             (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) 70)
                             "\n")))))))

(defun horizon-match--host (url)
  "The site URL is on, without what follows it."
  (and (stringp url) (string-match "\\`[a-z]+://\\(?:www\\.\\)?\\([^/:?#]+\\)" url) (match-string 1 url)))

(defun horizon-match-tool-browser ()
  "What the agent is told of what the learner reads in the browser.
Titles of pages and the sites they are on; never an address in full."
  (if (not (fboundp '+firefox-history)) "Nothing of the browser can be read here."
    (let* ((history (ignore-errors (+firefox-history)))
           (sites (let ((table (make-hash-table :test #'equal)) rows)
                    (dolist (row history)
                      (when-let* ((host (horizon-match--host (nth 1 row))))
                        (cl-incf (gethash host table 0) (or (nth 3 row) 1))))
                    (maphash (lambda (host visits) (push (cons host visits) rows)) table)
                    (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) 40)))
           (titles (lambda (rows count)
                     (mapconcat (lambda (row)
                                  (format "- %s (%s)" (truncate-string-to-width (format "%s" (car row)) 90 nil nil "…")
                                          (or (horizon-match--host (nth 1 row)) "?")))
                                (seq-take rows count) "\n"))))
      (if (and (null history) (not (fboundp '+firefox-bookmarks))) "The browser's history could not be read."
        (string-join
         (delq nil
               (list (when sites
                       (concat "Sites by visits: "
                               (mapconcat (lambda (site) (format "%s %d" (car site) (cdr site))) sites ", ")))
                     (when history (concat "The pages visited last:\n" (funcall titles history 50)))
                     (when-let* ((tabs (and (fboundp '+firefox-tabs) (ignore-errors (+firefox-tabs)))))
                       (concat "Open tabs:\n" (funcall titles tabs 40)))
                     (when-let* ((marks (and (fboundp '+firefox-bookmarks) (ignore-errors (+firefox-bookmarks)))))
                       (concat "Bookmarks, the last changed first:\n" (funcall titles marks 50)))))
         "\n\n")))))

(defun horizon-match-tool-prompts ()
  "What the agent is told the learner asked models about lately: the first lines."
  (let* ((directory (bound-and-true-p familiar-history-directory))
         (files (and directory (file-directory-p directory)
                     (seq-take (nreverse (directory-files directory t "\\`[0-9]+-[0-9]+\\.org\\'")) 2)))
         titles)
    (dolist (file files)
      (with-temp-buffer
        (let ((size (file-attribute-size (file-attributes file))))
          (insert-file-contents file nil (max 0 (- size 400000)) size))
        (goto-char (point-max))
        (while (and (< (length titles) 120) (re-search-backward "^\\*+ \\(.+\\)$" nil t))
          (push (match-string 1) titles))))
    (if (null titles) "No history of prompts is kept here."
      (concat "The first line of what the learner asked models from Emacs lately, the newest last:\n"
              (mapconcat (lambda (title) (concat "- " title)) (last titles 120) "\n")))))

(defun horizon-match-tool-machine ()
  "What the agent is told of the machine this runs on."
  (let ((first (lambda (file pattern)
                 (when (file-readable-p file)
                   (with-temp-buffer
                     (insert-file-contents file)
                     (when (re-search-forward pattern nil t) (string-trim (match-string 1))))))))
    (string-join
     (delq nil
           (list (format "System: %s%s." system-type
                         (if-let* ((name (funcall first "/etc/os-release" "^PRETTY_NAME=\"?\\([^\"\n]+\\)")))
                             (format ", %s" name) ""))
                 (when-let* ((cpu (funcall first "/proc/cpuinfo" "^model name[ \t]*:[ \t]*\\(.+\\)")))
                   (format "Processor: %s, %d threads." cpu (num-processors)))
                 (when-let* ((memory (funcall first "/proc/meminfo" "^MemTotal:[ \t]*\\([0-9]+\\)")))
                   (format "Memory: %d GB." (round (/ (string-to-number memory) 1048576.0))))
                 (when (display-graphic-p)
                   (format "Display: %d by %d pixels, %s%s." (display-pixel-width) (display-pixel-height)
                           (or window-system "")
                           (if-let* ((desktop (getenv "XDG_CURRENT_DESKTOP"))) (format ", desktop %s" desktop) "")))
                 (when (file-directory-p "/sys/class/power_supply/BAT0") "It has a battery: a laptop.")
                 (format "Shell: %s." (file-name-nondirectory (or (getenv "SHELL") shell-file-name)))))
     "\n")))

(defun horizon-match-tool-learner ()
  "What the agent is told of the learner in Horizon."
  (require 'horizon-views)
  (let* ((courses (horizon-courses))
         (concepts (horizon-views-concepts))
         (count (lambda (state) (cl-count state concepts :key (lambda (concept) (plist-get concept :state))))))
    (string-join
     (delq nil
           (list (if (null courses) "The learner has no course yet."
                   (concat "Their courses (title, topic, lessons done of all):\n"
                           (mapconcat (lambda (course)
                                        (let ((progress (horizon-course-progress course)))
                                          (format "- %s | %s | %d of %d" (plist-get course :title)
                                                  (or (plist-get course :topic) "") (car progress) (cdr progress))))
                                      courses "\n")))
                 (format "Concepts: %d learned, %d due for review, %d that can come next, %d later."
                         (funcall count 'learned) (funcall count 'due) (funcall count 'next) (funcall count 'later))
                 (when-let* ((todo (plist-get (horizon-state) :todo)))
                   (concat "What they noted to learn later:\n" (mapconcat (lambda (topic) (concat "- " topic)) todo "\n")))
                 (when-let* ((wishes (horizon-pref :wishes))) (format "How every lesson should be for them: %s" wishes))
                 (when-let* ((notes (ignore-errors (require 'horizon-notebook) (horizon-notebook-notes))))
                   (concat "What Horizon remembers about them:\n"
                           (mapconcat (lambda (note) (format "- %s" note)) (last notes 40) "\n")))))
     "\n\n")))

(defun horizon-match-tool-wishes ()
  "What the agent is told the learner asked of the cards."
  (string-join
   (list (format "Standing instructions for the cards: %s" (or (horizon-pref :match-wishes) "none"))
         (format "For now only: %s" (or horizon-match--wish-now "nothing"))
         (format "The filter they set: %s" (or (horizon-match--filter-words) "none"))
         (format "Cards waiting: %d, of them %d pass the filter."
                 (length (horizon-match-queue)) (length (horizon-match-deck))))
   "\n"))

(defun horizon-match-tool-queue ()
  "What the agent is told waits."
  (let ((queue (horizon-match-queue)))
    (if (null queue) "No card waits."
      (concat "The cards that wait, in their order (id | title | categories | difficulty | hours | by):\n"
              (mapconcat (lambda (card)
                           (format "%s | %s | %s | %s | %s | %s" (plist-get card :id) (plist-get card :title)
                                   (string-join (plist-get card :categories) ", ")
                                   (or (plist-get card :difficulty) "?") (or (plist-get card :hours) "?")
                                   (plist-get card :by)))
                         queue "\n")))))

(defun horizon-match-tool-timeline (&optional count)
  "What the agent is told happened with the cards: the last COUNT events."
  (let* ((events (horizon-match-events))
         (decided (horizon-match-decided))
         (by (let (table)
               (dolist (card decided)
                 (dolist (category (plist-get card :categories))
                   (let ((cell (or (assoc category table) (car (push (list category 0 0) table)))))
                     (if (eq (plist-get card :decision) 'no) (cl-incf (nth 2 cell)) (cl-incf (nth 1 cell))))))
               table)))
    (if (null events) "Nothing happened with the cards yet."
      (concat
       (format "%d cards decided. By category (wanted, not wanted): %s.\n" (length decided)
               (mapconcat (lambda (cell) (format "%s %d/%d" (car cell) (nth 1 cell) (nth 2 cell))) by ", "))
       "What happened, the newest last. A long look, the card opened, a question: interest, whatever was decided. A second or two before a no: the title alone decided.\n"
       (mapconcat
        (lambda (event)
          (concat (format-time-string "%F %R" (plist-get event :time)) " " (format "%s" (plist-get event :what))
                  (cl-loop for (key value) on event by #'cddr
                           unless (or (memq key '(:time :what)) (null value))
                           concat (format " %s=%s" (substring (symbol-name key) 1)
                                          (if (listp value) (string-join (mapcar (lambda (v) (format "%s" v)) value) ",")
                                            value)))))
        (last events (if (and (integerp count) (> count 0)) (min count 300) 80)) "\n")))))

(defun horizon-match-tool-add (json)
  "Take the card JSON from the agent, if it holds; what it is told."
  (pcase (horizon-match--made (format "%s" json))
    (`(nil . ,wrong) (concat "Not taken. " wrong))
    (`(,card) (horizon-match--set-queue (append (horizon-match-queue) (list card)))
              (horizon-match--record 'added :id (plist-get card :id) :title (plist-get card :title))
              (format "Taken as \"%s\"; %d cards wait." (plist-get card :id) (length (horizon-match-queue))))))

(defun horizon-match-tool-replace (id json)
  "Put the card JSON in the place of the card ID; what the agent is told."
  (let ((old (cl-find id (horizon-match-queue) :key (lambda (card) (plist-get card :id)) :test #'equal)))
    (if (null old) (format "No card \"%s\" waits (see matches_queue)." id)
      (pcase (horizon-match--made (format "%s" json) id)
        (`(nil . ,wrong) (concat "Not taken. " wrong))
        (`(,card) (horizon-match--set-queue (cl-substitute card old (horizon-match-queue)))
                  (horizon-match--record 'replaced :id id :title (plist-get card :title))
                  (when (equal id horizon-match--current) (setq horizon-match--current (plist-get card :id)))
                  "Replaced.")))))

(defun horizon-match-tool-drop (id &optional why)
  "Take the card ID out of the queue, for WHY; what the agent is told."
  (let ((old (cl-find id (horizon-match-queue) :key (lambda (card) (plist-get card :id)) :test #'equal)))
    (cond ((null old) (format "No card \"%s\" waits." id))
          ((equal id horizon-match--current) "That card is in front of the learner right now; it stays.")
          (t (horizon-match--set-queue (remove old (horizon-match-queue)))
             (horizon-match--record 'dropped :id id :title (plist-get old :title) :why why)
             "Dropped."))))

(defun horizon-match-tool-order (ids)
  "Put the cards named in IDS (commas between) first, in that order."
  (let* ((ids (split-string (format "%s" ids) "[, \n]+" t))
         (queue (horizon-match-queue))
         (front (cl-find horizon-match--current queue :key (lambda (card) (plist-get card :id)) :test #'equal))
         (named (delq nil (mapcar (lambda (id) (cl-find id queue :key (lambda (card) (plist-get card :id)) :test #'equal))
                                  ids)))
         (rest (cl-set-difference queue named)))
    (if (null named) "None of these waits (see matches_queue)."
      ;; What is in front of the learner stays in front.
      (horizon-match--set-queue
       (append (and front (list front)) (remove front named) (remove front (seq-filter (lambda (c) (memq c rest)) queue))))
      (format "Ordered; %d named cards come first." (length named)))))

(defun horizon-match--tools ()
  "The tools of the agent that keeps the cards."
  (when (and (require 'gptel nil t) (fboundp 'gptel-make-tool))
    (require 'horizon-tips)
    (let ((make (lambda (name function description &rest arguments)
                  (gptel-make-tool :name name :category "horizon" :function function
                                   :description description :args arguments))))
      (append
       (seq-filter (lambda (tool) (member (gptel-tool-name tool) '("horizon_numbers" "horizon_log")))
                   (horizon-insight-tools))
       (list
        (funcall make "learner" #'horizon-match-tool-learner
                 "The learner in Horizon: courses and how far, concepts, what they noted to learn later, what Horizon remembers about them")
        (funcall make "emacs_setup" #'horizon-tips-tool-emacs
                 "The Emacs this runs in: version, Doom modules, what of Horizon's companions is loaded")
        (funcall make "emacs_usage" #'horizon-match-tool-usage
                 "How the learner uses Emacs: commands by how often and by which keys, and the order they work in")
        (funcall make "emacs_packages" #'horizon-match-tool-packages
                 "The packages and loaded libraries of this Emacs, by name"
                 '(:name "filter" :type string :optional t :description "A word the names must have"))
        (funcall make "browser" #'horizon-match-tool-browser
                 "What the learner reads in the browser: sites by visits, titles of the pages visited last, open tabs, bookmarks")
        (funcall make "prompts" #'horizon-match-tool-prompts
                 "What the learner asked models from Emacs lately: the first line of each prompt")
        (funcall make "machine" #'horizon-match-tool-machine
                 "The machine: system, processor, memory, display, desktop, shell")
        (funcall make "projects" #'horizon-match-tool-projects
                 "The learner's projects as Emacs knows them, the last changed first")
        (funcall make "project" #'horizon-match-tool-project
                 "One project closely: languages, what lies at its top, the last commits, how its README begins"
                 '(:name "path" :type string :description "Its directory"))
        (funcall make "recent_files" #'horizon-match-tool-recent
                 "The files the learner had open lately, and of which kinds")
        (funcall make "shell_commands" #'horizon-match-tool-shell
                 "The programs the learner runs in the shell, by how often (names only)")
        (funcall make "look_directory" #'horizon-match-tool-directory
                 "What lies in a directory under the home directory: the dotfiles, notes, anything. What may hold secrets is left out"
                 '(:name "path" :type string :description "The directory, ~ for home"))
        (funcall make "read_file" #'horizon-match-tool-file
                 "6000 characters of a text file under the home directory. What may hold secrets is refused"
                 '(:name "path" :type string :description "The file")
                 '(:name "from" :type integer :optional t :description "The byte to begin at; default 0"))
        (funcall make "matches_wishes" #'horizon-match-tool-wishes
                 "What the learner asked of the cards: standing instructions, for now only, the filter")
        (funcall make "matches_queue" #'horizon-match-tool-queue "The cards that wait, in their order")
        (funcall make "matches_timeline" #'horizon-match-tool-timeline
                 "What happened with the cards: shown, looked at for how long, opened, asked about, decided how"
                 '(:name "count" :type integer :optional t :description "How many of the last events; default 80"))
        (funcall make "match_add" #'horizon-match-tool-add
                 "Add a card at the end of the queue; refused with what is wrong until it holds"
                 '(:name "json" :type string :description "The card as one JSON object"))
        (funcall make "match_replace" #'horizon-match-tool-replace
                 "Put a better card in the place of one that waits"
                 '(:name "id" :type string :description "The id of the card that waits")
                 '(:name "json" :type string :description "The new card as one JSON object"))
        (funcall make "match_drop" #'horizon-match-tool-drop
                 "Take a card out of the queue: it went stale, or what was decided speaks against it"
                 '(:name "id" :type string :description "Its id")
                 '(:name "why" :type string :optional t :description "Why, in a few words"))
        (funcall make "matches_order" #'horizon-match-tool-order
                 "Put cards first, in the order given; the others follow as they were"
                 '(:name "ids" :type string :description "Ids, commas between")))))))

(defun horizon-match--system ()
  "What the agent that keeps the cards is told once."
  (require 'horizon-author)
  (concat
   "You find courses that could suit one learner in Horizon, a learning environment inside Emacs, and keep them as a queue of cards. The learner sees one card at a time and decides: no, later, create the course now. You do not answer in text: nobody reads it. You work with your tools, and end each turn with one short line.

# Look around first
Nobody told you who this learner is: find out. `learner' is what Horizon knows. Then hunt, as far as your curiosity goes, for what they do and what they miss: `emacs_usage' (what they use, and what they do the long way), `emacs_setup' and `emacs_packages' (what is installed and hardly used is a course waiting), `projects' and `project' (what they build, in which languages, what they added last), `recent_files', `shell_commands', `machine' (the hardware and the desktop they work on), `browser' (what they read) and `prompts' (what they ask models about), `look_directory' and `read_file' (their configuration, their notes, whatever lies there). A gap between what they have and what they use, a tool beside the one they know, the theory under what they practise, the next step of a course they finished, something far away that fits how they think: all of these are cards.

# What was decided teaches you
`matches_timeline' is every card shown, how long it was looked at, whether it was opened or asked about, and what was decided. Read it at every turn. More of what was wanted, but not the same again; less of what got a quick no. `matches_wishes' is what they asked for in words and the filter they set: both hold.

# The queue
Keep six to ten cards waiting, the best first (`matches_order'), of several categories: never ten of one kind. Replace what you can now do better, drop what went stale. Never bring back what was decided.

# A card
One JSON object for `match_add':
{\"title\": the course's name, at most 60 characters,
 \"icon\": a name of the icon library (the tool tells you the names if yours is none), or one drawn: {\"frames\": [the inside of a 24 by 24 SVG picture, lines only], \"move\": \"wiggle\"},
 \"scene\": a small picture of what the course is about, as a part: {\"type\": \"drawing\", \"width\": 240, \"height\": 120, \"frames\": [two to four frames, so that it moves], \"hover\": [frames shown while the mouse is on it: what changes says something], \"text\": what it shows, \"info\": a sentence for the echo area}; or a part `scene',
 \"pitch\": one sentence that makes one want it, at most 160 characters, no exclamation mark,
 \"description\": 25 to 90 words on what the course is about and what one does in it,
 \"why\": why this learner sees it: what you found, concretely (\"you ran X 212 times and never Y\"); never flattery,
 \"request\": the words the course is made from when they say yes: topic, angle, what to build on, what to leave out; two to five sentences, written as the learner would ask,
 \"categories\": one to four, short and reused across cards,
 \"goals\": two to six, each what one can do afterwards,
 \"prerequisites\": what one should know before, \"uses\": what it is used for,
 \"related\": related concepts, \"general\": more general ones, \"special\": more special ones,
 \"inspirations\": people, books, projects worth knowing here, \"facts\": one or two curious, true facts,
 \"difficulty\": 1 to 5 for this learner, \"hours\": the whole course, \"lessons\": how many}
A drawing uses flat colours that read on a dark and on a light background, no background rectangle, currentColor for lines.

"
   (horizon-ui-catalog '(figure))))

;;;; The agent

(defvar horizon-match--session nil "The agent's conversation, while there is one.")
(defvar horizon-match--offer nil "The tools offered to it.")
(defvar horizon-match--session-turns 0 "How many turns the conversation had.")
(defvar horizon-match--busy nil "While the agent works on the cards: (SINCE . REASON).")
(defvar horizon-match--turns nil "(DAY . HOW-MANY turns the agent took by itself that day).")

(defun horizon-match--end-session ()
  "End the agent's conversation; the next turn begins a new one."
  (when (and horizon-match--session (fboundp 'familiar-agent-stop))
    (ignore-errors (familiar-agent-stop horizon-match--session)))
  (when (and horizon-match--offer (fboundp 'familiar-agent-tools-withdraw))
    (ignore-errors (familiar-agent-tools-withdraw horizon-match--offer)))
  (setq horizon-match--session nil horizon-match--offer nil horizon-match--session-turns 0))

(defun horizon-match--agent (reason done)
  "Have the agent work on the cards for REASON.
DONE is called with non-nil if it went well.  The conversation is kept
from turn to turn; after twenty turns a new one begins."
  (unless (and (require 'familiar-agent nil t) (familiar-agent-available-p))
    (error "The agent backend of familiar is not available"))
  (when (or (>= horizon-match--session-turns 20)
            (and horizon-match--session (not (familiar-agent-live-p horizon-match--session))))
    (horizon-match--end-session))
  (let ((first (null horizon-match--session))
        (started (float-time)))
    (when first
      (let* ((tools (or (horizon-match--tools) (error "The tools of the cards need gptel")))
             (offer (progn (require 'familiar-agent-tools) (familiar-agent-tools-offer tools :confirm nil))))
        (setq horizon-match--offer offer
              horizon-match--session
              (familiar-agent-start
               :model (format "%s" (horizon-model-id)) :effort horizon-effort
               :system (horizon-match--system) :owner 'horizon-match
               :directory horizon-state-directory
               :options (append (familiar-agent-tools-options familiar-agent-transport offer)
                                (list :allowed-tools (familiar-agent-tools-names offer)
                                      :persist nil :name "Horizon: matches"))))))
    (cl-incf horizon-match--session-turns)
    (familiar-agent-prompt
     horizon-match--session
     (concat (format "Work on the cards now: %s.\n\n" reason)
             (horizon-match-tool-wishes) "\n\n"
             (if first "This is your first turn: look around widely before you add anything."
               "Read matches_timeline for what happened since your last turn; look around again where it helps."))
     (lambda (event)
       (pcase (plist-get event :type)
         ('done
          (let ((tokens (plist-get event :tokens)))
            (horizon-log :what 'request :purpose "matches" :ok (not (plist-get event :cancelled))
                         :model (or (plist-get event :model) (horizon-model-id))
                         :seconds (or (plist-get event :seconds) (- (float-time) started))
                         :input (plist-get tokens :input) :output (plist-get tokens :output)
                         :cached (plist-get tokens :cached) :equivalent (plist-get event :equivalent)))
          (funcall done (not (plist-get event :cancelled))))
         ('error (horizon-match--end-session) (funcall done nil)))))))

(defvar horizon-match-agent-function #'horizon-match--agent
  "What has the agent work on the cards: called with REASON and DONE.
DONE is called with non-nil when the turn ended well.")

(defun horizon-match--redraw ()
  "Draw the cards again, if they are what is shown."
  (when-let* ((buffer (get-buffer (bound-and-true-p horizon-home-buffer)))
              ((eq (buffer-local-value 'horizon--overview buffer) #'horizon-matches)))
    (horizon-matches)))

(defun horizon-match-think (reason &optional asked)
  "Have the agent work on the cards for REASON.
ASKED says that the learner asked for it: then the turns of the day are
not counted."
  (let ((day (horizon-day)))
    (unless (equal (car horizon-match--turns) day) (setq horizon-match--turns (cons day 0)))
    (cond (horizon-match--busy (when asked (message "Horizon: the cards are being worked on already")))
          ;; A batch Emacs asks the model for nothing by itself.
          ((and noninteractive (eq horizon-match-agent-function #'horizon-match--agent)) nil)
          ((and (not asked) (>= (cdr horizon-match--turns) horizon-match-turns-a-day)) nil)
          (t (unless asked (cl-incf (cdr horizon-match--turns)))
             (setq horizon-match--busy (cons (float-time) reason) horizon-match--since-turn 0)
             (let ((before (length (horizon-match-queue))))
               (condition-case err
                   (funcall horizon-match-agent-function reason
                            (lambda (ok)
                              (setq horizon-match--busy nil)
                              (horizon-match--record 'agent :reason reason :ok (and ok t)
                                                     :cards (- (length (horizon-match-queue)) before))
                              (run-at-time 0 nil #'horizon-match--redraw)))
                 (error (setq horizon-match--busy nil)
                        (message "Horizon: the cards are not worked on: %s" (error-message-string err)))))))))

;;;; The card

(defun horizon-match--list (title items)
  "A heading TITLE and ITEMS as a list, or nothing when there are none."
  (when items
    `((:type heading :props (:level 3 :text ,title))
      (:type text :props (:text ,(mapconcat (lambda (item) (concat "- " item)) items "\n"))))))

(defun horizon-match--badges (title items tone about)
  "A heading TITLE and ITEMS as badges of TONE one can click, ABOUT says what for."
  (when items
    `((:type heading :props (:level 3 :text ,title))
      (:type row
       :children ,(mapcar (lambda (item)
                            `(:type badge :props (:text ,item :tone ,tone :action (emit toward ,item)
                                                  :info ,(format "%s: %s. A click asks for cards toward it." about item))))
                          items)))))

(defun horizon-match--card (card position count)
  "The parts that show CARD, number POSITION of COUNT."
  (let* ((difficulty (plist-get card :difficulty))
         (scene (plist-get card :scene))
         (more "A click shows everything about it: goals, what you need before, what it is used for, what lies around it"))
    `((:type card
       :id "match-card"
       :props (:title ,(plist-get card :title) :tone note
               :icon (,@(or (plist-get card :icon) '(:name "compass")) :action (emit details) :does "more about it"))
       :children
       ((:type row
         :children
         (,@(mapcar (lambda (category)
                      `(:type badge :props (:text ,category :tone note :action (emit category ,category)
                                            :info ,(format "Category %s. A click shows only cards of it; again, all." category))))
                    (plist-get card :categories))
          ,@(when difficulty
              `((:type badge
                 :props (:text ,(concat (make-string difficulty ?●) (make-string (- 5 difficulty) ?○) " "
                                        (nth (1- difficulty) '("gentle" "easy going" "takes effort" "demanding" "hard")))
                         :tone plain :info ,(format "Difficulty for you: %d of 5" difficulty)))))
          ,@(when (plist-get card :hours)
              `((:type badge
                 :props (:text ,(concat (format "%s h" (plist-get card :hours))
                                        (if (plist-get card :lessons) (format " · %d lessons" (plist-get card :lessons)) ""))
                         :tone plain :info "About how long the whole course takes"))))
          (:type badge :props (:text ,(format "%d of %d" position count) :tone plain
                               :info "Which of the cards that wait this is"))))
      ,@(when scene
          (list (let ((node (copy-sequence scene)))
                  (plist-put node :id "match-scene")
                  (plist-put node :props
                             (append (list :action '(emit details) :does "more about it")
                                     (cl-loop for (key value) on (plist-get scene :props) by #'cddr
                                              unless (memq key '(:action :does)) append (list key value))))
                  node)))
      (:type text :props (:text ,(concat "*" (string-replace "*" "" (plist-get card :pitch)) "*")))
      (:type text :props (:text ,(plist-get card :description) :info ,more
                          :action (emit details) :does "more about it"))
      (:type text :props (:tone dim :text ,(concat "Why you see this: " (or (plist-get card :why) ""))
                          :info "What the agent found that speaks for this course"))))
      (:type row
       :children
       ((:type button :props (:label "✗ Not for me" :tone plain :action (emit no)
                              :info "The card goes to the left and does not come back (x); u takes it back"))
        (:type button :props (:label "★ Later" :tone plain :action (emit later)
                              :info "The card goes to the right, onto what you noted to learn later (s)"))
        (:type button :props (:label "✓ Create it now" :action (emit create)
                              :info "Makes the course from the card as it is (c)"))
        (:type button :props (:label "✎ In your words…" :tone plain :action (emit words)
                              :info "Change what the course is made from before it is made (o)"))
        (:type button :props (:label "? Ask" :tone plain :action (emit ask)
                              :info "Ask the tutor about this course; it is told everything on the card (a)"))
        (:type button :props (:label ,(if horizon-match--open "▴ Less" "▾ More about it") :tone plain
                              :action (emit details) :info ,(concat more " (d)")))))
      ,@(when horizon-match--open
          (append
           (horizon-match--list "What you can do afterwards" (plist-get card :goals))
           (horizon-match--list "What you should know before" (plist-get card :prerequisites))
           (horizon-match--list "What it is used for" (plist-get card :uses))
           (horizon-match--badges "Related" (plist-get card :related) 'note "A related concept")
           (horizon-match--badges "More general" (plist-get card :general) 'plain "A more general concept")
           (horizon-match--badges "More special" (plist-get card :special) 'example "A more special concept")
           (horizon-match--list "Worth knowing here" (plist-get card :inspirations))
           (when (plist-get card :facts)
             `((:type callout :props (:tone example :title "Curious"
                                      :text ,(string-join (plist-get card :facts) "\n\n")))))
           `((:type fold :props (:label "The words the course would be made from")
              :children ((:type text :props (:tone dim :text ,(or (plist-get card :request) "")))))))))))

(defun horizon-match--bar ()
  "What the keys do on the cards."
  (append
   (when (horizon-match-current)
     (list (list "x" "no" (lambda () (interactive) (horizon-match-emit 'no)) "not for me: the card goes to the left")
           (list "s" "later" (lambda () (interactive) (horizon-match-emit 'later)) "keep it for later: the card goes to the right")
           (list "c" "create" (lambda () (interactive) (horizon-match-emit 'create)) "make the course now")
           (list "o" "in your words" (lambda () (interactive) (horizon-match-emit 'words))
                 "change what the course is made from, then make it")
           (list "a" "ask" (lambda () (interactive) (horizon-match-emit 'ask)) "ask the tutor about this course")
           (list "d" "more" (lambda () (interactive) (horizon-match-emit 'details)) "everything about it, and back")))
   (list (list "u" "undo" #'horizon-match-undo "take the last decision back")
         (list "r" "find more" (lambda () (interactive) (horizon-match-emit 'more)) "have the agent look for more cards")
         (list "p" "filter" (lambda () (interactive) (horizon-match-emit 'filter)) "show only some categories, or easier, or shorter ones")
         (list "i" "instructions" (lambda () (interactive) (horizon-match-emit 'wishes)) "say what kind of courses you want to see")
         (list "q" "back" #'horizon "back to the home view"))))

(defun horizon-match-emit (name &rest arguments)
  "Do what the learner asked on the cards: NAME with ARGUMENTS."
  (pcase name
    ((or 'no 'later 'create 'words) (horizon-match-decide name))
    ('details (horizon-match--touch)
              (setq horizon-match--open (not horizon-match--open))
              (when horizon-match--open
                (horizon-match--record 'opened :id horizon-match--current))
              (horizon-matches)
              ;; What opened is below the card: bring it into sight; closed, the card again.
              (when-let* ((window (get-buffer-window horizon-home-buffer)))
                (with-current-buffer horizon-home-buffer
                  (save-excursion
                    (goto-char (point-min))
                    (when (and horizon-match--open (search-forward "Not for me" nil t))
                      (forward-line -6))
                    (set-window-start window (point))))))
    ('ask (let ((card (or (horizon-match-current) (user-error "No card is shown"))))
            (horizon-match--touch)
            (horizon-match--record 'asked :id (plist-get card :id) :title (plist-get card :title))
            (require 'horizon-ask)
            (horizon-ask (list :node "match-card" :title (plist-get card :title)
                               :info "a course suggested to you"
                               :text (concat "The learner looks at a card that suggests a course to them and asks about it before deciding. Everything on the card, shown or not:\n"
                                             (horizon-match--words card))))))
    ('more (horizon-match-think "the learner asked for more cards" t) (horizon-matches))
    ('toward (horizon-match--touch)
             (setq horizon-match--wish-now (format "more toward \"%s\"" (car arguments)))
             (horizon-match--record 'toward :id horizon-match--current :concept (car arguments))
             (horizon-match-think (format "the learner clicked the concept \"%s\" on a card: they want cards toward it"
                                          (car arguments))
                                  t)
             (horizon-matches))
    ('category (let* ((filter (horizon-match-filter))
                      (category (car arguments))
                      (only (equal (plist-get filter :categories) (list category))))
                 (horizon-match--touch)
                 (horizon-set-pref :match-filter (plist-put (copy-sequence filter) :categories
                                                            (unless only (list category))))
                 (horizon-save)
                 (horizon-match--record 'filter :filter (horizon-match--filter-words))
                 (horizon-matches)))
    ('filter (horizon-match-set-filter))
    ('no-filter (horizon-set-pref :match-filter nil) (horizon-save)
                (horizon-match--record 'filter :filter nil) (horizon-matches))
    ('wishes (horizon-match-set-wishes))
    ('wish-now (horizon-match-set-wishes t))
    ('timeline (horizon-match-timeline))
    ('undo (horizon-match-undo))
    ('matches (horizon-matches))
    (_ (require 'horizon-views) (apply #'horizon-views--emit name arguments))))

(defun horizon-match-set-filter ()
  "Choose which cards are shown: categories, how hard at most, how long at most."
  (interactive)
  (let* ((categories (delete-dups (cl-loop for card in (horizon-match-queue) append (copy-sequence (plist-get card :categories)))))
         (filter (horizon-match-filter))
         (chosen (completing-read-multiple
                  "Only these categories (commas between; empty: all): " categories nil nil
                  (string-join (plist-get filter :categories) ",")))
         (difficulty (read-string "Difficulty at most, 1 to 5 (empty: any): "
                                  (if-let* ((most (plist-get filter :difficulty))) (number-to-string most) "")))
         (hours (read-string "Hours at most (empty: any): "
                             (if-let* ((most (plist-get filter :hours))) (number-to-string most) "")))
         (number (lambda (words) (and (string-match-p "\\`[0-9.]+\\'" (string-trim words))
                                      (string-to-number words))))
         (new (append (when chosen (list :categories chosen))
                      (when-let* ((most (funcall number difficulty))) (list :difficulty (truncate most)))
                      (when-let* ((most (funcall number hours))) (list :hours most)))))
    (horizon-set-pref :match-filter new)
    (horizon-save)
    (horizon-match--record 'filter :filter (horizon-match--filter-words))
    (horizon-matches)))

(defun horizon-match-set-wishes (&optional now)
  "Say what kind of courses the cards should show; with NOW only until Emacs ends."
  (interactive "P")
  (require 'horizon-prompt)
  (let* ((before (if now horizon-match--wish-now (horizon-pref :match-wishes)))
         (words (string-trim (or (horizon-prompt-read
                                  (if now "What the cards should show for now (empty: nothing in particular): "
                                    "What the cards should show, always (empty: no instruction): ")
                                  before)
                                 "")))
         (words (unless (string-empty-p words) words)))
    (if now (setq horizon-match--wish-now words)
      (horizon-set-pref :match-wishes words)
      (horizon-save))
    (horizon-match--record 'wishes :words words :kept (not now))
    (unless (equal words before)
      (horizon-match-think (if words (format "the learner gave instructions for the cards: %s" words)
                             "the learner took their instructions for the cards back")
                           t))
    (horizon-matches)))

;;;###autoload
(defun horizon-matches ()
  "Show courses that could suit you, one card at a time."
  (interactive)
  (require 'horizon)
  (horizon-match--watch)
  (let* ((deck (horizon-match-deck))
         (queue (horizon-match-queue))
         (card (or (cl-find horizon-match--current deck :key (lambda (c) (plist-get c :id)) :test #'equal)
                   (car deck)))
         (position (1+ (or (cl-position card deck) 0)))
         ;; The same card drawn again stays where it was read.
         (same (and card (equal (plist-get card :id) horizon-match--current)))
         (filter (horizon-match--filter-words)))
    (horizon-match--now-showing card)
    (cond ((< (length deck) horizon-match-low)
           (horizon-match-think (format "only %d cards wait%s" (length deck) (if filter " that pass the filter" ""))))
          ;; Only what the map suggested waits: the agent has not looked around yet.
          ((not (cl-find 'agent queue :key (lambda (c) (plist-get c :by))))
           (horizon-match-think "the learner opened the cards, and none of yours waits yet")))
    (setq horizon-views--current #'horizon-matches)
    (horizon--show
     `(:type stack :props (:gap 1)
       :children
       (,(horizon-place-heading #'horizon-matches)
        ,@(cond
           (card (horizon-match--card card position (length deck)))
           (horizon-match--busy nil)
           (queue '((:type text :props (:text "No card passes the filter."))))
           (t '((:type text :props (:text "No card waits. An agent looks around for courses that could suit you: what you learn, what you use in Emacs and beside it, your projects. It needs the model; the cards are kept and are there without it afterwards.")))))
        ,@(when horizon-match--busy
            `((:type activity :props (:label "The agent works on the cards" :since ,(car horizon-match--busy) :usual 150
                                      :info ,(format "Why: %s. It looks around with its tools and adds, replaces and orders cards; you can go on meanwhile"
                                                     (cdr horizon-match--busy))))))
        (:type divider)
        ,@(when (or filter horizon-match--wish-now (horizon-pref :match-wishes))
            `((:type text
               :props (:tone dim
                       :text ,(string-join
                               (delq nil (list (and filter (format "Filter: %s." filter))
                                               (when-let* ((wishes (horizon-pref :match-wishes)))
                                                 (format "Your instructions: %s" wishes))
                                               (and horizon-match--wish-now
                                                    (format "For now: %s" horizon-match--wish-now))))
                               "\n")))))
        (:type row
         :children
         ((:type button :props (:label "Find more" :tone plain :action (emit more)
                                :info "Have the agent look around for more cards now (r)"))
          (:type button :props (:label "Filter…" :tone plain :action (emit filter)
                                :info "Only some categories, or easier, or shorter courses (p)"))
          ,@(when filter
              '((:type button :props (:label "All cards" :tone plain :action (emit no-filter) :info "Take the filter away"))))
          (:type button :props (:label "Instructions…" :tone plain :action (emit wishes)
                                :info "What kind of courses you want to see, kept (i)"))
          (:type button :props (:label "For now…" :tone plain :action (emit wish-now)
                                :info "What you want to see just now; forgotten when Emacs ends"))
          (:type button :props (:label "Timeline" :tone plain :action (emit timeline)
                                :info "Every card that was shown, how long you looked, what you decided"))
          (:type button :props (:label "Take back" :tone plain :action (emit undo)
                                :info "The last decision is undone; the card waits in front again (u)"))))
        ;; A tip about the cards stands under them, not between the learner and the card.
        ,@(when-let* ((tip (progn (require 'horizon-tips) (horizon-tips-node 'matches)))) (list tip))))
     (list :emit #'horizon-match-emit :bar #'horizon-match--bar :menu #'horizon-ask-menu)
     same)
    (with-current-buffer horizon-home-buffer
      (setq-local horizon--home-shown nil horizon--overview #'horizon-matches))
    ;; The view is there now: how it is in sight counts from here.
    (when horizon-match--clock
      (setf (nth 0 horizon-match--clock) (float-time)
            (nth 1 horizon-match--clock) (horizon-match--in-sight)))))

;;;; The timeline

(defun horizon-match--seconds (seconds)
  "SECONDS in a few characters."
  (cond ((null seconds) "–")
        ((< seconds 90) (format "%d s" seconds))
        (t (format "%d min" (round (/ seconds 60.0))))))

;;;###autoload
(defun horizon-match-timeline ()
  "Show what happened with the cards: shown, looked at, decided."
  (interactive)
  (require 'horizon)
  (let* ((events (horizon-match-events))
         (decided (horizon-match-decided))
         (count (lambda (&rest decisions)
                  (cl-count-if (lambda (card) (memq (plist-get card :decision) decisions)) decided)))
         (looks (sort (mapcar (lambda (card) (+ (or (plist-get card :focused) 0) (or (plist-get card :unfocused) 0)))
                              decided)
                      #'<))
         (days (let (table)
                 (dolist (card decided)
                   (let* ((day (format-time-string "%m-%d" (plist-get card :time)))
                          (cell (or (assoc day table) (car (push (list day 0 0) table)))))
                     (if (eq (plist-get card :decision) 'no) (cl-incf (nth 2 cell)) (cl-incf (nth 1 cell)))))
                 (last (nreverse table) 14)))
         (words '((shown . "shown") (looked . "looked at") (decided . "decided") (opened . "opened")
                  (asked . "asked about") (undone . "taken back") (added . "added by the agent")
                  (replaced . "replaced by the agent") (dropped . "dropped by the agent")
                  (agent . "the agent worked") (filter . "filter set") (wishes . "instructions")
                  (toward . "asked for more toward"))))
    (setq horizon-views--current #'horizon-match-timeline)
    (horizon--show
     `(:type stack :props (:gap 1)
       :children
       ((:type heading :props (:text "Matches: what happened" :icon "hourglass"
                               :action (emit matches) :does "back to the cards"))
        ,@(if (null events)
              '((:type text :props (:tone dim :text "Nothing happened with the cards yet.")))
            `((:type row
               :children
               ((:type stat :props (:label "Decided" :value ,(length decided)
                                    :note ,(format "%d wait" (length (horizon-match-queue)))))
                (:type stat :props (:label "Wanted" :value ,(funcall count 'later 'create 'words)
                                    :note ,(format "%d made at once, %d for later"
                                                   (funcall count 'create 'words) (funcall count 'later))))
                (:type stat :props (:label "Not for you" :value ,(funcall count 'no)))
                (:type stat :props (:label "A look, usually"
                                    :value ,(horizon-match--seconds (and looks (nth (/ (length looks) 2) looks)))
                                    :note "the middle of all cards"))))
              ,@(when days
                  `((:type chart :props (:title "Decided, by day" :kind bar :labels ,(mapcar #'car days)
                                         :series ((:name "wanted" :values ,(mapcar #'cadr days))
                                                  (:name "not wanted" :values ,(mapcar #'caddr days)))))))
              (:type table
               :props (:columns ("When" "What" "Card" "Looked" "More")
                       :rows ,(mapcar
                               (lambda (event)
                                 (list (format-time-string "%m-%d %R" (plist-get event :time))
                                       (concat (or (cdr (assq (plist-get event :what) words))
                                                   (format "%s" (plist-get event :what)))
                                               (if-let* ((decision (plist-get event :decision)))
                                                   (format ": %s" (pcase decision ('no "no") ('later "later")
                                                                    ('create "create") ('words "in own words")
                                                                    (_ decision)))
                                                 ""))
                                       (or (plist-get event :title) (plist-get event :id) "")
                                       (if (plist-get event :focused)
                                           (concat (horizon-match--seconds (plist-get event :focused))
                                                   (if (> (or (plist-get event :unfocused) 0) 0)
                                                       (format " + %s beside"
                                                               (horizon-match--seconds (plist-get event :unfocused)))
                                                     ""))
                                         "")
                                       (format "%s" (or (plist-get event :concept) (plist-get event :filter)
                                                        (plist-get event :words) (plist-get event :why)
                                                        (plist-get event :reason)
                                                        (and (plist-get event :opened) "opened") ""))))
                               (seq-take (reverse events) 150))))
              (:type text :props (:tone dim :text "Looked: with the cards in front, and beside other work. The agent reads all of this before it changes the cards. With strata, every state of the queue is in its record.")))))
        (:type row
         :children ((:type button :props (:label "Back to the cards" :action (emit matches))))))
     (list :emit #'horizon-match-emit
           :bar (lambda () (list (list "q" "back" #'horizon-matches "back to the cards")))
           :menu #'horizon-ask-menu))
    (with-current-buffer horizon-home-buffer
      (setq-local horizon--home-shown nil horizon--overview #'horizon-match-timeline))))

(with-eval-after-load 'horizon
  (define-key horizon-home-mode-map [wheel-left] #'horizon-match-swipe)
  (define-key horizon-home-mode-map [wheel-right] #'horizon-match-swipe))

(provide 'horizon-match)
;;; horizon-match.el ends here
