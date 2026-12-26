;;; horizon-views-test.el --- Tests for the overviews -*- lexical-binding: t; -*-

;;; Commentary:

;; Run: emacs -Q --batch -l horizon-views-test.el -f ert-run-tests-batch-and-exit
;; Everything in here is invented; no model is asked.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
;; The session tests bring the garden course and the fresh state.
(require 'horizon-session-test
         (expand-file-name "horizon-session-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'horizon)
(require 'horizon-views)

(defun horizon-views-test--course ()
  "The garden course with a second concept that builds on the first."
  (let ((course (horizon-test--course)))
    (plist-put course :concepts
               '((:id "sun" :name "Sun" :summary "Plants need light.")
                 (:id "water" :name "Water" :summary "How much and when." :needs ("sun"))))))

(defmacro horizon-views-test--with (&rest body)
  "Run BODY with the garden course written; `problems' collects what a shown tree had wrong."
  (declare (indent 0))
  `(horizon-test--with-state
     (let ((problems nil))
       (horizon-course-write (horizon-views-test--course))
       (cl-letf* ((set-tree (symbol-function 'horizon-ui-set-tree))
                  ((symbol-function 'horizon-ui-set-tree)
                   (lambda (tree) (setq problems (append problems (funcall set-tree tree))))))
         (unwind-protect (progn ,@body)
           (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer)))))))

(defun horizon-views-test--text ()
  (with-current-buffer horizon-home-buffer (buffer-substring-no-properties (point-min) (point-max))))

(defun horizon-views-test--state (id)
  (plist-get (cl-find id (horizon-views-concepts) :key (lambda (c) (plist-get c :id)) :test #'equal)
             :state))

(ert-deftest horizon/map-says-what-can-come-next ()
  (horizon-views-test--with
    ;; Nothing learned: what builds on nothing comes next, the rest later.
    (should (eq (horizon-views-test--state "sun") 'next))
    (should (eq (horizon-views-test--state "water") 'later))
    ;; The lesson on the sun is done: water can come.
    (let ((course (horizon-course "garden")))
      (puthash (horizon-lesson-key course (horizon-course-lesson course "light")) (float-time)
               (plist-get (horizon-state) :lessons)))
    (should (eq (horizon-views-test--state "sun") 'learned))
    (should (eq (horizon-views-test--state "water") 'next))
    (horizon-map)
    (should-not problems)
    (let ((text (horizon-views-test--text)))
      (should (string-match-p "Map of concepts" text))
      (should (string-match-p "learned: 1" text))
      (should (string-match-p "can come next: 1" text))
      ;; The concept that can come next is the one whose details are open.
      (should (string-match-p "How much and when" text))
      (should-not (string-match-p "Plants need light\\.\n" text))
      (should (string-match-p "builds on sun" text))
      (should (string-match-p "Suggest what to learn next" text)))))

(ert-deftest horizon/map-key-shows-and-hides-what-it-names ()
  "The counts over the map are its key: a click on one takes its concepts
off the map and puts them back, and the map follows the mouse on it."
  (horizon-views-test--with
    (let ((horizon-views--map-hidden nil))
      (cl-flet ((map () (let (found)
                          (horizon-ui-walk (buffer-local-value 'horizon-ui--tree (get-buffer horizon-home-buffer))
                                           (lambda (node) (when (eq (horizon-ui-type node) 'graph) (setq found node))))
                          found))
                (badge (id) (let (found)
                              (horizon-ui-walk (buffer-local-value 'horizon-ui--tree (get-buffer horizon-home-buffer))
                                               (lambda (node) (when (equal (horizon-ui-id node) id) (setq found node))))
                              found))
                (ids (graph) (mapcar (lambda (n) (plist-get n :id)) (horizon-ui-prop graph :nodes))))
        (horizon-map)
        (should-not problems)
        (should (equal '("sun" "water") (sort (ids (map)) #'string<)))
        ;; Each count can be clicked and says which concepts it means.
        (let ((next (badge "state-next")))
          (should (equal '(emit map-state next) (horizon-ui-prop next :action)))
          (should (string-match-p "Sun" (horizon-ui-prop next :info)))
          (should-not (horizon-ui-prop next :off)))
        ;; The map knows which of its nodes each count means.
        (should (equal '("sun") (plist-get (cl-find "state-next" (horizon-ui-prop (map) :spotlight)
                                                    :key (lambda (e) (plist-get e :part)) :test #'equal)
                                           :nodes)))
        ;; The count is a place that lights others: the view is drawn again
        ;; when the mouse comes to it, and the map lets the others fade.
        (with-current-buffer horizon-home-buffer
          (goto-char (point-min))
          (search-forward "can come next")
          (let ((place (get-text-property (point) 'horizon-ui-place)))
            (should (equal "state-next" (plist-get place :node)))
            (should (plist-get place :lights))
            (should (equal "Show only these" (car (car (plist-get place :menu)))))))
        ;; A click takes them off the map, the count stays and is hollow.
        (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit map-state later)))
        (should (equal '(later) horizon-views--map-hidden))
        (should (equal '("sun") (ids (map))))
        (should (horizon-ui-prop (badge "state-later") :off))
        (should (string-match-p "later: 1" (horizon-views-test--text)))
        (should-not (equal (horizon-ui-id (map)) "map"))
        ;; Only these, from its menu; then nothing is left when that goes too.
        (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit map-only later)))
        (should (equal '("water") (ids (map))))
        (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit map-state later)))
        (should-not (map))
        (should (string-match-p "Nothing on the map" (horizon-views-test--text)))
        (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit map-all)))
        (should (equal '("sun" "water") (sort (ids (map)) #'string<)))
        (should-not problems)))))

(ert-deftest horizon/mascot-only-when-wanted-and-of-ones-own ()
  (horizon-views-test--with
    ;; None unless wanted.
    (should-not (horizon-mascot-node 2))
    (horizon-set-pref :mascot t)
    ;; Nothing done yet: it waits, and says what is due.
    (should (eq 'waiting (horizon-mascot-mood)))
    (should (string-match-p "2 things are due" (horizon-mascot-words 'waiting 2)))
    (let* ((node (horizon-mascot-node 2))
           (checked (horizon-ui-check (copy-tree node))))
      ;; The sun that comes along is a drawing that passes its own check.
      (should-not (cdr checked))
      (should (= (* 4 (1+ (horizon-mascot-between)))
                 (length (horizon-ui-prop (car (horizon-ui-children (car checked))) :frames)))))
    (dolist (mood horizon-mascot-moods)
      (dolist (frame (horizon-mascot--sun mood)) (should-not (horizon-ui--drawing-problem frame))))
    ;; Still: one frame.
    (horizon-set-pref :mascot 'still)
    (should (= 1 (length (horizon-ui-prop (car (horizon-ui-children (horizon-mascot-node 0))) :frames))))
    ;; Days decide the mood.
    (cl-letf (((symbol-function 'horizon-active-days) (lambda () '("2026-03-01"))))
      (should (eq 'glad (horizon-mascot-mood "2026-03-01")))
      (should (eq 'waiting (horizon-mascot-mood "2026-03-02")))
      (should (eq 'asleep (horizon-mascot-mood "2026-03-09"))))
    ;; One of the learner's own: drawn by the model, checked, kept.
    (let* ((frame "<circle cx='70' cy='55' r='20' fill='#888'/>")
           (replies (list "{\"name\": \"Bad\", \"moods\": {\"glad\": [\"<script>x</script>\"], \"waiting\": [\"<circle\"]}}"
                          (format "{\"name\": \"Pip\", \"moods\": {\"glad\": [\"%s\", \"%s\"], \"waiting\": [\"%s\"], \"asleep\": [\"%s\"]}}"
                                  frame frame frame frame)))
           (horizon-author-function (lambda (_prompt _system callback) (funcall callback (pop replies) nil))))
      (horizon-mascot-make "a small owl")
      (should-not (horizon-pref :mascot-own))
      (horizon-mascot-make "a small owl")
      (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :name)))
      (horizon-set-pref :mascot t)
      (should (equal (list frame) (horizon-ui-prop (car (horizon-ui-children (horizon-mascot-node 0))) :frames)))
      (horizon-mascot-reset)
      (should-not (horizon-pref :mascot-own)))
    ;; On the home view it is there, and the view has nothing wrong.
    (let ((horizon-home-function #'horizon))
      (horizon)
      (should-not problems)
      (should (string-match-p "Nothing is due\\|due" (horizon-views-test--text))))))

(ert-deftest horizon/a-mascot-is-drawn-once-and-its-frames-say-what-moves ()
  "The figure comes as parts; a frame names parts and how they are moved.
What is shown are whole frames; the parts are kept for customizing."
  (horizon-views-test--with
    (let* ((body "<circle cx='70' cy='55' r='20' fill='#888'/>")
           (wing "<path d='M90 55 l14 6' stroke='#444'/>")
           (reply (lambda (moods)
                    (json-encode `((name . "Pip") (parts . ((body . ,body) (wing . ,wing))) (moods . ,moods)))))
           (good `((glad . [["body" "wing"] ["body translate(0 -3)" "wing rotate(-14 96 58)"]])
                   (waiting . [["body"]]) (asleep . [["body" "wing"]])))
           asked
           (replies (list (funcall reply `((glad . [["body" "tail"]]) (waiting . [["body"]]) (asleep . [["body"]])))
                          (funcall reply `((glad . [["body" "wing <b>"]]) (waiting . [["body"]]) (asleep . [["body"]])))
                          (funcall reply good)
                          (funcall reply good)))
           (horizon-author-function (lambda (prompt system callback)
                                      (push (cons prompt system) asked)
                                      (funcall callback (pop replies) nil))))
      ;; A part that is not there, and a move that is no transform: no mascot.
      (horizon-mascot-make "a small owl")
      (should-not (horizon-pref :mascot-own))
      (horizon-mascot-make "a small owl")
      (should-not (horizon-pref :mascot-own))
      (horizon-mascot-make "a small owl")
      (let ((own (horizon-pref :mascot-own)))
        (should (equal (list (concat body wing)
                             (concat "<g transform=\"translate(0 -3)\">" body "</g>"
                                     "<g transform=\"rotate(-14 96 58)\">" wing "</g>"))
                       (plist-get (plist-get own :moods) 'glad)))
        (should (equal (list body) (plist-get (plist-get own :moods) 'waiting)))
        (dolist (mood horizon-mascot-moods)
          (dolist (frame (plist-get (plist-get own :moods) mood))
            (should-not (horizon-ui--drawing-problem frame))))
        (should (equal '("body" "wing") (car (plist-get (plist-get own :made-of) 'glad))))
        (should (string-match-p "ONCE" (cdr (car asked))))
        ;; Customized, it is sent as it was drawn: each part once.
        (horizon-mascot-customize "a red wing" own)
        (let ((sent (car (car asked))))
          (should (string-match-p "\"parts\"" sent))
          (should-not (string-search "M90 55" sent (1+ (string-search "M90 55" sent))))
          (should (string-match-p "a red wing" sent)))))))

(ert-deftest horizon/mascots-come-with-horizon-and-are-worn-without-the-model ()
  "At least ten are there, drawn: every frame is a sound drawing, each can
be worn at once and customized like one of the learner's own."
  (horizon-views-test--with
    (let* ((library (horizon-mascot-library))
           asked
           (horizon-author-function (lambda (prompt _system callback)
                                      (push prompt asked)
                                      (funcall callback nil "not asked in this test"))))
      (should (>= (length library) 10))
      (should (= (length library) (length (delete-dups (mapcar (lambda (one) (plist-get one :name)) library)))))
      (dolist (one library)
        (should (stringp (plist-get one :wish)))
        (dolist (mood horizon-mascot-moods)
          (let ((frames (plist-get (plist-get one :moods) mood)))
            (should (<= 2 (length frames) 4))
            ;; It lives: its frames are not all the same.
            (should (> (length (delete-dups (copy-sequence frames))) 1))
            (dolist (frame frames) (should-not (horizon-ui--drawing-problem frame))))))
      ;; Worn without a request; among all there are, after the learner's own.
      (horizon-mascot-wear-library "Hoot")
      (should-not asked)
      (should (equal "Hoot" (plist-get (horizon-pref :mascot-own) :name)))
      (should (equal "Hoot" (plist-get (car (horizon-mascot-all)) :name)))
      (should (string-match-p "comes with Horizon, worn now" (horizon-mascot--line (car (horizon-mascot-all)))))
      ;; Another one worn: the first is not written among the learner's own.
      (horizon-mascot-wear-library "Boo")
      (should-not (horizon-mascot-kept))
      ;; The settings show them, and a click wears one.
      (horizon-settings)
      (should-not problems)
      (should (string-search (format "Mascots that come with Horizon (%d)" (length library)) (horizon-views-test--text)))
      ;; Asked for by its key, one chooses among those that come along only,
      ;; each in a line that says what it is.
      (let (offered)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt lines &rest _)
                     (setq offered lines)
                     (seq-find (lambda (line) (string-prefix-p "Hoot" line)) lines))))
          (call-interactively #'horizon-mascot-wear-library))
        (should (= (length offered) (length (horizon-mascot-library))))
        (should (cl-every (lambda (line) (string-search "comes with Horizon" line)) offered))
        (should (equal "Hoot" (plist-get (horizon-pref :mascot-own) :name))))
      (horizon-views--emit 'mascot-wear-library "Pip")
      (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :name)))
      ;; Customized, it is sent in parts.
      (horizon-mascot-customize "a green scarf" (horizon-pref :mascot-own))
      (should (string-match-p "\"parts\"" (car asked))))))

(ert-deftest horizon/how-many-lessons-at-a-time-is-chosen-in-the-settings ()
  (horizon-views-test--with
    (let ((horizon-author-width 2))
      (horizon-settings)
      (should-not problems)
      (should (string-search "Lessons composed at a time" (horizon-views-test--text)))
      (horizon-views--emit 'pref :width 4)
      (should (= 4 horizon-author-width))
      (should (= 4 (horizon-pref :width))))))

(defconst horizon-views-test--own (copy-sequence horizon-tips-own)
  "The tips that come with Horizon, as they were when the tests were loaded.")

(defmacro horizon-views-test--with-tips (&rest body)
  "Run BODY with the tips as in a new Emacs, and no agent but a stand-in.
Of the tips that come with Horizon there is one, which always fits."
  (declare (indent 0))
  `(let ((horizon-tips--queue nil) (horizon-tips--current nil) (horizon-tips--timer nil)
         (horizon-tips-own
          (list (cons 'horizon-views-test-own
                      (list :when (lambda () 1)
                            :text (lambda (_) "Anything on the screen can be asked about: point at it.")
                            :details #'ignore :why #'ignore :seconds #'ignore
                            :action (lambda (_) '(command horizon-ask))
                            :icon "magnifier" :where 'any :again 14))))
         (horizon-tips--count 0) (horizon-tips--busy nil) (horizon-tips--asked 0.0)
         (horizon-tips--turns nil) (horizon-tips--told nil) (horizon-tips--reactions nil)
         (horizon-tips--session nil) (horizon-tips--used nil) (horizon-tips-gap 0)
         (horizon-tips--before nil) (horizon-tips--after nil) (horizon-tips--hover nil)
         (horizon-insight--queue nil) (horizon-insight--current nil) (horizon-insight--timer nil)
         (horizon-insight--facts nil) (horizon-insight--last nil) (horizon-insight--reactions nil)
         (horizon-insight--count 0) (horizon-insight--hover nil)
         (horizon-tips-agent-function (lambda (_reason _where done) (funcall done t))))
     (unwind-protect (progn ,@body)
       (when horizon-insight--timer (cancel-timer horizon-insight--timer))
       (when horizon-tips--timer (cancel-timer horizon-tips--timer)))))

(ert-deftest horizon/tips-wait-in-a-queue-the-agent-can-change ()
  "The agent adds tips, drops, replaces and reorders them; what is wrong with
one is said, and one much like another is refused."
  (require 'horizon-usage) (require 'horizon-versions) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (should (string-match-p "Queued as t1, place 1 of 1"
                              (horizon-tips-tool-add "The review of what is due starts with r on the home view." 20 "three are due")))
      (should (string-match-p "place 2 of 2"
                              (horizon-tips-tool-add "A course can be customized in your own words." 300 "never used"
                                                     "Say what should differ; the state before is kept." "gear" "home"
                                                     "command" "horizon-course-customize")))
      (should (string-match-p "place 1 of 3" (horizon-tips-tool-add "Every lesson can be composed ahead of time." 2 "offline" nil nil "wait" nil nil 1)))
      (should (equal '("t3" "t1" "t2") (mapcar (lambda (tip) (plist-get tip :id)) horizon-tips--queue)))
      ;; How long one stays is the agent's to say, within bounds.
      (should (equal '(6 20 120) (mapcar (lambda (tip) (plist-get tip :seconds)) horizon-tips--queue)))
      (should (eq 'horizon-course-customize (plist-get (nth 2 horizon-tips--queue) :command)))
      (should (equal '(:name "gear") (plist-get (nth 2 horizon-tips--queue) :icon)))
      ;; Much like one that waits; no text; too long; no such icon; no command of Horizon.
      (should (string-match-p "Much like one that waits"
                              (horizon-tips-tool-add "On the home view, r starts the review of what is due." 20 "again")))
      (should (string-match-p "needs its text" (horizon-tips-tool-add " " 20 "x")))
      (should (string-match-p "longer than 280" (horizon-tips-tool-add (make-string 300 ?a) 20 "x")))
      (should (string-match-p "no icon \"unicorn-of-nowhere\"" (horizon-tips-tool-add "Icons can move." 20 "x" nil "unicorn-of-nowhere")))
      (should (string-match-p "is no command here" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "command" "find-no-such-file")))
      (should (string-match-p "needs its `target'" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "go")))
      (should (string-match-p "explain, go, command, set or lisp" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "dance" "now")))
      (should (string-match-p "No view is called" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "go" "cellar")))
      (should (string-match-p "is no user option" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "set" "no-such-option-anywhere 3")))
      (should (string-match-p "one form that reads" (horizon-tips-tool-add "Files can be found." 20 "x" nil nil nil "lisp" "(message \"a\") (message \"b\")")))
      (should (= 3 (length horizon-tips--queue)))
      ;; An icon drawn for the tip, checked as any icon is.
      (should (string-match-p "Queued as"
                              (horizon-tips-tool-add "Points are counted per answer." 15 "plays with points" nil
                                                     "{\"frames\": [\"<circle cx='12' cy='12' r='7'/>\"], \"move\": \"pulse\", \"hue\": 2, \"text\": \"A ring\"}")))
      (should (equal "A ring" (plist-get (plist-get (car (last horizon-tips--queue)) :icon) :text)))
      (should (string-match-p "The icon:" (horizon-tips-tool-add "Badges are given for steps." 15 "x" nil "{\"frames\": [\"<script/>\"]}")))
      ;; Another order, one dropped, one replaced in its place.
      (should (string-match-p "t2, t3, t1" (horizon-tips-tool-order "t2, t3")))
      (should (string-match-p "Dropped t3" (horizon-tips-tool-drop "t3")))
      (should (string-match-p "No tip called t3" (horizon-tips-tool-drop "t3")))
      (should (string-match-p "t1 is now t[0-9]+, place 2 of 3"
                              (horizon-tips-tool-replace "t1" "The tutor answers about whatever the mouse is on." 30 "fits the wait")))
      (should (string-match-p "tutor answers" (plist-get (nth 1 horizon-tips--queue) :text)))
      (should (string-match-p "Waiting, the next first" (horizon-tips-tool-queue)))
      ;; What it can look at says something.
      (should (string-match-p "horizon-usage | " (horizon-tips-tool-commands "took")))
      (should (string-match-p "Due for review: 0" (horizon-tips-tool-context)))
      (should (string-match-p "Emacs [0-9]" (horizon-tips-tool-emacs)))
      (should (equal "No tip was shown yet." (horizon-tips-tool-shown))))))

(ert-deftest horizon/a-tip-is-shown-kept-and-the-agent-told-what-came-of-it ()
  "A tip stands on the home view and on a wait; when its time is over or the
learner says something of it, it is written down with how it came to be
there, strata is given the file, and the agent hears of it."
  (require 'horizon-usage)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let* (asked recorded
             (horizon-home-function #'horizon)
             (horizon-tips-agent-function
              (lambda (reason where done)
                (push (list reason where (horizon-tips--prompt reason where (null (cdr asked)))) asked)
                (pcase (length asked)
                  (1 (horizon-tips-tool-add "The review of what is due starts with r." 20 "nothing reviewed yet" "It takes what is due, oldest first.")
                     (horizon-tips-tool-add "A wait is a good time to read the introduction again." 30 "they wait" nil nil "wait")
                     (horizon-tips-tool-add "Tokens and seconds are added up by day and by course." 25 "never opened" nil nil "home" "command" "horizon-usage"))
                  (2 (horizon-tips-tool-order "t3")))
                (funcall done t))))
        (cl-letf (((symbol-function 'strata-record-file) (lambda (file &rest _) (push file recorded)))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil)))
          (horizon)
          (horizon-tips-look)
          ;; Until the agent's are there, one that comes with Horizon; the agent was asked.
          (should-not problems)
          (should (plist-get horizon-tips--current :own))
          (should (string-search "Anything on the screen can be asked about" (horizon-views-test--text)))
          (should (string-match-p "No tip waits" (car (car asked))))
          (should (string-match-p "Shown before this conversation" (nth 2 (car asked))))
          (should (= 3 (length horizon-tips--queue)))
          ;; Its time is over: written down, the agent's first comes.
          (horizon-tips--over)
          (should (equal "The review of what is due starts with r." (plist-get horizon-tips--current :text)))
          (should (string-search "starts with r" (horizon-views-test--text)))
          (let ((kept (car (horizon-tips-shown))))
            (should (plist-get kept :own))
            (should (eq 'home (plist-get kept :where)))
            (should (string-match-p "home view" (plist-get kept :context)))
            (should (numberp (plist-get kept :stayed))))
          (should (equal (list (horizon-tips-file) (horizon-tips-impressions-file))
                         (sort (delete-dups recorded) (lambda (a b) (string> a b)))))
          ;; The learner says it is useful: kept so, and the next one fits the place.
          (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'tip 'useful))
          (should (equal "useful" (plist-get (car (horizon-tips-shown)) :reaction)))
          (should (equal "nothing reviewed yet" (plist-get (car (horizon-tips-shown)) :why)))
          (should (equal "Tokens and seconds are added up by day and by course." (plist-get horizon-tips--current :text)))
          (should (string-search "Try it" (horizon-views-test--text)))
          ;; On a wait: the agent is told that the learner went elsewhere, with what they did.
          (setq horizon-tips--queue (append horizon-tips--queue
                                            (list (list :id "t9" :text "Mascots come along." :seconds 20 :where 'any))))
          (horizon--wait "A lesson" "It is being composed." "a lesson")
          (horizon-tips-look)
          (should (string-match-p "went elsewhere" (car (car asked))))
          (should (eq 'wait (nth 1 (car asked))))
          ;; (What they did was told in the turn before: asked for more when few waited.)
          (should (string-match-p "t2 (.*): useful" (nth 2 (cadr asked))))
          (should-not (string-match-p "useful" (nth 2 (car asked))))
          (should-not (string-match-p "Shown before this conversation" (nth 2 (car asked))))
          (should (string-search "Tip" (horizon-views-test--text)))
          ;; Switched off: nothing more is shown or asked.
          (let ((turns (length asked)))
            (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'tip 'off))
            (should (eq 'off (horizon-pref :tips)))
            (should-not horizon-tips--current)
            (should-not (horizon-tips-node 'home))
            (horizon-tips-look)
            (should (= turns (length asked))))
          ;; Every one that was shown, with why.
          (horizon-tips-timeline)
          (should-not problems)
          (let ((text (horizon-views-test--text)))
            (dolist (words '("Tips, as they were shown" "starts with r" "Why: nothing reviewed yet" "useful" "at home"))
              (should (string-search words text))))
          (horizon-settings)
          (should-not problems)
          (should (string-search "Every tip that was shown" (horizon-views-test--text))))))))

(ert-deftest horizon/a-click-on-a-tip-does-what-it-says-and-asks-first ()
  "A tip brings what a click on it does: more to read, a view, a command, an
option set, Lisp.  It is said under the mouse before, what changes something
asks first, and a no leaves everything as it was.  Its menu is about it."
  (require 'horizon-usage) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let* ((horizon-home-function #'horizon) asked (answer t) ran
             (horizon-tips-confirm-function (lambda (question) (push question asked) answer))
             (emit (lambda (&rest what)
                     (with-current-buffer horizon-home-buffer (apply (plist-get horizon-ui-host :emit) 'tip what))))
             (place (lambda (words)
                      (with-current-buffer horizon-home-buffer
                        (goto-char (point-min))
                        (search-forward words)
                        (get-text-property (1- (point)) 'horizon-ui-place)))))
        (defvar horizon-views-test--option 1)
        (put 'horizon-views-test--option 'standard-value '(1))
        (put 'horizon-views-test--option 'custom-type 'integer)
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'horizon-usage) (lambda () (interactive) (push 'usage ran))))
          (horizon-tips-tool-add "A memory fades at its own pace." 20 "x" "The pace is worked out per answer."
                                 "clock" nil "explain" "Each answer moves the day a thing comes back: sooner after a miss, later after a hit.")
          (horizon-tips-tool-add "What the model took is counted." 20 "x" nil nil nil "go" "usage")
          (horizon-tips-tool-add "The option can be three." 20 "x" nil nil nil "set" "horizon-views-test--option '3")
          (horizon-tips-tool-add "The option can be doubled." 20 "x" nil nil nil "lisp"
                                 "(setq horizon-views-test--option (* 2 horizon-views-test--option))")
          (horizon-tips-tool-add "Words can be counted." 20 "x" nil nil nil "command" "count-words")
          (should (= 5 (length horizon-tips--queue)))
          (horizon)
          (horizon-tips-look)
          ;; More to read: said first, shown below, and the tip stays.
          (let ((words (funcall place "A memory fades")))
            (should (equal '(emit tip act) (plist-get words :act)))
            (should (string-search "click: shows more about it" (substring-no-properties (horizon-ui-describe words))))
            (let ((items (mapcar #'car-safe (horizon-ui--menu-items words))))
              (should (equal "Shows more about it, in a window below" (car items)))
              (dolist (entry '("Why this tip, why now" "Never one like this" "Let it stay longer" "No tips any more"))
                (should (member entry items)))
              ;; What is the tip's comes before what every place has.
              (should (< (cl-position "Useful: more like it" items :test #'equal)
                         (cl-position "Copy what it says" items :test #'equal)))))
          (should (string-search "More about it" (horizon-views-test--text)))
          (funcall emit 'act)
          (should (get-buffer-window "*horizon-tip*"))
          (with-current-buffer "*horizon-tip*"
            (should (string-search "sooner after a miss" (buffer-string)))
            (should (string-search "The pace is worked out per answer." (buffer-string))))
          (should (equal "A memory fades at its own pace." (plist-get horizon-tips--current :text)))
          (should-not asked)
          ;; A view: gone there without a question.
          (funcall emit 'next)
          (should (string-search "Go there" (horizon-views-test--text)))
          (should (string-search "click: opens what the model took"
                                 (substring-no-properties (horizon-ui-describe (funcall place "What the model took")))))
          (funcall emit 'act)
          (should (eq 'usage (car ran)))
          (should (equal "went there" (plist-get (car (horizon-tips-shown)) :reaction)))
          (should-not asked)
          ;; An option: asked first; a no leaves it, a yes sets it.
          (horizon-tips-look)
          (should (string-search "Set it" (horizon-views-test--text)))
          (should (string-match-p "click: sets horizon-views-test--option to 3 for this session (it is 1); asks first"
                                  (substring-no-properties (horizon-ui-describe (funcall place "The option can be three")))))
          (setq answer nil)
          (funcall emit 'act)
          (should (string-match-p "sets horizon-views-test--option to 3" (car asked)))
          (should (= 1 horizon-views-test--option))
          (setq answer t)
          (funcall emit 'act)
          (should (= 3 horizon-views-test--option))
          ;; Lisp: asked, with the form in sight.
          (funcall emit 'next)
          (should (string-search "Run it" (horizon-views-test--text)))
          (funcall emit 'act)
          (should (string-match-p "evaluates (setq horizon-views-test--option" (car asked)))
          (should (= 6 horizon-views-test--option))
          ;; A command that is not Horizon's asks; never asking is the learner's to set.
          (funcall emit 'next)
          (should (horizon-tips--asks-p (plist-get horizon-tips--current :action)))
          (let ((horizon-tips-confirm 'never))
            (should-not (horizon-tips--asks-p (plist-get horizon-tips--current :action))))
          (let ((horizon-tips-confirm 'always))
            (should (horizon-tips--asks-p '(:kind command :target horizon-usage)))
            (should-not (horizon-tips--asks-p '(:kind go :target "usage"))))
          ;; What was done is what the record says.
          (should (equal '(explain "\"Each answer moves the day a thing comes back: sooner after a miss, later after a hit.\"")
                         (plist-get (car (last (horizon-tips-shown))) :action))))))))

(ert-deftest horizon/what-is-done-with-a-tip-is-written-down ()
  "Every showing, look, click, choice and what followed is a line with when
and where; a score comes of it, the timeline shows it and the agent reads it."
  (require 'horizon-usage) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let* ((horizon-home-function #'horizon) recorded (now 1000.0)
             (emit (lambda (&rest what)
                     (with-current-buffer horizon-home-buffer (apply (plist-get horizon-ui-host :emit) 'tip what)))))
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'float-time) (lambda (&rest _) now))
                  ((symbol-function 'strata-record-file) (lambda (file &rest _) (push file recorded)))
                  ((symbol-function 'horizon-usage) (lambda () (interactive) nil)))
          (horizon-tips-tool-add "What the model took is counted." 20 "never opened" nil nil nil "command" "horizon-usage")
          (horizon-tips-tool-add "A course can be put first." 20 "many courses")
          (horizon-tips-tool-add "The map shows what builds on what." 20 "never opened")
          (horizon)
          (horizon-tips-look)
          ;; The mouse rests on the words, then on a button; a pass over it is no look.
          (horizon-tips--over-place '(:node "horizon-tip-text"))
          (setq now 1003.5)
          (horizon-tips--over-place '(:node "horizon-tip-useful"))
          (setq now 1003.6)
          (horizon-tips--over-place nil)
          ;; A tip the mouse is on does not go when its time is over.
          (horizon-tips--over-place '(:node "horizon-tip-text"))
          (horizon-tips--over)
          (should (equal "What the model took is counted." (plist-get horizon-tips--current :text)))
          (setq now 1005.0)
          (horizon-tips--over-place nil)
          (let ((this-command 'horizon-map) (last-input-event ?m)) (horizon-tips--note-command))
          (funcall emit 'menu 'useful)
          ;; What follows: the command it was about is among it.
          (dolist (command '(horizon-ui-next horizon-usage forward-char))
            (let ((this-command command) (last-input-event ?x)) (horizon-tips--note-command)))
          ;; A movement of the mouse is not the command before once more.
          (let ((this-command 'forward-char) (last-input-event '(mouse-movement (nil 1 (0 . 0) 0))))
            (horizon-tips--note-command))
          ;; The second one is passed at once, the third runs out unseen.
          (setq now 1007.0)
          (funcall emit 'next)
          (setq now 1030.0)
          (horizon-tips--over)
          (horizon-tips--settle t)
          (should (member (horizon-tips-impressions-file) recorded))
          (let* ((all (horizon-tips-impressions))
                 (first (cdr (car (last all))))
                 (what (lambda (events) (mapcar (lambda (event) (plist-get event :what)) events))))
            ;; (The fourth came with Horizon, when none of the agent's was left.)
            (should (= 4 (length all)))
            (should (equal '(shown hover hover said left after) (funcall what first)))
            (should (equal "text" (plist-get (nth 1 first) :part)))
            (should (= 3.5 (plist-get (nth 1 first) :for)))
            (should (eq 'menu (plist-get (nth 3 first) :by)))
            (should (equal '(horizon-map) (plist-get (nth 3 first) :before)))
            (should (equal '(horizon-ui-next horizon-usage forward-char) (plist-get (nth 5 first) :commands)))
            (should (plist-get (nth 5 first) :followed))
            ;; Useful, looked at for long, and followed: taken up.
            (should (equal '(6 . "taken up") (horizon-tips--score first)))
            (should (equal "turned down" (cdr (horizon-tips--score (cdr (nth 2 all))))))
            (should (equal "passed" (cdr (horizon-tips--score (cdr (nth 1 all)))))))
          (let ((told (horizon-tips-tool-impressions)))
            (dolist (words '("Of the last 4 tips: 1 taken up, 0 looked at, 2 passed, 1 turned down"
                             "At home: 4 shown, 1 taken up, 1 turned down"
                             "taken up (+6) | What the model took is counted."
                             "the mouse on its text for 3.5 s" "said: useful, by its menu"
                             "then: horizon-ui-next, horizon-usage, forward-char (what the tip was about)"))
              (should (string-search words told))))
          (horizon-tips-timeline)
          (should-not problems)
          (let ((text (horizon-views-test--text)))
            (dolist (words '("Taken up" "Turned down" "taken up" "What was done with it (6)" "A click on it: command horizon-usage"))
              (should (string-search words text)))))))))

(defmacro horizon-views-test--own (&rest body)
  "Run BODY with the tips Horizon brings as they are, and nothing shown yet."
  (declare (indent 0))
  `(let ((horizon-tips-own horizon-views-test--own) (horizon-tips--count 0)
         (horizon-tips--queue nil) (horizon-tips--current nil)
         (horizon-tips--used (make-hash-table :test #'eq)))
     ,@body))

(ert-deftest horizon/tips-of-its-own-are-many-and-each-is-sound ()
  "More than fifty tips come with Horizon.  Whatever its condition says, each
has words of the right length, an icon there is, an action that can be done
and a time to stay: with a course there, and with nothing there at all."
  (should (>= (length horizon-views-test--own) 50))
  (should (= (length horizon-views-test--own)
             (length (delete-dups (mapcar #'car horizon-views-test--own)))))
  (require 'horizon-usage) (require 'horizon-ask) (require 'horizon-tutor) (require 'horizon-notebook)
  (dolist (state '(with-a-course with-nothing))
    (horizon-views-test--with
      (horizon-views-test--own
        (when (eq state 'with-nothing)
          (delete-file (horizon-course-file (horizon-course "garden")))
          (should-not (horizon-courses)))
        (dolist (entry horizon-tips-own)
          (pcase-let* ((`(,name . ,tip) entry)
                       (horizon-tips-own--facts (make-hash-table :test #'eq))
                       ;; Its condition must be answerable in any state …
                       (it (funcall (plist-get tip :when))))
            (ert-info ((format "%s, %s" name state))
              (should (or (memq (plist-get tip :where) '(home wait any))
                          (rassq (plist-get tip :where)
                                 (mapcar (lambda (view) (cons nil (horizon-tips--view-name (cadr view))))
                                         horizon-tips--views))))
              (should (member (plist-get tip :icon) (horizon-icon-names)))
              (should (and (integerp (plist-get tip :again)) (> (plist-get tip :again) 0)))
              ;; … and where it holds, what it says is sound.
              (when it
                (let ((made (horizon-tips-own--make name tip it 'home)))
                  (should made)
                  (should (<= 30 (length (horizon-ui-markup (plist-get made :text))) 280))
                  (should-not (string-match-p "\\bnil\\b\\|%[sd]" (plist-get made :text)))
                  (should (<= 6 (plist-get made :seconds) 120))
                  (should (stringp (plist-get made :why)))
                  (should (eq name (plist-get made :own-name)))
                  (when-let* ((action (plist-get made :action)))
                    (should (stringp (nth 1 (horizon-tips--action-words action))))
                    (pcase (plist-get action :kind)
                      ('go (should (horizon-tips--view-there (horizon-tips--action-command action))))
                      ('command (should (commandp (horizon-tips--action-command action)))))))))))))))

(ert-deftest horizon/a-tip-of-its-own-looks-before-it-speaks ()
  "A tip that comes with Horizon says what is so now: what is due, how far a
course is.  What matters most comes first, a pressing one before the
agent's; one that was shown waits its days, and never means never."
  (require 'horizon-usage) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--own
      (let ((due 0) (now (float-time)))
        (cl-letf (((symbol-function 'horizon-memories-due) (lambda (&rest _) (make-list due 'x)))
                  ((symbol-function 'horizon-tips--where) (lambda () 'home)))
          ;; A course is there and nothing was done: to begin it matters most.
          (let ((tip (horizon-tips-own-next 'home)))
            (should (eq 'begin-a-course (plist-get tip :own-name)))
            (should (string-search "\"A garden\" is composed and not begun" (plist-get tip :text))))
          (should-not (horizon-tips-own-next 'home t))
          ;; Three things are due: that is pressing, and said with the number and the key.
          (setq due 3)
          (let ((tip (horizon-tips-own-next 'home t)))
            (should (eq 'review-due (plist-get tip :own-name)))
            (should (string-search "3 things are due for review. <kbd>r</kbd> goes through them" (plist-get tip :text)))
            (should (equal "3 due now" (plist-get tip :why)))
            (should (= 25 (plist-get tip :seconds)))
            (should (equal '(:kind command :target horizon-review) (plist-get tip :action)))
            (should (equal '(:name "clock") (plist-get tip :icon))))
          (setq due 1)
          ;; One alone matters less than a course not begun, and is said as one.
          (should (eq 'begin-a-course (plist-get (horizon-tips-own-next 'home) :own-name)))
          (should (string-search "1 thing is due"
                                 (plist-get (horizon-tips-own--make 'review-due (alist-get 'review-due horizon-tips-own)
                                                                    6 'home)
                                            :text)))
          ;; On a wait other ones fit, and none that is for the home view.
          (dolist (candidate (horizon-tips-own-candidates 'wait))
            (should (memq (plist-get (nth 2 candidate) :where) '(wait any))))
          (should (assq 'while-it-is-made (mapcar #'cdr (horizon-tips-own-candidates 'wait))))
          (should-not (assq 'while-it-is-made (mapcar #'cdr (horizon-tips-own-candidates 'home))))
          ;; A command that was used is not pointed out as unused.
          (should (assq 'the-manual (mapcar #'cdr (horizon-tips-own-candidates 'home))))
          (puthash 'horizon-info 1 horizon-tips--used)
          (should-not (assq 'the-manual (mapcar #'cdr (horizon-tips-own-candidates 'home))))
          ;; Shown today: not again before its days are over (one, for what is due).
          (horizon-tips--keep (list :time now :id "t1" :text "x" :own t :own-name 'review-due))
          (should-not (assq 'review-due (mapcar #'cdr (horizon-tips-own-candidates 'home))))
          (cl-letf (((symbol-function 'float-time) (lambda (&rest _) (+ now (* 2 86400)))))
            (should (assq 'review-due (mapcar #'cdr (horizon-tips-own-candidates 'home)))))
          ;; Never one like this: never.
          (horizon-set-pref :tips-never '(begin-a-course))
          (should-not (assq 'begin-a-course (mapcar #'cdr (horizon-tips-own-candidates 'home))))
          ;; One's own is defined the same way, with Lisp of its own.
          (horizon-tips-define horizon-views-test-mine
            :when (and (= due 1) 50)
            :text (format "Exactly %d thing is due, and this sentence knows it and says so." due)
            :seconds (* 2 it) :icon "leaf" :again 1
            :action (list 'lisp '(+ 1 2)))
          (let ((tip (horizon-tips-own-next 'home t)))
            (should (eq 'horizon-views-test-mine (plist-get tip :own-name)))
            (should (= 100 (plist-get tip :seconds)))
            (should (equal '(:kind lisp :target (+ 1 2)) (plist-get tip :action)))))))))

(ert-deftest horizon/a-pressing-tip-of-its-own-goes-before-the-agents ()
  "The agent's tips come first; Horizon's own when none waits, and before
them when one is pressing.  Never one like this is remembered for it."
  (require 'horizon-usage) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (horizon-views-test--own
        (let ((horizon-home-function #'horizon) (due 0))
          (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
                    ((symbol-function 'horizon-memories-due) (lambda (&rest _) (make-list due 'x))))
            (horizon-tips-tool-add "The map shows what builds on what." 20 "never opened")
            (horizon)
            (horizon-tips-look)
            (should (equal "The map shows what builds on what." (plist-get horizon-tips--current :text)))
            (setq due 4)
            (horizon-tips-tool-add "A wish for a course can name a file to learn from." 20 "x")
            (horizon-tips--over)
            (should (eq 'review-due (plist-get horizon-tips--current :own-name)))
            (should (string-search "4 things are due for review" (horizon-views-test--text)))
            (should (string-search "Try it" (horizon-views-test--text)))
            (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'tip 'menu 'never))
            (should (equal '(review-due) (horizon-pref :tips-never)))
            (should (eq 'review-due (plist-get (car (horizon-tips-shown)) :own-name)))
            ;; The agent's follows, and the one that was pressing does not come back.
            (should (equal "A wish for a course can name a file to learn from." (plist-get horizon-tips--current :text)))
            (horizon-tips--over)
            (should (plist-get horizon-tips--current :own))
            (should-not (eq 'review-due (plist-get horizon-tips--current :own-name)))))))))

(ert-deftest horizon/every-tip-of-its-own-has-its-words-when-its-moment-comes ()
  "With much going on (courses at every stage, things due, tutors, notes,
things to read) every tip that comes with Horizon can say its sentence,
also those whose moment is not now: none breaks on what it looks at."
  (require 'horizon-usage) (require 'horizon-ask) (require 'horizon-tutor) (require 'horizon-notebook)
  (horizon-views-test--with
    (horizon-views-test--own
      (let ((horizon--questions '(:request "x")) fitting)
        (dolist (command '(horizon-ask horizon-ask-explain horizon-ask-own horizon-map))
          (puthash command 2 horizon-tips--used))
        (horizon-want "Knots")
        (cl-letf (((symbol-function 'horizon-tips-courses)
                   (lambda ()
                     '((:title "Knots" :done 0 :all 3 :ready 1) (:title "Tides" :done 2 :all 4 :ready 4)
                       (:title "Bread" :done 3 :all 3 :ready 3))))
                  ((symbol-function 'horizon-tips-due) (lambda () 25))
                  ((symbol-function 'horizon-tips-memories) (lambda () 40))
                  ((symbol-function 'horizon-tips-log) (lambda (_what) 12))
                  ((symbol-function 'horizon-tips-days) (lambda () 5))
                  ((symbol-function 'horizon-tips-xp) (lambda () 250))
                  ((symbol-function 'horizon-tips-notes) (lambda () 3))
                  ((symbol-function 'horizon-tips-materials) (lambda () 2))
                  ((symbol-function 'horizon-tips-hour) (lambda () 2))
                  ((symbol-function 'horizon-removed-courses) (lambda () '((:title "a") (:title "b"))))
                  ((symbol-function 'horizon-tutors) (lambda () '("Mara" "Ilo" "Sen")))
                  ((symbol-function 'horizon-concepts) (lambda () (make-list 8 '("c"))))
                  ((symbol-function 'horizon-streaks-p) (lambda () t))
                  ((symbol-function 'horizon-streak) (lambda (&rest _) 4))
                  ((symbol-function 'horizon-tips-shown) (lambda (&rest _) nil)))
          (dolist (entry horizon-tips-own)
            (pcase-let* ((`(,name . ,tip) entry)
                         (it (funcall (plist-get tip :when))))
              (when it (push name fitting))
              (ert-info ((format "%s" name))
                (let ((made (horizon-tips-own--make name tip (or it 1) 'home)))
                  (should made)
                  (should (<= 30 (length (plist-get made :text)) 280))
                  (should-not (string-match-p "\\bnil\\b\\|%[sd]\\|  " (plist-get made :text)))))))
          ;; Most of them have their moment in such a state.
          (should (> (length fitting) 40))
          ;; What they say is about what is there.
          (cl-flet ((text (name) (plist-get (horizon-tips-own--make name (alist-get name horizon-tips-own) 1 'home) :text)))
            (should (string-search "\"Tides\" stands at 2 of 4 lessons" (text 'go-on)))
            (should (string-search "Only 2 lessons of \"Tides\" are left" (text 'nearly-there)))
            (should (string-search "\"Bread\" is finished" (text 'what-follows)))
            (should (string-search "2 lessons of \"Knots\" are not composed yet" (text 'compose-ahead)))
            (should (string-search "\"Tides\" is composed whole" (text 'whole-course-offline)))
            (should (string-search "25 things are due. A review takes at most 20" (text 'review-in-rounds)))
            (should (string-search "2 removed courses are kept" (text 'removed-are-kept)))
            (should (string-search "1 topic waits under" (text 'later-waits)))
            (should (string-search "3 tutors are there" (text 'choose-who-answers)))
            (should (string-search "Horizon remembers 3 things about you" (text 'what-is-remembered)))
            (should (string-search "The model was asked 12 times" (text 'what-it-took)))
            (should (string-search "2 things written for you to read lie ready" (text 'written-for-you)))
            (should (string-search "Level 3, with 250 points" (text 'how-points-came-about)))
            (should (string-search "4 days in a row" (text 'days-in-a-row)))
            (should (string-search "a day begins at 4 o'clock" (text 'after-midnight)))))))))

(ert-deftest horizon/a-tip-stands-on-the-overviews-and-is-about-them ()
  "An overview has a tip too.  The tips know which view is shown, the agent
is told what the learner has in front of them, and a tip made for one view
is shown there only, before those that fit anywhere."
  (require 'horizon-usage) (require 'horizon-ask) (require 'horizon-points)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let ((horizon-home-function #'horizon)
            (text (lambda () (with-current-buffer horizon-home-buffer
                               (replace-regexp-in-string (string #xa0) " " (buffer-string))))))
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil)))
          ;; Every place has a name the agent can give.
          (should (string-match-p "Queued as t1"
                                  (horizon-tips-tool-add "The settings say under the mouse what each choice changes."
                                                         20 "x" nil nil "settings")))
          (should (string-match-p "`where' is one of: home, wait, any, settings"
                                  (horizon-tips-tool-add "A place that is not there is refused." 20 "x" nil nil "nowhere")))
          (should (string-match-p "Queued as t2" (horizon-tips-tool-add "Anything fits anywhere at all times." 20 "x")))
          (should-not (horizon-tips--view-name 'horizon-tips-timeline))
          (should (eq 'progress (horizon-tips--view-name 'horizon-progress)))
          ;; At home the one for the settings is not shown: the other is.
          (horizon)
          (should (eq 'home (horizon-tips--where)))
          (horizon-tips-look)
          (should (equal "t2" (plist-get horizon-tips--current :id)))
          (should (string-search "Anything fits anywhere" (funcall text)))
          ;; On the settings there is a tip as well, and it is the one made for them.
          (horizon-tips--leave)
          (horizon-tips-tool-add "Another one that fits anywhere, whatever is shown." 20 "x")
          (horizon-settings)
          (should (eq 'settings (horizon-tips--where)))
          (horizon-tips-look)
          (should (equal "t1" (plist-get horizon-tips--current :id)))
          (should (eq 'settings (plist-get horizon-tips--current :at)))
          (should (string-search "The settings say under the mouse" (funcall text)))
          ;; The agent is told the view, without the tip that stands on it.
          (let ((context (horizon-tips-tool-context)))
            (should (string-search "The learner is on the view \"settings\" (the settings)." context))
            (should (string-search "# The view, as the learner has it in front of them" context))
            (should (string-search "Tips" context))
            (should-not (string-search "The settings say under the mouse" context)))
          ;; What was shown says where.
          (horizon-tips--leave "useful")
          (should (eq 'settings (plist-get (car (horizon-tips-shown 1)) :where)))
          (should (string-search "on \"settings\"" (horizon-tips-tool-impressions 5)))
          ;; Going elsewhere while tips wait is told with both places by name.
          (let (reasons)
            (setq horizon-tips-agent-function (lambda (reason _where done) (push reason reasons) (funcall done t))
                  horizon-tips--told 'settings)
            (cl-letf (((symbol-function 'horizon-tips--may-think-p) (lambda () t)))
              (horizon-tips--think 'home))
            (should (string-search "they were on the view \"settings\" (the settings), now they are on the home view"
                                   (car reasons))))
          ;; The view of the tips themselves has none above it.
          (horizon-tips-timeline)
          (should-not (horizon-tips--where))))))
  ;; Horizon's own tips for a view fit that view only, and come first there.
  (horizon-views-test--with
    (let ((horizon-tips-own--facts (make-hash-table :test #'eq)))
      (should (eq 'on-settings (nth 1 (car (horizon-tips-own-candidates 'settings)))))
      (should-not (assq 'on-settings (mapcar #'cdr (horizon-tips-own-candidates 'home))))
      (should (>= (cl-count-if (lambda (entry) (not (memq (plist-get (cdr entry) :where) '(home wait any))))
                               horizon-tips-own)
                  10)))))

(ert-deftest horizon/a-tip-can-be-asked-about-and-marks-what-stands-out ()
  "A tip has a button and a menu entry to ask the tutor about it, told what
it says, why and where.  Keys, code and formulas in it are drawn as such,
and the marks do not count for its length."
  (require 'horizon-usage) (require 'horizon-ask)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let ((horizon-home-function #'horizon) (horizon-ui-math-pictures nil) asked)
        (cl-letf (((symbol-function 'run-at-time) (lambda (&rest _) nil))
                  ((symbol-function 'horizon-ask) (lambda (&optional place) (setq asked place))))
          ;; 280 characters are what is read: the marks come on top.
          (let ((long (concat "Press <kbd>SPC L H</kbd> for `horizon-tips-timeline`, as $2^{10}$ says. "
                              (make-string 215 ?a))))
            (should (> (length long) 280))
            (should (string-match-p "Queued as t1" (horizon-tips-tool-add long 20 "x")))
            (horizon-tips-tool-drop "t1"))
          (should (string-match-p "longer than 280"
                                  (horizon-tips-tool-add (make-string 281 ?a) 20 "x")))
          (horizon-tips-tool-add "Press <kbd>SPC L H</kbd>, or `M-x horizon-tips-timeline`; $2^{10}$ fits *well*."
                                 30 "they never opened it" "It lists every tip.")
          (horizon)
          (horizon-tips-look)
          (with-current-buffer horizon-home-buffer
            (goto-char (point-min))
            ;; Drawn: keys as keys, the command by name, the formula with signs.
            (should (search-forward "SPC" nil t))
            (should (eq 'horizon-ui-key (car (ensure-list (get-text-property (1- (point)) 'face)))))
            (should (search-forward "horizon-tips-timeline" nil t))
            (should (memq 'horizon-ui-command (ensure-list (get-text-property (1- (point)) 'face))))
            (should (search-forward "2¹⁰" nil t))
            (should-not (save-excursion (goto-char (point-min)) (search-forward "<kbd>" nil t)))
            ;; The button, and the entry of the menu.
            (goto-char (point-min))
            (should (search-forward "Ask" nil t))
            (let ((place (get-text-property (1- (point)) 'horizon-ui-place)))
              (should (equal (plist-get place :act) '(emit tip ask)))
              (should (rassoc '(emit tip menu ask) (plist-get place :menu))))
            (funcall (plist-get horizon-ui-host :emit) 'tip 'ask))
          ;; The tutor is told the tip, its why and where it stands; it stays.
          (should (equal (plist-get asked :node) "horizon-tip-text"))
          (should (string-search "SPC L H" (plist-get asked :text)))
          (should (string-search "Why it is shown now: they never opened it" (plist-get asked :text)))
          (should (string-search "on the home view" (plist-get asked :text)))
          (should (string-search "More about it: It lists every tip." (plist-get asked :text)))
          (should horizon-tips--current)
          (should (equal "asked about it" (plist-get horizon-tips--current :reaction)))
          (should (cl-find-if (lambda (event) (and (eq (plist-get event :what) 'said) (eq (plist-get event :value) 'ask)))
                              (cdr (car (horizon-tips-impressions 1))))))))))

(ert-deftest horizon/what-was-sent-is-kept-and-shown-with-what-it-made ()
  "A request is kept word for word, each text once; the view of a course
says for every lesson which model made it, how and when, and shows the
texts; for the next lesson it shows what would be sent now."
  (require 'horizon-usage) (require 'horizon-footprint) (require 'horizon-ask)
  (horizon-views-test--with
    (let* ((horizon-home-function #'horizon)
           (course (car (horizon-courses)))
           (lessons (horizon-course-lessons course))
           (first (plist-get (car lessons) :id))
           (horizon-model "test-model") (horizon-effort 'high)
           (horizon-author-function
            (lambda (prompt system callback)
              (let ((request (horizon-author--began prompt system)))
                (horizon-author--ended request t (list :seconds 12 :first-token 3
                                                       :tokens (list :input 3000 :output 700 :cached 1000)))
                (funcall callback "{}" nil)))))
      ;; Two requests with the same instructions, one for a lesson.
      (let ((horizon-author-course (plist-get course :id)))
        (horizon-author-send "Plan a course about beds." "You plan a course. Rules follow." #'ignore)
        (let ((horizon-author-lesson-id first))
          (horizon-author-send "Compose the lesson about soil." "You compose one lesson. Parts follow." #'ignore)
          (horizon-author-send "Compose the lesson about soil, easier." "You compose one lesson. Parts follow." #'ignore)))
      (let* ((requests (horizon-footprint-requests course))
             (lesson (car (last requests)))
             (texts (plist-get lesson :texts)))
        (should (= 3 (length requests)))
        (should (equal "a lesson" (plist-get lesson :purpose)))
        (should (equal first (plist-get lesson :lesson)))
        (should (eq 'high (plist-get lesson :effort)))
        ;; Word for word, the instructions without what is told about the learner.
        (should (equal "Compose the lesson about soil, easier." (horizon-author-kept-text (plist-get texts :prompt))))
        (should (equal "You compose one lesson. Parts follow." (horizon-author-kept-text (plist-get texts :instructions))))
        (should (equal (horizon-notebook-text) (horizon-author-kept-text (plist-get texts :about))))
        ;; Each text once: three prompts, two instructions, one about.
        (should (= 6 (length (directory-files (horizon-author-texts-directory) nil "\\`[0-9a-f]+\\'"))))
        (should-not (horizon-author-kept-text "../../etc/passwd"))
        ;; The view.
        (horizon-footprint course first)
        (should-not problems)
        (let ((text (horizon-views-test--text)))
          (should (string-search (format "Of what \"%s\" was made" (plist-get course :title)) text))
          (should (string-search "The course itself" text))
          (should (string-search "The plan of a course" text))
          (should (string-search "test-model" text))
          (should (string-search "effort high" text))
          (should (string-search "3.0k in (1.0k from the cache), 700 out" text))
          (should (string-search "first word after" text))
          ;; The lesson asked for is open, with both requests that made it.
          (should (string-search "▾ 1. " text))
          (should (= 2 (cl-count-if (lambda (line) (string-match-p "A lesson +· +test-model" line))
                                    (split-string text "\n")))))
        ;; A button shows the text in a window of its own.
        (cl-letf (((symbol-function 'pop-to-buffer) (lambda (buffer &rest _) buffer)))
          (with-current-buffer horizon-home-buffer
            (funcall (plist-get horizon-ui-host :emit) 'footprint 'text (plist-get texts :prompt) "The request of lesson 1"))
          (with-current-buffer horizon-footprint-buffer
            (should (equal "Compose the lesson about soil, easier.\n" (buffer-string)))
            (should (string-search "The request of lesson 1" header-line-format))
            (should (derived-mode-p 'horizon-footprint-text-mode)))
          ;; The next lesson to compose: what would be sent now, nothing sent.
          (when-let* ((next (cl-find-if-not #'horizon-lesson-ready-p lessons)))
            (let ((sent 0))
              (setq horizon-author-function (lambda (&rest _) (cl-incf sent)))
              (horizon-footprint course (plist-get next :id))
              (should (string-search "It is the next lesson to compose" (horizon-views-test--text)))
              (with-current-buffer horizon-home-buffer
                (funcall (plist-get horizon-ui-host :emit) 'footprint 'would (plist-get next :id) :prompt "As it would be"))
              (with-current-buffer horizon-footprint-buffer
                (should (string-search (plist-get next :title) (buffer-string))))
              (should (zerop sent)))))
        (when (get-buffer horizon-footprint-buffer) (kill-buffer horizon-footprint-buffer))
        ;; Kept for none when that is said.
        (let ((horizon-author-keep-texts nil) (horizon-author-course "garden"))
          (should-not (horizon-author--keep-texts "Another one." "Rules.")))
        ;; Or only for what belongs to a course.
        (let ((horizon-author-keep-texts 'courses))
          (should-not (let ((horizon-author-course nil)) (horizon-author--keep-texts "Another one." "Rules.")))
          (should (plist-get (let ((horizon-author-course "garden"))
                               (horizon-author--keep-texts "Another one." "Rules."))
                             :prompt)))))))

(ert-deftest horizon/an-insight-stands-beside-the-level-and-comes-of-the-numbers ()
  "Numbers of the log become insights; one stands at home, and can be turned away."
  (horizon-views-test--with
   (horizon-views-test--with-tips
    (let* ((now (float-time))
           (horizon-home-function #'horizon)
           (horizon-gamification 'minimal))
      ;; Nothing counted: that is said, and nothing else.
      (let ((made (horizon-insight--own-next)))
        (should (eq (plist-get made :own-name) 'nothing-yet))
        (should (equal (plist-get made :value) "none yet")))
      ;; Twelve first tries over six days, nine of them right, one concept weak.
      (dotimes (n 12)
        (horizon-log :what 'answer :time (- now (* 86400 (/ n 2)) 60) :first t
                     :credit (if (memq n '(1 5 9)) 0 1) :hints (if (= n 1) 1 0) :seconds (+ 20 n)
                     :concept (if (memq n '(1 5 9 10)) "limits" "sums") :part 'choice))
      (dotimes (n 3) (horizon-log :what 'lesson :time (- now (* 86400 n) 30) :seconds 600 :exercises 4 :right 3))
      (horizon-memory-add "m1" :concept "limits")
      (setq horizon-insight--facts nil)
      (let* ((f (horizon-insight-facts))
             (week (plist-get f :week)))
        (should (= (plist-get f :answers-all) 12))
        (should (= (horizon-insight--sum week :firsts) 12))
        (should (= (horizon-insight--sum week :right) 9))
        (should (= (horizon-insight--sum week :seconds) 1800))
        (should (= (plist-get (plist-get f :memories) :due) 1))
        (should (equal (car (car (plist-get f :concepts))) "limits"))
        (let ((first (horizon-insight--own-make 'first-try f))
              (weak (horizon-insight--own-make 'weakest-concept f))
              (time (horizon-insight--own-make 'time-week f)))
          (should (equal (plist-get first :value) "75 %"))
          (should (plist-get first :figure))
          (should (equal (plist-get weak :note) "1 of 4 right at once"))
          (should (eq (plist-get weak :kind) 'heuristic))
          (should (equal (plist-get time :value) "30 min")))
        (should-not (horizon-insight--own-make 'nothing-yet f))
        ;; Whatever fits says something sound and short.
        (dolist (own horizon-insight-own)
          (when-let* ((made (horizon-insight--own-make (car own) f)))
            (ert-info ((format "%s" (car own)))
              (should (<= (length (plist-get made :label)) 30))
              (should (<= (length (horizon-ui-number (plist-get made :value))) 24))
              (should (<= (length (or (plist-get made :note) "")) 44))
              (should (plist-get made :details))
              (should (plist-get made :why)))))
        (should (string-match-p "12 first tries, 9 of them right" (horizon-insight-numbers-words))))
      (should (equal (horizon-insight-spark '(0 4 8)) "▁▅█"))
      ;; At home it stands in the row of numbers, and turns when told to.
      (unwind-protect
          (progn
            (horizon)
            (horizon-insight-look)
            (let ((first horizon-insight--current))
              (should first)
              (with-current-buffer horizon-home-buffer
                (should (gethash "horizon-insight-stat" horizon-ui--index))
                (should (string-match-p (regexp-quote (plist-get first :label)) (buffer-string))))
              (horizon-insight-emit 'not)
              (should horizon-insight--current)
              (should-not (eq (plist-get horizon-insight--current :own-name) (plist-get first :own-name)))
              (should (equal (plist-get (car (horizon-insight-shown 1)) :reaction) "not for me"))
              ;; Kept: its time does not run.
              (horizon-insight-emit 'pin)
              (should (plist-get horizon-insight--current :pinned))
              (should-not horizon-insight--timer)
              (horizon-insight-emit 'pin)
              (should horizon-insight--timer))
            ;; The agent's go first, and what does not hold is refused.
            (should (string-prefix-p "Not taken" (horizon-insight-tool-add "forecast" "Level" "soon" "" "why")))
            (should (string-prefix-p "Not taken" (horizon-insight-tool-add "guess" "Level 3" "in 4 days" "" "why")))
            (should (string-prefix-p "Taken as"
                                     (horizon-insight-tool-add "forecast" "Sums, all right" "in 4 days" "at 3 a day" "it is near"
                                                               "Reckoned from 12 answers." 60 "1, 2, 3"
                                                               "{\"type\": \"progress\", \"props\": {\"value\": 40}}"
                                                               "go" "points")))
            (should (string-prefix-p "Not taken" (horizon-insight-tool-add "forecast" "sums, all right" "in 5 days" "" "again")))
            (should (= (length horizon-insight--queue) 1))
            (should (string-match-p "Sums, all right: in 4 days" (horizon-insight-tool-queue)))
            (horizon-insight-emit 'next)
            (should (equal (plist-get horizon-insight--current :label) "Sums, all right"))
            (should (eq (horizon-ui-type (plist-get horizon-insight--current :figure)) 'progress))
            (horizon-insight-emit 'useful)
            (should (string-match-p "useful" (car horizon-insight--reactions)))
            (should (string-match-p "Sums, all right.*useful" (horizon-insight-tool-shown 5)))
            (should (equal (horizon-insight-tool-reckon "round(100 * 9 / 12)") "75"))
            (should (string-match-p "12 events" (horizon-insight-tool-log "answer" 30)))
            ;; Its view shows what can be said, and the numbers.
            (horizon-insights)
            (with-current-buffer horizon-home-buffer
              (should (string-match-p "What can be said now" (buffer-string))))
            ;; Off: nothing stands there.
            (horizon-insight-emit 'off)
            (should-not (horizon-insight-node))
            (should-not horizon-insight--current))
        (horizon-set-pref :insights nil))))))

(ert-deftest horizon/analytics-has-a-report-the-model-composes-of-parts ()
  "The report is asked for, checked, kept as a file and shown; earlier ones stay."
  (horizon-views-test--with
    (require 'horizon-report)
    (let* ((now (float-time)) (asked nil) (finish nil)
           (horizon-report--busy nil) (horizon-report--shown nil) (horizon-report--taken nil)
           (good "{\"type\":\"stack\",\"children\":[{\"type\":\"heading\",\"level\":3,\"text\":\"What stands out\"},{\"type\":\"text\",\"text\":\"Nine of twelve first tries were right.\"}]}"))
      (dotimes (n 12)
        (horizon-log :what 'answer :time (- now (* 3600 n) 60) :first t :credit (if (< n 9) 1 0)
                     :concept "sun" :part 'choice))
      (setq horizon-insight--facts nil)
      ;; A batch Emacs asks the model for nothing by itself.
      (should-not (horizon-report--due-p))
      (horizon-analytics)
      (should-not problems)
      (should (string-match-p "In depth" (horizon-views-test--text)))
      (should (string-match-p "Have it written" (horizon-views-test--text)))
      (should-not horizon-report--busy)
      ;; What the agent hands in is checked before it is taken.
      (should (string-match-p "\\`Not taken.*JSON" (horizon-report-tool-write "{no")))
      (should (string-match-p "\\`Not taken" (horizon-report-tool-write "{\"type\":\"wobble\"}")))
      (should (string-match-p "\\`Not taken"
                              (horizon-report-tool-write
                               "{\"type\":\"stack\",\"children\":[{\"type\":\"chart\",\"wrong\":1}]}")))
      (should (string-match-p "bare array"
                              (horizon-report-tool-write
                               "{\"type\":\"stat\",\"label\":\"Days\",\"value\":[\"/\",120,[\"state\",\"pace\"]]}")))
      (should (string-match-p "\\`Taken"
                              (horizon-report-tool-write
                               "{\"type\":\"stat\",\"label\":\"Days\",\"value\":{\"expr\":[\"/\",120,[\"state\",\"pace\"]]}}")))
      (setq horizon-report--taken nil)
      (should (string-match-p "\\`Sound" (horizon-report-tool-check good)))
      (should (string-match-p "\\`Taken" (horizon-report-tool-write good)))
      (should (eq (plist-get horizon-report--taken :type) 'stack))
      (let ((horizon-report-agent-function
             (lambda (wish done) (push wish asked) (setq finish done))))
        ;; With numbers and no report yet, opening the view has one written.
        (should (horizon-report--due-p))
        (horizon-analytics)
        (should (equal asked '(nil)))
        (should horizon-report--busy)
        (should (string-match-p "The report is being written" (horizon-views-test--text)))
        ;; A second one is not begun beside it.
        (horizon-report-write "again")
        (should (equal asked '(nil)))
        (funcall finish horizon-report--taken)
        (should-not horizon-report--busy)
        (should (= (length (horizon-report-files)) 1))
        (should-not (horizon-report--due-p))
        (setq problems nil)
        (horizon-analytics)
        (should-not problems)
        (should (string-match-p "Nine of twelve first tries were right" (horizon-views-test--text)))
        (should (string-match-p "from 12 answers" (horizon-views-test--text)))
        (should (string-match-p "Write it anew" (horizon-views-test--text)))
        (should (cl-find-if (lambda (e) (and (eq (plist-get e :what) 'composed) (eq (plist-get e :kind) 'report)))
                            (horizon-log-events)))
        ;; In the learner's words; the one before is kept and can be shown.
        (horizon-report-write "only the evenings")
        (should (equal (car asked) "only the evenings"))
        (funcall finish (car (horizon-report--checked
                              "{\"type\":\"text\",\"text\":\"In the evening it goes best.\"}")))
        (should (= (length (horizon-report-files)) 2))
        (horizon-analytics)
        (should (string-match-p "In the evening it goes best" (horizon-views-test--text)))
        (should (string-match-p "Asked for: only the evenings\\."
                                (replace-regexp-in-string "[ \n]+" " " (horizon-views-test--text))))
        (should (string-match-p "Earlier reports: 1" (horizon-views-test--text)))
        (horizon-report-emit 'show (cadr (horizon-report-files)))
        (should (string-match-p "Nine of twelve" (horizon-views-test--text)))
        (should-not (string-match-p "In the evening it goes best" (horizon-views-test--text)))
        ;; No report comes: said, and the newest stays.
        (horizon-report-write)
        (funcall finish nil "nothing")
        (should-not horizon-report--busy)
        (should (= (length (horizon-report-files)) 2)))
      ;; Asking about the view hands the numbers over.
      (let (place)
        (cl-letf (((symbol-function 'horizon-ask) (lambda (&optional p) (setq place p))))
          (horizon-report-emit 'ask))
        (should (string-match-p "12 first tries, 9 of them right" (plist-get place :text)))))))

(defconst horizon-views-test--match
  "{\"title\":\"%s\",\"icon\":\"terminal\",\"pitch\":\"Make the shell do the typing you repeat.\",\"description\":\"You write small scripts that take over what you type again and again: loops over files, pipes that filter, functions with arguments. Each lesson ends with a script you keep and use the same day.\",\"why\":\"You ran the same three commands 212 times last month.\",\"request\":\"A course on shell scripting for someone who uses the shell daily but writes no scripts.\",\"categories\":[\"shell\",\"automation\"],\"goals\":[\"Write a loop over files\",\"Turn a repeated command into a function\"],\"related\":[\"pipes\"],\"special\":[\"awk\"],\"facts\":[\"The pipe is from 1973.\"],\"difficulty\":%d,\"hours\":6,\"lessons\":8,\"scene\":{\"type\":\"drawing\",\"frames\":[\"<path d='M5 5 L20 20'/>\",\"<path d='M5 20 L20 5'/>\"],\"hover\":[\"<circle cx='12' cy='12' r='6'/>\"],\"text\":\"A prompt that blinks\"}}"
  "A card as the agent hands it in: its title and its difficulty are filled in.")

(ert-deftest horizon/matches-are-cards-one-decides-and-the-agent-keeps ()
  "A card is checked, shown alone, decided; what happened is kept; the agent is asked when few wait."
  (horizon-views-test--with
    (require 'horizon-match)
    (let* ((horizon-match--queue nil) (horizon-match--current nil) (horizon-match--clock nil)
           (horizon-match--open nil) (horizon-match--busy nil) (horizon-match--turns nil)
           (horizon-match--since-turn 0) (horizon-match--wish-now nil)
           (reasons nil) (finish nil) (made nil)
           (horizon-match-agent-function (lambda (reason done) (push reason reasons) (setq finish done))))
      (cl-letf (((symbol-function 'horizon-new-course) (lambda (&optional request _material) (setq made request))))
        ;; What the map suggested waits as cards before the agent looked around; opening asks it.
        (horizon-set-pref :suggested '((:topic "Tides" :kind "wider" :why "The moon pulls.")))
        (should (equal (mapcar (lambda (card) (plist-get card :title)) (horizon-match-queue)) '("Tides")))
        (let ((horizon-match-low 1))
          (horizon-matches)
          (should-not problems)
          (should (string-match-p "The moon pulls" (horizon-views-test--text)))
          (should (string-match-p "none of yours waits yet" (car reasons)))
          (funcall finish t))
        (horizon-match--set-queue nil)
        (setq reasons nil horizon-match--current nil horizon-match--clock nil)
        ;; What the agent hands in is checked.
        (should (string-match-p "\\`Not taken.*JSON" (horizon-match-tool-add "{no")))
        (should (string-match-p "needs its title" (horizon-match-tool-add "{\"pitch\":\"x\"}")))
        (should (string-match-p "no icon \"wobble\""
                                (horizon-match-tool-add
                                 (string-replace "\"terminal\"" "\"wobble\"" (format horizon-views-test--match "Shell" 2)))))
        (should (string-match-p "hover"
                                (horizon-match-tool-add
                                 (string-replace ",\"hover\":[\"<circle cx='12' cy='12' r='6'/>\"]" ""
                                                 (format horizon-views-test--match "Shell" 2)))))
        (should-not (horizon-match-queue))
        (should (string-match-p "\\`Taken" (horizon-match-tool-add (format horizon-views-test--match "Shell scripts" 2))))
        (should (string-match-p "waits already" (horizon-match-tool-add (format horizon-views-test--match "Shell scripts" 2))))
        (dolist (title '("Regular expressions" "Git from the inside" "Nix flakes"))
          (should (string-match-p "\\`Taken" (horizon-match-tool-add (format horizon-views-test--match title 4)))))
        (should (= (length (horizon-match-queue)) 4))
        (should (string-match-p "shell-scripts | Shell scripts | shell, automation | 2 | 6 | agent"
                                (horizon-match-tool-queue)))
        ;; The agent orders, replaces and drops.
        (horizon-match-tool-order "nix-flakes")
        (should (equal (plist-get (car (horizon-match-queue)) :id) "nix-flakes"))
        (should (equal (horizon-match-tool-replace "nix-flakes" (format horizon-views-test--match "Nix flakes" 5))
                       "Replaced."))
        (should (= (plist-get (car (horizon-match-queue)) :difficulty) 5))
        (should (equal (horizon-match-tool-drop "regular-expressions" "stale") "Dropped."))
        (horizon-match-tool-order "shell-scripts")
        ;; One card is shown, with what can be done.
        (horizon-matches)
        (should-not problems)
        (should (equal horizon-match--current "shell-scripts"))
        (let ((text (horizon-views-test--text)))
          (should (string-match-p "Shell scripts" text))
          (should (string-match-p "Make the shell do the typing" text))
          (should (string-match-p "212 times" text))
          (should (string-match-p "1 of 3" text))
          (should (string-match-p "Not for me" text))
          (should-not (string-match-p "Git from the inside" text))
          (should-not (string-match-p "Write a loop over files" text)))
        (should (equal (mapcar #'car (seq-take (horizon-match--bar) 6)) '("x" "s" "c" "o" "a" "d")))
        ;; More about it.
        (horizon-match-emit 'details)
        (should-not problems)
        (should (string-match-p "Write a loop over files" (horizon-views-test--text)))
        (should (string-match-p "awk" (horizon-views-test--text)))
        ;; Asking hands the whole card over.
        (let (place)
          (cl-letf (((symbol-function 'horizon-ask) (lambda (&optional p) (setq place p))))
            (horizon-match-emit 'ask))
          (should (string-match-p "Learning goals: Write a loop over files" (plist-get place :text)))
          (should (string-match-p "The pipe is from 1973" (plist-get place :text))))
        ;; Later: it is noted, the next card is in front, and it was the third to wait: the agent is asked.
        (horizon-match-emit 'later)
        (should (member "A course on shell scripting for someone who uses the shell daily but writes no scripts."
                        (plist-get (horizon-state) :todo)))
        (should (equal horizon-match--current "nix-flakes"))
        (should (= (length reasons) 1))
        (should (string-match-p "only 2 cards wait" (car reasons)))
        (should (string-match-p "The agent works on the cards" (horizon-views-test--text)))
        (funcall finish t)
        (should-not horizon-match--busy)
        ;; A slip to the side does nothing; a swipe to the left says no.  Taken back.
        (with-current-buffer horizon-home-buffer
          (dotimes (_ 3) (horizon-match-swipe '(wheel-left)))
          (should (equal horizon-match--current "nix-flakes"))
          (setq horizon-match--swipe nil)
          (dotimes (_ 9) (horizon-match-swipe '(wheel-left))))
        (should (equal horizon-match--current "git-from-the-inside"))
        (should (equal (mapcar (lambda (card) (plist-get card :decision)) (horizon-match-decided)) '(later no)))
        (horizon-match-undo)
        (should (equal horizon-match--current "nix-flakes"))
        (should (= (length (horizon-match-decided)) 1))
        (should (string-match-p "decided already" (horizon-match-tool-add (format horizon-views-test--match "Shell scripts" 2))))
        ;; The filter leaves out what is too hard; a click on a category narrows too.
        (horizon-set-pref :match-filter '(:difficulty 4))
        (should (equal (mapcar (lambda (card) (plist-get card :id)) (horizon-match-deck)) '("git-from-the-inside")))
        (horizon-match-emit 'no-filter)
        (should (= (length (horizon-match-deck)) 2))
        ;; Create: the course is made from the card's words.
        (horizon-match-emit 'create)
        (should (string-match-p "\\`A course on shell scripting" made))
        (should (eq (plist-get (car (last (horizon-match-decided))) :decision) 'create))
        (should-error (horizon-match-undo))
        ;; What happened is there for the learner and for the agent.
        (let ((whats (mapcar (lambda (event) (plist-get event :what)) (horizon-match-events))))
          (dolist (what '(added replaced dropped shown opened asked decided agent undone filter))
            (should (memq what whats))))
        (should (string-match-p "2 cards decided" (horizon-match-tool-timeline)))
        (should (string-match-p "decision=later" (horizon-match-tool-timeline)))
        (setq problems nil)
        (horizon-match-timeline)
        (should-not problems)
        (should (string-match-p "decided: later" (horizon-views-test--text)))
        ;; What may hold a secret is never shown to the agent.
        (should (string-match-p "secret" (horizon-match-tool-file "~/.ssh/id_ed25519")))
        (dolist (name '("/home/x/.config/gh/hosts.yml" "/home/x/.zsh_history" "/home/x/.config/nix/nix.conf"
                        "/home/x/notes/api-key.txt" "/home/x/.local/share/atuin/key" "/home/x/.git-credentials"))
          (should (let ((case-fold-search t)) (string-match-p horizon-match--secret name))))
        (dolist (name '("/home/x/dev/author/README.md" "/home/x/dotfiles/flake.nix" "/home/x/vault/inbox.org"))
          (should-not (let ((case-fold-search t)) (string-match-p horizon-match--secret name))))
        (let* ((directory (file-name-as-directory (make-temp-file (expand-file-name "horizon-match-test" "~/") t)))
               (file (expand-file-name "notes.txt" directory)))
          (unwind-protect
              (progn
                (write-region "Fine words about tides.\n" nil file nil 'silent)
                (should (string-match-p "Fine words about tides" (horizon-match-tool-file file)))
                (write-region "deploy:\n  token = abcdefgh12345678\n" nil file nil 'silent)
                (should (string-match-p "looks like a key" (horizon-match-tool-file file))))
            (delete-directory directory t)))
        (should (string-match-p "Only under the home directory\\|There is no" (horizon-match-tool-file "/etc/passwd")))
        (should (string-match-p "learned" (horizon-match-tool-learner)))
        (should (string-match-p "\\`System: " (horizon-match-tool-machine)))
        ;; Of the browser: titles and sites, never an address in full.
        (cl-letf (((symbol-function '+firefox-history)
                   (lambda () '(("Tides explained" "https://www.example.org/tides?session=abc123" 1 7)
                                ("More tides" "https://example.org/more" 2 3))))
                  ((symbol-function '+firefox-tabs) (lambda () nil))
                  ((symbol-function '+firefox-bookmarks) (lambda () nil)))
          (let ((told (horizon-match-tool-browser)))
            (should (string-match-p "example.org 10" told))
            (should (string-match-p "- Tides explained (example.org)" told))
            (should-not (string-match-p "abc123" told))))
        (should (stringp (horizon-match-tool-prompts)))
        (should (stringp (horizon-match-tool-shell)))
        (should (stringp (horizon-match-tool-projects)))
        (should (stringp (horizon-match-tool-recent)))
        (should (string-match-p "horizon" (horizon-match-tool-packages "horizon")))
        (should (stringp (horizon-match-tool-usage)))))))

(ert-deftest horizon/mascot-moves-smoothly-between-its-frames ()
  "What lies between two frames is reckoned: parts move evenly, others fade."
  (horizon-views-test--with
    (let* ((parts '(("body" . "<circle cx='70' cy='60' r='20' fill='#888'/>")
                    ("wing" . "<path d='M90 60 l12 -6' stroke='#888'/>")
                    ("eyes" . "<circle cx='64' cy='54' r='2' fill='#222'/>")
                    ("shut" . "<path d='M62 54 h4' stroke='#222'/>")))
           (way (horizon-mascot--way '("body" "wing rotate(-10 96 58)" "eyes" "wing rotate(20 10 10)")
                                     '("body translate(0 -4)" "wing rotate(10 96 58)" "shut" "wing translate(4 0)")))
           (half (horizon-mascot--between way 0.5 parts))
           (start (horizon-mascot--between way 0.0 parts)))
      ;; A turn goes evenly, a part that was at rest is shifted from nothing.
      (should (string-search "rotate(0.00 96.00 58.00)" half))
      (should (string-search "translate(0.00 -2.00)" half))
      ;; A turn here, a shift there: the one comes to rest while the other sets in.
      (should (string-search "rotate(10.00 10.00 10.00) translate(2.00 0.00)" half))
      ;; What goes and what comes fade, the one over the other.
      (should (= 2 (cl-count-if (lambda (at) at) (list (string-search "opacity=\"0.50\"><circle cx='64'" half)
                                                         (string-search "opacity=\"0.50\"><path d='M62" half)))))
      ;; At its start the way is the first frame: nothing of the next, nothing faded.
      (should (string-search "rotate(-10.00 96.00 58.00)" start))
      (should-not (string-search "M62 54" start))
      (should-not (string-search "opacity" start))
      (should-not (horizon-ui--drawing-problem half))
      ;; A mascot drawn in parts gets so many steps from each frame to the next, round.
      (let* ((json (json-parse-string
                    (json-encode `((name . "Pip")
                                   (parts . ,(mapcar (lambda (part) (cons (intern (car part)) (cdr part))) parts))
                                   (moods . ((glad . [["body" "wing rotate(-10 96 58)" "eyes"]
                                                      ["body translate(0 -4)" "wing rotate(10 96 58)" "shut"]
                                                      ["body" "wing" "eyes"]])
                                             (waiting . [["body" "eyes"] ["body" "shut"]])
                                             (asleep . [["body" "shut"]])))))
                    :object-type 'alist :array-type 'list))
             (mascot (car (horizon-mascot--from-json json)))
             (drawn (plist-get (plist-get mascot :moods) 'glad)))
        (should mascot)
        (should (eq drawn (horizon-mascot--smooth-frames mascot 'glad 1)))
        (let ((frames (horizon-mascot--smooth-frames mascot 'glad 4)))
          (should (= 12 (length frames)))
          (should-not (cl-some #'horizon-ui--drawing-problem frames))
          ;; Reckoned once.
          (should (eq frames (horizon-mascot--smooth-frames mascot 'glad 4))))
        ;; One frame only: nothing to move between.
        (should (= 1 (length (horizon-mascot--smooth-frames mascot 'asleep 8))))
        ;; On the home view: the learner's number decides, and a round takes as long as before.
        (horizon-set-pref :mascot t)
        (horizon-set-pref :mascot-own mascot)
        (horizon-set-pref :mascot-smooth 2)
        (cl-letf (((symbol-function 'horizon-mascot-mood) (lambda (&rest _) 'glad)))
          (let ((picture (car (horizon-ui-children (horizon-mascot-node 0)))))
            (should (= 9 (length (horizon-ui-prop picture :frames))))
            (should (< (abs (- (/ 0.7 3) (horizon-ui-prop picture :every))) 0.001))
            ;; Under the mouse it goes on as it moves, bobbing, at the same pace.
            (should (= 9 (length (horizon-ui-prop picture :hover))))
            (should (= (horizon-ui-prop picture :every) (horizon-ui-prop picture :hover-every)))
            (should-not (cl-some #'horizon-ui--drawing-problem (horizon-ui-prop picture :hover)))
            (should (cl-some (lambda (entry) (and (consp entry) (string-prefix-p "Move more smoothly" (car entry))
                                                  (equal '(emit mascot-smoother 2) (cdr entry))))
                             (horizon-ui-prop picture :menu))))
          ;; Fewer and more, within what is told apart.
          (should (= 0 (horizon-mascot-smoother -2)))
          (should (= 0 (horizon-mascot-smoother -2)))
          (should (eq drawn (horizon-ui-prop (car (horizon-ui-children (horizon-mascot-node 0))) :frames)))
          (should (= horizon-mascot-smooth-most (horizon-mascot-smoother 40)))
          ;; By name, as the variable and the settings say it.
          (dolist (name '(static min compromise default average max))
            (horizon-set-pref :mascot-smooth name)
            (should (= (cdr (assq name horizon-mascot-smooth-levels)) (horizon-mascot-between))))
          (should (= 0 (cdr (assq 'static horizon-mascot-smooth-levels))))
          (should (< 0 (cdr (assq 'compromise horizon-mascot-smooth-levels))
                     (cdr (assq 'max horizon-mascot-smooth-levels))))
          (horizon-set-pref :mascot-smooth nil)
          (let ((horizon-mascot-smooth 3)) (should (= 3 (horizon-mascot-between))))
          (let ((horizon-mascot-smooth 'static)) (should (= 0 (horizon-mascot-between))))
          (horizon-set-pref :mascot-smooth 2))
        ;; Said in words: the model answers with the number alone, the mascot stays.
        (let ((horizon-author-function
               (lambda (prompt system callback)
                 (should (string-search "Between two of its frames 2 are reckoned now" prompt))
                 (should (string-search "\"smooth\"" system))
                 (funcall callback "{\"smooth\": 9}" nil))))
          (horizon-mascot-customize "a little smoother" (horizon-pref :mascot-own))
          (should (= 9 (horizon-mascot-between)))
          (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :name)))))
      ;; The sun turns its rays in as many steps.
      (horizon-set-pref :mascot-own nil)
      (should (= 20 (length (horizon-mascot--sun 'glad nil 5))))
      (should (= 6 (length (horizon-mascot--sun 'asleep nil 3))))
      (dolist (frame (horizon-mascot--sun 'asleep nil 3)) (should-not (horizon-ui--drawing-problem frame))))))

(ert-deftest horizon/a-tip-is-always-there-and-may-wait-for-its-condition ()
  "With nothing new to show, one of Horizon's own comes again; the agent's
tip with a condition waits until it holds; every tip has an icon."
  (require 'horizon-usage)
  (horizon-views-test--with
    (horizon-views-test--with-tips
      (let ((horizon-home-function #'horizon) (horizon-views-test--flag nil))
        (cl-letf (((symbol-function 'strata-record-file) (lambda (&rest _) nil))
                  ((symbol-function 'run-at-time) (lambda (&rest _) nil)))
          (horizon)
          ;; Every one of Horizon's own that fits was shown a moment ago.
          (let ((names (mapcar #'cadr (horizon-tips-own-candidates 'home))))
            (should names)
            (cl-letf (((symbol-function 'horizon-tips-own--last)
                       (lambda () (cl-loop for name in (mapcar #'car horizon-tips-own) for n from 0
                                           collect (cons name (- (float-time) n))))))
              (should-not (horizon-tips-own-next 'home))
              ;; The place is not empty for that: the one longest not shown comes again.
              (should (horizon-tips-own-next 'home nil t))
              (horizon-tips-look)
              (should (plist-get horizon-tips--current :own))
              (horizon-tips--leave)
              ;; A tip of the agent's that waits for its condition does not come before it holds.
              (should (string-match-p "Queued as"
                                      (horizon-tips-tool-add "The flag is up: look at the map of concepts." 20 "the flag"
                                                             nil nil nil nil nil nil "(bound-and-true-p horizon-views-test--flag)")))
              (should (string-match-p "only when (bound-and-true-p horizon-views-test--flag), which does not hold now"
                                      (horizon-tips-tool-queue)))
              (horizon-tips-look)
              (should (plist-get horizon-tips--current :own))
              (horizon-tips--leave)
              (setq horizon-views-test--flag t)
              (should (string-match-p "which holds now" (horizon-tips-tool-queue)))
              (horizon-tips-look)
              (should (equal "The flag is up: look at the map of concepts." (plist-get horizon-tips--current :text)))
              ;; Given no icon, it has one all the same.
              (should (plist-get (plist-get horizon-tips--current :icon) :name))
              (should-not problems))))
        ;; A condition that does not read is refused.
        (should (string-match-p "one Lisp form that reads"
                                (horizon-tips-tool-add "Something else entirely about shelves." 20 "x"
                                                       nil nil nil nil nil nil "(broken")))
        ;; A turn of the agent that never came back does not keep the next away for good.
        (setq horizon-tips--busy (- (float-time) 700))
        (horizon-tips--may-think-p)
        (should-not horizon-tips--busy)))))

(defvar horizon-views-test--flag nil "Set by a test of the tips: a condition reads it.")

(defconst horizon-views-test--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Where this file is, to find the files beside Horizon.")

(ert-deftest horizon/every-key-of-the-menu-finds-its-command ()
  ;; A key bound before Horizon is loaded needs an autoload, or it fails
  ;; the first time it is pressed.
  (let ((file (expand-file-name "../../+horizon.el" horizon-views-test--directory)))
    (skip-unless (file-readable-p file))
    (with-temp-buffer
      (insert-file-contents file)
      (let ((text (buffer-string)) (start 0) missing)
        (should (string-match "(map! :leader" text))
        (setq start (match-beginning 0))
        (while (string-match "#'\\([-+/a-z]+\\)" text start)
          (let ((name (match-string 1 text)))
            (setq start (match-end 0))
            (unless (or (string-match-p (format "(autoload '%s " (regexp-quote name)) text)
                        (string-match-p (format "(defun %s " (regexp-quote name)) text))
              (push name missing))))
        (should-not missing)))))

(ert-deftest horizon/shelf-added-looked-through-and-put-on ()
  (skip-unless (executable-find "git"))
  (horizon-views-test--with
    (let* ((horizon-shelf-directory (expand-file-name "shelves/" root))
           (far (expand-file-name "far/" root))
           (process-environment (append '("GIT_AUTHOR_NAME=Horizon" "GIT_AUTHOR_EMAIL=horizon@localhost"
                                          "GIT_COMMITTER_NAME=Horizon" "GIT_COMMITTER_EMAIL=horizon@localhost"
                                          "GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_SYSTEM=/dev/null")
                                        process-environment)))
      ;; Someone's shelf, somewhere else: one course on it.
      (make-directory far t)
      (horizon-shelf--git far "init" "--quiet")
      (horizon-course-export (horizon-course "garden") (expand-file-name "garden.org" far))
      (with-temp-file (expand-file-name "notes.org" far) (insert "Not a course.\n"))
      (horizon-shelf--git far "add" ".")
      (horizon-shelf--git far "commit" "--quiet" "-m" "A garden")
      ;; Added by its address, it is beside the others with its courses.
      (horizon-shelf-add far "Friends")
      (should (equal '("friends") (mapcar #'car (horizon-shelves-list))))
      (let ((courses (horizon-shelf-courses (cdr (car (horizon-shelves-list))))))
        (should (= 1 (length courses)))
        (should (equal "A garden" (plist-get (car courses) :title)))
        (should (= 2 (plist-get (car courses) :lessons)))
        ;; The view shows it, and taking it in makes it one of the learner's.
        (horizon-shelves)
        (should-not problems)
        (should (string-match-p "friends\\(.\\|\n\\)*A garden\\(.\\|\n\\)*Take in" (horizon-views-test--text)))
        (horizon-views--emit 'take (plist-get (car courses) :file))
        (should (horizon-course "garden-2")))
      (should-error (horizon-shelf-add far "Friends") :type 'user-error)
      ;; One of the learner's put on the shelf: committed there, not pushed.
      (horizon-shelf-put (horizon-course "garden-2") "friends")
      (let ((directory (cdr (car (horizon-shelves-list)))))
        (should (file-exists-p (expand-file-name "garden-2.org" directory)))
        (should (string-match-p "Add A garden" (horizon-shelf--git directory "log" "--oneline" "-1")))
        (should (equal "1" (horizon-shelf--git far "rev-list" "--count" "HEAD")))))))

(ert-deftest horizon/something-to-read-is-written-as-a-file ()
  (horizon-views-test--with
    (let* ((sent nil)
           (horizon-material-directory (expand-file-name "material/" root))
           (horizon-author-function
            (lambda (prompt system callback)
              (setq sent (cons prompt system))
              (funcall callback "```org\n#+title: Watering at a glance\n\n* When\n| Bed | How often |\n| sun | daily |\n```" nil))))
      (horizon-set-pref :wishes "tables before prose")
      (unwind-protect
          (progn
            (horizon-write-material "a cheat sheet on watering" "They are in the course \"A garden\".")
            (should (string-match-p "cheat sheet on watering" (car sent)))
            (should (string-match-p "A garden" (car sent)))
            (should (string-match-p "tables before prose" (car sent)))
            (let ((file (expand-file-name "watering-at-a-glance.org" horizon-material-directory)))
              (should (file-exists-p file))
              (with-temp-buffer
                (insert-file-contents file)
                ;; The document itself, without the fence it came in.
                (should (string-prefix-p "#+title: Watering at a glance" (buffer-string)))
                (should-not (string-match-p "```" (buffer-string))))))
        (dolist (buffer (buffer-list))
          (when (and (buffer-file-name buffer)
                     (string-prefix-p root (buffer-file-name buffer)))
            (kill-buffer buffer)))))))

(ert-deftest horizon/map-shows-what-the-model-suggests ()
  (horizon-views-test--with
    (let* ((sent nil)
           (horizon-author-function
            (lambda (prompt system callback)
              (setq sent (cons prompt system))
              (funcall callback
                       "{\"suggestions\": [{\"topic\": \"Composting\", \"kind\": \"related\", \"why\": \"Feeds the beds.\"}]}"
                       nil))))
      (horizon-map)
      (horizon-views-suggest)
      (should (string-match-p "A garden" (car sent)))
      (should (string-match-p "Sun: next" (car sent)))
      (should-not problems)
      (let ((text (horizon-views-test--text)))
        (should (string-match-p "Composting · related" text))
        (should (string-match-p "Feeds the beds" text))
        (should (string-match-p "Make a course" text))))))

(ert-deftest horizon/mascot-answers-the-mouse ()
  "Under the mouse the mascot looks up, a click makes it jump and say the
next of its remarks, and its menu has what it can do."
  (horizon-views-test--with
   (horizon-set-pref :mascot t)
   ;; Every mood has frames for the mouse on it and for a click, all drawable.
   (dolist (mood horizon-mascot-moods)
     (dolist (doing '(hover poke))
       (let ((frames (horizon-mascot--sun mood doing)))
         (should (cdr frames))
         (should-not (equal frames (horizon-mascot--sun mood)))
         (dolist (frame frames) (should-not (horizon-ui--drawing-problem frame))))))
   (let ((horizon-mascot--poked 0.0) (horizon-mascot--said 0))
     (cl-flet ((picture () (car (horizon-ui-children (horizon-mascot-node 2))))
               (words () (horizon-ui-prop (cadr (horizon-ui-children (horizon-mascot-node 2))) :text)))
       ;; As it is: it says what is due, looks up under the mouse, can be clicked.
       (should (string-match-p "2 things are due" (words)))
       ;; Under the mouse it shows a picture as often as it does anyway.
       (let ((turns (max 1 (round (/ 0.2 (horizon-ui-prop (picture) :every))))))
         (should (equal (horizon-mascot--sun 'waiting 'hover turns) (horizon-ui-prop (picture) :hover)))
         (should (= (* 6 turns) (length (horizon-ui-prop (picture) :hover))))
         (should (< (abs (- (/ 0.2 turns) (horizon-ui-prop (picture) :hover-every))) 0.001)))
       (should (equal '(emit mascot-poke) (horizon-ui-prop (picture) :action)))
       (let ((menu (horizon-ui-prop (picture) :menu)))
         (should (equal '(emit review) (cdr (assoc "Review what is due (2)" menu))))
         (should (equal '(emit lesson "garden" "light") (cdr (assoc "Go on: Light" menu))))
         (should (equal '(emit mascot-how still) (cdr (assoc "Stand still" menu))))
         (should (assoc "Have one of my own drawn…" menu))
         (should-not (assoc "The sun again" menu)))
       ;; It has more than one thing to say, each in one line beside it.
       (let ((remarks (horizon-mascot-remarks 'waiting 2)))
         (should (>= (length remarks) 4))
         (should (cl-find-if (lambda (remark) (string-match-p "Next would be \"Light\"" remark)) remarks))
         (dolist (remark remarks) (should (< (length remark) 80))))
       ;; A click: it jumps for a moment and says the next thing.
       (horizon-mascot-poke)
       (should (equal (horizon-mascot--sun 'waiting 'poke) (horizon-ui-prop (picture) :frames)))
       (should-not (horizon-ui-prop (picture) :hover))
       (should (string-match-p "Next would be" (words)))
       ;; Then it is as it was, and goes on saying what it said last.
       (setq horizon-mascot--poked (- (float-time) 5))
       (should (equal (horizon-mascot--sun 'waiting nil (1+ (horizon-mascot-between))) (horizon-ui-prop (picture) :frames)))
       (should (string-match-p "Next would be" (words)))
       ;; From the home view, by its place there.
       (let ((horizon-ui-frontend 'graphical))
         (horizon)
         (should-not problems)
         (with-current-buffer horizon-home-buffer
           (should (cl-find-if (lambda (spot) (equal (plist-get (cdr spot) :act) '(emit mascot-poke)))
                               horizon-ui--spots))
           (let ((before horizon-mascot--said))
             (cl-letf (((symbol-function 'run-at-time) #'ignore))
               (horizon-ui-run '(emit mascot-poke)))
             (should (= (1+ before) horizon-mascot--said)))
           ;; Standing still it neither looks up nor jumps, and says so in its menu.
           (horizon-ui-run '(emit mascot-how still))))
       (should (eq 'still (horizon-pref :mascot)))
       (should-not (horizon-ui-prop (picture) :hover))
       (should (= 1 (length (horizon-ui-prop (picture) :frames))))
       (should (assoc "Move again" (horizon-ui-prop (picture) :menu)))
       ;; Sent away, it is gone until the settings bring it back.
       (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit mascot-how nil)))
       (should-not (horizon-mascot-node 2))))))

(ert-deftest horizon/timeline-and-analytics-read-the-log ()
  (horizon-views-test--with
    (horizon-log :what 'answer :course "garden" :lesson "light" :part 'pick :concept "sun"
                 :credit 1 :first t :hints 0 :seconds 9)
    (horizon-log :what 'answer :course "garden" :lesson "light" :part 'number :concept "sun"
                 :credit 0 :first t :hints 1 :seconds 20)
    (horizon-log :what 'lesson :course "garden" :lesson "light" :exercises 2 :right 1 :seconds 120)
    (horizon-log :what 'composed :kind 'lesson :course "garden" :lesson "light" :steps 3
                 :problems-first 1 :problems 0 :repaired t :variety 0.5 :used-lisp nil :seconds 90)
    (horizon-log :what 'asked :kind 'why :course "garden" :lesson "light" :ok t :seconds 12)
    (horizon-timeline)
    (should-not problems)
    (let ((text (horizon-views-test--text)))
      (should (string-match-p "Lesson: Light" text))
      (should (string-match-p "2 answers in all" text)))
    (horizon-analytics)
    (should-not problems)
    (let ((text (horizon-views-test--text)))
      (should (string-match-p "50 %" text))
      (should (string-match-p "1 of 2 answers" text))
      (should (string-match-p "pick" text))
      (should (string-match-p "Valid after one repair" text))
      (should (string-match-p "why" text)))))

(ert-deftest horizon/overviews-are-fine-with-nothing-there ()
  (horizon-test--with-state
    (let (problems)
      (cl-letf* ((set-tree (symbol-function 'horizon-ui-set-tree))
                 ((symbol-function 'horizon-ui-set-tree)
                  (lambda (tree) (setq problems (append problems (funcall set-tree tree))))))
        (unwind-protect
            (dolist (view '(horizon-map horizon-timeline horizon-analytics horizon-settings))
              (funcall view)
              (should-not problems))
          (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer)))))))

(ert-deftest horizon/gallery-shows-every-part ()
  (horizon-views-test--with
    (horizon-gallery)
    (should-not problems)
    (let ((text (horizon-views-test--text)))
      (dolist (entry horizon-ui-parts)
        (should (string-match-p (format "^ *▸ %s: " (regexp-quote (symbol-name (car entry)))) text))))
    ;; An example opens and is live.
    (with-current-buffer horizon-home-buffer
      (horizon-ui-run '(toggle "gallery-table"))
      (should (string-match-p "(\\+ 1 2)" (horizon-views-test--text))))
    ;; Every part can be tried: it has an example, and the example fits it.
    (dolist (entry horizon-ui-parts)
      (let ((example (or (plist-get (cdr entry) :example) (cdr (assq (car entry) horizon-views--examples)))))
        (should example)
        (should (eq (plist-get example :type) (car entry)))
        (should-not (cdr (horizon-ui-check (copy-tree example))))))))

(ert-deftest horizon/settings-are-kept ()
  (horizon-views-test--with
    (let ((horizon-gamification 'minimal) (horizon-ui-frontend 'auto) (horizon-author-lisp t))
      (horizon-settings)
      (should-not problems)
      (with-current-buffer horizon-home-buffer
        (horizon-views--emit 'pref :gamification 'off)
        (horizon-views--emit 'pref :hint-delays nil))
      (should (eq (horizon-pref :gamification) 'off))
      (should (eq horizon-gamification 'off))
      (should-not (horizon-pref :hint-delays '(45 100)))
      (should-not problems))))

(ert-deftest horizon/intake-does-not-answer-for-the-learner ()
  (horizon-test--with-state
    (let* ((probe (lambda (n)
                    (list :id (format "p%d" n) :kind 'probe :question (format "Which is it, %d?" n)
                          :options (list (list :text "right" :right t) (list :text "wrong")
                                         (list :text "also wrong") (list :text "wrong again")))))
           (intake (horizon--mix-probes
                    (list :topic "Bread" :request "bread"
                          :questions (cons (list :id "aim" :kind 'ask :question "What for?"
                                                 :options (list (list :text "Wheat") (list :text "Rye")))
                                           (mapcar probe (number-sequence 1 12)))))))
      ;; The right option is not always the first any more, and stays right.
      (let ((firsts (cl-count-if (lambda (question)
                                   (plist-get (car (plist-get question :options)) :right))
                                 (cdr (plist-get intake :questions)))))
        (should (< firsts 9)))
      (dolist (question (cdr (plist-get intake :questions)))
        (should (= 1 (cl-count-if (lambda (option) (plist-get option :right)) (plist-get question :options))))
        (should (= 4 (length (plist-get question :options)))))
      (unwind-protect
          (progn
            (horizon--show (horizon--intake-tree intake))
            (with-current-buffer horizon-home-buffer
              (setq horizon--questions intake)
              ;; Untouched: no aim was given, and no probe was answered.
              (should-not (cdr (assoc "aim" (horizon--intake-answers))))
              (should-not (cdr (assoc "p1" (horizon--intake-answers))))
              (horizon-ui-run '(set "aim" 1))
              (should (equal (cdr (assoc "aim" (horizon--intake-answers))) "Rye"))))
        (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer))))))

(ert-deftest horizon/course-built-on-material ()
  (horizon-test--with-state
    (let* ((sent nil)
           (horizon-author-function
            (lambda (prompt system callback)
              (push (cons prompt system) sent)
              (funcall
               callback
               (cond ((eq system horizon-author--intake-system)
                      "{\"topic\": \"Beds\", \"questions\": [{\"id\": \"aim\", \"kind\": \"ask\", \"question\": \"What for?\", \"options\": [\"Herbs\", \"Roots\"]}]}")
                     ((eq system horizon-author--outline-system)
                      "{\"title\": \"Beds\", \"summary\": \"Two beds.\", \"concepts\": [{\"id\": \"bed\", \"name\": \"Bed\", \"summary\": \"Where plants grow.\"}], \"units\": [{\"title\": \"One\", \"lessons\": [{\"title\": \"A bed\", \"objective\": \"Choose a bed.\", \"concepts\": [\"bed\"], \"idea\": \"Pick.\"}]}]}")
                     (t "{\"scheme\": \"Ask.\", \"steps\": [{\"type\": \"stack\", \"children\": [{\"type\": \"number\", \"id\": \"q\", \"prompt\": \"How wide?\", \"concept\": \"bed\", \"answer\": 120}]}]}"))
               nil))))
      (unwind-protect
          (progn
            (horizon-new-course "beds" "The bed by the wall is 120 cm wide.")
            ;; The material goes along from the first question on.
            (should (string-match-p "120 cm wide" (car (car sent))))
            (with-current-buffer horizon-home-buffer (horizon--make-course))
            (let ((course (car (horizon-courses))))
              ;; It is kept in the course file, and every lesson is composed with it.
              (should (equal (plist-get course :material) "The bed by the wall is 120 cm wide."))
              ;; The icon alone is drawn from what the course is, not from it.
              (should (cl-every (lambda (request)
                                  (or (string-prefix-p horizon-author--icon-system (cdr request))
                                      (string-match-p "120 cm wide" (car request))))
                                sent))
              ;; Questions, plan, introduction, icon, the one lesson.
              (should (= 5 (length sent)))))
        (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer))))))

(ert-deftest horizon/one-model-for-everything ()
  ;; inbox 2026-12-25: a global model variable and a command to select.
  "The model and how hard it thinks are chosen in one place, remembered, shown
in the settings, and every request is sent with them."
  (defvar familiar-models)
  (horizon-views-test--with
    (let ((horizon-model nil) (horizon-effort nil) (familiar-models '((fast . small) (deep . large))) sent)
      (cl-letf (((symbol-function 'familiar-agent-available-p) (lambda (&rest _) t))
                ((symbol-function 'familiar-request)
                 (lambda (_prompt &rest keys) (push (list (plist-get keys :model) (plist-get keys :effort) (plist-get keys :via)) sent))))
        ;; Nothing chosen: the newest Opus by the agent's own name for it,
        ;; whatever familiar's tiers say; no effort asked for.
        (horizon-author--familiar "p" "s" #'ignore)
        (should (equal '(opus nil agent) (car sent)))
        (should (equal "Opus, the newest" (horizon-model-label)))
        ;; What the agent reports it to have been is said by its version.
        (should (equal "Opus 5.6" (horizon-model-label "claude-opus-5-6")))
        (horizon-select-model 'claude-sonnet-5-6)
        (horizon-select-effort 'low)
        (should (eq 'claude-sonnet-5-6 horizon-model))
        (should (equal "Sonnet 5.6" (horizon-model-label)))
        (horizon-author--familiar "p" "s" #'ignore)
        (should (equal '(claude-sonnet-5-6 low agent) (car sent)))
        ;; The old name of the option still means it.
        (should (eq 'claude-sonnet-5-6 (symbol-value 'horizon-author-model)))
        ;; Remembered: forgotten here, it is back from the state.
        (setq horizon-model nil horizon-effort nil horizon--state nil)
        (horizon-apply-prefs)
        (should (equal '(claude-sonnet-5-6 low) (list horizon-model horizon-effort)))
        (should-error (horizon-select-effort 'frantic))
        ;; The settings say which, offer the others, and one named by hand.
        (horizon-select-model 'some-model-of-tomorrow)
        (horizon-settings)
        (should-not problems)
        (with-current-buffer horizon-home-buffer
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (dolist (words '("The model: some-model-of-tomorrow" "Fable 5.2" "Haiku 5.5" "How hard it thinks" "Another model, by name"))
              (should (string-search words text)))))
        (horizon-views--emit 'pref :model nil)
        (should-not horizon-model)
        (horizon-author--familiar "p" "s" #'ignore)
        (should (equal '(opus low agent) (car sent)))))))

(ert-deftest horizon/the-learner-says-who-they-are ()
  ;; inbox 2026-12-25: optional fields about the learner, used by every call.
  "What the learner says about themselves is optional, kept, asked for once on
the home view, sorted into fields by the model, and goes with every request."
  (horizon-views-test--with
    (let ((horizon--about-later nil) sent answer)
      (progn
        (let ((horizon-author-function
               (lambda (prompt system callback) (push (list prompt system) sent) (when answer (funcall callback answer nil)))))
          ;; Nothing said: nothing about the learner is added to a request
          ;; (only how the model notes what it learns), and the home view asks.
          (should-not (horizon-about-text))
          (horizon-author-ask "p" "the system" #'ignore)
          (should (string-prefix-p "the system\n\nIf, while doing this" (nth 1 (car sent))))
          (should-not (string-search "Who the learner is" (nth 1 (car sent))))
          (let ((horizon-home-function #'horizon))
            (horizon)
            (with-current-buffer horizon-home-buffer
              (should (string-search "Who are you?" (buffer-string)))
              ;; Put off: not asked again in this Emacs, but nothing is decided.
              (horizon--home-emit 'about-later)
              (should-not (string-search "Who are you?" (buffer-string)))
              (should-not (horizon-pref :about-asked))))
          ;; A field by hand; blank forgets it.
          (horizon-set-about :name "Robin")
          (horizon-set-about :interests "  sailing, bread  ")
          (should (equal "sailing, bread" (horizon-about :interests)))
          (horizon-set-about :name "  ")
          (should-not (horizon-about :name))
          (horizon-author-ask "p" "the system" #'ignore)
          (should (string-prefix-p "the system\n\nWho the learner is" (nth 1 (car sent))))
          (should (string-search "- interests: sailing, bread" (nth 1 (car sent))))
          (should-not (string-search "name:" (nth 1 (car sent))))
          ;; In their own words: kept whole when the model does not answer …
          (horizon-set-pref :about nil)
          (horizon-introduce-yourself "I am Robin, a nurse, I speak Dutch and English.")
          (should (equal "I am Robin, a nurse, I speak Dutch and English." (horizon-about :more)))
          (should (horizon-pref :about-asked))
          (should (string-search "The learner writes:" (car (car sent))))
          ;; … and sorted into the fields when it does, nothing made up.
          (horizon-set-pref :about nil)
          (setq answer "{\"name\": \"Robin\", \"profession\": \"nurse\", \"languages\": \"Dutch, English\", \"age\": \"\", \"shoe\": \"44\"}")
          (horizon-introduce-yourself "I am Robin, a nurse, I speak Dutch and English.")
          (should (equal '(:name "Robin" :languages "Dutch, English" :profession "nurse")
                         (cl-loop for (key) in horizon-about-fields
                                  when (horizon-about key) append (list key (horizon-about key)))))
          ;; The settings show it, each field to change; the home view asks no more.
          (setq answer nil)
          (horizon-settings)
          (should-not problems)
          (with-current-buffer horizon-home-buffer
            (dolist (words '("About you" "Name: Robin" "What you do: nurse" "Interests…" "Forget all of it"))
              (should (string-search words (buffer-substring-no-properties (point-min) (point-max))))))
          (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Rotterdam")))
            (horizon-views--emit 'about :location))
          (should (equal "Rotterdam" (horizon-about :location)))
          (setq horizon--about-later nil horizon-views--current nil)
          (let ((horizon-home-function #'horizon))
            (horizon)
            (with-current-buffer horizon-home-buffer
              (should-not (string-search "Who are you?" (buffer-string))))))))))

(ert-deftest horizon/what-is-being-made-is-shown-everywhere ()
  ;; inbox 2026-12-25: a progress bar to hover and click, with the model's
  ;; tokens; an indicator for all background work.
  "Every request is kept with its time and tokens; the mode line says whether
none, one or several wait; the view shows all of it; a progress bar is a place."
  (defvar familiar-models)
  (require 'horizon-indicator)
  (horizon-views-test--with
    (let ((horizon-author--requests nil) (horizon-model 'large) (horizon-effort nil)
          (horizon-indicator 'always)
          (horizon-indicator--ended nil) (horizon-indicator--failed nil)
          (horizon-author-request-functions (list #'horizon-indicator--note))
          callbacks)
      (cl-letf (((symbol-function 'familiar-agent-available-p) (lambda (&rest _) t))
                ((symbol-function 'familiar-request)
                 (lambda (_prompt &rest keys) (push (plist-get keys :callback) callbacks))))
        ;; Nothing: idle, and still there to click on.
        (should (equal '(idle . 0) (horizon-indicator-state)))
        (should (string-search "nothing is being made" (horizon-indicator-words)))
        (should (get-text-property 1 'local-map (horizon-indicator-string)))
        ;; The mode line of the configuration leaves a part alone that names itself.
        (should (eq 'horizon (get-text-property 1 '+modeline-element (horizon-indicator-string))))
        (let ((horizon-indicator 'busy)) (should (equal "" (horizon-indicator-string))))
        ;; One: what it is for is said.
        (horizon-author--familiar "p" horizon-author--icon-system #'ignore)
        (should (equal '(one . 1) (horizon-indicator-state)))
        (should (string-search "icon" (horizon-indicator-string)))
        (should (string-search "an icon" (horizon-indicator-words)))
        ;; Several: their number.
        (horizon-author--familiar "p" horizon-author--outline-system #'ignore)
        (should (equal '(many . 2) (horizon-indicator-state)))
        (should (string-search " 2" (horizon-indicator-string)))
        (should (string-search "2 things are being made at once" (horizon-indicator-words)))
        ;; Under the mouse: one line, however much there is, so that the echo
        ;; area does not grow and push the mode line away from the mouse.
        (let ((tooltip-mode nil))
          (should-not (string-search "\n" (horizon-indicator-help)))
          (should (<= (string-width (horizon-indicator-help)) (frame-width)))
          (should (string-search "an icon" (horizon-indicator-help))))
        ;; The pictures differ: none, one, several, and from frame to frame.
        (let ((pictures (list (horizon-indicator--svg 'idle 0 0 16) (horizon-indicator--svg 'one 1 0 16)
                              (horizon-indicator--svg 'many 3 0 16) (horizon-indicator--svg 'one 1 1 16)
                              (horizon-indicator--svg 'done 0 0 16) (horizon-indicator--svg 'failed 0 0 16))))
          (should (= 6 (length (delete-dups (copy-sequence pictures)))))
          (when (libxml-available-p)
            (dolist (picture pictures)
              (with-temp-buffer (insert picture)
                                (should (eq 'svg (car (libxml-parse-xml-region (point-min) (point-max)))))))))
        ;; The view while they wait.
        (horizon-progress)
        (should-not problems)
        (with-current-buffer horizon-home-buffer
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (dolist (words '("2 things are being made at once" "an icon" "the plan of a course" "large" "Courses that are not whole yet" "Since the beginning"))
              (should (string-search words text)))))
        ;; One comes back with what it took, the other fails.
        (funcall (nth 1 callbacks) "{}" (list :tokens '(:input 12400 :output 950 :cached 8000) :seconds 41.0
                                              :first-token 2.0 :equivalent 0.25 :model 'large))
        (should (equal '(one . 1) (horizon-indicator-state)))
        (funcall (nth 0 callbacks) nil (list :status "no network"))
        (should (equal '(failed . 0) (horizon-indicator-state)))
        (should (string-search "Failed: the plan of a course (no network)" (horizon-indicator-words)))
        (let ((usage (horizon-author-usage)))
          (should (equal '(2 0 1 12400 950 8000)
                         (mapcar (lambda (key) (plist-get usage key)) '(:count :flying :failed :input :output :cached)))))
        ;; Written down: the sum since the beginning has it too.
        (let ((events (seq-filter (lambda (event) (eq (plist-get event :what) 'request)) (horizon-log-events))))
          (should (= 2 (length events)))
          (should (equal 12400 (plist-get (horizon-author-usage events) :input)))
          (should (equal 1 (plist-get (horizon-author-usage events) :failed))))
        (horizon-progress)
        (should-not problems)
        (with-current-buffer horizon-home-buffer
          (let ((text (buffer-substring-no-properties (point-min) (point-max))))
            (dolist (words '("Nothing is being made right now" "12.4k" "950" "8.0k" "41 s" "failed: no" "$0.25"))
              (should (string-search words text)))))
        ;; Looked at: the mark of the failure goes.
        (cl-letf (((symbol-function 'horizon-progress) #'ignore)) (horizon-indicator-open))
        (setq horizon-indicator--ended nil)
        (should (equal '(idle . 0) (horizon-indicator-state)))
        ;; A bar with something to say is a place to hover and click.
        (horizon-ui-test--with-view
            '(:type stack :children
              ((:type progress :id "bar" :props (:label "Composed" :value 3 :max 13 :info "under way: Bed 4"
                                                 :action (emit progress) :does "all of it"))
               (:type progress :id "plain" :props (:label "Plain" :value 1 :max 2))))
          (goto-char (point-min))
          (search-forward "Composed")
          (let ((place (get-text-property (point) 'horizon-ui-place)))
            (should (equal '(emit progress) (plist-get place :act)))
            (should (string-search "under way: Bed 4" (horizon-ui-describe place)))
            (should (string-search "click: all of it" (horizon-ui-describe place))))
          (search-forward "Plain")
          (should-not (get-text-property (point) 'horizon-ui-place)))))))

(ert-deftest horizon/a-course-has-an-icon ()
  "A course wears an icon of the library until the model has drawn one;
what is drawn is text in the course file and is refused when it is none."
  ;; The library: more than the 25 asked for, every one fit to be shown.
  (should (>= (length horizon-icon-library) 25))
  (should (= (length horizon-icon-library) (length (delete-dups (horizon-icon-names)))))
  (dolist (entry horizon-icon-library)
    (should-not (horizon-icon-problems (list :name (car entry))))
    (should-not (horizon-icon--frame-problem (nth 3 entry)))
    (should (memq (nth 1 entry) horizon-icon-moves))
    ;; It moves: more than one frame under the mouse.
    (should (cdr (horizon-icon--bodies (list :name (car entry))))))
  ;; One that suits the words, the same every time.
  (should (equal "code" (plist-get (horizon-icon-for "Evil editing for code in Emacs") :name)))
  (should (equal "note" (plist-get (horizon-icon-for "Harmony and melody on the piano") :name)))
  (should (equal (horizon-icon-for "Zzz qqq") (horizon-icon-for "Zzz qqq")))
  (should (assoc (plist-get (horizon-icon-for "Zzz qqq") :name) horizon-icon-library))
  ;; What is no icon is said so.
  (should (horizon-icon-problems '(:frames ("<circle cx=\"12\" cy=\"12\" r=\"9\" stroke=\"#ff0000\"/>"))))
  (should (horizon-icon-problems '(:frames ("<text x=\"2\" y=\"12\">A</text>"))))
  (should (horizon-icon-problems '(:frames ("<circle cx=\"12\""))))
  (should (horizon-icon-problems '(:name "no-such-icon")))
  (should (horizon-icon-problems '(:frames ("<path d=\"M2 2h20\"/>") :move jump)))
  (should-not (horizon-icon-problems
               '(:frames ("<circle cx=\"12\" cy=\"12\" r=\"9\" stroke=\"accent\" fill=\"soft\"/>")
                 :move pulse :hue 3)))
  ;; What is known by its colours names them, a flag for one (inbox
  ;; 2026-12-25: \"the red-and-white flag\" was drawn in the theme's blue);
  ;; they come out as colours of the theme, and red is not blue.
  (let ((flag "<path d=\"M5 21V3\"/><rect x=\"5\" y=\"4\" width=\"14\" height=\"5\" stroke=\"red\" fill='Red'/><rect x=\"5\" y=\"9\" width=\"14\" height=\"5\" stroke=\"white\" fill=\"white\"/>"))
    (should-not (horizon-icon-problems (list :frames (list flag))))
    (should (horizon-icon-problems '(:frames ("<path d=\"M2 2h20\" stroke=\"#ff0000\"/>"))))
    (let ((svg (horizon-icon--svg flag 24 "#123456")))
      (should-not (string-match-p "=[\"']\\(red\\|white\\)[\"']" (downcase svg)))
      (should (= 2 (cl-count-if (lambda (part) (string-prefix-p (horizon-icon--named "red") part))
                                (cdr (split-string svg "=\"")))))
      (should (string-match-p (regexp-quote (horizon-icon--named "white")) svg)))
    (dolist (name (mapcar #'car horizon-icon-colours))
      (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (horizon-icon--named name))))
    (should-not (equal (horizon-icon--named "red") (horizon-icon--named "blue"))))
  (horizon-test--with-state
    (let* ((good "{\"icon\": {\"frames\": [\"<circle cx='12' cy='12' r='8' stroke='accent'/><path d='M12 7v5l3 2'/>\"], \"move\": \"wiggle\", \"hue\": 4, \"text\": \"A raised bed\"}}")
           (bad "{\"icon\": {\"frames\": [\"<circle cx='12' cy='12' r='8' stroke='crimson'/>\"], \"move\": \"wiggle\"}}")
           (answers nil) (sent nil)
           (horizon-author-function
            (lambda (prompt _system callback)
              (push prompt sent)
              (funcall callback (pop answers) nil)))
           (course (list :id "beds" :title "Beds for a small garden" :topic "garden beds"
                         :summary "Two beds." :concepts '((:id "bed" :name "Bed"))
                         :units '((:title "One" :lessons ((:id "l1" :title "A bed" :objective "Build one."
                                                            :concepts ("bed")))))))
           got)
      (horizon-course-write course)
      ;; Without one of its own: one of the library, by its words.
      (should (equal "leaf" (plist-get (horizon-course-icon (horizon-course "beds")) :name)))
      (should-not (plist-get (horizon-course "beds") :icon))
      ;; A drawing with a colour of its own is sent back once, then taken.
      (setq answers (list bad good))
      (horizon-author-icon (horizon-course "beds") (lambda (now why) (setq got (or now why))) "with a spade")
      (should (= 2 (length sent)))
      (should (string-match-p "with a spade" (car (last sent))))
      (should (string-match-p "has the colour crimson" (car sent)))
      (should (equal "A raised bed" (plist-get (plist-get got :icon) :text)))
      ;; It lies in the file as text and comes back from it.
      (remhash (horizon-course-file course) horizon--course-cache)
      (let ((icon (plist-get (horizon-course "beds") :icon)))
        (should (equal 'wiggle (plist-get icon :move)))
        (should (equal 4 (plist-get icon :hue)))
        (should (string-match-p "stroke='accent'" (car (plist-get icon :frames))))
        (should (equal icon (horizon-course-icon (horizon-course "beds"))))
        ;; Its colours are the theme's, however the attribute was quoted.
        (let ((svg (horizon-icon--svg (car (plist-get icon :frames)) 24 "#123456")))
          (should (string-match-p "stroke=\"#123456\"" svg))
          (should-not (string-match-p "accent" svg))))
      (should (string-match-p ":icon" (with-temp-buffer
                                         (insert-file-contents (horizon-course-file course))
                                         (buffer-string))))
      ;; One that cannot be shown twice is not kept: the course keeps its own.
      (setq answers (list bad bad) got nil)
      (horizon-author-icon (horizon-course "beds") (lambda (now why) (setq got (or now why))))
      (should (stringp got))
      (should (equal "A raised bed" (plist-get (plist-get (horizon-course "beds") :icon) :text)))
      ;; The home view shows it before the title, and the view of the icons
      ;; gives the course one of the library by a click.
      (let ((horizon-ui-frontend 'graphical))
        (unwind-protect
            (progn
              (horizon)
              (with-current-buffer horizon-home-buffer
                (should (cl-find-if (lambda (spot) (equal (plist-get (cdr spot) :act) '(emit icon "beds")))
                                    horizon-ui--spots)))
              (horizon-icons (horizon-course "beds"))
              (with-current-buffer horizon-home-buffer
                (should (string-match-p "hourglass" (buffer-string)))
                (horizon-ui-run '(emit take "rocket")))
              (should (equal '(:name "rocket" :hue 4) (plist-get (horizon-course "beds") :icon)))
              (with-current-buffer horizon-home-buffer (horizon-ui-run '(emit hue 1)))
              (should (equal 1 (plist-get (plist-get (horizon-course "beds") :icon) :hue))))
          (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer)))))))

(defconst horizon-views-test--introduction
  "{\"introduction\": {\"type\": \"stack\", \"children\": [{\"type\": \"text\", \"text\": \"A bed that gets water at noon loses half of it to the air before a root has seen it. The same bed watered at six in the morning needs a third less, and the leaves stay dry when the sun comes. That is the whole of this course in one picture: when and how much decide more than how often.\"}, {\"type\": \"heading\", \"level\": 2, \"text\": \"Where you will use it\"}, {\"type\": \"table\", \"columns\": [\"Who\", \"Does what\"], \"rows\": [[\"On a balcony\", \"keeps herbs alive over a hot week\"], [\"In an allotment\", \"plans the cans for a dry month\"]]}, {\"type\": \"flow\", \"title\": \"From the can to the root\", \"steps\": [{\"label\": \"Pour\"}, {\"label\": \"Seep\"}, {\"label\": \"Root\"}]}%s]}}"
  "An invented introduction; %s takes one more part.")

(ert-deftest horizon/introduction-is-read-first-and-asks-nothing ()
  (horizon-views-test--with
    (let* ((good (format horizon-views-test--introduction ""))
           (asking (format horizon-views-test--introduction
                           ", {\"type\": \"number\", \"id\": \"q\", \"prompt\": \"How many cans?\", \"answer\": 2}"))
           (tree (lambda (text) (horizon-ui-from-json (cdr (assq 'introduction (horizon-author--json text))))))
           (replies (list asking good))
           (sent nil)
           (horizon-author-function (lambda (prompt system callback)
                                      (push (cons prompt system) sent)
                                      (funcall callback (pop replies) nil))))
      ;; What it must be: read, with a picture, nothing asked, not a line only.
      (should-not (horizon-introduction-problems (funcall tree good)))
      (should (cl-some (lambda (problem) (string-match-p "exercise" problem))
                       (horizon-introduction-problems (funcall tree asking))))
      (let ((bare (horizon-introduction-problems '(:type stack :children ((:type text :props (:text "Short.")))))))
        (should (cl-some (lambda (problem) (string-match-p "no picture" problem)) bare))
        (should (cl-some (lambda (problem) (string-match-p "too short" problem)) bare)))
      ;; Before it is written the plan is there, and a way to have it written.
      (horizon-introduction (horizon-course "garden"))
      (should-not problems)
      (should (string-match-p "What you will be able to do\\(.\\|\n\\)*Begin: " (horizon-views-test--text)))
      (should (string-match-p "Have an introduction written" (horizon-views-test--text)))
      ;; A key does what the line at the top says it does in this view.
      (with-current-buffer horizon-home-buffer
        (should (equal "begin the next lesson" (nth 1 (assoc "c" (horizon-ui--bar-entries)))))
        (cl-letf* ((opened nil)
                   ((symbol-function 'horizon-open-lesson) (lambda (_course id) (setq opened id))))
          (funcall (lookup-key horizon-home-mode-map "c"))
          (should (equal opened (plist-get (car (horizon-course-lessons (horizon-course "garden"))) :id)))))
      ;; Written on request: what asked something is sent back once, then kept.
      (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'write))
      (should (= 2 (length sent)))
      (should (string-match-p "It holds an exercise" (car (car sent))))
      (should (string-match-p "The plan of the course" (car (car sent))))
      (should-not problems)
      (should (string-match-p "loses half of it\\(.\\|\n\\)*From the can to the root\\(.\\|\n\\)*What you will be able to do"
                              (horizon-views-test--text)))
      (should-not (string-match-p "How many cans\\|being written" (horizon-views-test--text)))
      ;; It is in the course file, and goes along when the course is given away.
      (let ((course (horizon-course "garden"))
            (file (expand-file-name "away.org" root)))
        (should (plist-get course :introduction))
        (horizon-course-export course file)
        (let ((taken (horizon-course-import file)))
          (should (equal (plist-get taken :introduction) (plist-get course :introduction)))))
      ;; Emacs Lisp in one from elsewhere is counted and never run when shown.
      (let* ((course (horizon-course "garden"))
             (ran nil)
             (with (plist-put (copy-tree course) :introduction
                              '(:type stack :children
                                ((:type text :props (:text (:lisp (setq ran t)))))))))
        (ignore ran)
        (should (equal "Introduction" (car (car (horizon-course-lisp with)))))
        (horizon--introduction-show with)
        (should-not ran)))))

(ert-deftest horizon/introduction-kinds-are-a-library ()
  ;; Every kind says what it is, for the learner and for the model.
  (should (> (length horizon-introduction-kinds) 30))
  (should (= (length horizon-introduction-kinds)
             (length (delete-dups (mapcar #'car horizon-introduction-kinds)))))
  (dolist (entry horizon-introduction-kinds)
    (let ((kind (horizon-introduction-kind (car entry))))
      (should (assq (plist-get kind :group) horizon-introduction-groups))
      (should (stringp (plist-get kind :label)))
      (should (string-suffix-p "." (plist-get kind :what)))
      (should (> (length (plist-get kind :brief)) 80))
      (if (plist-get kind :document)
          (should (memq (plist-get kind :document) '(org pdf)))
        (should (< (car (plist-get kind :words)) (cdr (plist-get kind :words)))))
      ;; The model is told which way of beginning was chosen, and how.
      (unless (plist-get kind :document)
        (let ((system (horizon-author--introduction-system (car entry))))
          (should (string-match-p (regexp-quote (plist-get kind :label)) system))
          (should (string-match-p (regexp-quote (plist-get kind :brief)) system))
          (should (string-match-p "nothing is asked of them yet" system))))))
  ;; What is wrong with an introduction depends on what it is to be.
  (let ((short '(:type stack :children
                 ((:type text :props (:text "Beds dry out at noon and stay wet in the evening. After this course you water at the right hour and with the right amount. It begins at the can, since you know the plants already."))))))
    (should-not (horizon-introduction-problems short 'brief))
    (should (cl-some (lambda (problem) (string-match-p "no picture" problem))
                     (horizon-introduction-problems short 'standard)))
    (should (cl-some (lambda (problem) (string-match-p "too short" problem))
                     (horizon-introduction-problems short 'theory)))))

(ert-deftest horizon/introduction-begins-the-way-the-learner-chooses ()
  (horizon-views-test--with
    (let* ((first (format horizon-views-test--introduction ""))
           (short "{\"introduction\": {\"type\": \"stack\", \"children\": [{\"type\": \"text\", \"text\": \"Beds dry out at noon and stay wet in the evening. After this course you water at the right hour and with the right amount. It begins at the can, since you know the plants already.\"}]}}")
           (replies (list first short "#+title: Watering, a survey\n\n* Abstract\nWater at six.\n"))
           (sent nil)
           (set nil)
           (horizon-material-directory (expand-file-name "read/" root))
           (horizon-introduction-kind 'learned)
           (horizon-pdf-function (lambda (org then)
                                   (let ((pdf (concat (file-name-sans-extension org) ".pdf")))
                                     (push org set)
                                     (with-temp-file pdf (insert "%PDF"))
                                     (funcall then pdf nil))))
           (horizon-author-function (lambda (prompt system callback)
                                      (push (cons prompt system) sent)
                                      (funcall callback (pop replies) nil))))
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        ;; Until something was chosen twice a course begins the usual way.
        (should (eq 'standard (horizon-introduction-default-kind)))
        (horizon-introduction (horizon-course "garden"))
        (should (string-match-p "Choose how it begins" (horizon-views-test--text)))
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'write))
        (should (eq 'standard (plist-get (horizon-course "garden") :introduction-kind)))
        ;; The library is a view; every kind is there with what it is.
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'kinds))
        (should-not problems)
        (dolist (entry horizon-introduction-kinds)
          (should (string-match-p (regexp-quote (nth 2 entry)) (horizon-views-test--text))))
        (should (string-match-p "Why, where, what ✓" (horizon-views-test--text)))
        ;; Choosing one has it written in that spirit and judged by its own measure.
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'kind 'brief))
        (should (= 2 (length sent)))
        (should (string-match-p "the learner chose: Brief" (cdr (car sent))))
        (let ((course (horizon-course "garden")))
          (should (eq 'brief (plist-get course :introduction-kind)))
          (should (equal '(standard brief)
                         (mapcar (lambda (one) (plist-get one :kind)) (plist-get course :introductions))))
          (should (string-match-p "Beds dry out at noon" (horizon-views-test--text)))
          (should-not (string-match-p "loses half of it" (horizon-views-test--text)))
          ;; One written before is shown at once: nothing is sent.
          (horizon-introduction-as course 'standard)
          (should (= 2 (length sent)))
          (should (string-match-p "loses half of it" (horizon-views-test--text)))
          (should (eq 'standard (plist-get (horizon-course "garden") :introduction-kind))))
        ;; What is chosen most is how new courses begin.
        (horizon-introduction-as (horizon-course "garden") 'brief)
        (should (eq 'brief (horizon-introduction-default-kind)))
        (should (= 2 (length sent)))
        ;; A paper is something to read: an Org file, set as a PDF, kept with the course.
        (horizon-introduction-as (horizon-course "garden") 'paper)
        (should (= 3 (length sent)))
        (should (string-match-p "scientific survey" (car (car sent))))
        (should (= 1 (length set)))
        (let* ((course (horizon-course "garden"))
               (one (car (plist-get course :reading))))
          (should (equal "Watering, a survey" (plist-get one :title)))
          (should (file-exists-p (plist-get one :file)))
          (should (string-suffix-p ".pdf" (plist-get one :pdf)))
          ;; (No window in a batch Emacs: the view is not drawn again by itself.)
          (horizon-introduction course)
          (should (string-match-p "▤ Watering, a survey" (horizon-views-test--text)))
          ;; The files are here only: they do not go along with the course.
          (let ((file (expand-file-name "away.org" root)))
            (horizon-course-export course file)
            (let ((taken (horizon-course-import file)))
              (should-not (plist-get taken :reading))
              (should (= 2 (length (plist-get taken :introductions)))))))
        ;; In one's own words: the wish is the brief.
        (setq replies (list first))
        (horizon-introduction-as (horizon-course "garden") 'own "As a letter from the garden.")
        (should (string-match-p "As a letter from the garden" (car (car sent))))
        (should (eq 'own (plist-get (horizon-course "garden") :introduction-kind)))))))

(ert-deftest horizon/course-file-says-not-where-it-is-kept ()
  (let ((course (horizon-course-parse
                 "#+title: Far\n#+horizon: 1\n\n#+begin_src lisp-data\n(:file \"/tmp/elsewhere.org\" :concepts ((:id \"a\" :name \"A\")))\n#+end_src\n\n* Unit\n** Lesson\n")))
    (should-not (plist-get course :file))
    (should (plist-get course :concepts))))

(ert-deftest horizon/lesson-opens-before-it-asks ()
  (let* ((ask '(:type stack :children
                ((:type number :id "q" :props (:prompt "How wide?" :concept "bed" :answer 120)))))
         (tell '(:type stack :children ((:type text :props (:text "A bed is as wide as two arms reach.")))))
         (opening (lambda (lesson)
                    (cl-some (lambda (problem) (string-match-p "Step 1 holds an exercise" problem))
                             (horizon-lesson-problems lesson)))))
    (should (funcall opening (list :title "Beds" :concepts '("bed") :steps (list ask (copy-tree ask)))))
    (should-not (funcall opening (list :title "Beds" :concepts '("bed") :steps (list tell ask))))))

(ert-deftest horizon/what-arrives-is-drawn-where-the-wait-was ()
  ;; The questions came while the learner was in another buffer: the home
  ;; buffer kept saying "One moment" although nothing was running any more.
  (horizon-test--with-state
    (let* ((answer nil)
           (horizon-author-function (lambda (_prompt _system callback) (setq answer callback)))
           (questions "{\"topic\": \"Beds\", \"questions\": [{\"id\": \"aim\", \"kind\": \"ask\", \"question\": \"What for?\", \"options\": [\"Herbs\", \"Roots\"]}]}")
           (elsewhere (generate-new-buffer " *elsewhere*")))
      (unwind-protect
          (progn
            ;; Elsewhere when they arrive: drawn behind, nobody is taken along.
            (horizon-new-course "beds")
            (should (string-match-p "One moment" (horizon-views-test--text)))
            (switch-to-buffer elsewhere)
            (funcall answer questions nil)
            (should (eq (window-buffer) elsewhere))
            (should-not (string-match-p "One moment" (horizon-views-test--text)))
            (should (string-match-p "What for\\?" (horizon-views-test--text)))
            ;; Looking at it: drawn there, as before.
            (setq horizon--questions nil)
            (horizon-new-course "beds")
            (funcall answer questions nil)
            (should (eq (window-buffer) (get-buffer horizon-home-buffer)))
            (should (string-match-p "What for\\?" (horizon-views-test--text)))
            ;; Gone on to another view: that one stays, the home view tells.
            (setq horizon--questions nil)
            (horizon-new-course "beds")
            (let ((horizon-home-function #'horizon)) (horizon))
            (funcall answer questions nil)
            (should-not (string-match-p "What for\\?" (horizon-views-test--text)))
            (should (string-match-p "Questions are waiting" (horizon-views-test--text)))
            (with-current-buffer horizon-home-buffer (horizon--home-emit 'questions))
            (should (string-match-p "What for\\?" (horizon-views-test--text)))
            ;; Nothing came back while elsewhere: no wait is left behind.
            (setq horizon--questions nil)
            (horizon-new-course "beds")
            (switch-to-buffer elsewhere)
            (funcall answer nil "no line")
            (should (eq (window-buffer) elsewhere))
            (should-not (string-match-p "One moment" (horizon-views-test--text))))
        (kill-buffer elsewhere)
        (when (get-buffer horizon-home-buffer) (kill-buffer horizon-home-buffer))))))

(ert-deftest horizon/lesson-composed-anew-on-a-wish ()
  (horizon-views-test--with
    (let* ((sent nil)
           (horizon-author-function
            (lambda (prompt system callback)
              (push (cons prompt system) sent)
              (funcall callback
                       "{\"scheme\": \"One small step.\", \"steps\": [{\"type\": \"stack\", \"children\": [{\"type\": \"number\", \"id\": \"easy\", \"prompt\": \"How many suns?\", \"concept\": \"sun\", \"answer\": 1}]}]}"
                       nil)))
           (course (horizon-course "garden"))
           (lesson (horizon-course-lesson course "light")))
      (puthash "garden/light/2/q1" (list :course "garden" :lesson "light" :step 2 :exercise "q1" :concept "sun")
               (plist-get (horizon-state) :memories))
      (puthash "garden/water/1/q9" (list :course "garden" :lesson "water" :step 1 :exercise "q9" :concept "water")
               (plist-get (horizon-state) :memories))
      (horizon-set-pref :wishes "An example from real life first.")
      (horizon-lesson-anew course lesson "Easier, please.")
      ;; The model got the wish for this lesson and the standing one.
      (should (string-match-p "For this lesson the learner asked: Easier, please\\." (car (car sent))))
      (should (string-match-p "every lesson to be.*An example from real life first" (car (car sent))))
      ;; The lesson is the new one, in the file too; the wish stays with it.
      (let ((now (horizon-course-lesson (horizon-course "garden") "light")))
        (should (equal (plist-get now :scheme) "One small step."))
        (should (equal (plist-get now :wishes) "Easier, please."))
        (should (= 1 (length (plist-get now :steps)))))
      ;; What was remembered of the old exercises is gone, the rest stays.
      (should-not (horizon-memory "garden/light/2/q1"))
      (should (horizon-memory "garden/water/1/q9"))
      ;; It opened.
      (should (get-buffer "*horizon*")))))

(ert-deftest horizon/whole-course-is-composed-ahead ()
  "All lessons are made at once, some at a time; one that fails is tried
again and left out, one that is wanted now is not asked for twice."
  (horizon-test--with-state
    (let* ((pending nil) (told nil) (said nil) (got nil)
           (horizon-author-width 2)
           (horizon-notify-function (lambda (title words) (push (cons title words) told)))
           (horizon-author-progress-functions (cons (lambda (_course words) (push words said)) horizon-author-progress-functions))
           (good "{\"scheme\": \"Ask.\", \"steps\": [{\"type\": \"stack\", \"children\": [{\"type\": \"text\", \"text\": \"A bed wants light from the south.\"}]}, {\"type\": \"stack\", \"children\": [{\"type\": \"number\", \"id\": \"q\", \"prompt\": \"How wide?\", \"concept\": \"sun\", \"answer\": 120}]}]}")
           (horizon-author-function
            (lambda (prompt _system callback)
              (string-match "The lesson to compose: \\(.*\\)" prompt)
              (setq pending (append pending (list (cons (match-string 1 prompt) callback))))))
           (answer (lambda (title text)
                     (let ((entry (assoc title pending)))
                       (should entry)
                       (setq pending (delq entry pending))
                       (funcall (cdr entry) text nil))))
           (titles (lambda () (mapcar #'car pending)))
           (course (horizon-test--course)))
      (plist-put course :units
                 (list (list :title "Beds" :summary "Five of them."
                             :lessons (mapcar (lambda (n) (list :id (format "l%d" n) :title (format "Bed %d" n)
                                                                :objective "Place a bed." :concepts '("sun")))
                                              '(1 2 3 4 5)))))
      (horizon-course-write course)
      (setq course (horizon-course "garden"))
      (should (string-match-p "Compose all 5 lessons" (format "%S" (horizon--composing-nodes course))))
      (horizon-compose-all course)
      ;; Two at a time, in their order.
      (should (equal (funcall titles) '("Bed 1" "Bed 2")))
      (let ((outlook (horizon-author-outlook course)))
        (should (equal (list (plist-get outlook :ready) (plist-get outlook :all) (plist-get outlook :flying)) '(0 5 2)))
        (should (plist-get outlook :whole))
        (should (= 450 (plist-get outlook :seconds))))
      (should (string-match-p "Composed: 0 of 5 lessons, about 8 minutes left" (format "%S" (horizon--composing-nodes course))))
      ;; Wanted now: the fourth goes ahead; the first, on its way, is not asked for twice.
      (horizon-author-want course (horizon-course-lesson course "l4") (lambda (now why) (push (list "l4" (and now t) why) got)))
      (horizon-author-want course (horizon-course-lesson course "l1") (lambda (now why) (push (list "l1" (and now t) why) got)))
      (should (equal (funcall titles) '("Bed 1" "Bed 2" "Bed 4")))
      ;; An answer that cannot be read: once more, then it is left out, and the rest still follows.
      (funcall answer "Bed 1" "no lesson")
      (should (equal (funcall titles) '("Bed 2" "Bed 4" "Bed 1")))
      (funcall answer "Bed 1" "no lesson")
      (should (equal (car got) '("l1" nil "the answer was no JSON")))
      (should (equal (funcall titles) '("Bed 2" "Bed 4")))
      (funcall answer "Bed 2" good)
      (should (equal (funcall titles) '("Bed 4" "Bed 3")))
      (funcall answer "Bed 4" good)
      (should (equal (car got) '("l4" t nil)))
      (funcall answer "Bed 3" good)
      (should-not told)
      (funcall answer "Bed 5" good)
      (should-not pending)
      (should (string-match-p "\\`Stopped: 1 of its lessons could not be composed (Bed 1)" (car said)))
      (should (equal (caar told) "A garden"))
      (setq course (horizon-course "garden"))
      (should (= 4 (plist-get (horizon-author-outlook course) :ready)))
      (should-not (plist-get (horizon-author-outlook course) :whole))
      ;; What is missing can be asked for again.
      (should (string-match-p "Compose the lesson that is missing" (format "%S" (horizon--composing-nodes course))))
      (horizon-compose-all course)
      (funcall answer "Bed 1" good)
      (should (equal (car said) "Every lesson is ready"))
      (should (string-match-p "Every lesson is ready" (cdar told)))
      (should-not (horizon--composing-nodes (horizon-course "garden")))
      (should (cl-every #'horizon-lesson-ready-p (horizon-course-lessons (horizon-course "garden")))))))

(ert-deftest horizon/a-wait-moves-and-says-how-far ()
  ;; "One moment" stood still for minutes and looked like a freeze.
  ;; The line of an activity: it differs from moment to moment and keeps its width.
  (let ((one (horizon-ui-activity-line "Making a lesson" 100.0 120 80 141.0))
        (two (horizon-ui-activity-line "Making a lesson" 100.0 120 80 141.4))
        (late (horizon-ui-activity-line "Making a lesson" 100.0 120 80 300.0))
        (unknown (horizon-ui-activity-line "Working" 100.0 nil 80 141.0))
        (unknown-later (horizon-ui-activity-line "Working" 100.0 nil 80 142.0)))
    (should (string-search "41 s of about 2 min" one))
    (should-not (equal one two))
    (should (string-search "3 min 20 s, usually 2 min" late))
    ;; It never looks finished before it is.
    (should (string-search "─" late))
    (should (string-search "41 s" unknown))
    (should-not (string-search "about" unknown))
    (should-not (equal (substring unknown 2) (substring unknown-later 2)))
    (dolist (line (list one two late unknown)) (should (= 80 (string-width line)))))
  (horizon-views-test--with
    (let ((horizon-author--requests nil) (horizon-model nil) (horizon-effort nil)
          (horizon-author-function #'horizon-author--familiar)
          callbacks heard)
      (defvar familiar-models)
      (cl-letf (((symbol-function 'familiar-agent-available-p) (lambda (&rest _) t))
                ((symbol-function 'familiar-request)
                 (lambda (_prompt &rest keys)
                   (should (plist-get keys :stream))
                   (push (plist-get keys :callback) callbacks))))
        (let ((horizon-model 'large))
          ;; Nothing came back yet: no usual time, the model thinks.
          (should-not (horizon-author-usual "an icon"))
          (horizon-author--familiar "p" horizon-author--icon-system (lambda (answer _why) (setq heard answer)))
          (let ((request (car (horizon-author-waiting "an icon"))))
            (should request)
            (should (equal "large thinks" (horizon-author-telling request)))
            ;; The backend names the model as text, sometimes with more behind the name.
            (let ((horizon-models '((some-model "Some" ""))))
              (should (equal "Some" (horizon-model-label "some-model")))
              (should (equal "Some" (horizon-model-label "some-model-20260101")))
              (should (equal "other" (horizon-model-label "other"))))
            ;; It arrives in pieces: how much is there is known while it flies.
            (funcall (car callbacks) "{\"a\":" '(:backend agent))
            (funcall (car callbacks) " 1}" '(:backend agent))
            (should-not heard)
            (should (= 8 (plist-get request :written)))
            (should (equal "large has written 8 characters" (horizon-author-telling request)))
            (funcall (car callbacks) t (list :tokens '(:input 10 :output 4 :cached 0) :seconds 30.0))
            (should (equal "{\"a\": 1}" heard))
            (should-not (horizon-author-waiting)))
          ;; What it took is what the next one of its kind is measured by.
          (should (= 30.0 (horizon-author-usual "an icon")))
          ;; The wait shows it, and moves: a line that says itself anew.
          (horizon-progress)
          (horizon--wait "Beds" "The course is being planned." "an icon")
          (should-not problems)
          (with-current-buffer horizon-home-buffer
            (let ((text (buffer-substring-no-properties (point-min) (point-max))))
              (dolist (words '("One moment" "Making an icon" "of about 30 s"))
                (should (string-search words text)))
              ;; No request of its kind flies yet: the second line is there and empty.
              (should-not (string-search "thinks" text))
              (dolist (words '("One moment"))
                (should (string-search words text))))
            (let ((at (text-property-not-all (point-min) (point-max) 'horizon-ui-moving nil)))
              (should at)
              (should (stringp (funcall (get-text-property at 'horizon-ui-moving))))
              ;; The timer puts the words of the moment in the line's place.
              (set-window-buffer (selected-window) (current-buffer))
              ;; The overview that was there before does not draw itself over the wait.
              (horizon--progress-refresh)
              (should (string-search "One moment" (buffer-substring-no-properties (point-min) (point-max))))
              (setq at (text-property-not-all (point-min) (point-max) 'horizon-ui-moving nil))
              (let ((horizon-ui--tick 1)) (horizon-ui--animate))
              (should (stringp (get-text-property at 'display))))))))))

(ert-deftest horizon/a-prompt-says-how-it-is-answered ()
  (require 'horizon-prompt)
  (let ((horizon-models '((big-one "Big" "") (small-one "Small" "")))
        (file (make-temp-file "horizon-prompt" nil ".org" "Spring tides follow the new moon.")))
    (unwind-protect
        (progn
          ;; Keywords are taken out; what they said is kept.  A part of a name is enough.
          (pcase-let ((`(,words . ,said)
                       (horizon-prompt-parse (format "@model:small Tides for sailors @effort:low @file:%s @scope:deep @lang:Dutch" file))))
            (should (equal "Tides for sailors" words))
            (should (eq 'small-one (plist-get said :model)))
            (should (eq 'low (plist-get said :effort)))
            (should (eq 'deep (plist-get said :scope)))
            (should (equal "Dutch" (plist-get said :lang)))
            (should (equal (list file) (plist-get said :files)))
            ;; The file goes along with its words.
            (should (string-search "Spring tides follow the new moon." (horizon-prompt-material said))))
          ;; A link to a file is that file going along; its name stays in the words.
          (pcase-let ((`(,words . ,said) (horizon-prompt-parse (format "Teach me [[file:%s][the tide notes]] and [[file:/no/such/file.org]]" file))))
            (should (equal "Teach me the tide notes and [[file:/no/such/file.org]]" words))
            (should (equal (list file) (plist-get said :files))))
          ;; What is no keyword stays: an address, a decorator.
          (should (equal "write to robin@example.org about @property"
                         (car (horizon-prompt-parse "write to robin@example.org about @property"))))
          (should-not (cdr (horizon-prompt-parse "nothing special")))
          ;; A name nobody has is said, with those there are.
          (should (string-search "big-one, small-one"
                                 (cadr (should-error (horizon-prompt-parse "@model:huge x") :type 'user-error))))
          (should-error (horizon-prompt-material '(:region t) nil) :type 'user-error)
          ;; How much goes to the model is told while it is written.
          (let ((footprint (horizon-prompt-footprint (format "Tides for sailors @model:small @file:%s @region" file)
                                                     "0123456789")))
            (should (= 17 (plist-get footprint :words)))
            (should (= 33 (plist-get footprint :files)))
            (should (= 10 (plist-get footprint :region)))
            (should (= 2 (plist-get footprint :count)))
            (should (>= (plist-get footprint :tokens) 15))
            (should (string-match-p "\\`≈ [0-9]+ tokens: your words 5, what goes along 11"
                                    (horizon-prompt-footprint-words footprint))))
          ;; A keyword half written is words still; nothing written is nothing.
          (should (= 9 (plist-get (horizon-prompt-footprint "x @model:") :words)))
          (should-not (horizon-prompt-footprint-words (horizon-prompt-footprint "")))
          (should (string-search "low tide" (horizon-prompt-material '(:region t) "low tide")))
          ;; Completion: the keywords after @, their values after the colon.
          (with-temp-buffer
            (insert "Tides @mo")
            (should (member "model" (nth 2 (horizon-prompt-capf))))
            (insert "del:sm")
            (should (equal '("big-one" "small-one") (nth 2 (horizon-prompt-capf)))))
          ;; Read: the words without keywords; the language is asked for in them.
          (horizon-test--with-state
            (let (sent horizon-author-directives)
              (cl-letf (((symbol-function 'read-string) (lambda (&rest _) "Tides @model:small @lang:Dutch")))
                (should (equal "Tides\n\nWrite everything in Dutch." (horizon-prompt-read "What? "))))
              (should (equal '(:model small-one) horizon-author-directives))
              ;; What is sent now obeys, and so does what its answer sets off, later.
              (let* ((horizon-model 'big-one)
                     (horizon-author-function
                      (lambda (_prompt _system callback) (push (cons horizon-model callback) sent))))
                (horizon-author-send "p" "s" (lambda (&rest _) (horizon-author-send "q" "s" #'ignore)))
                (should (eq 'small-one (car (car sent))))
                ;; The command is over; the answer comes afterwards.
                (horizon-prompt--over)
                (should-not horizon-author-directives)
                (funcall (cdr (car sent)) "answer" nil)
                (should (= 2 (length sent)))
                (should (eq 'small-one (car (car sent))))
                (should-not horizon-author-directives)
                ;; A request of its own, later, is as ever.
                (horizon-author-send "r" "s" #'ignore)
                (should (eq 'big-one (car (car sent))))))))
      (delete-file file))))

(ert-deftest horizon/material-is-read-whole-and-a-lesson-gets-its-passages ()
  ;; A file handed over was cut after 30000 characters, for every request alike.
  (let* ((filler (lambda (word) (mapconcat (lambda (_) (format "The %s is described at length here." word))
                                           (number-sequence 1 60) " ")))
         (material (mapconcat #'identity
                              (list "A manual on boats, in four parts."
                                    (funcall filler "rudder") (funcall filler "anchor")
                                    (funcall filler "mainsail") (funcall filler "bilge pump"))
                              "\n\n")))
    ;; The plan and the questions get all of it, and are told to read all of it.
    (let ((whole (horizon-author--material material)))
      (dolist (word '("rudder" "anchor" "mainsail" "bilge pump" "from its beginning to its end" "ask it about what is in here"))
        (should (string-search word whole))))
    ;; Material that fits goes to a lesson whole.
    (should (equal material (horizon-author-material-for "anchor" material 100000)))
    ;; Longer: the passages that speak of the lesson, the beginning always, gaps marked.
    (let ((part (horizon-author-material-for "Dropping the anchor" material 6000)))
      (should (<= (length part) 6200))
      (should (string-search "A manual on boats" part))
      (should (string-search "anchor" part))
      (should-not (string-search "mainsail" part))
      (should (string-search "left out here" part)))
    ;; A lesson's prompt is made that way.
    (let ((horizon-author-lesson-material-limit 6000))
      (let ((part (horizon-author--material material "Hoisting the mainsail")))
        (should (string-search "mainsail" part))
        (should-not (string-search "anchor is" part))))))

(ert-deftest horizon/something-to-read-is-a-pdf-when-asked ()
  (require 'horizon-prompt)
  (horizon-views-test--with
    (let* ((sent nil) (set nil) (shown nil) (seen nil) (why-not nil)
           (horizon-author--requests nil)
           (horizon-author-request-functions
            (list (lambda (request) (push (cons (plist-get request :state) (plist-get request :local)) seen))))
           (horizon-material-directory (expand-file-name "read/" root))
           (horizon-pdf-function (lambda (org then)
                                   ;; While it is set, it stands with what is under way.
                                   (let ((work (car horizon-author--requests)))
                                     (should (plist-get work :local))
                                     (should (eq 'flying (plist-get work :state)))
                                     (should (equal "this machine" (horizon-author-by work)))
                                     (should (string-search "without the model" (horizon-author-telling work))))
                                   (push org set)
                                   (if why-not (funcall then nil why-not)
                                     (let ((pdf (concat (file-name-sans-extension org) ".pdf")))
                                       (with-temp-file pdf (insert "%PDF"))
                                       (funcall then pdf nil)))))
           (horizon-author-function (lambda (prompt system callback)
                                      (push (cons prompt system) sent)
                                      (funcall callback "#+title: Knots at a glance\n\n* Bowline\nA loop.\n" nil))))
      (cl-letf (((symbol-function 'display-buffer) (lambda (buffer &rest _) (push (buffer-file-name buffer) shown))))
        ;; Asked for in the words, or by the keyword.
        (should (horizon--asks-for-pdf-p "A cheat sheet on knots as a PDF"))
        (should (horizon--asks-for-pdf-p "knots, als PDF"))
        (should-not (horizon--asks-for-pdf-p "how to read PDF files"))
        (should (plist-get (cdr (horizon-prompt-parse "knots @pdf")) :pdf))
        (should (equal "knots" (car (horizon-prompt-parse "knots @pdf"))))
        ;; Without it nothing is set and the Org file opens.
        (horizon-write-material "A cheat sheet on knots" "")
        (should-not set)
        (should (string-suffix-p ".org" (car shown)))
        (should-not (string-search "set as a PDF" (cdr (car sent))))
        ;; With it the model is told, the PDF is set and is what opens.
        (horizon-write-material "A cheat sheet on knots as a PDF" "")
        (should (= 1 (length set)))
        (should (string-search "set as a PDF" (cdr (car sent))))
        (should (string-suffix-p ".pdf" (car shown)))
        (should (equal '((done . t) (flying . t)) seen))
        ;; It is no request to the model: nothing of it is counted.
        (should (zerop (plist-get (horizon-author-usage) :count)))
        ;; No PDF: what was written opens all the same, and the work is told as failed.
        (setq why-not "no lualatex")
        (horizon-write-material "knots" "" t)
        (should (string-suffix-p ".org" (car shown)))
        (should (eq 'failed (plist-get (car horizon-author--requests) :state)))
        (should (equal "no lualatex" (plist-get (car horizon-author--requests) :why)))))))

(ert-deftest horizon/what-the-model-took-is-told-in-depth ()
  (require 'horizon-usage)
  (horizon-views-test--with
    (let* ((now (float-time (encode-time '(0 0 12 20 6 2031 nil nil nil))))
           (day 86400)
           (horizon-models '((large "Large" "") (small "Small" "")))
           (horizon-usage-span nil)
           (events
            (list (list :time (- now (* 9 day)) :what 'request :purpose "the plan of a course" :ok t :model 'large
                        :seconds 60.0 :input 4000 :output 2000 :cached 0 :equivalent 0.5 :first-token 4.0
                        :parts '(:instructions 3000 :about 200 :material 6000 :words 800))
                  (list :time (- now (* 2 day)) :what 'request :purpose "a lesson" :ok t :model 'large :course "garden"
                        :seconds 100.0 :input 10000 :output 5000 :cached 8000 :equivalent 1.0 :first-token 2.0
                        :written 9000 :beside 1
                        :parts '(:instructions 9000 :about 200 :material 0 :words 800))
                  (list :time (- now (* 2 day)) :what 'composed :kind 'lesson :course "garden" :lesson "light")
                  (list :time (- now 3600) :what 'request :purpose "a lesson" :ok nil :model 'small :course "garden"
                        :seconds 20.0 :equivalent 0.0)
                  (list :time (- now 1800) :what 'request :purpose "an icon" :ok t :model 'small :course "garden"
                        :seconds 10.0 :input 1000 :output 500 :cached 0 :equivalent 0.25 :first-token 1.0)
                  (list :time (- now 600) :what 'answer :first t :credit 1)))
           (report (horizon-usage-report events nil now)))
      ;; All of it, and each way of cutting it; the dearest first.
      (should (= 4 (plist-get (plist-get report :sum) :count)))
      (should (= 1 (plist-get (plist-get report :sum) :failed)))
      (should (= 1.75 (plist-get (plist-get report :sum) :equivalent)))
      (should (equal '("a lesson" "the plan of a course" "an icon") (mapcar #'car (plist-get report :by-purpose))))
      (should (= 2 (plist-get (cdr (assoc "a lesson" (plist-get report :by-purpose))) :count)))
      (should (equal '("Large" "Small") (mapcar #'car (plist-get report :by-model))))
      (should (= 1.25 (plist-get (cdr (assoc "garden" (plist-get report :by-course))) :equivalent)))
      ;; Every day of the span is there, also those nothing was asked on.
      (should (= 10 (length (plist-get report :days))))
      (should (equal "2031-06-11" (car (car (plist-get report :days)))))
      (should (= 0 (plist-get (cdr (nth 3 (plist-get report :days))) :count)))
      ;; Of what the requests were made.
      (should (equal '(12000 400 6000 1600)
                     (mapcar (lambda (key) (plist-get (plist-get report :parts) key)) '(:instructions :about :material :words))))
      (should (= 2.0 (plist-get report :first)))
      (should (= (/ 7500 170.0) (plist-get report :speed)))
      (should (= (/ 1.25 7.0) (plist-get report :a-day)))
      (should (= 1.0 (plist-get (car (plist-get report :largest)) :equivalent)))
      ;; Where the time went: what took most first; one that failed is no time of an answer.
      (let ((times (plist-get report :times)))
        (should (equal '("a lesson" "the plan of a course" "an icon")
                       (mapcar (lambda (entry) (plist-get entry :purpose)) times)))
        (should (equal '(1 100.0 2.0 98.0 5000 9000 1.0)
                       (mapcar (lambda (key) (plist-get (car times) key))
                               '(:count :middle :first :writing :output :written :beside))))
        (should-not (plist-get (cadr times) :written)))
      ;; A span leaves out what is older; today is its first day.
      (should (= 2 (plist-get (plist-get (horizon-usage-report events 1 now) :sum) :count)))
      (should (= 3 (plist-get (plist-get (horizon-usage-report events 7 now) :sum) :count)))
      (should (= 7 (length (plist-get (horizon-usage-report events 7 now) :days))))
      (should (zerop (plist-get (plist-get (horizon-usage-report nil nil now) :sum) :count)))
      ;; What is to come: the lesson not composed yet, by what one took.
      (let ((come (car (horizon-usage-to-come events))))
        (should (equal "garden" (plist-get come :course)))
        (should (= (plist-get come :missing) (/ (plist-get come :worth) 1.0)))
        (should (= (* 120.0 (plist-get come :missing)) (plist-get come :seconds))))
      ;; A request says of what it is made; material is told from the words.
      (let* ((sent nil)
             (horizon-author-function (lambda (_prompt _system _callback) (setq sent horizon-author--parts))))
        (horizon-author-send (concat "Teach me" (horizon-author--material "0123456789")) "You do." #'ignore)
        (should (= 10 (plist-get sent :material)))
        (should (= 7 (plist-get sent :instructions)))
        (should (> (plist-get sent :words) 8)))
      (should (= 3 (horizon-author-tokens 9)))
      ;; The view shows it, and the span can be chosen.
      (cl-letf (((symbol-function 'horizon-log-events) (lambda () events)))
        (horizon-usage)
        (should-not problems)
        (let ((text (horizon-views-test--text)))
          (dolist (words '("What the model took" "By what it was for" "By model" "By course" "A garden"
                           "Of what the requests were made" "Instructions" "The largest requests"
                           "Where the time goes" "Thinks" "9.0k"
                           "What is still to come" "$1.75" "Large"))
            (should (string-search words text))))
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'usage-span 1))
        (should (eql 1 horizon-usage-span))
        (should-not problems)))))

(ert-deftest horizon/what-a-course-took-is-told-lesson-by-lesson ()
  (require 'horizon-usage)
  (horizon-views-test--with
    (let* ((now (float-time (encode-time '(0 0 12 20 6 2031 nil nil nil))))
           (course (horizon-course "garden"))
           (ids (mapcar (lambda (lesson) (plist-get lesson :id)) (horizon-course-lessons course)))
           (first (car ids)) (second (cadr ids))
           (events
            (list (list :time (- now 9000) :what 'request :purpose "the plan of a course" :ok t :course "garden"
                        :seconds 60.0 :input 4000 :output 2000 :cached 0 :equivalent 0.5
                        :parts '(:instructions 3000 :about 200 :material 6000 :words 800))
                  ;; From before lessons were noted: known by the lesson composed right after.
                  (list :time (- now 8000) :what 'request :purpose "a lesson" :ok t :course "garden"
                        :seconds 100.0 :input 10000 :output 5000 :cached 8000 :equivalent 1.0
                        :parts '(:instructions 9000 :about 200 :material 0 :words 800))
                  (list :time (- now 7999) :what 'composed :kind 'lesson :course "garden" :lesson first)
                  ;; One nothing was composed after: not known which.
                  (list :time (- now 7000) :what 'request :purpose "a lesson" :ok nil :course "garden"
                        :seconds 20.0 :equivalent 0.0)
                  ;; Noted with its lesson, as requests are now; and a question from within it.
                  (list :time (- now 6000) :what 'request :purpose "a lesson" :ok t :course "garden" :lesson second
                        :seconds 80.0 :input 9000 :output 4000 :cached 0 :equivalent 0.75
                        :parts '(:instructions 9000 :about 200 :material 0 :words 1200))
                  (list :time (- now 5000) :what 'request :purpose "an answer of the tutor" :ok t
                        :course "garden" :lesson second
                        :seconds 8.0 :input 2000 :output 300 :cached 0 :equivalent 0.05
                        :parts '(:instructions 1000 :about 200 :material 0 :words 400))
                  ;; A lesson that was mended: both requests are its own.
                  (list :time (- now 4900) :what 'request :purpose "a lesson" :ok t :course "garden"
                        :seconds 60.0 :equivalent 0.0)
                  (list :time (- now 4801) :what 'request :purpose "a lesson" :ok t :course "garden"
                        :seconds 40.0 :equivalent 0.0)
                  (list :time (- now 4800) :what 'composed :kind 'lesson :course "garden" :lesson second
                        :repaired t :seconds 160)
                  ;; Another course's is not this one's.
                  (list :time (- now 4000) :what 'request :purpose "a lesson" :ok t :course "else" :lesson first
                        :seconds 80.0 :input 9000 :output 4000 :cached 0 :equivalent 0.75)))
           (report (horizon-usage-course-report course events))
           (lesson (lambda (id) (cl-find id (plist-get report :lessons)
                                         :key (lambda (entry) (plist-get entry :id)) :test #'equal))))
      (should (= 7 (plist-get (plist-get report :sum) :count)))
      (should (= 2.3 (plist-get (plist-get report :sum) :equivalent)))
      (should (equal (length ids) (length (plist-get report :lessons))))
      (should (= 1 (plist-get (plist-get (funcall lesson first) :usage) :count)))
      (should (= 10000 (plist-get (plist-get (funcall lesson first) :usage) :input)))
      (should (= 4 (plist-get (plist-get (funcall lesson second) :usage) :count)))
      (should (= 3 (plist-get (plist-get (funcall lesson second) :made) :count)))
      (should (= 1 (plist-get (plist-get (funcall lesson second) :asked) :count)))
      (should (= 1600 (plist-get (plist-get (funcall lesson second) :parts) :words)))
      (should (= 1 (plist-get (plist-get report :unplaced) :count)))
      (should (= 22000 (plist-get (plist-get report :parts) :instructions)))
      ;; A request sent now says its lesson: what composes names it, and
      ;; what is asked from within a lesson is for that lesson.
      (let* ((seen nil)
             (horizon-author-function
              (lambda (_prompt _system _callback)
                (setq seen (cons horizon-author-course horizon-author-lesson-id)))))
        (let ((horizon-author-course "garden") (horizon-author-lesson-id "water"))
          (horizon-author-send "Compose" "You compose one lesson" #'ignore))
        (should (equal '("garden" . "water") seen))
        (with-temp-buffer
          (setq-local horizon-session (list :course course :lesson (car (horizon-course-lessons course))))
          (horizon-author-send "Why?" "You are the tutor of one learner" #'ignore))
        (should (equal (cons "garden" first) seen))
        (horizon-author-send "Else" "You do." #'ignore)
        (should (equal '(nil) seen)))
      ;; The request for a lesson, as it would be now, without sending it.
      (let ((would (horizon-usage-lesson-footprint course (car (horizon-course-lessons course)))))
        (should (> (plist-get would :instructions) 1000))
        (should (> (plist-get would :words) 50)))
      ;; The view, from the course's card and from the view of all courses.
      (cl-letf (((symbol-function 'horizon-log-events) (lambda () events)))
        (horizon-course-usage course)
        (should-not problems)
        (let ((text (horizon-views-test--text)))
          (dolist (words '("What \"A garden\" took" "By what it was for" "Lesson by lesson"
                           "Of what the requests were made" "Tutor" "$2.30" "Every course"))
            (should (string-search words text))))
        ;; Drawn again it is the same course.
        (horizon-views-refresh)
        (should (string-search "What \"A garden\" took" (horizon-views-test--text)))
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'usage))
        (should (string-search "What the model took" (horizon-views-test--text)))
        (with-current-buffer horizon-home-buffer (funcall (plist-get horizon-ui-host :emit) 'course-usage "garden"))
        (should (string-search "Lesson by lesson" (horizon-views-test--text)))
        (should-not problems)))))

(ert-deftest horizon/every-view-is-headed-by-its-icon ()
  (require 'horizon-usage)
  (require 'horizon-points)
  (require 'horizon-shelf)
  (horizon-views-test--with
    ;; Horizon has an icon of its own, and every view one of the library.
    (should (assoc "horizon" horizon-icon-library))
    ;; Its own moves in a way of its own: it stands as drawn, then the sun
    ;; comes up from under the line and the rays grow.  Every frame is a
    ;; drawing as good as one the model may send.
    (let* ((drawn (nth 3 (assoc "horizon" horizon-icon-library)))
           (frames (horizon-icon--bodies '(:name "horizon"))))
      (should (equal drawn (car frames)))
      (should (> (length frames) 12))
      (should-not (cl-some #'horizon-icon--frame-problem frames))
      (should-not (string-search "M12 7.500v" (nth 1 frames)))
      (should (string-search "M12 7.500v-2.000" (nth 12 frames)))
      ;; Another one of the library moves by its move, as before.
      (should (= 4 (length (horizon-icon--bodies '(:name "star" :move pulse))))))
    ;; When icons move is the learner's to say, before what a view asked.
    (should (eq 'hover (horizon-icon-moving nil)))
    (should (eq 'always (horizon-icon-moving 'always)))
    (horizon-set-pref :icons-moving 'never)
    (should (eq 'never (horizon-icon-moving 'always)))
    (horizon-set-pref :icons-moving 'always)
    (should (eq 'always (horizon-icon-moving 'hover)))
    (horizon-set-pref :icons-moving nil)
    (dolist (place horizon-places)
      (should (assoc (nth 1 place) horizon-icon-library))
      (should (commandp (car place))))
    ;; At home a click on it leads to what Horizon is, elsewhere home; the
    ;; right click offers every view.
    (let ((home (plist-get (horizon-place-heading 'horizon) :props))
          (map (plist-get (horizon-place-heading 'horizon-map) :props)))
      (should (equal "horizon" (plist-get home :icon)))
      (should (eq 'horizon-itself (plist-get home :action)))
      (should (equal "Map of concepts" (plist-get map :text)))
      (should (eq 'horizon (plist-get map :action)))
      (should (equal (cons "Timeline" 'horizon-timeline) (nth 2 (plist-get map :menu)))))
    ;; A view that is no place of its own is headed by its words alone.
    (should-not (plist-get (plist-get (horizon-place-heading 'ignore "Else") :props) :icon))
    ;; A place does a command as well as an action.
    (let ((done nil))
      (cl-letf (((symbol-function 'horizon-ui--do) (lambda (what) (push what done)))
                ((symbol-function 'horizon-ui-run) (lambda (what) (push (list 'run what) done))))
        (horizon-ui--act 'horizon-map)
        (horizon-ui--act '(emit map))
        (should (equal '((run (emit map)) horizon-map) done))))
    ;; What Horizon is: a view like the others, with every place in it.
    (horizon-itself)
    (should-not problems)
    (let ((text (horizon-views-test--text)))
      (dolist (words '("Horizon itself" "Everything there is" "What the model took" "Where it lies" "Courses"))
        (should (string-search words text))))))

(ert-deftest horizon/a-scene-is-built-from-solids-one-can-touch ()
  (require 'horizon-ui-scene)
  (let* ((scene (plist-get (cdr (assq 'scene horizon-ui-parts)) :example))
         (things (plist-get (plist-get scene :props) :things))
         (context (list :width 90 :frontend 'graphical :state #'ignore :spots (list nil))))
    ;; Every solid has faces, from far to near; a box shows three.
    (dolist (shape horizon-ui-scene-shapes)
      (should (horizon-ui-scene--faces (list :shape shape :at '(0 0 0) :size '(1 1 1) :to '(2 0 0)) 0)))
    (should (equal '(top left right)
                   (mapcar #'car (horizon-ui-scene--faces '(:shape box :at (0 0 0) :size (1 1 1)) 0))))
    ;; x runs to the lower right, y to the lower left, z up.
    (should (> (car (horizon-ui-scene--flat '(1 0 0))) 0))
    (should (< (car (horizon-ui-scene--flat '(0 1 0))) 0))
    (should (< (cdr (horizon-ui-scene--flat '(0 0 1))) 0))
    ;; The outline of a square is its four corners.
    (should (= 4 (length (horizon-ui-scene--hull '((0 . 0) (2 . 0) (2 . 2) (0 . 2) (1 . 1))))))
    ;; What is nearer is drawn later; what lies flat is under what stands.
    (should (< (horizon-ui-scene--depth '(:shape box :at (0 0 0))) (horizon-ui-scene--depth '(:shape box :at (2 2 0)))))
    (should (< (horizon-ui-scene--depth '(:shape arrow :at (5 5 0) :to (6 5 0)))
               (horizon-ui-scene--depth '(:shape box :at (0 0 0)))))
    ;; The picture: every named solid is a place with its outline, the nearest first.
    (pcase-let ((`(,body ,width ,height ,areas) (horizon-ui-scene--svg scene context 0)))
      (should (string-match-p "<path" body))
      (should (string-match-p "<ellipse" body))
      (should (and (> width 100) (> height 100)))
      (should (= 4 (length areas)))
      (should (eq 'poly (car (car (car areas)))))
      (should (= 4 (length (car (plist-get context :spots)))))
      (should (equal "Code" (plist-get (cdr (car (car (plist-get context :spots)))) :title))))
    ;; A gear that spins is another picture a moment later; the places stay.
    (should-not (equal (car (horizon-ui-scene--svg scene context 0)) (car (horizon-ui-scene--svg scene context 0.5))))
    (should-not (nth 3 (horizon-ui-scene--svg scene context 0.5)))
    ;; What is wrong with one is said.
    (should-not (horizon-ui-scene--problems scene))
    (should (= 3 (length (horizon-ui-scene--problems
                          '(:type scene :props (:text "x" :things ((:shape box :at (0 0 0) :name "a")
                                                                   (:shape box :at "here" :name "a")
                                                                   (:shape arrow :at (0 0 0)))))))))
    ;; Without pictures it is its words and its parts; the chosen one is told.
    (let* ((terminal (list :width 90 :frontend 'terminal :state (lambda (name) (and (equal name "compiler") "Parser"))
                           :spots (list nil)))
           (text (mapconcat #'substring-no-properties
                            (funcall (plist-get (cdr (assq 'scene horizon-ui-parts)) :draw) scene terminal) "\n")))
      (should (string-search "[A compiler as a small machine" text))
      (should (string-search "- Source: What you write" text))
      (should (string-search "\nParser Reads the text" text)))
    (should (= 5 (length things)))
    (should (memq 'scene horizon-introduction-figures))))

(ert-deftest horizon/a-wait-shows-what-is-made-as-a-scene ()
  "Every wait is headed by an illustration of what is made from what."
  (dolist (what '("the questions before a course" "the plan of a course" "a lesson" nil))
    (let* ((tree (horizon--waiting-tree "Reading the tides" "It is being made." what))
           (checked (horizon-ui-check tree))
           scene)
      (should-not (cdr checked))
      (horizon-ui-walk (car checked) (lambda (node) (when (eq (horizon-ui-type node) 'scene) (setq scene node))))
      (should scene)
      (should (eq (horizon-ui-prop scene :moving) 'always))
      ;; Everything that means something can be touched and says what it is.
      (let ((named (seq-filter (lambda (thing) (plist-get thing :name)) (horizon-ui-prop scene :things))))
        (should (>= (length named) 5))
        (should (member "The model" (mapcar (lambda (thing) (plist-get thing :name)) named)))
        (dolist (thing named) (should (plist-get thing :info)))))))

(defvar strata-record-mode)

(ert-deftest horizon/a-removed-course-is-kept-and-comes-back ()
  "Removing moves the course aside; it comes back whole, also from strata."
  (horizon-views-test--with
    (let* ((horizon--removed-now nil)
           (course (car (horizon-courses)))
           (id (plist-get course :id))
           (file (horizon-course-file course))
           (text (with-temp-buffer (insert-file-contents file) (buffer-string)))
           (given nil))
      (cl-letf (((symbol-function 'strata-record-file) (lambda (file &rest _) (push file given) t)))
        (horizon-remove-course course))
      ;; strata was given the text before the file went.
      (should (equal given (list file)))
      (should-not (file-exists-p file))
      (should-not (horizon-courses))
      ;; A lesson that was under way does not write the course anew.
      (should-error (horizon-course-write course))
      (should-not (file-exists-p file))
      (let ((removed (horizon-removed-courses)))
        (should (= 1 (length removed)))
        (should (equal id (plist-get (car removed) :id)))
        (should (equal (plist-get course :title) (plist-get (car removed) :title)))
        (should (= (length (horizon-course-lessons course)) (plist-get (car removed) :lessons)))
        (should (< (abs (- (float-time) (plist-get (car removed) :time))) 5)))
      ;; The home view offers the removed ones, their view lists them.
      (horizon)
      (should (string-search "Removed (1)" (horizon-views-test--text)))
      (horizon-removed)
      (should (string-search "Bring back" (horizon-views-test--text)))
      (should (string-search "kept as a file" (horizon-views-test--text)))
      (should-not problems)
      ;; Back, byte for byte.
      (call-interactively #'horizon-restore-course)
      (should (equal text (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (should (= 1 (length (horizon-courses))))
      (should-not (horizon-removed-courses))
      (should (horizon-course-write (car (horizon-courses))))
      ;; Deleted for good, it is still had back from what strata recorded.
      (let ((text (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (horizon-remove-course (car (horizon-courses)))
        (horizon-course-forget (car (horizon-removed-courses)))
        (should-not (horizon-removed-courses))
        (let ((strata-record-mode t))
          (cl-letf (((symbol-function 'strata-files-under) (lambda (_) (list file)))
                    ((symbol-function 'strata-file-texts) (lambda (_) (list (cons 1798240000.0 "h1"))))
                    ((symbol-function 'strata-file-text) (lambda (hash) (and (equal hash "h1") text))))
            (let ((removed (horizon-removed-courses)))
              (should (= 1 (length removed)))
              (should (equal "h1" (plist-get (car removed) :strata)))
              (horizon-removed)
              (should (string-search "only in strata's record now" (horizon-views-test--text)))
              (horizon-course-restore (car removed)))))
        (should (equal text (with-temp-buffer (insert-file-contents file) (buffer-string))))
        (should (= 1 (length (horizon-courses))))))))

(ert-deftest horizon/every-mascot-is-kept-and-can-be-worn-again ()
  "A mascot is changed by words; the ones before are kept and come back."
  (horizon-views-test--with
    (let* ((frame "<circle cx='70' cy='55' r='%d' fill='#888'/>")
           (reply (lambda (name r)
                    (format "{\"name\": \"%s\", \"moods\": {\"glad\": [\"%s\"], \"waiting\": [\"%s\"], \"asleep\": [\"%s\"]}}"
                            name (format frame r) (format frame r) (format frame r))))
           (replies (list (funcall reply "Pip" 20) (funcall reply "Pip with a hat" 25)))
           sent given
           (horizon-author-function (lambda (prompt _system callback)
                                      (push prompt sent)
                                      (funcall callback (pop replies) nil))))
      (cl-letf (((symbol-function 'strata-record-file) (lambda (file &rest _) (push file given) t)))
        (should-error (horizon-mascot-customize "a hat"))
        (horizon-mascot-make "a small owl")
        (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :name)))
        (should (equal "a small owl" (plist-get (horizon-pref :mascot-own) :wish)))
        ;; Changed by words: the model gets the one there is and the wish.
        (horizon-mascot-customize "give it a hat")
        (should (string-search "r='20'" (car sent)))
        (should (string-search "give it a hat" (car sent)))
        (let ((own (horizon-pref :mascot-own)))
          (should (equal "Pip with a hat" (plist-get own :name)))
          (should (equal "Pip" (plist-get own :from))))
        ;; Both are kept, each in a file strata was given.
        (let ((kept (horizon-mascot-kept)))
          (should (equal '("Pip with a hat" "Pip") (mapcar (lambda (one) (plist-get one :name)) kept)))
          (should (= 2 (length given)))
          ;; The sun again: nothing is lost; the first one is worn again.
          (horizon-mascot-reset)
          (should-not (horizon-pref :mascot-own))
          (should (= 2 (length (horizon-mascot-kept))))
          (horizon-mascot-back (cadr kept))
          (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :name)))
          (should (= 2 (length (horizon-mascot-kept))))))
      ;; One from before mascots were kept is kept when it is replaced.
      (horizon-set-pref :mascot-own (list :name "Old" :moods (plist-get (horizon-pref :mascot-own) :moods)))
      (horizon-mascot-reset)
      (should (member "Old" (mapcar (lambda (one) (plist-get one :name)) (horizon-mascot-kept))))
      ;; The settings list them, each to be worn again.
      (horizon-settings)
      (should-not problems)
      (should (string-search "Every mascot that was drawn (3)" (horizon-views-test--text)))
      (horizon-views--emit 'mascot-back 0)
      (should (equal "Old" (plist-get (horizon-pref :mascot-own) :name))))))

(ert-deftest horizon/a-mascot-is-chosen-among-all-there-ever-were ()
  "Which one to wear or to change is chosen; strata's record has more of them."
  (horizon-views-test--with
    (let* ((frame "<circle cx='70' cy='55' r='%d' fill='#888'/>")
           (moods (lambda (r) (list 'glad (list (format frame r)) 'waiting (list (format frame r))
                                    'asleep (list (format frame r)))))
           (reply (lambda (name r)
                    (format "{\"name\": \"%s\", \"moods\": {\"glad\": [\"%s\"], \"waiting\": [\"%s\"], \"asleep\": [\"%s\"]}}"
                            name (format frame r) (format frame r) (format frame r))))
           (replies (list (funcall reply "Pip" 20) (funcall reply "Mo" 25) (funcall reply "Pip in red" 30)))
           sent
           (horizon-author-function (lambda (prompt _system callback)
                                      (push prompt sent)
                                      (funcall callback (pop replies) nil)))
           (strata-record-mode nil))
      (cl-letf (((symbol-function 'strata-record-file) #'ignore))
        (horizon-mascot-make "a small owl")
        (sleep-for 1.1)                 ; a file is named by its second
        (horizon-mascot-make "a mole")
        ;; The worn one first, each in a line of its own.
        ;; (Those that come with Horizon follow; they have a test of their own.)
        (let* ((all (seq-remove (lambda (one) (plist-get one :library)) (horizon-mascot-all)))
               (lines (mapcar #'horizon-mascot--line all)))
          (should (equal '("Mo" "Pip") (mapcar (lambda (one) (plist-get one :name)) all)))
          (should (string-search "worn now" (car lines)))
          (should (string-search "\"a small owl\"" (cadr lines)))
          (should (= 2 (length (delete-dups (copy-sequence lines))))))
        ;; Chosen by its line; the sun can be chosen where it is offered.
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt lines &rest _) (seq-find (lambda (line) (string-prefix-p "Pip" line)) lines))))
          (should (equal "Pip" (plist-get (horizon-mascot-read "Which: ") :name)))
          ;; Changed is the one chosen, not the one worn; what comes of it is worn.
          (cl-letf (((symbol-function 'horizon-prompt-read) (lambda (&rest _) "make it red")))
            (call-interactively #'horizon-mascot-customize))
          (should (string-search "r='20'" (car sent)))
          (should (string-search "make it red" (car sent)))
          (should (equal "Pip in red" (plist-get (horizon-pref :mascot-own) :name)))
          (should (equal "Pip" (plist-get (horizon-pref :mascot-own) :from)))
          ;; From its own menu the worn one is changed without a question.
          (let ((asked nil) (horizon-mascot-customize-worn t))
            (cl-letf (((symbol-function 'horizon-mascot-read) (lambda (&rest _) (setq asked t) nil))
                      ((symbol-function 'horizon-prompt-read) (lambda (&rest _) "")))
              (should-error (call-interactively #'horizon-mascot-customize) :type 'user-error))
            (should-not asked)))
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt lines &rest _) (seq-find (lambda (line) (string-prefix-p "The sun" line)) lines))))
          (should (eq 'sun (horizon-mascot-read "Wear: " t)))
          (call-interactively #'horizon-mascot-back)
          (should-not (horizon-pref :mascot-own)))
        ;; What only strata's record has: a state before a change by hand,
        ;; and one whose file is gone.  What the files hold is not said twice.
        (let* ((strata-record-mode t)
               (there (car (directory-files (horizon-mascot-directory) t "\\.el\\'")))
               (texts (list (cons "h-same" (with-temp-buffer (insert-file-contents there) (buffer-string)))
                            (cons "h-before" (prin1-to-string (list :name "Pip, before" :moods (funcall moods 40)
                                                                    :kept 100.0)))
                            (cons "h-gone" (concat ";;; A mascot\n"
                                                   (prin1-to-string (list :name "Ghost" :moods (funcall moods 50)
                                                                          :kept 50.0)))))))
          (cl-letf (((symbol-function 'strata-files-under) (lambda (_directory) (list there "/nowhere/ghost.el")))
                    ((symbol-function 'strata-file-texts)
                     (lambda (file) (if (equal file there) '((300.0 . "h-same") (200.0 . "h-before"))
                                      '((60.0 . "h-gone")))))
                    ((symbol-function 'strata-file-text) (lambda (hash) (cdr (assoc hash texts)))))
            (let ((recorded (horizon-mascot-recorded)))
              (should (equal '("Pip, before" "Ghost") (mapcar (lambda (one) (plist-get one :name)) recorded)))
              (should-not (plist-get (car recorded) :gone))
              (should (plist-get (cadr recorded) :gone))
              (should (string-search "an earlier state" (horizon-mascot--line (car recorded))))
              (should (string-search "removed" (horizon-mascot--line (cadr recorded))))
              (should (= 5 (length (seq-remove (lambda (one) (plist-get one :library)) (horizon-mascot-all)))))
              ;; Worn again, it has a file again.
              (let ((files (length (horizon-mascot-kept))))
                (horizon-mascot-back (cadr recorded))
                (should (equal "Ghost" (plist-get (horizon-pref :mascot-own) :name)))
                (should (= (1+ files) (length (horizon-mascot-kept))))
                (should-not (plist-get (horizon-pref :mascot-own) :gone))))))
        ;; What is shown of one while it is chosen: its three moods, and what is known of it.
        (let ((tree (horizon-mascot--preview-tree (cadr (horizon-mascot-kept)))))
          (should-not (cdr (horizon-ui-check tree)))
          (should (string-search "translate(300 0)"
                                 (car (plist-get (plist-get (nth 1 (plist-get tree :children)) :props) :frames)))))
        (should-not (cdr (horizon-ui-check (horizon-mascot--preview-tree nil))))
        ;; The settings offer to change any of them, and to choose among all.
        (horizon-settings)
        (should-not problems)
        (should (string-search "Choose among all" (horizon-views-test--text)))
        (cl-letf (((symbol-function 'horizon-prompt-read) (lambda (&rest _) "")))
          (should-error (horizon-views--emit 'mascot-customize-one 0) :type 'user-error))))))

(ert-deftest horizon/days-in-a-row-are-shown-only-where-wanted ()
  "The days in a row go with the full game, unless the learner says otherwise."
  (horizon-views-test--with
    (let ((shown (lambda () (and (string-search "Days in a row"
                                                (format "%S" (let ((horizon-home-function #'ignore))
                                                               (horizon--home-tree))))
                                 t))))
      ;; Nothing said: with all of the game, not otherwise.
      (let ((horizon-gamification 'minimal))
        (should-not (horizon-streaks-p))
        (should-not (funcall shown)))
      (let ((horizon-gamification 'full))
        (should (horizon-streaks-p))
        (should (funcall shown))
        (should (cl-find 'week (horizon-badges) :key (lambda (badge) (plist-get badge :id))))
        ;; Not wanted: nowhere, and no badge for them.
        (horizon-set-pref :streaks 'off)
        (should-not (horizon-streaks-p))
        (should-not (funcall shown))
        (should-not (cl-find 'week (horizon-badges) :key (lambda (badge) (plist-get badge :id))))
        (should (cl-find 'curious (horizon-badges) :key (lambda (badge) (plist-get badge :id)))))
      ;; Wanted: also beside a small game, and with none.
      (horizon-set-pref :streaks 'on)
      (let ((horizon-gamification 'minimal))
        (should (horizon-streaks-p))
        (should (funcall shown)))
      (let ((horizon-gamification 'off))
        (should (funcall shown)))
      ;; The settings ask.
      (horizon-settings)
      (should-not problems)
      (should (string-search "Days in a row" (horizon-views-test--text)))
      (horizon-views--emit 'pref :streaks nil)
      (should-not (horizon-pref :streaks)))))

(ert-deftest horizon/what-is-noted-about-the-learner-lasts ()
  "Notes are written by the learner and by the model, go along, and are forgotten."
  (horizon-views-test--with
    (let (sent)
      (should-not (horizon-notebook-notes))
      ;; The learner notes something; twice is once.
      (should (horizon-notebook-add "Likes examples from the garden."))
      (should-not (horizon-notebook-add "likes examples from the garden."))
      (should (equal '("Likes examples from the garden.")
                     (mapcar #'horizon-notebook-words (horizon-notebook-notes))))
      ;; It goes with a request, with how the model notes more; what the
      ;; answer notes is taken off it and kept.
      (let ((horizon-author-function
             (lambda (_prompt system callback)
               (setq sent system)
               (funcall callback "{\"a\": 1}\nREMEMBER: Mixes up rows and beds.\nFORGET: Likes examples from the garden.\n" nil)))
            answer)
        (horizon-author-send "p" "s" (lambda (text _why) (setq answer text)))
        (should (string-search "Likes examples from the garden." sent))
        (should (string-search "REMEMBER: " sent))
        (should (equal "{\"a\": 1}" answer)))
      (should (equal '("Mixes up rows and beds.")
                     (mapcar #'horizon-notebook-words (horizon-notebook-notes))))
      (should (string-search "(horizon" (car (horizon-notebook-notes))))
      (should (equal '("Likes examples from the garden.")
                     (mapcar #'horizon-notebook-words (horizon-notebook-forgotten))))
      ;; Such a line inside an answer is part of the answer.
      (should (equal "a\nREMEMBER: x\nb" (horizon-notebook-take "a\nREMEMBER: x\nb")))
      ;; By hand in the file: a line added there counts, also unsaved in a buffer.
      (with-current-buffer (find-file-noselect (horizon-notebook-file))
        (unwind-protect
            (progn
              (goto-char (point-min))
              (re-search-forward "^\\* Remembered\n")
              (insert "- Reads German and English.\n")
              (should (member "Reads German and English." (horizon-notebook-notes)))
              ;; A change made meanwhile goes through that buffer.
              (horizon-notebook-add "Has twenty minutes a day.")
              (should-not (buffer-modified-p))
              (should (string-search "Has twenty minutes a day." (buffer-string))))
          (set-buffer-modified-p nil)
          (kill-buffer)))
      (should (= 3 (length (horizon-notebook-notes))))
      ;; The view shows them; forgetting and remembering again from there.
      (horizon-notebook)
      (should-not problems)
      (should (string-search "Mixes up rows and beds." (horizon-views-test--text)))
      (should (string-search "Forgotten (1)" (horizon-views-test--text)))
      (horizon-views--emit 'note-forget 0)
      (should (= 2 (length (horizon-notebook-notes))))
      (should-not (member "Has twenty minutes a day." (mapcar #'horizon-notebook-words (horizon-notebook-notes))))
      (horizon-views--emit 'note-again 0)
      (should (= 3 (length (horizon-notebook-notes))))
      ;; The model notes nothing by itself when that is turned off, and is not asked to.
      (horizon-views--emit 'note-itself)
      (should-not (horizon-notebook-by-itself-p))
      (should-not (string-search "REMEMBER: " (horizon-notebook-text)))
      (should (equal "ok" (horizon-notebook-take "ok\nREMEMBER: Something new.")))
      (should (= 3 (length (horizon-notebook-notes))))
      (should-not problems))))

(ert-deftest horizon/days-are-a-calendar-one-can-touch ()
  "The part days shows a number per day; every day is a place and can be chosen."
  (let* ((example (plist-get (horizon-ui-part 'days) :example))
         (checked (horizon-ui-check (copy-tree example))))
    (should-not (cdr checked))
    ;; Eight weeks up to Sunday 2026-03-29, from Monday on.
    (let ((weeks (horizon-ui-days--weeks "2026-03-29" 8)))
      (should (= 8 (length weeks)))
      (should (equal "2026-02-02" (car (car weeks))))
      (should (equal "2026-03-29" (car (last (car (last weeks)))))))
    ;; A week that is not over has no days to come.
    (should (equal '("2026-03-23" "2026-03-24" "2026-03-25" nil nil nil nil)
                   (car (last (horizon-ui-days--weeks "2026-03-25" 2)))))
    (should (= 0 (horizon-ui-days--level 0 40)))
    (should (= 1 (horizon-ui-days--level 5 40)))
    (should (= 4 (horizon-ui-days--level 40 40)))
    (should (equal "Tue 10 Mar 2026" (horizon-ui-days--words "2026-03-10")))
    (with-temp-buffer
      (horizon-ui-view-mode)
      (horizon-ui-set-tree (copy-tree example))
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (should (string-search "Minutes practised" text))
        (should (string-search "Point at a day" text))
        ;; Seven lines of days, a character each; the fullest day is full.
        (should (string-search "Mon " text))
        (should (string-search "█" text)))
      (horizon-ui-run '(set "practice" "2026-03-10"))
      (should (string-search "Tue 10 Mar 2026 40 minutes · a long session"
                             (buffer-substring-no-properties (point-min) (point-max)))))))

(ert-deftest horizon/points-are-told-day-by-day ()
  "The points of each day, the rows of days and what follows come from the
awards and the log alone."
  (require 'horizon-points)
  (horizon-views-test--with
    (let ((horizon-day-starts 0)
          (at (lambda (day hour)
                (pcase-let ((`(,y ,m ,d) (mapcar #'string-to-number (split-string day "-"))))
                  (float-time (encode-time 0 0 hour d m y))))))
      ;; Three days in a row, a gap, then two up to yesterday (a Tuesday).
      (dolist (day '("2026-03-02" "2026-03-03" "2026-03-04" "2026-03-09" "2026-03-10"))
        (horizon-award (format "one@%s" day) 10)
        (horizon-log :time (funcall at day 19) :what 'answer :credit 1)
        (horizon-log :time (funcall at day 19) :what 'answer :credit 0))
      (horizon-award "two@2026-03-10" 4)
      (puthash "garden/first" (funcall at "2026-03-10" 20) (plist-get (horizon-state) :lessons))
      (horizon-award "lesson:garden/first" 20)
      (let ((report (horizon-points-report "2026-03-11")))
        (should (= 74 (plist-get report :xp)))
        (should (equal '("2026-03-10" 34 2 1) (car (last (plist-get report :days)))))
        (should (= 2 (plist-get report :streak)))
        (should (= 3 (plist-get report :longest)))
        (should (equal '("2026-03-10" . 34) (plist-get report :best)))
        ;; Mondays 20, Tuesdays 44, Wednesdays 10.
        (should (equal '(20 44 10 0 0 0 0) (plist-get report :weekdays)))
        (should (= 10 (nth 19 (plist-get report :hours))))
        (should (= 12 (length (plist-get report :weeks))))
        (should (= 44 (cdr (car (last (plist-get report :weeks))))))
        ;; 26 points are missing; 74 in fourteen days are a little over 5 a day.
        (should (= 5 (plist-get report :to-next)))
        (should (seq-some (lambda (s) (string-search "2 days in a row" s)) (plist-get report :suggestions)))
        (should (seq-some (lambda (s) (string-search "Tuesdays" s)) (plist-get report :suggestions)))
        (should (seq-some (lambda (s) (string-search "19 o'clock" s)) (plist-get report :suggestions))))
      ;; The view draws all of it without a problem.
      (horizon-points)
      (should-not problems)
      (dolist (words '("Points and level" "To level 2" "Points, day by day" "Points by weekday"
                       "The last days" "2026-03-10" "50 %"))
        (should (string-search words (horizon-views-test--text))))
      ;; At home the level is a place: a click leads here.
      (let ((horizon-gamification 'minimal))
        (should (equal '(emit points)
                       (plist-get (plist-get (seq-find (lambda (node) (equal "Level" (plist-get (plist-get node :props) :label)))
                                                       (plist-get (seq-find (lambda (node) (eq 'row (plist-get node :type)))
                                                                            (plist-get (horizon--home-tree) :children))
                                                                  :children))
                                             :props)
                                  :action))))
      ;; Nothing done at all: a report all the same, with nothing to say.
      (let ((horizon--state nil) (horizon-state-directory (expand-file-name "none/" root)))
        (let ((report (horizon-points-report "2026-03-11")))
          (should (= 0 (plist-get report :xp)))
          (should-not (plist-get report :days))
          (should-not (plist-get report :suggestions)))))))

(ert-deftest horizon/what-one-sets-can-be-put-back ()
  "A slider or a choice that was changed shows a mark that puts it back;
one key puts everything back.  Answers to exercises are left alone."
  (with-temp-buffer
    (horizon-ui-view-mode)
    (horizon-ui-set-tree
     (copy-tree
      '(:type stack :children
        ((:type slider :id "a" :props (:label "Leg a" :min 1 :max 12 :value 3))
         (:type slider :id "b" :props (:label "Leg b" :min 1 :max 12 :value 4))
         (:type choice :id "unit" :props (:label "Unit" :options ("cm" "m")))
         (:type text :props (:text (:expr ("+" ("state" "a") ("state" "b")))))
         (:type number :id "q" :props (:prompt "How long?" :answer 5))))))
    (let ((text (lambda () (buffer-substring-no-properties (point-min) (point-max)))))
      (should-not (string-search "↺" (funcall text)))
      (should-not (horizon-ui-changed-inputs))
      (should-not (assoc "0" (horizon-ui--bar-entries)))
      (horizon-ui-run '(set "a" 9))
      (horizon-ui-run '(set "unit" 1))
      (horizon-ui-hold "q" 7)
      (should (equal '("a" "unit") (sort (horizon-ui-changed-inputs) #'string<)))
      (should (= 2 (cl-count ?↺ (funcall text))))
      (should (assoc "0" (horizon-ui--bar-entries)))
      ;; Set back by hand to where it started: no mark.
      (horizon-ui-run '(set "a" 3.0))
      (should (equal '("unit") (horizon-ui-changed-inputs)))
      ;; One part put back by its mark, the rest by the key.
      (horizon-ui-run '(set "a" 9))
      (horizon-ui-run '(set "b" 2))
      (horizon-ui-run '(reset "a"))
      (should (= 3 (horizon-ui-held "a")))
      (should (= 2 (horizon-ui-held "b")))
      (horizon-ui-reset)
      (should (= 4 (horizon-ui-held "b")))
      (should (= 0 (horizon-ui-held "unit")))
      (should-not (string-search "↺" (funcall text)))
      ;; The answer typed into the exercise is still there.
      (should (= 7 (horizon-ui-held "q"))))))

(ert-deftest horizon/labels-of-points-keep-apart ()
  "In a plot the label of a point lies on no other label and on no point."
  (let* ((points '((60 300 "right angle") (120 300 "b") (60 200 "a") (400 100 nil) (630 20 "far corner")))
         (size 12) (char (* 0.6 size))
         (places (horizon-ui--label-places points size 640 320))
         (boxes (cl-loop for (_x _y label) in points for place in places
                         when place
                         collect (pcase-let* ((`(,x ,y ,anchor) place)
                                              (w (* char (string-width label)))
                                              (x0 (pcase anchor ("start" x) ("end" (- x w)) (_ (- x (/ w 2.0))))))
                                   (list x0 (- y size) (+ x0 w) (+ y 2)))))
         (apart (lambda (a b) (or (<= (nth 2 a) (nth 0 b)) (>= (nth 0 a) (nth 2 b))
                                  (<= (nth 3 a) (nth 1 b)) (>= (nth 1 a) (nth 3 b))))))
    (should (= 5 (length places)))
    (should-not (nth 3 places))
    ;; With nothing in the way a label is right above its point.
    (should (equal '(70 192 "start") (nth 2 places)))
    ;; There "right angle" would lie on the point of "b": it went elsewhere.
    (should-not (equal '(70 292 "start") (car places)))
    (cl-loop for (a . rest) on boxes
             do (dolist (b rest) (should (funcall apart a b))))
    ;; On no point, and inside the picture.
    (dolist (box boxes)
      (should (and (>= (nth 0 box) 0) (<= (nth 2 box) 640) (>= (nth 1 box) 0) (<= (nth 3 box) 320)))
      (dolist (point points)
        (should (funcall apart box (list (- (car point) 7) (- (cadr point) 7)
                                         (+ (car point) 7) (+ (cadr point) 7))))))))

(ert-deftest horizon/a-point-given-in-whole-numbers-is-where-it-belongs ()
  "A point at 5 of 10 is drawn half way up, also when all are whole numbers."
  (let* ((node (car (horizon-ui-check
                     (copy-tree '(:type plot :id "p"
                                  :props (:from 0 :to 12 :low 0 :high 10
                                          :curves ((:y (- 4 (* 2 (var "x")))))
                                          :points ((:x 0 :y 0 :label "corner") (:x 0 :y 5 :label "a"))))))))
         (line (car (horizon-ui--plot-svg node (list :width 80 :frontend 'graphical
                                                     :state #'ignore :spots (list nil)))))
         (svg (plist-get (cdr (get-text-property 0 'display line)) :data))
         (heights nil) (at 0))
    (while (string-match "<circle cx=\"[0-9.]+\" cy=\"\\([0-9.]+\\)\"" svg at)
      (push (string-to-number (match-string 1 svg)) heights)
      (setq at (match-end 0)))
    (setq heights (nreverse heights))
    (should (= 2 (length heights)))
    ;; The picture is 320 high with 12 above and 30 below the curves.
    (should (= 290.0 (nth 0 heights)))
    (should (= 151.0 (nth 1 heights)))))

(ert-deftest horizon/the-manual-says-what-there-is ()
  "The manual has every part, action and word read off the code, and is
Org that can be made into a manual."
  (require 'horizon-manual)
  (horizon-test--with-state
    (let ((text (horizon-manual-text)))
      ;; Nothing is left to fill in.
      (should-not (string-match-p "^# \\(PARTS\\|ACTIONS\\|WORDS\\|COMMANDS\\|OPTIONS\\)$" text))
      (dolist (part horizon-ui-parts)
        (should (string-search (format "*** The part %s\n" (car part)) text)))
      (dolist (action horizon-ui-actions)
        (should (string-search (format "- ~%s~ :: " (car action)) text)))
      (should (string-search "~state~" text))
      (should (string-search "- ~M-x horizon-review~" text))
      (should (string-search "- ~horizon-gamification~ :: " text))
      ;; No heading by accident, and nobody's home.
      (should-not (string-match-p "^\\*+ \\*" text))
      (should-not (string-search (expand-file-name "~") text))
      ;; Written once; written again only when it changed.
      (let* ((file (horizon-manual-org))
             (time (file-attribute-modification-time (file-attributes file))))
        (should (string-prefix-p (expand-file-name "manual/" horizon-state-directory) file))
        (horizon-manual-org)
        (should (equal time (file-attribute-modification-time (file-attributes file)))))
      ;; Org takes it.
      (require 'ox-texinfo)
      (let ((texinfo (with-temp-buffer
                       (insert text)
                       (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
                       (org-export-as 'texinfo nil nil nil '(:with-broken-links mark)))))
        (should (string-search "@node The part slider" texinfo))
        (should-not (string-search "BROKEN LINK" texinfo))))))

;;;; Customizing, and the states a course was in

(require 'horizon-versions)

(defmacro horizon-views-test--with-record (&rest body)
  "Run BODY with a record that stands in for strata's: `kept' is what it holds."
  (declare (indent 0))
  `(let ((kept nil) (clock 1798240000.0) (strata-record-mode t))
     (cl-letf (((symbol-function 'strata-record-file)
                (lambda (file &rest _)
                  (push (cons (cl-incf clock 60) (with-temp-buffer (insert-file-contents file) (buffer-string)))
                        kept)
                  t))
               ((symbol-function 'strata-file-texts)
                (lambda (_file)
                  (let (seen out)
                    (dolist (entry kept)
                      (let ((hash (md5 (cdr entry))))
                        (unless (member hash seen)
                          (push hash seen)
                          (push (cons (car entry) hash) out))))
                    (nreverse out))))
               ((symbol-function 'strata-file-text)
                (lambda (hash) (cdr (cl-find hash kept :key (lambda (entry) (md5 (cdr entry))) :test #'equal)))))
       ,@body)))

(defconst horizon-views-test--customized
  "{\"scheme\": \"Predict, then hear it.\", \"steps\": [{\"type\": \"stack\", \"children\": [{\"type\": \"text\", \"text\": \"Plants turn light into sugar, as a string turns a bow into sound.\"}]}, {\"type\": \"stack\", \"children\": [{\"type\": \"pick\", \"id\": \"q1\", \"prompt\": \"Which bed for tomatoes?\", \"concept\": \"sun\", \"hints\": [\"Think of noon.\"], \"options\": [{\"text\": \"South\", \"right\": true, \"why\": \"Yes.\"}, {\"text\": \"North\", \"why\": \"Too dark.\"}]}]}]}"
  "The lesson about light as a model sends it back with an example from music
and without its last step.")

(ert-deftest horizon/a-lesson-is-customized-and-its-states-are-kept ()
  "A lesson is changed in words; what it was is kept and comes back."
  (horizon-views-test--with
    (horizon-views-test--with-record
      (let* ((sent nil) (reply horizon-views-test--customized)
             (horizon-author-function
              (lambda (prompt system callback) (push (cons prompt system) sent) (funcall callback reply nil)))
             (course (horizon-course "garden"))
             (lesson (horizon-course-lesson course "light")))
        (puthash "garden/light/2/q1" (list :course "garden" :lesson "light" :step 2 :exercise "q1" :concept "sun")
                 (plist-get (horizon-state) :memories))
        (puthash "garden/light/3/q2" (list :course "garden" :lesson "light" :step 3 :exercise "q2" :concept "sun")
                 (plist-get (horizon-state) :memories))
        ;; Nothing to customize where nothing is composed, and nothing without words.
        (should-error (horizon-lesson-customize course (horizon-course-lesson course "water") "shorter")
                      :type 'user-error)
        (should-error (horizon-lesson-customize course lesson " ") :type 'user-error)
        ;; The model fails: the lesson is as it was, and can be asked for again.
        (setq reply nil)
        (horizon-lesson-customize course lesson "An example from music.")
        (should (= 3 (length (plist-get (horizon-course-lesson (horizon-course "garden") "light") :steps))))
        (should-not (horizon-versions-busy-p course lesson))
        ;; It answers: it got the lesson as it is and the wish.
        (setq reply horizon-views-test--customized sent nil)
        (horizon-lesson-customize course lesson "An example from music.")
        (should (cl-some (lambda (one)
                           (and (string-search "As it is now" (car one))
                                (string-search "Hours of sun a tomato wants?" (car one))
                                (string-search "in their words: An example from music." (car one))))
                         sent))
        (let* ((now (horizon-course "garden")) (made (horizon-course-lesson now "light")))
          (should (equal "Predict, then hear it." (plist-get made :scheme)))
          (should (= 2 (length (plist-get made :steps))))
          ;; The course says what was done to it.
          (should (eq 'lesson (plist-get (car (plist-get now :changes)) :what)))
          (should (equal "An example from music." (plist-get (car (plist-get now :changes)) :wish)))
          ;; What is remembered stays for the exercise that is still there.
          (should (horizon-memory "garden/light/2/q1"))
          (should-not (horizon-memory "garden/light/3/q2"))
          ;; Two states of the lesson: the one now, and the one before.
          (let ((states (horizon-lesson-versions now made)))
            (should (= 2 (length states)))
            (should (plist-get (car states) :now))
            (should (string-search "customized: \"An example from music.\"" (plist-get (car states) :made)))
            (should (= 3 (length (plist-get (plist-get (cadr states) :lesson) :steps))))
            ;; The view shows them and what leads on.
            (horizon-lesson-timeline now made)
            (should-not problems)
            (let ((text (horizon-views-test--text)))
              (should (string-search "Timeline of the lesson \"Light\"" text))
              (should (string-search "2 steps, 1 exercises" text))
              (should (string-search "3 steps, 2 exercises" text))
              (should (string-search "Bring this one back" text))
              (should (string-search "Customize this lesson…" text)))
            ;; The one before comes back by its button; the one now is kept.
            (horizon-views--emit 'versions 'lesson-back "garden" "light" (plist-get (cadr states) :hash))
            (should-not problems)
            (let* ((back (horizon-course "garden")) (again (horizon-course-lesson back "light")))
              (should (= 3 (length (plist-get again :steps))))
              (should (equal "Predict, then see." (plist-get again :scheme)))
              (should (eq 'lesson-back (plist-get (car (plist-get back :changes)) :what)))
              (should (= 3 (length (horizon-lesson-versions back again)))))))
        ;; The course's timeline tells the same story, newest first.
        (let* ((now (horizon-course "garden")) (states (horizon-course-versions now)))
          (should (>= (length states) 3))
          (should (plist-get (car states) :now))
          (should (string-search "brought back" (horizon-versions--made-by (plist-get (cadr states) :course)
                                                                          (plist-get (car states) :course))))
          (should (member "Other steps in: Light (3; before, 2)"
                          (horizon-versions-differences (plist-get (cadr states) :course)
                                                        (plist-get (car states) :course))))
          (horizon-course-timeline now)
          (should-not problems)
          (let ((text (horizon-views-test--text)))
            (should (string-search "Timeline of \"A garden\"" text))
            (should (string-search "as it is now" text))
            (should (string-search "\"Light\" customized: \"An example from music.\"" text))
            (should (string-search "Read its file" text)))
          ;; A state is read as the file it was.
          (horizon-versions-emit 'look "garden" (plist-get (cadr states) :hash))
          (should (string-search "Predict, then hear it." (buffer-string)))
          (kill-buffer (current-buffer)))
        ;; A course that goes to someone else does not tell what was wished.
        (let ((file (expand-file-name "given.org" root)))
          (horizon-course-export (horizon-course "garden") file)
          (should-not (string-search "from music" (with-temp-buffer (insert-file-contents file) (buffer-string)))))))))

(ert-deftest horizon/a-course-is-customized-in-words ()
  "The plan of a course is changed in words; what stays keeps what was composed."
  (horizon-views-test--with
    (horizon-views-test--with-record
      (let* ((sent nil)
             (reply "{\"changed\": \"A unit on the soil at the end.\", \"title\": \"A garden, and its soil\", \"summary\": \"From seed to plate.\", \"concepts\": [{\"id\": \"sun\", \"name\": \"Sun\", \"summary\": \"Plants need light.\"}, {\"id\": \"water\", \"name\": \"Water\", \"summary\": \"How much and when.\", \"needs\": [\"sun\"]}, {\"id\": \"soil\", \"name\": \"Soil\", \"summary\": \"What roots stand in.\"}], \"units\": [{\"title\": \"Light and water\", \"summary\": \"What a plant needs.\", \"lessons\": [{\"id\": \"light\", \"title\": \"Light\", \"objective\": \"Choose the bed for a plant.\", \"concepts\": [\"sun\"]}, {\"id\": \"water\", \"title\": \"Water\", \"objective\": \"Decide when to water.\", \"concepts\": [\"water\"]}]}, {\"title\": \"Soil\", \"summary\": \"Where it all stands.\", \"lessons\": [{\"title\": \"Soil by hand\", \"objective\": \"Distinguish clay from sand by touch.\", \"concepts\": [\"soil\"], \"idea\": \"Three samples to tell apart.\"}]}]}")
             (horizon-author-function
              (lambda (prompt system callback) (push (cons prompt system) sent) (funcall callback reply nil)))
             (course (horizon-course "garden")))
        (should-error (horizon-course-customize course "") :type 'user-error)
        (horizon-course-customize course "A unit on the soil at the end.")
        ;; The model got the plan with what is composed, and the wish.
        (should (string-search "\"composed\":true" (car (car sent))))
        (should (string-search "\"composed\":false" (car (car sent))))
        (should (string-search "wants changed, in their words: A unit on the soil at the end." (car (car sent))))
        (should (string-search "You change the plan of a course" (cdr (car sent))))
        (let* ((now (horizon-course "garden")) (lessons (horizon-course-lessons now)))
          (should (equal "A garden, and its soil" (plist-get now :title)))
          (should (= 3 (length lessons)))
          ;; The lesson that stays as planned keeps its steps; the new one
          ;; has a name of its own and is yet to be composed.
          (should (= 3 (length (plist-get (horizon-course-lesson now "light") :steps))))
          (let ((new (car (last lessons))))
            (should (equal "Soil by hand" (plist-get new :title)))
            (should-not (member (plist-get new :id) '("light" "water")))
            (should-not (horizon-lesson-ready-p new)))
          (should (equal "A unit on the soil at the end." (plist-get (car (plist-get now :changes)) :said)))
          ;; Its timeline says what was done and what is different.
          (horizon-course-timeline now)
          (should-not problems)
          (let ((text (horizon-views-test--text)))
            (should (string-search "The plan customized: \"A unit on the soil at the end.\"" text))
            (should (string-search "New lesson: Soil by hand" text))
            (should (string-search "Bring this one back" text)))
          ;; The plan before comes back whole.
          (let ((before (cl-find-if-not (lambda (state) (plist-get state :now)) (horizon-course-versions now))))
            (horizon-course-bring-back now (plist-get before :hash))
            (let ((back (horizon-course "garden")))
              (should (equal "A garden" (plist-get back :title)))
              (should (= 2 (length (horizon-course-lessons back))))
              (should (eq 'back (plist-get (car (plist-get back :changes)) :what)))
              (should (eq 'course (plist-get (cadr (plist-get back :changes)) :what))))))
        ;; A lesson whose objective is another one is composed anew; one
        ;; the plan leaves out is gone.
        (setq reply "{\"changed\": \"Only light, and harder.\", \"title\": \"A garden\", \"units\": [{\"title\": \"Light\", \"lessons\": [{\"id\": \"light\", \"title\": \"Light\", \"objective\": \"Predict the yield of a bed from its hours of sun.\", \"concepts\": [\"sun\"]}]}]}")
        (let* ((made (horizon-author--changed-course
                      (horizon-course "garden")
                      (json-parse-string reply :object-type 'alist :array-type 'list)))
               (what (cdr made)))
          (should (equal '("Light") (plist-get what :anew)))
          (should (equal '("Water") (plist-get what :removed)))
          (should-not (plist-get what :added))
          (should-not (horizon-lesson-ready-p (horizon-course-lesson (car made) "light")))
          (should (string-search "to be composed anew: Light; left out: Water" (horizon-versions--became what))))
        ;; The card of a course and its lessons lead there.
        (let ((tree (format "%S" (horizon--course-node (horizon-course "garden")))))
          (should (string-search "(emit versions course-customize \"garden\")" tree))
          (should (string-search "(emit versions course-timeline \"garden\")" tree))
          (should (string-search "emit versions lesson-customize \"garden\" \"light\"" tree))
          (should (string-search "emit versions lesson-timeline \"garden\" \"water\"" tree)))))
    ;; Where nothing records, the view says why there is only one state.
    (let ((strata-record-mode nil))
      (horizon-course-timeline (horizon-course "garden"))
      (should-not problems)
      (should (string-search "Only what there is now" (horizon-views-test--text)))
      (should-not (string-search "Bring this one back" (horizon-views-test--text))))))

(ert-deftest horizon/what-the-model-is-told-fits-what-is-checked ()
  "What a prompt promises is what the code does: found by reading both."
  (horizon-views-test--with
    ;; The catalog tells of the actions a button can be given.
    (let ((catalog (horizon-ui-catalog)))
      (should (string-search "## Actions" catalog))
      (should (string-search "[\"toggle\", NAME]" catalog))
      (should (string-search "[\"reset\", NAME, ...]" catalog))
      (should-not (string-search "[\"emit\"" catalog)))
    (should-not (string-search "## Actions" (horizon-ui-catalog '(figure))))
    ;; The words of an introduction are those the learner reads: terms and
    ;; tables too, not what a picture says it shows.
    (should (= 7 (horizon-introduction--words
                  '(:type terms :props (:items ((:term "Bed" :meaning "Where plants stand.")
                                                (:term "Row" :meaning "A line")))))))
    (should (= 4 (horizon-introduction--words
                  '(:type table :props (:columns ("Plant" "Sun") :rows (("Tomato" "Much")))))))
    (should (= 0 (horizon-introduction--words
                  '(:type drawing :props (:text "A bed seen from above" :frames ("<circle r=\"3\"/>"))))))
    (should (= 2 (horizon-introduction--words
                  '(:type text :props (:text "Two words" :when (:expr (state "a")))))))
    ;; And the model is told the range that is checked for the kind.
    (let ((range (or (plist-get (horizon-introduction-kind 'glossary) :words) '(60 . 450))))
      (should (string-search (format "are at least %d and at most %d." (car range) (cdr range))
                             (horizon-author--introduction-system 'glossary))))
    ;; The words an expression may use are all named to the model.
    (dolist (word horizon-expr-words)
      (should (string-search (symbol-name word) horizon-author--expressions)))
    (should (equal 2 (horizon-expr-eval (horizon-expr-from-json '("nth" 1 ("list" 1 2 3))) #'ignore)))
    ;; A request to change a plan is called what it is.
    (should (equal "a change to the plan of a course" (horizon-author--purpose horizon-author--change-system)))
    ;; The points the tutor found are handed on to the exercise.
    (let* ((horizon-author-function
            (lambda (_prompt _system callback)
              (funcall callback "{\"met\": [0, 2], \"credit\": 0.6, \"words\": \"Two of three.\"}" nil)))
           got)
      (horizon-author-judge '(:type write :id "w" :props (:prompt "Why?" :answer "Because." :points ("a" "b" "c")))
                            "An answer."
                            (lambda (&rest all) (setq got all)))
      (should (equal '(0.6 "Two of three." (0 2)) got)))))

(provide 'horizon-views-test)
;;; horizon-views-test.el ends here
