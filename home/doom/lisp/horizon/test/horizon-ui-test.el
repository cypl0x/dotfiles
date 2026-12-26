;;; horizon-ui-test.el --- Tests for Horizon's views -*- lexical-binding: t; -*-

;;; Commentary:

;; Run: emacs -Q --batch -l horizon-ui-test.el -f ert-run-tests-batch-and-exit
;; Everything in here is invented.

;;; Code:

(require 'ert)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'horizon-ui-view)
(require 'horizon-ui-parts)
(require 'horizon-ui-figure)
(require 'horizon-ui-web)
(require 'horizon-ui-exercise)

(defconst horizon-ui-test--json
  "Sure, here it is:
```json
{\"type\":\"stack\",\"children\":[
 {\"type\":\"heading\",\"text\":\"Watering\"},
 {\"type\":\"slider\",\"id\":\"cans\",\"label\":\"Cans\",\"min\":0,\"max\":10,\"value\":2},
 {\"type\":\"text\",\"text\":{\"expr\":[\"concat\",\"That is \",[\"*\",5,[\"state\",\"cans\"]],\" litres\"]}},
 {\"type\":\"text\",\"when\":{\"expr\":[\">\",[\"state\",\"cans\"],3]},\"text\":\"Too much for a cactus.\"},
 {\"type\":\"button\",\"label\":\"None\",\"action\":[\"set\",\"cans\",0],\"colour\":\"red\"},
 {\"type\":\"hologram\"}
]}
```"
  "What a model might answer: a view with one unknown part and one unknown property.")

(defmacro horizon-ui-test--with-view (tree &rest body)
  "Run BODY in a buffer that shows TREE."
  (declare (indent 1))
  `(with-temp-buffer
     (horizon-ui-view-mode)
     (horizon-ui-set-tree ,tree)
     ,@body))

(defun horizon-ui-test--text ()
  (buffer-substring-no-properties (point-min) (point-max)))

(ert-deftest horizon/ui-check-drops-what-does-not-fit-and-says-so ()
  (pcase-let ((`(,tree . ,problems) (horizon-ui-check (horizon-ui-read-json horizon-ui-test--json))))
    (should (= 5 (length (horizon-ui-children tree))))
    (should (= 2 (length problems)))
    (should (cl-some (lambda (p) (string-match-p "hologram" (car p))) problems))
    (should (cl-some (lambda (p) (string-match-p "colour" (car p))) problems))
    ;; Every node has a name, defaults are filled in.
    (horizon-ui-walk tree (lambda (node) (should (stringp (horizon-ui-id node)))))
    (should (equal 1 (horizon-ui-prop (horizon-ui-find tree "cans") :step)))))

(ert-deftest horizon/ui-check-wants-what-is-required ()
  (let ((problems (cdr (horizon-ui-check '(:type slider :props (:min "low"))))))
    (should (cl-some (lambda (p) (equal (cdr p) "is missing")) problems))
    (should (cl-some (lambda (p) (equal (cdr p) "must be a number")) problems))))

(ert-deftest horizon/ui-json-there-and-back ()
  (let* ((tree (car (horizon-ui-check (horizon-ui-read-json horizon-ui-test--json))))
         (again (car (horizon-ui-check (horizon-ui-read-json (horizon-ui-write-json tree))))))
    (should (equal tree again))))

(ert-deftest horizon/ui-json-flat-form ()
  (let ((tree (horizon-ui-read-json
               "{\"root\":\"a\",\"nodes\":{\"a\":{\"type\":\"stack\",\"children\":[\"b\"]},\"b\":{\"type\":\"heading\",\"text\":\"Soil\"}}}")))
    (should (eq 'stack (horizon-ui-type tree)))
    (should (equal "b" (horizon-ui-id (car (horizon-ui-children tree)))))
    (should (equal "Soil" (horizon-ui-prop (car (horizon-ui-children tree)) :text)))))

(ert-deftest horizon/ui-catalog-names-every-part ()
  (let ((catalog (horizon-ui-catalog)))
    (dolist (part horizon-ui-parts)
      (should (string-match-p (format "^### %s\\b" (car part)) catalog)))
    (should (string-match-p "example: {" catalog))))

(ert-deftest horizon/ui-every-example-fits-its-part ()
  (dolist (part horizon-ui-parts)
    (when-let* ((example (plist-get (cdr part) :example)))
      (should-not (cdr (horizon-ui-check (copy-tree example)))))))

(ert-deftest horizon/ui-blocks ()
  (should (equal '("a   b" "    c") (horizon-ui-beside '(("a") ("b" "c")) 3)))
  (should (= 12 (horizon-ui-block-width (horizon-ui-frame '("x") 12 "T"))))
  (should (equal '("one two" "three") (horizon-ui-wrap "one two three" 8)))
  (let ((marked (horizon-ui-markup "a *bold* and `code` and **more**")))
    (should (equal "a bold and code and more" (substring-no-properties marked)))
    (should (eq 'bold (get-text-property 2 'face marked)))))

(ert-deftest horizon/ui-a-value-follows-the-state ()
  (horizon-ui-test--with-view (horizon-ui-read-json horizon-ui-test--json)
    (should (string-match-p "That is 10 litres" (horizon-ui-test--text)))
    (should-not (string-match-p "cactus" (horizon-ui-test--text)))
    (horizon-ui-run '(set "cans" 4))
    (should (string-match-p "That is 20 litres" (horizon-ui-test--text)))
    (should (string-match-p "cactus" (horizon-ui-test--text)))))

(ert-deftest horizon/ui-keys-walk-and-act ()
  (horizon-ui-test--with-view (horizon-ui-read-json horizon-ui-test--json)
    (goto-char (point-min))
    (horizon-ui-next)
    (should (equal "cans" (car horizon-ui--focus)))
    (horizon-ui-right) (horizon-ui-right)
    (should (= 4 (horizon-ui-held "cans")))
    (horizon-ui-left)
    (should (= 3 (horizon-ui-held "cans")))
    (horizon-ui-next)
    (should (eq 'button (horizon-ui-type (gethash (car horizon-ui--focus) horizon-ui--index))))
    (horizon-ui-activate)
    (should (= 0 (horizon-ui-held "cans")))
    ;; The place says what it is and what the keys do.
    (should (string-match-p "RET: do it" (horizon-ui-describe (horizon-ui-focused) t)))))

(ert-deftest horizon/ui-the-cursor-goes-anywhere ()
  (horizon-ui-test--with-view (horizon-ui-read-json horizon-ui-test--json)
    ;; The letters that move, select and search are not taken.
    (dolist (key '("h" "j" "k" "l" "w" "b" "e" "n" "v" "y" "/"))
      (should-not (commandp (lookup-key horizon-ui-view-mode-map (kbd key)))))
    (should (eq #'horizon-ui-redraw (lookup-key horizon-ui-view-mode-map (kbd "g r"))))
    (should-not (local-variable-p 'cursor-type))
    ;; On plain text nothing is the keyboard's place, and an arrow moves.
    (goto-char (point-min))
    (search-forward "That is")
    (horizon-ui--follow)
    (should-not horizon-ui--focus)
    (let ((before (point)))
      (horizon-ui-right)
      (should (= (1+ before) (point)))
      (should (= 2 (horizon-ui-held "cans"))))
    ;; The text knows which part wrote it: it can be asked about.
    (let ((part (horizon-ui-part-at (point))))
      (should (equal "Text" (plist-get part :title)))
      (should (string-match-p "That is 10 litres" (plist-get part :info)))
      (should (eq 'text (horizon-ui-type (gethash (plist-get part :node) horizon-ui--index)))))
    ;; Where the cursor stands on a place, that is the keyboard's place,
    ;; and the cursor stays where it was put.
    (let* ((entry (cl-find "cans" (horizon-ui--places)
                           :key (lambda (entry) (plist-get (cddr entry) :node)) :test #'equal))
           (inside (1+ (car entry))))
      (goto-char inside)
      (horizon-ui--follow)
      (should (equal "cans" (car horizon-ui--focus)))
      (should (= inside (point)))
      ;; There the arrow changes the value and the cursor stays.
      (horizon-ui-right)
      (should (= 3 (horizon-ui-held "cans")))
      (should (equal "cans" (car horizon-ui--focus))))
    ;; A selection is the text without the margins and outlives a redraw.
    (transient-mark-mode 1)
    (goto-char (point-min))
    (search-forward "That is")
    (set-mark (match-beginning 0))
    (end-of-line)
    (activate-mark)
    (should (equal "That is 15 litres" (horizon-ui-selection)))
    (horizon-ui--follow)
    (horizon-ui-render)
    (should (region-active-p))
    (should (equal "That is 15 litres" (horizon-ui-selection)))
    (should (equal "Copy the selection" (car (car (horizon-ui--menu-items nil)))))))

(ert-deftest horizon/ui-the-host-hears-of-changes-and-emits ()
  (let (heard)
    (horizon-ui-test--with-view '(:type button :props (:label "Go" :action (emit "go" 7)))
      (setq horizon-ui-host (list :changed (lambda () (push 'changed heard))
                                  :emit (lambda (name &rest args) (push (cons name args) heard))))
      (horizon-ui-next)
      (horizon-ui-activate))
    (should (equal '(changed (go 7)) heard))))

(ert-deftest horizon/ui-lisp-in-a-tree ()
  (let ((tree (horizon-ui-read-json
               "{\"type\":\"text\",\"text\":{\"lisp\":\"(format \\\"%d beds\\\" (* 2 (or (funcall state \\\"n\\\") 3)))\"}}")))
    (horizon-ui-test--with-view tree
      (should (string-match-p "6 beds" (horizon-ui-test--text)))
      (horizon-ui-run '(lisp "(horizon-ui-hold \"n\" 5)"))
      (should (string-match-p "10 beds" (horizon-ui-test--text))))
    (let ((horizon-ui-allow-lisp nil))
      (should (cdr (horizon-ui-check tree))))))

(ert-deftest horizon/ui-a-part-that-fails-says-so-and-the-rest-is-drawn ()
  (horizon-ui-define horizon-ui-test-broken "Fails." :group text
    :draw (lambda (_node _context) (error "No water")))
  (unwind-protect
      (horizon-ui-test--with-view '(:type stack :children ((:type horizon-ui-test-broken)
                                                           (:type heading :props (:text "Still here"))))
        (should (string-match-p "No water" (horizon-ui-test--text)))
        (should (string-match-p "Still here" (horizon-ui-test--text))))
    (setq horizon-ui-parts (assq-delete-all 'horizon-ui-test-broken horizon-ui-parts))))

(ert-deftest horizon/ui-figures-have-places-in-text-too ()
  (let ((horizon-ui-frontend 'terminal))
    (horizon-ui-test--with-view
        '(:type stack :children
          ((:type chart :props (:labels ("Mon" "Tue") :series ((:name "pots" :values (3 5)))))
           (:type graph :id "g" :props (:nodes ((:id "seed" :label "Seed" :info "It starts here.")
                                               (:id "plant" :label "Plant"))
                                        :edges ((:from "seed" :to "plant" :label "grows"))))
           (:type plot :props (:curves ((:y (* (var "x") (var "x")))) :from 0 :to 3))))
      (should (string-match-p "Seed" (horizon-ui-test--text)))
      (let ((places (horizon-ui--places)))
        (should (cl-find '("g" . "seed") places :key (lambda (e) (horizon-ui--key (cddr e))) :test #'equal))
        (should (cl-some (lambda (e) (equal "pots: 5" (plist-get (cddr e) :info))) places)))
      (horizon-ui-run '(set "g" "plant"))
      (should (equal "plant" (horizon-ui-held "g"))))))

(ert-deftest horizon/ui-figures-as-pictures ()
  (let ((horizon-ui-frontend 'graphical))
    (horizon-ui-test--with-view
        '(:type stack :children
          ((:type chart :props (:kind line :labels ("Mon" "Tue") :series ((:values (3 5)))))
           (:type plot :props (:curves ((:y (/ 1 (var "x")))) :from -1 :to 1))
           (:type graph :props (:layout circle :nodes ((:id "a") (:id "b")) :edges ((:from "a" :to "b"))))))
      (should (= 3 (cl-count-if (lambda (pos) (get-text-property pos 'display))
                                (number-sequence (point-min) (1- (point-max))))))
      ;; The bars and nodes are places, reached by TAB as well.
      (should (>= (length horizon-ui--spots) 4))
      (should (cl-find "a" (horizon-ui--places) :key (lambda (e) (plist-get (cddr e) :sub)) :test #'equal)))))

(ert-deftest horizon/ui-menu-of-a-place ()
  (horizon-ui-test--with-view '(:type fold :props (:label "More") :children ((:type text :props (:text "Deep"))))
    (horizon-ui-next)
    (let ((items (horizon-ui--menu-items (horizon-ui-focused))))
      (should (equal "Open it" (car (car items))))
      (should (assoc "Copy what it says" items)))
    (horizon-ui-activate)
    (should (string-match-p "Deep" (horizon-ui-test--text)))))

;;;; Exercises

(defconst horizon-ui-test--pick
  '(:type pick :id "q"
    :props (:prompt "Which bed gets the most sun?" :concept "sun"
            :hints ("Think of noon." "It faces south.")
            :explain "South-facing beds get sun all day."
            :options ((:text "The north bed" :why "It lies in the shade of the house.")
                      (:text "The south bed" :right t :why "Yes.")
                      (:text "The cellar" :why "No sun there at all.")))))

(ert-deftest horizon/row-of-buttons-flows ()
  "Seven buttons are one line where there is room, and more lines where not."
  (let* ((tree `(:type row :children
                 ,(mapcar (lambda (n) `(:type button :props (:label ,(format "Button %d" n) :action (say "x"))))
                          (number-sequence 1 7))))
         (checked (car (horizon-ui-check tree))))
    (should (= 1 (length (horizon-ui-draw checked (list :width 96 :frontend 'terminal :spots (list nil))))))
    (let ((narrow (horizon-ui-draw checked (list :width 40 :frontend 'terminal :spots (list nil)))))
      (should (> (length narrow) 1))
      (should (cl-every (lambda (line) (<= (string-width line) 40)) narrow)))))

(ert-deftest horizon/prose-with-a-list-after-a-line ()
  "A list or a heading right after a plain line: a model wrote that, and it failed."
  (let ((block (horizon-ui-prose "Two kinds:\n- *By looking:* the value.\n- By order: a bound.\n## After\nDone." 40)))
    (should (equal '("Two kinds:" " • By looking: the value." " • By order: a bound." "After" "Done.")
                   (mapcar #'substring-no-properties block)))))

(ert-deftest horizon/pick-options-are-mixed ()
  "The place of the right option says nothing: it moves with the salt."
  (let ((firsts nil))
    (dotimes (salt 12)
      (horizon-ui-test--with-view (copy-tree horizon-ui-test--pick)
        (setq horizon-ui-salt salt)
        (horizon-ui-render)
        (push (cdr (horizon-ui--key (cddr (cl-find-if (lambda (entry) (eql 1 (plist-get (cddr entry) :digit)))
                                                      (horizon-ui--places)))))
              firsts)))
    (should (> (length (delete-dups firsts)) 1)))
  ;; A scale keeps the order written.
  (let ((tree (copy-tree horizon-ui-test--pick)))
    (horizon-ui-walk tree (lambda (node)
                            (when (eq (horizon-ui-type node) 'pick)
                              (plist-put (plist-get node :props) :fixed t))))
    (horizon-ui-test--with-view tree
      (should (equal 1 (plist-get (cddr (horizon-ui--place '("q" . 0))) :digit)))
      (should (equal 3 (plist-get (cddr (horizon-ui--place '("q" . 2))) :digit))))))

(ert-deftest horizon/exercise-pick-by-keys ()
  (let (graded)
    (horizon-ui-test--with-view (copy-tree horizon-ui-test--pick)
      (setq horizon-ui-host (list :graded (lambda (node credit) (push (cons (horizon-ui-id node) credit) graded))))
      (should-not (string-match-p "Hint 1" (horizon-ui-test--text)))
      (horizon-ui-run '(hint "q"))
      (should (string-match-p "Hint 1 of 2" (horizon-ui-test--text)))
      ;; The digit chooses and puts the keyboard on the check; RET checks.
      ;; Options are mixed, so the digit is the one shown beside the option.
      (let ((last-command-event
             (+ ?0 (plist-get (cddr (horizon-ui--place '("q" . 0))) :digit))))
        (horizon-ui-digit))
      (should (equal 0 (horizon-ui-held "q")))
      (should (equal '("q" . "check") horizon-ui--focus))
      (horizon-ui-activate)
      (should (horizon-ui-exercise-checked-p "q"))
      (should (= 0 (horizon-ui-exercise-credit "q")))
      (should (string-match-p "shade of the house" (horizon-ui-test--text)))
      (should (string-match-p "Answer: The south bed" (horizon-ui-test--text)))
      (should (string-match-p "sun all day" (horizon-ui-test--text)))
      ;; Locked: a second answer changes nothing.
      (should-not (cl-find '("q" . 1) (horizon-ui--places)
                           :key (lambda (e) (horizon-ui--key (cddr e))) :test #'equal))
      (horizon-ui-exercise-reset "q")
      (horizon-ui-run '(answer "q" 1))
      (horizon-ui-run '(check "q"))
      (should (= 1 (horizon-ui-exercise-credit "q"))))
    (should (equal '(("q" . 1.0) ("q" . 0.0)) graded))))

(defun horizon-ui-test--credit (node value)
  "The credit NODE gives for VALUE."
  (horizon-ui-test--with-view node
    (let ((id (horizon-ui-id horizon-ui--tree)))
      (when value (horizon-ui-hold id value))
      (horizon-ui-run (list 'check id))
      (horizon-ui-exercise-credit id))))

(ert-deftest horizon/exercise-grades ()
  (let ((many '(:type pick :props (:prompt "Which grow underground?" :many t
                                   :options ((:text "Carrot" :right t) (:text "Bean")
                                             (:text "Potato" :right t)))))
        (gaps '(:type gaps :props (:prompt "Fill in." :text "Water {{early|in the morning}}, not at {{noon}}.")))
        (type '(:type type :props (:prompt "Name it." :accept ("Compost")
                                   :near ((:text "mulch" :why "Mulch covers; compost feeds.")))))
        (number '(:type number :props (:prompt "How many?" :answer 12 :within 1)))
        (order '(:type order :props (:prompt "Order." :items ("sow" "water" "harvest"))))
        (match '(:type match :id "m" :props (:prompt "Match." :pairs ((:left "root" :right "carrot")
                                                                   (:left "leaf" :right "lettuce")
                                                                   (:left "fruit" :right "tomato")))))
        (sort '(:type sort :props (:prompt "Sort." :groups ("sun" "shade")
                                   :items ((:text "tomato" :group 0) (:text "fern" :group 1)))))
        (recall '(:type recall :props (:prompt "When to sow beans?" :answer "After the last frost.")))
        (goal '(:type goal :props (:prompt "Half full." :done (:expr (between (state "w") 4 6)))
                :children ((:type slider :id "w" :props (:label "Water" :value 0))))))
    (should (= 1 (horizon-ui-test--credit many '(0 2))))
    (should (= 0.5 (horizon-ui-test--credit many '(0))))
    (should (= 0 (horizon-ui-test--credit many '(0 1))))
    (should (= 1 (horizon-ui-test--credit gaps '("In the Morning" "noon"))))
    (should (= 0.5 (horizon-ui-test--credit gaps '("late" "noon"))))
    (should (= 1 (horizon-ui-test--credit type " compost ")))
    (should (= 0 (horizon-ui-test--credit type "mulch")))
    (should (= 1 (horizon-ui-test--credit number 13)))
    (should (= 0 (horizon-ui-test--credit number 14)))
    (should (= 1 (horizon-ui-test--credit order '(0 1 2))))
    (should (< (horizon-ui-test--credit order '(1 0 2)) 1))
    (should (< (horizon-ui-test--credit order nil) 1))
    (let ((shuffled (horizon-ui-shuffled 3 "m")))
      ;; The learner's choice n means the n-th shown, which is pair shuffled[n].
      (should (= 1 (horizon-ui-test--credit
                    match (mapcar (lambda (pair) (cl-position pair shuffled)) '(0 1 2))))))
    (should (= 0.5 (horizon-ui-test--credit sort '(0 0))))
    (should (= 1 (horizon-ui-test--credit recall 3)))
    (should (= 0 (horizon-ui-test--credit recall 1)))
    (should (= 0 (horizon-ui-test--credit goal nil)))
    (horizon-ui-test--with-view goal
      (horizon-ui-run '(set "w" 5))
      (horizon-ui-run (list 'check (horizon-ui-id horizon-ui--tree)))
      (should (= 1 (horizon-ui-exercise-credit (horizon-ui-id horizon-ui--tree)))))))

(ert-deftest horizon/exercise-a-near-miss-gets-its-own-word ()
  (horizon-ui-test--with-view '(:type type :id "t" :props (:prompt "Name it." :accept ("compost")
                                                           :near ((:text "mulch" :why "Mulch covers."))))
    (horizon-ui-hold "t" "Mulch")
    (horizon-ui-run '(check "t"))
    (should (string-match-p "Mulch covers" (horizon-ui-test--text)))))

(ert-deftest horizon/exercise-order-moves-and-match-cycles ()
  (horizon-ui-test--with-view '(:type order :id "o" :props (:prompt "Order." :items ("a" "b" "c")))
    (let ((start (horizon-ui-shuffled 3 "o")))
      (horizon-ui-hold "o" start)
      (horizon-ui-run (list 'move "o" (car start) 1))
      (should (equal (cadr (horizon-ui-held "o")) (car start)))))
  (horizon-ui-test--with-view '(:type sort :id "s" :props (:prompt "Sort." :groups ("x" "y")
                                                           :items ((:text "one" :group 1))))
    (horizon-ui-run '(assign "s" 0 2 1))
    (should (equal '(0) (horizon-ui-held "s")))
    (horizon-ui-run '(assign "s" 0 2 1))
    (should (equal '(1) (horizon-ui-held "s")))))

(ert-deftest horizon/exercise-what-follows-waits-for-the-check ()
  (horizon-ui-test--with-view
      `(:type stack :children
        (,(copy-tree horizon-ui-test--pick)
         (:type text :props (:when (:expr (state "q/checked")) :text "Now watch what happens."))))
    (should-not (string-match-p "Now watch" (horizon-ui-test--text)))
    (horizon-ui-run '(answer "q" 1))
    (horizon-ui-run '(check "q"))
    (should (string-match-p "Now watch" (horizon-ui-test--text)))))

(defconst horizon-ui-test--banned
  '("player" "gamer" "student" "pupil" "lecture" "\\bquests?\\b" "\\bcard-review" "\\bplay\\b")
  "Words Horizon does not use: the one who learns is the learner; a course
has units, a unit has lessons, a lesson has steps.")

(defconst horizon-ui-test--directory
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name)))
  "Where Horizon's files are.")

(ert-deftest horizon/words-are-used-one-way ()
  (dolist (file (directory-files horizon-ui-test--directory
                                 t "\\`horizon-\\(ui\\|expr\\|session\\|course\\|author\\|learner\\|home\\).*\\.el\\'"))
    (with-temp-buffer
      (insert-file-contents file)
      (dolist (word horizon-ui-test--banned)
        (goto-char (point-min))
        (let ((case-fold-search t))
          (should-not (and (re-search-forward word nil t)
                           (format "%s: %s" (file-name-nondirectory file) (match-string 0)))))))))

(ert-deftest horizon/table-cuts-nothing-off ()
  ;; A narrow column leaves its room to a wide one; what still does not fit
  ;; goes on in the next line.
  (should (equal '(10 40) (horizon-ui--shares '(10 40) 60)))
  (should (equal '(10 50) (horizon-ui--shares '(10 90) 60)))
  (should (equal '(30 30) (horizon-ui--shares '(80 90) 60)))
  (let* ((long "see whether its dough was too wet for the flour that is in the cupboard")
         (tree (list :type 'table
                     :props (list :columns '("When" "What it lets you do")
                                  :rows (list (list "A recipe fails" long) (list "Cold kitchen" "wait")))))
         (draw (lambda (width)
                 (mapcar #'substring-no-properties
                         (horizon-ui-draw (car (horizon-ui-check (copy-tree tree)))
                                          (list :width width :frontend 'terminal :spots (list nil)
                                                :state #'ignore)))))
         (wide (funcall draw 100)) (narrow (funcall draw 40)))
    (should (= 4 (length wide)))
    (should (string-match-p (regexp-quote long) (nth 2 wide)))
    (should (> (length narrow) 4))
    (dolist (line narrow) (should (<= (string-width line) 40)))
    (should-not (string-match-p "…" (string-join narrow "\n")))
    (dolist (word (split-string long))
      (should (string-match-p (regexp-quote word) (string-join narrow "\n"))))))

(ert-deftest horizon/menu-by-key-and-words-under-the-mouse-hold ()
  "The menu by key opens where the cursor is, and the words for the echo
area do not fail when the view has become shorter."
  (with-temp-buffer
    (horizon-ui-view-mode)
    (horizon-ui-set-tree '(:type stack :children ((:type button :props (:label "Go" :action (emit go))))))
    (horizon-ui-render)
    ;; Beyond the end, where the mouse was seen before the view was drawn again.
    (should-not (horizon-ui--help-echo nil (current-buffer) (+ (point-max) 40)))
    (goto-char (point-min))
    (search-forward "Go")
    (should (stringp (horizon-ui--help-echo nil (current-buffer) (1- (point)))))
    ;; The menu is asked for with a click at the cursor or at the mouse,
    ;; never with the bare place: Emacs takes that for something else.
    (let (asked)
      (cl-letf (((symbol-function 'x-popup-menu) (lambda (position _menu) (setq asked position) nil))
                ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'posn-at-point) (lambda (&rest _) (list (selected-window) 5 '(18 . 10) 0))))
        (horizon-ui-menu-here)
        (should (eq (car asked) 'mouse-3))
        (should (windowp (car (cadr asked)))))
      (cl-letf (((symbol-function 'x-popup-menu) (lambda (position _menu) (setq asked position) nil))
                ((symbol-function 'display-graphic-p) (lambda (&rest _) t))
                ((symbol-function 'posn-at-point) (lambda (&rest _) nil)))
        (horizon-ui-menu-here)
        (should (eq asked t))))))

(ert-deftest horizon/graph-as-a-web-is-zoomed-moved-and-pulled-at ()
  "A web lays its nodes out the same way every time, apart from each other,
and the view holds how near one is and where nodes were pulled to."
  (let* ((horizon-ui-frontend 'graphical)
         (names '("seed" "root" "stem" "leaf" "flower" "alone"))
         (pairs '(("seed" . "root") ("root" . "stem") ("stem" . "leaf") ("stem" . "flower")))
         (places (horizon-ui-web--settle names pairs))
         (again (horizon-ui-web--settle names pairs)))
    ;; The same graph, the same places; no two nodes on one spot.
    (dolist (name names) (should (equal (gethash name places) (gethash name again))))
    (cl-loop for (a . more) on names
             do (dolist (b more)
                  (should (> (+ (abs (- (car (gethash a places)) (car (gethash b places))))
                                (abs (- (cdr (gethash a places)) (cdr (gethash b places)))))
                             0.3))))
    ;; What nothing connects is a group of its own, beside the others.
    (should (equal '(("seed" "root" "stem" "leaf" "flower") ("alone"))
                   (horizon-ui-web--groups names pairs)))
    ;; What something follows from stands left of it.
    (should (< (car (gethash "seed" places)) (car (gethash "stem" places))))
    (should (< (car (gethash "stem" places)) (car (gethash "flower" places))))
    (horizon-ui-test--with-view
        `(:type graph :id "g"
          :props (:layout web :value "root"
                  :nodes ,(mapcar (lambda (name)
                                    (list :id name :label (concat "The " name " of a sunflower")
                                          :group (if (equal name "alone") "Tools" "Sunflowers")
                                          :info (format "What the %s does." name)))
                                  names)
                  :edges ,(mapcar (lambda (pair) (list :from (car pair) :to (cdr pair))) pairs)))
      (let* ((at (text-property-any (point-min) (point-max) 'horizon-ui-web
                                    (get-text-property (text-property-not-all (point-min) (point-max)
                                                                              'horizon-ui-web nil)
                                                       'horizon-ui-web)))
             (web (get-text-property at 'horizon-ui-web))
             (svg (lambda () (decode-coding-string
                              (plist-get (cdr (get-text-property at 'display)) :data) 'utf-8)))
             (scene (lambda () (cdr (horizon-ui-web--scene-of "g")))))
        (should (equal "g" (car web)))
        ;; Every node is a place with its words; no name is broken in a word.
        (should (= (length names)
                   (cl-count-if (lambda (spot) (member (plist-get (cdr spot) :sub) names)) horizon-ui--spots)))
        (should (string-match-p ">The root of a<" (funcall svg)))
        (should-not (string-match-p ">sunflo<" (funcall svg)))
        ;; What the nodes belong to stands over them.
        (should (string-match-p ">Sunflowers<" (funcall svg)))
        (should (string-match-p ">Tools<" (funcall svg)))
        ;; The arrows go to the node that lies that way.
        (let ((points (plist-get (funcall scene) :points)))
          (should (equal "root" (horizon-ui-web--towards points "seed" 1 0)))
          (should-not (horizon-ui-web--towards points "seed" -1 0)))
        ;; A node is found where it was painted.
        (pcase-let ((`(,name ,x ,y ,_) (nth 2 (plist-get (funcall scene) :points))))
          (should (equal name (horizon-ui-web--hit (funcall scene) (+ x 2) (- y 2))))
          (should-not (horizon-ui-web--hit (funcall scene) 2 2)))
        ;; Nearer: what was under the mouse stays under it.
        (pcase-let* ((`(,_ ,x ,y ,_) (nth 3 (plist-get (funcall scene) :points))))
          (horizon-ui-web--zoom "g" 2.0 x y)
          (pcase-let ((`(,_ ,nx ,ny ,_) (nth 3 (plist-get (funcall scene) :points))))
            (should (< (abs (- nx x)) 0.01))
            (should (< (abs (- ny y)) 0.01))))
        (should (= 2.0 (plist-get (funcall scene) :zoom)))
        ;; The keys reach it once the keyboard is on the graph.
        (should-not (horizon-ui-web--focused))
        (setq horizon-ui--focus (cons "g" "root"))
        (should (equal "g" (horizon-ui-web--focused)))
        (should (eq 'horizon-ui-web-zoom-in (key-binding "+")))
        (horizon-ui-web-zoom-out)
        (should (< (plist-get (funcall scene) :zoom) 2.0))
        (horizon-ui-web-fit)
        (should (= 1.0 (plist-get (funcall scene) :zoom)))
        ;; A node pulled somewhere stays there and can be let go again.
        (let ((before (cdr (assoc "leaf" (plist-get (funcall scene) :world)))))
          (horizon-ui-hold "g/places" '(("leaf" 9.0 . 9.0)))
          (should (equal '(9.0 . 9.0) (cdr (assoc "leaf" (plist-get (funcall scene) :world)))))
          (horizon-ui-run '(web-free "g" "leaf"))
          (should (equal before (cdr (assoc "leaf" (plist-get (funcall scene) :world))))))
        ;; A choice can be taken back: Escape and C-g choose none, and with
        ;; none chosen they are the keys they are anywhere.
        (horizon-ui-run '(set "g" "leaf"))
        (setq horizon-ui--focus (cons "g" "leaf"))
        (should (eq 'horizon-ui-web-let-go (key-binding (kbd "<escape>"))))
        (should (eq 'horizon-ui-web-let-go (key-binding (kbd "C-g"))))
        (should (assoc "Choose none  (ESC)" (horizon-ui-web-menu (gethash "g" horizon-ui--index))))
        (horizon-ui-web-let-go)
        (should-not (horizon-ui-held "g"))
        ;; The keyboard stays on the node, which is unlit until it moves.
        (should (equal '("g" . "leaf") horizon-ui--focus))
        (should (equal "leaf" (horizon-ui-held "g/quiet")))
        (should-not (assoc "Choose none  (ESC)" (horizon-ui-web-menu (gethash "g" horizon-ui--index))))
        (should-not (eq 'horizon-ui-web-let-go (key-binding (kbd "C-g"))))
        (should-not (eq 'horizon-ui-web-let-go (key-binding (kbd "<escape>"))))
        (horizon-ui-run '(web-go "g" "root"))
        (should-not (horizon-ui-held "g/quiet"))
        (horizon-ui-run '(set "g" "root"))
        ;; The node the keyboard goes to says what it does on a card; the
        ;; chosen one does not say it twice.
        (should-not (string-match-p "What the root does" (funcall svg)))
        (horizon-ui-run '(web-go "g" "stem"))
        (should (equal '("g" . "stem") horizon-ui--focus))
        (should (string-match-p "What the stem does" (funcall svg)))))
    ;; A graph with more nodes than boxes have room for becomes a web itself.
    (should (horizon-ui-web-p
             `(:type graph :props (:nodes ,(mapcar (lambda (n) (list :id (format "n%d" n)))
                                                   (number-sequence 1 13))))))
    (should-not (horizon-ui-web-p '(:type graph :props (:nodes ((:id "a") (:id "b"))))))))

(ert-deftest horizon/graph-as-text-says-every-edge ()
  (let* ((names '("alpha" "beta" "gamma" "delta" "epsilon" "zeta" "eta" "theta"))
         (tree (list :type 'graph :id "g"
                     :props (list :nodes (cons '(:id "root" :label "The root of it all")
                                               (mapcar (lambda (name) (list :id name :label (concat "Node " name)))
                                                       names))
                                  :edges (mapcar (lambda (name) (list :from "root" :to name :label "leads to"))
                                                 names))))
         (lines (horizon-ui-draw (car (horizon-ui-check tree))
                                 (list :width 60 :frontend 'terminal :spots (list nil) :state #'ignore)))
         (text (mapconcat #'substring-no-properties lines "\n")))
    (dolist (name names) (should (string-match-p (concat "→\\(.\\|\n\\)*Node " name " (leads to)") text)))
    (dolist (line lines) (should (<= (string-width line) 60)))))

(ert-deftest horizon/drawing-is-checked-and-has-words ()
  (let* ((good "<circle cx='10' cy='10' r='5'/>")
         (checked (horizon-ui-check
                   (list :type 'drawing :props (list :text "A dot" :frames (list good "<circle" "<script>x</script>")))))
         (context (list :width 60 :frontend 'terminal :spots (list nil) :state #'ignore)))
    ;; A frame that is no picture, and one that brings a script, are named.
    (should (= 2 (length (cdr checked))))
    (should (string-match-p "frame 2" (cdr (nth 0 (cdr checked)))))
    (should (string-match-p "script" (cdr (nth 1 (cdr checked)))))
    ;; Without pictures it is its words.
    (should (equal '("[A dot]") (mapcar #'substring-no-properties (horizon-ui-draw (car checked) context))))
    ;; With pictures: the good frame only, and one frame does not move.
    (let ((line (car (horizon-ui-draw (car checked) (plist-put (copy-sequence context) :frontend 'graphical)))))
      (should (eq 'image (car (get-text-property 0 'display line))))
      (should-not (get-text-property 0 'horizon-ui-frames line)))
    (let ((line (car (horizon-ui-draw
                      (car (horizon-ui-check (list :type 'drawing :props (list :text "Two" :frames (list good good)))))
                      (plist-put (copy-sequence context) :frontend 'graphical)))))
      (should (= 2 (length (get-text-property 0 'horizon-ui-frames line)))))))

(ert-deftest horizon/task-is-done-in-a-practice-buffer ()
  (horizon-ui-test--with-view
      '(:type task :id "t" :props (:prompt "Swap the words." :start "▮world hello" :goal "hello world"
                                    :also ("Hello world") :mode "text"))
    (let ((view (current-buffer)))
      (unwind-protect
          (progn
            (horizon-ui-run '(practise "t"))
            (with-current-buffer horizon-ui-practice-buffer
              ;; The start text without the mark, the cursor where the mark was.
              (should (equal (buffer-string) "world hello"))
              (should (= (point) 1))
              (should (derived-mode-p 'text-mode))
              (should-not buffer-file-name)
              (erase-buffer) (insert "nothing like it")
              (horizon-ui-practice-restart)
              (should (equal (buffer-string) "world hello"))
              (erase-buffer) (insert "hello world  \n")
              (horizon-ui-practice-done))
            ;; The buffer is gone, the lesson has judged what it held.
            (should-not (get-buffer horizon-ui-practice-buffer))
            (with-current-buffer view
              (should (horizon-ui-exercise-checked-p "t"))
              (should (= 1.0 (horizon-ui-exercise-credit "t")))))
        (when (get-buffer horizon-ui-practice-buffer) (kill-buffer horizon-ui-practice-buffer)))))
  (let ((node (car (horizon-ui-check
                    (copy-tree '(:type task :id "t" :props (:prompt "p" :start "a" :goal "b" :also ("B"))))))))
    (should (= 1 (horizon-ui-test--credit node "B")))
    (should (= 0 (horizon-ui-test--credit node "a")))))

(ert-deftest horizon/write-is-judged-by-the-tutor-or-by-oneself ()
  (let ((tree '(:type write :id "w" :props (:prompt "Why?" :answer "Because of a and b."
                                            :points ("a" "b")))))
    ;; With a tutor: the answer goes there, and what comes back is the result.
    (let* ((sent nil) (answer nil)
           (horizon-ui-judge-function
            (lambda (node given callback) (setq sent (list (horizon-ui-id node) given) answer callback))))
      (horizon-ui-test--with-view (copy-tree tree)
        (horizon-ui-run '(answer "w" "It is a."))
        (should (equal (horizon-ui--check-action (horizon-ui--node "w")) '(judge "w")))
        (horizon-ui-run '(judge "w"))
        (should (equal sent '("w" "It is a.")))
        (should (string-match-p "is reading your answer" (buffer-string)))
        (should-not (horizon-ui-exercise-checked-p "w"))
        (funcall answer 0.5 "You name a; b is missing.")
        (should (horizon-ui-exercise-checked-p "w"))
        (should (= 0.5 (horizon-ui-exercise-credit "w")))
        (should (string-match-p "b is missing" (buffer-string)))
        ;; Anew: nothing of the first round is left.
        (horizon-ui-exercise-reset "w")
        (should-not (horizon-ui-held "w/judged"))))
    ;; The tutor does not answer: the learner compares for themselves.
    (let ((horizon-ui-judge-function (lambda (_node _given callback) (funcall callback nil "no connection"))))
      (horizon-ui-test--with-view (copy-tree tree)
        (horizon-ui-run '(answer "w" "It is a."))
        (horizon-ui-run '(judge "w"))
        (should (string-match-p "could not be reached (no connection)" (buffer-string)))
        (should (string-match-p "Because of a and b" (buffer-string)))
        (should (equal (horizon-ui--check-action (horizon-ui--node "w")) '(check "w")))
        (horizon-ui-run '(met "w" 0))
        (horizon-ui-run '(check "w"))
        (should (= 0.5 (horizon-ui-exercise-credit "w")))))
    ;; No tutor at all, and one that fails at once: the same way.
    (dolist (judge (list nil (lambda (&rest _) (error "Not there"))))
      (let ((horizon-ui-judge-function judge))
        (horizon-ui-test--with-view (copy-tree tree)
          (horizon-ui-run '(answer "w" "a and b"))
          (horizon-ui-run '(judge "w"))
          (horizon-ui-run '(met "w" 0)) (horizon-ui-run '(met "w" 1))
          (horizon-ui-run '(met "w" 1)) (horizon-ui-run '(met "w" 1))
          (horizon-ui-run '(check "w"))
          (should (= 1.0 (horizon-ui-exercise-credit "w"))))))))

(ert-deftest horizon/ui-words-can-be-clicked-and-say-so-first ()
  "A text with an action is a place: a click does it, what the click does is
said with what it holds, and its own menu entries come before all others.
Whoever wants to know is told which place the mouse came onto."
  (let (heard over)
    (horizon-ui-test--with-view
        '(:type stack :children
          ((:type text :id "words"
            :props (:text "Reviews keep what you learned." :info "They come when a memory fades."
                    :action (emit "more" 1) :does "shows more about it"
                    :menu (("Why this" . (emit "why")))))
           (:type button :id "b" :props (:label "Go" :action (emit "go") :does "opens the door"))))
      (setq horizon-ui-host (list :emit (lambda (name &rest args) (push (cons name args) heard))))
      (goto-char (point-min))
      (search-forward "Reviews")
      (let ((place (get-text-property (point) 'horizon-ui-place)))
        (should (equal '(emit "more" 1) (plist-get place :act)))
        (let ((said (substring-no-properties (horizon-ui-describe place))))
          (should (string-search "They come when a memory fades." said))
          (should (string-search "click: shows more about it" said)))
        (let ((items (horizon-ui--menu-items place)))
          (should (equal "Shows more about it" (car (nth 0 items))))
          (should (equal "Why this" (car (nth 1 items)))))
        (horizon-ui--do (plist-get place :act))
        (should (equal '((more 1)) heard)))
      (search-forward "Go")
      (should (string-search "click: opens the door"
                             (substring-no-properties
                              (horizon-ui-describe (get-text-property (1- (point)) 'horizon-ui-place)))))
      ;; The mouse comes onto the words, stays, and goes: told twice.
      (let ((horizon-ui-over-functions (list (lambda (place) (push (plist-get place :node) over)))))
        (cl-letf (((symbol-function 'horizon-ui--place-at)
                   (let ((places (list (list :node "words") (list :node "words") nil)))
                     (lambda (_event) (pop places)))))
          (dotimes (_ 3)
            (let ((window (selected-window)))
              (set-window-buffer window (current-buffer))
              (horizon-ui-hover `(mouse-movement (,window 1 (0 . 0) 0)))))))
      (should (equal '(nil "words") over)))))

(ert-deftest horizon/ui-keys-commands-and-formulas-stand-out-in-a-text ()
  "Keys are drawn as keys, a command by name or by its keys, a formula as
mathematics; what only looks like one of them is left as it is."
  (let ((horizon-ui-math-pictures nil))
    (cl-flet ((face-at (string words)
                (let ((at (string-match (regexp-quote words) string)))
                  (and at (get-text-property at 'face string)))))
      ;; Keys: said so, or code that can only be keys.
      (let ((marked (horizon-ui-markup "Press <kbd>g g</kbd> or `C-x C-s`, then `SPC f f`.")))
        (should (equal (substring-no-properties marked)
                       (format "Press g%sg or C-x%sC-s, then SPC%sf%sf."
                               (string #xa0) (string #xa0) (string #xa0) (string #xa0))))
        (should (eq (face-at marked "C-x") 'horizon-ui-key))
        (should (eq (face-at marked "SPC") 'horizon-ui-key)))
      (should (horizon-ui-keys-p "M-RET"))
      (should (horizon-ui-keys-p "<f5>"))
      (should-not (horizon-ui-keys-p "q"))
      (should-not (horizon-ui-keys-p "S-expression"))
      (should-not (horizon-ui-keys-p "x y"))
      (should (eq (face-at (horizon-ui-markup "a `q` b") "q") 'horizon-ui-code))
      ;; Keys stay on one line.
      (should (member (format "C-x%sC-s" (string #xa0))
                      (mapcar #'substring-no-properties
                              (horizon-ui-prose "Some words before `C-x C-s`" 22))))
      ;; A command: by name, or by the keys it has here.
      (let ((marked (horizon-ui-markup "Call `M-x horizon-home` now.")))
        (should (eq (face-at marked "M-x") 'horizon-ui-key))
        (should (eq (face-at marked "horizon-home") 'horizon-ui-command)))
      (should (equal (substring-no-properties (horizon-ui-markup "\\[forward-char]")) "C-f"))
      (should (string-match-p "M-x.horizon-ui-test-no-such-command"
                              (horizon-ui-markup "\\[horizon-ui-test-no-such-command]")))
      ;; Formulas, between dollars or \( \); money is not one.
      (should (equal (substring-no-properties (horizon-ui-markup "So $x^2$ and \\(a_1\\)."))
                     "So x² and a₁."))
      (should (eq (face-at (horizon-ui-markup "So $x^2$.") "x²") 'horizon-ui-math))
      (should (equal (substring-no-properties (horizon-ui-markup "From $5 to $10 it costs."))
                     "From $5 to $10 it costs."))
      ;; What stands in code or in a formula is not marked up again.
      (let ((marked (horizon-ui-markup "`/usr/bin/` and $a*b*c$")))
        (should (equal (substring-no-properties marked) "/usr/bin/ and a*b*c"))
        (should (eq (face-at marked "/usr") 'horizon-ui-code))))))

(ert-deftest horizon/ui-a-formula-is-said-with-signs ()
  "LaTeX becomes words with Unicode's signs where no picture can be shown."
  (dolist (pair '(("x^2 + y_1" . "x² + y₁")
                  ("\\frac{a}{b}" . "a⁄b")
                  ("\\frac{a+1}{b}" . "(a+1)⁄b")
                  ("\\sqrt{x^2+1}" . "√(x²+1)")
                  ("\\alpha \\cdot \\beta \\in \\mathbb{R}" . "α · β ∈ ℝ")
                  ("\\sum_{i=1}^n i" . "∑ᵢ₌₁ⁿ i")
                  ("e^{i\\pi} = -1" . "e^(iπ) = -1")
                  ("\\left( \\frac{n}{2} \\right)^{k+1}" . "( n⁄2 )ᵏ⁺¹")
                  ("O(n \\log n)" . "O(n log n)")
                  ("a \\le b \\Rightarrow \\vec{v} \\ne 0" . "a ≤ b ⇒ v⃗ ≠ 0")))
    (should (equal (horizon-ui-math-words (car pair)) (cdr pair))))
  ;; The part: a line of its own, and it says what it holds.
  (let* ((horizon-ui-math-pictures nil)
         (block (horizon-ui-draw '(:type formula :props (:tex "a^2 + b^2 = c^2" :says "Pythagoras"))
                                 '(:width 40 :frontend terminal))))
    (should (= (length block) 1))
    (should (string-match-p "a² \\+ b² = c²"
                            (replace-regexp-in-string (string #xa0) " " (car block))))
    (should (equal (plist-get (get-text-property (string-match "a" (car block)) 'horizon-ui-place (car block))
                              :info)
                   "Pythagoras"))))

(ert-deftest horizon/ui-a-formula-is-set-by-latex-and-kept ()
  "LaTeX sets a formula in the background; the picture is kept and found again."
  (skip-unless (and (executable-find "latex") (executable-find "dvisvgm")))
  (let* ((horizon-ui-math-directory (file-name-as-directory (make-temp-file "horizon-math-test" t)))
         (horizon-ui-math--made (make-hash-table :test #'equal))
         (horizon-ui-math--failed (make-hash-table :test #'equal))
         (horizon-ui-math--running nil) (horizon-ui-math--waiting nil)
         (horizon-ui-math-ready-hook nil) (told 0)
         (good (horizon-ui-math--name "\\frac{a}{b}" nil))
         (bad (horizon-ui-math--name "\\frac{a}{" nil)))
    (unwind-protect
        (progn
          (add-hook 'horizon-ui-math-ready-hook (lambda () (cl-incf told)))
          (setq horizon-ui-math--waiting (list (list good "\\frac{a}{b}" nil) (list bad "\\frac{a}{" nil)))
          (horizon-ui-math--start)
          (with-timeout (60 (ert-fail "LaTeX did not come back"))
            (while (or horizon-ui-math--running horizon-ui-math--waiting horizon-ui-math--timer)
              (accept-process-output nil 0.1)))
          (should (file-exists-p (horizon-ui-math--file good)))
          (should (>= told 1))
          ;; What LaTeX could not set is not tried again, and no file is left.
          (should (gethash bad horizon-ui-math--failed))
          (should-not (file-exists-p (horizon-ui-math--file bad)))
          (let ((picture (horizon-ui-math--picture good)))
            (should (eq (car (car picture)) 'image))
            (should (eq (plist-get (cdr (car picture)) :type) 'svg))
            (should (>= (nth 1 picture) 1))
            (should (>= (nth 2 picture) 0))
            (should (string-match-p "fill='#" (plist-get (cdr (car picture)) :data)))))
      (delete-directory horizon-ui-math-directory t))))

(ert-deftest horizon/ui-a-formula-on-a-line-of-its-own-is-set-large ()
  "Between double dollars on its own line a formula is set large; money stays money."
  (let (seen)
    (cl-letf (((symbol-function 'horizon-ui-math)
               (lambda (tex &optional display) (push (cons tex display) seen) "F")))
      (horizon-ui-markup "Before.\n\n$$a^2 + b^2 = c^2$$\n\nAnd $x$ inline; from $5 to $10 not."))
    (should (equal (reverse seen) '(("a^2 + b^2 = c^2" . t) ("x"))))))

(provide 'horizon-ui-test)
;;; horizon-ui-test.el ends here
