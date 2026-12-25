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
      (should (equal "Open It" (car (car items))))
      (should (assoc "Copy what it says" items)))
    (horizon-ui-activate)
    (should (string-match-p "Deep" (horizon-ui-test--text)))))

(defconst horizon-ui-test--banned
  '("player" "gamer" "student" "pupil" "lecture" "quest\\b" "\\bcard-review" "\\bplay\\b")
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

(provide 'horizon-ui-test)
;;; horizon-ui-test.el ends here
