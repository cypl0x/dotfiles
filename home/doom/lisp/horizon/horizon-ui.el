;;; horizon-ui.el --- Views made of parts, described as data -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The ground Horizon stands on: a library of parts (a heading, a row, a
;; choice, a slider, a plot) that are put together into a view.  A view is
;; data, a tree of nodes:
;;
;;   (:type stack :children
;;     ((:type heading :props (:text "Speed"))
;;      (:type slider :id "v" :props (:label "Speed" :min 0 :max 10 :value 4))
;;      (:type text :props (:text (:expr (concat "Twice that is " (* 2 (state "v"))))))))
;;
;; or the same as JSON, which is how a model writes it.  Nothing in a view
;; is code: a part is one of those defined here with `horizon-ui-define', its
;; properties are plain values checked against what the part declares, and a
;; value that follows other values is an expression of `horizon-expr'.
;;
;; This file is the model: what a node is, how a kind of part is defined,
;; how a tree is read from JSON and checked, and how the list of all parts is
;; written down for a model to compose from (`horizon-ui-catalog').  How
;; parts are drawn is in `horizon-ui-draw', how a view lives in a buffer
;; (keys, mouse, focus, state) in `horizon-ui-view'.
;;
;; Words: a *part* is a kind (choice, slider); a *node* is one use of a part
;; in a tree; a *view* is a tree shown in a buffer; a *frontend* is a way to
;; show it (graphical, terminal, Org text).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'horizon-expr)

(defvar horizon-ui-parts nil
  "The parts there are: an alist of NAME to a plist.
:doc, :props (a list of property specifications), :children (nil: none;
`nodes': any nodes), :group (layout, text, input, exercise, figure,
action), :draw (a function of the node and the context), :example (a node),
and what `horizon-ui-define' was given besides.")

(defun horizon-ui-part (name) "The plist of the part NAME, or nil." (alist-get name horizon-ui-parts))

(defvar horizon-ui-actions nil
  "What a click can do: an alist of NAME to a plist.
:doc says it for whoever composes; :run is a function of the view's buffer
and the arguments.  An action in a tree is a list of such a name and its
arguments, never code.  See `horizon-ui-define-action'.")

(defmacro horizon-ui-define-action (name args doc &rest body)
  "Define the action NAME: what happens when a place with it is clicked.
ARGS are its arguments as written in the tree, with expressions already
worked out.  BODY runs in the view's buffer."
  (declare (indent 2) (doc-string 3))
  `(progn
     (setf (alist-get ',name horizon-ui-actions)
           (list :doc ,doc :args ',args :run (lambda ,args ,@body)))
     ',name))

(defconst horizon-ui-common-props
  '((when any "Shown only while this is true; usually an expression." :live t))
  "Properties every part has.")

(defmacro horizon-ui-define (name doc &rest plist)
  "Define the part NAME, described by DOC for whoever composes views.
PLIST: :props, a list of (NAME TYPE DOC [:required t] [:default VALUE]
\[:live t]); :children, `nodes' when it holds other nodes; :group; :draw, a
function of the node and the drawing context that returns a block;
:example, a node that shows a good use; :problems, a function of the node
that returns sentences on what is wrong with it beyond the kinds of its
properties; :menu, a function of the node that returns items for the menu
anywhere on the part, each (LABEL . WHAT).  A TYPE is string, text (with Org
markup), number, integer, boolean, any, expr, node, (enum A B...), (list
TYPE) or (object PROP...).  A :live property may be an expression."
  (declare (indent 2) (doc-string 2))
  `(progn
     (setf (alist-get ',name horizon-ui-parts)
           (list :doc ,doc
                 ;; What describes the part is data; the rest are functions.
                 ,@(cl-loop for (key value) on plist by #'cddr
                            append (list key (if (memq key '(:props :children :group :example :words))
                                                 (list 'quote value)
                                               value)))))
     ',name))

;;;; Nodes

(defun horizon-ui-node (type &rest args)
  "A node of TYPE.  ARGS: properties as a plist, then optionally :children
NODES and :id ID among them."
  (let (props children id)
    (cl-loop for (key value) on args by #'cddr
             do (pcase key
                  (:children (setq children value))
                  (:id (setq id value))
                  (_ (setq props (plist-put props key value)))))
    (list :type type :id id :props props :children children)))

(defsubst horizon-ui-type (node) (plist-get node :type))
(defsubst horizon-ui-id (node) (plist-get node :id))
(defsubst horizon-ui-children (node) (plist-get node :children))
(defsubst horizon-ui-props (node) (plist-get node :props))

(defun horizon-ui-prop (node name &optional default)
  "The property NAME of NODE as written, or DEFAULT."
  (let ((props (plist-get node :props)))
    (if (plist-member props name) (plist-get props name) default)))

(defun horizon-ui-expr-p (value)
  "Non-nil when VALUE is a property that follows other values."
  (and (consp value) (eq (car value) :expr)))

(defvar horizon-ui-allow-lisp t
  "Non-nil: a value or an action in a tree may be Emacs Lisp.
A value is then (:lisp FORM), in JSON {\"lisp\": \"FORM\"}; FORM sees `state',
a function of a part's name that gives what it holds, and `context'.  Bind
it to nil around the check of a tree from someone not trusted.")

(defun horizon-ui-lisp-p (value)
  "Non-nil when VALUE is a property worked out by Emacs Lisp."
  (and (consp value) (eq (car value) :lisp)))

(defun horizon-ui-walk (node function)
  "Call FUNCTION with NODE and every node below it, parents first."
  (funcall function node)
  (dolist (child (horizon-ui-children node)) (horizon-ui-walk child function))
  ;; Nodes that sit in properties, such as the tabs of a tabs part.
  (cl-loop for (_key value) on (horizon-ui-props node) by #'cddr
           do (cond ((and (consp value) (keywordp (car value)) (plist-get value :type)
                          (not (memq (car value) '(:expr :lisp))))
                     (horizon-ui-walk value function))
                    ((and (consp value) (consp (car value)) (keywordp (caar value)))
                     (dolist (item value)
                       (when (and (consp item) (plist-get item :type))
                         (horizon-ui-walk item function)))))))

(defun horizon-ui-find (node id)
  "The node with ID in the tree NODE, or nil."
  (catch 'found
    (horizon-ui-walk node (lambda (n) (when (equal (horizon-ui-id n) id) (throw 'found n))))
    nil))

;;;; Checking a tree against what the parts declare

(defun horizon-ui--type-name (type)
  (pcase type
    (`(enum . ,values) (format "one of %s" (mapconcat (lambda (v) (format "\"%s\"" v)) values ", ")))
    (`(list ,inner) (format "a list of %s" (horizon-ui--type-name inner)))
    (`(object . ,_) "an object")
    ('text "text") ('string "a string") ('number "a number") ('integer "a whole number")
    ('boolean "true or false") ('expr "an expression") ('node "a node")
    ('action "an action") (_ "a value")))

(defun horizon-ui--check-value (value type path problems live)
  "VALUE made to fit TYPE, or the symbol `horizon-ui--bad'.
What is wrong is pushed onto the list in the cell PROBLEMS, with PATH."
  (cl-flet ((bad (why) (push (cons path why) (car problems)) 'horizon-ui--bad))
    (cond
     ((horizon-ui-lisp-p value)
      (cond ((not horizon-ui-allow-lisp) (bad "is Emacs Lisp, which is switched off here"))
            ((stringp (cadr value))
             (condition-case err (list :lisp (car (read-from-string (cadr value))))
               (error (bad (format "is Emacs Lisp that cannot be read: %s" (error-message-string err))))))
            (t value)))
     ((horizon-ui-expr-p value)
      (cond ((not (or live (eq type 'expr)))
             (bad "cannot be an expression here"))
            ((horizon-expr-valid-p (cadr value)) value)
            (t (bad "is not a valid expression"))))
     (t
      (pcase type
        ((or 'string 'text)
         (cond ((stringp value) value)
               ((numberp value) (number-to-string value))
               (t (bad "must be text"))))
        ('number (if (numberp value) value (bad "must be a number")))
        ('integer (cond ((integerp value) value)
                        ((and (floatp value) (= value (ffloor value))) (truncate value))
                        (t (bad "must be a whole number"))))
        ('boolean (cond ((memq value '(t nil)) value)
                        ((eq value :false) nil)
                        (t (bad "must be true or false"))))
        ('any value)
        ('action
         (let ((name (and (consp value)
                          (cond ((symbolp (car value)) (car value))
                                ((stringp (car value)) (intern (car value)))))))
           (if (and name (assq name horizon-ui-actions))
               (cons name (cdr value))
             (bad (format "must be an action: a list that starts with one of %s"
                          (mapconcat (lambda (a) (symbol-name (car a)))
                                     (reverse horizon-ui-actions) ", "))))))
        ('expr (let ((expr (if (and (consp value) (stringp (car value)))
                               (ignore-errors (horizon-expr-from-json value))
                             value)))
                 (if (and expr (horizon-expr-valid-p expr)) (list :expr expr)
                   (bad "is not a valid expression"))))
        ('node (if (and (consp value) (plist-get value :type))
                   (let ((node (horizon-ui--check-node value path problems)))
                     (or node 'horizon-ui--bad))
                 (bad "must be a node")))
        (`(enum . ,values)
         (let ((symbol (cond ((symbolp value) value) ((stringp value) (intern value)))))
           (if (and symbol (memq symbol values)) symbol
             (bad (format "must be %s" (horizon-ui--type-name type))))))
        (`(list ,inner)
         (if (not (proper-list-p value)) (bad "must be a list")
           (let ((n -1))
             (delq 'horizon-ui--bad
                   (mapcar (lambda (item)
                             (horizon-ui--check-value item inner (format "%s[%d]" path (cl-incf n))
                                                      problems live))
                           value)))))
        (`(object . ,specs)
         (if (not (and (listp value) (or (null value) (keywordp (car value)))))
             (bad "must be an object")
           (horizon-ui--check-props value specs path problems)))
        (_ value))))))

(defun horizon-ui--check-props (props specs path problems)
  "PROPS, a plist, made to fit SPECS; defaults filled in, the unknown left out."
  (let (out)
    (dolist (spec specs)
      (pcase-let* ((`(,name ,type ,_doc . ,options) spec)
                   (key (intern (format ":%s" name)))
                   (where (if (string-empty-p path) (symbol-name name) (format "%s.%s" path name))))
        (cond ((plist-member props key)
               (let ((value (horizon-ui--check-value (plist-get props key) type where problems
                                                     (plist-get options :live))))
                 (unless (eq value 'horizon-ui--bad)
                   (setq out (plist-put out key value)))
                 (when (and (eq value 'horizon-ui--bad) (plist-member options :default))
                   (setq out (plist-put out key (plist-get options :default))))))
              ((plist-get options :required)
               (push (cons where "is missing") (car problems)))
              ((plist-member options :default)
               (setq out (plist-put out key (plist-get options :default)))))))
    (cl-loop for (key _value) on props by #'cddr
             unless (cl-find (intern (substring (symbol-name key) 1)) specs :key #'car)
             do (push (cons (format "%s%s" (if (string-empty-p path) "" (concat path "."))
                                    (substring (symbol-name key) 1))
                            "is not a property of this part (left out)")
                      (car problems)))
    out))

(defun horizon-ui--check-node (node path problems)
  "NODE made to fit its part, or nil when it has none."
  (let* ((type (horizon-ui-type node)) (part (horizon-ui-part type))
         (where (format "%s%s%s" path (if (string-empty-p path) "" " › ")
                        (if (horizon-ui-id node) (format "%s \"%s\"" type (horizon-ui-id node))
                          type))))
    (if (null part)
        (progn (push (cons where "is not a part there is") (car problems)) nil)
      (let ((props (horizon-ui--check-props (horizon-ui-props node)
                                            (append (plist-get part :props) horizon-ui-common-props)
                                            where problems))
            (children (horizon-ui-children node)))
        (when (and children (not (plist-get part :children)))
          (push (cons where "cannot hold other nodes (they are left out)") (car problems))
          (setq children nil))
        (let ((made (list :type type :id (horizon-ui-id node) :props props
                          :children (delq nil (mapcar (lambda (child)
                                                        (horizon-ui--check-node child where problems))
                                                      children)))))
          ;; What only the part itself can tell.
          (when-let* ((own (plist-get part :problems)))
            (dolist (sentence (ignore-errors (funcall own made)))
              (push (cons where sentence) (car problems))))
          made)))))

(defun horizon-ui--name-nodes (node)
  "Give every node of the tree NODE an id that has none, and make ids differ."
  (let ((seen (make-hash-table :test #'equal)) (counts (make-hash-table :test #'eq)) problems)
    (horizon-ui-walk
     node
     (lambda (n)
       (let ((id (horizon-ui-id n)))
         (when (and id (gethash id seen))
           (push (cons (format "%s \"%s\"" (horizon-ui-type n) id) "has the id of another node (renamed)")
                 problems)
           (setq id nil))
         (unless id
           (while (progn
                    (setq id (format "%s-%d" (horizon-ui-type n)
                                     (puthash (horizon-ui-type n)
                                              (1+ (gethash (horizon-ui-type n) counts 0)) counts)))
                    (gethash id seen))))
         (puthash id t seen)
         (plist-put n :id id))))
    (nreverse problems)))

(defun horizon-ui-check (node)
  "The tree NODE made to fit its parts, and what was wrong: (TREE . PROBLEMS).
PROBLEMS is a list of (WHERE . SENTENCE).  TREE is nil when NODE itself is
no part; otherwise every node has an id, defaults are filled in, and what
did not fit is left out, so TREE can always be drawn."
  (let* ((problems (list nil))
         (tree (horizon-ui--check-node node "" problems))
         (renamed (and tree (horizon-ui--name-nodes tree))))
    (cons tree (append (nreverse (car problems)) renamed))))

;;;; From and to JSON

(defun horizon-ui--from-json (json)
  "The node written as JSON, an alist as `json-parse-string' gives it."
  (cond
   ((and (consp json) (consp (car json)) (assq 'type json))
    (let ((type (cdr (assq 'type json))) props)
      (dolist (pair json)
        (unless (memq (car pair) '(type id children))
          (setq props (plist-put props (intern (format ":%s" (car pair)))
                                 (horizon-ui--value-from-json (cdr pair))))))
      (list :type (if (stringp type) (intern type) type)
            :id (let ((id (cdr (assq 'id json)))) (and id (format "%s" id)))
            :props props
            :children (mapcar #'horizon-ui--from-json (cdr (assq 'children json))))))
   (t json)))

(defun horizon-ui--value-from-json (value)
  (cond ((eq value :false) nil)
        ((eq value :null) nil)
        ;; {"expr": [...]} is a value that follows others.
        ((and (consp value) (consp (car value)) (assq 'expr value) (null (cdr value)))
         (list :expr (horizon-expr-from-json (cdr (assq 'expr value)))))
        ((and (consp value) (consp (car value)) (assq 'lisp value) (null (cdr value)))
         (list :lisp (cdr (assq 'lisp value))))
        ((and (consp value) (consp (car value)) (assq 'type value))
         (horizon-ui--from-json value))
        ((and (consp value) (consp (car value)) (symbolp (caar value)))
         (cl-loop for (key . item) in value
                  append (list (intern (format ":%s" key)) (horizon-ui--value-from-json item))))
        ((listp value) (mapcar #'horizon-ui--value-from-json value))
        (t value)))

(defun horizon-ui-read-json (text)
  "The tree written in TEXT as JSON, not yet checked.
Words around the JSON, and a fence of backquotes, are left out.  Signals
`json-error' or `user-error' when there is no JSON object in TEXT."
  (let* ((start (string-search "{" text))
         (end (and start (cl-position ?} text :from-end t))))
    (unless (and start end (< start end)) (user-error "No JSON object found"))
    (horizon-ui--from-json
     (horizon-ui--unflatten
      (json-parse-string (substring text start (1+ end))
                         :object-type 'alist :array-type 'list
                         :null-object :null :false-object :false)))))

(defun horizon-ui-from-json (json)
  "The tree for JSON, an alist as `json-parse-string' gives it, not yet checked."
  (horizon-ui--from-json (horizon-ui--unflatten json)))

(defun horizon-ui--unflatten (json)
  "JSON as a nested tree when it is the flat form, else JSON itself.
The flat form names every node and lets children be names:
{\"root\": \"a\", \"nodes\": {\"a\": {\"type\": ..., \"children\": [\"b\"]}, ...}}."
  (let ((root (cdr (assq 'root json))) (nodes (cdr (assq 'nodes json))))
    (if (not (and (stringp root) (consp nodes) (not (assq 'type json)))) json
      (let (seen)
        (cl-labels ((build (name)
                      (let ((node (cdr (assq (intern name) nodes))))
                        (when (and node (not (member name seen)))
                          (push name seen)
                          (prog1
                              (append (list (cons 'id name))
                                      (mapcar (lambda (pair)
                                                (if (eq (car pair) 'children)
                                                    (cons 'children
                                                          (delq nil (mapcar (lambda (child)
                                                                              (if (stringp child) (build child) child))
                                                                            (cdr pair))))
                                                  pair))
                                              (assq-delete-all 'id (copy-alist node))))
                            (pop seen))))))
          (or (build root) json))))))

(defun horizon-ui--value-to-json (value)
  (cond ((null value) :false)
        ((eq value t) t)
        ((horizon-ui-expr-p value)
         (list (cons 'expr (horizon-ui--expr-to-json (cadr value)))))
        ((horizon-ui-lisp-p value)
         (list (cons 'lisp (if (stringp (cadr value)) (cadr value) (prin1-to-string (cadr value))))))
        ((and (consp value) (plist-get value :type) (keywordp (car value)))
         (horizon-ui--to-json value))
        ((and (consp value) (keywordp (car value)))
         (cl-loop for (key item) on value by #'cddr
                  collect (cons (intern (substring (symbol-name key) 1))
                                (horizon-ui--value-to-json item))))
        ((listp value) (vconcat (mapcar #'horizon-ui--value-to-json value)))
        ((symbolp value) (symbol-name value))
        (t value)))

(defun horizon-ui--expr-to-json (expr)
  (cond ((null expr) :false)
        ((consp expr) (vconcat (list (symbol-name (car expr)))
                               (mapcar #'horizon-ui--expr-to-json (cdr expr))))
        (t expr)))

(defun horizon-ui--to-json (node)
  (append (list (cons 'type (symbol-name (horizon-ui-type node))))
          (and (horizon-ui-id node) (list (cons 'id (horizon-ui-id node))))
          (cl-loop for (key value) on (horizon-ui-props node) by #'cddr
                   collect (cons (intern (substring (symbol-name key) 1))
                                 (horizon-ui--value-to-json value)))
          (and (horizon-ui-children node)
               (list (cons 'children (vconcat (mapcar #'horizon-ui--to-json
                                                      (horizon-ui-children node))))))))

(defun horizon-ui-write-json (node &optional pretty)
  "The tree NODE as JSON text; over several lines when PRETTY."
  (let ((json-encoding-pretty-print pretty)
        (json-false :false))
    (json-encode (horizon-ui--to-json node))))

;;;; The list of parts, for whoever composes

(defun horizon-ui--prop-line (spec)
  (pcase-let ((`(,name ,type ,doc . ,options) spec))
    (format "    %s (%s%s%s)%s: %s"
            name (horizon-ui--type-name type)
            (if (plist-get options :required) ", required" "")
            (if (plist-get options :live) ", may be an expression" "")
            (if (plist-member options :default)
                (format ", default %s" (json-encode (horizon-ui--value-to-json
                                                     (plist-get options :default))))
              "")
            doc)))

(defun horizon-ui--object-lines (spec indent)
  "Lines that describe the properties inside the objects of SPEC, if any."
  (pcase (cadr spec)
    ((or `(list (object . ,inner)) `(object . ,inner))
     (mapcar (lambda (s) (concat indent (string-trim-left (horizon-ui--prop-line s)))) inner))))

(defconst horizon-ui-catalog-actions '(set toggle add reset flip say open)
  "The actions the catalog tells of: those a button or a picture is given.
The others belong to the parts that use them.")

(defun horizon-ui-catalog (&optional groups)
  "Every part as text a model can compose views from.
Only the parts of GROUPS, a list of group names, when given."
  (let ((order '(layout text input exercise figure action)) lines)
    (push "Every part also takes:" lines)
    (dolist (spec horizon-ui-common-props) (push (horizon-ui--prop-line spec) lines))
    (push "" lines)
    (dolist (group order)
      (let ((parts (cl-remove-if-not (lambda (entry) (eq (plist-get (cdr entry) :group) group))
                                     (reverse horizon-ui-parts))))
        (when (and parts (or (null groups) (memq group groups)))
          (push (format "## %s\n" (capitalize (symbol-name group))) lines)
          (dolist (entry parts)
            (let ((plist (cdr entry)))
              (push (format "### %s%s\n%s" (car entry)
                            (if (plist-get plist :children) " (holds children)" "")
                            (plist-get plist :doc))
                    lines)
              (dolist (spec (plist-get plist :props))
                (push (horizon-ui--prop-line spec) lines)
                (dolist (line (horizon-ui--object-lines spec "        ")) (push line lines)))
              (when (plist-get plist :example)
                (push (format "    example: %s"
                              (horizon-ui-write-json (plist-get plist :example)))
                      lines))
              (push "" lines))))))
    ;; What a click can do, where parts that take an action are shown.
    (when (or (null groups) (memq 'input groups))
      (push "## Actions\n\nWhere a property is an action, write an array of a name and its arguments:" lines)
      (dolist (name horizon-ui-catalog-actions)
        (when-let* ((entry (alist-get name horizon-ui-actions)))
          (push (concat "- " (replace-regexp-in-string "[ \t]*\n[ \t]*" " " (plist-get entry :doc))) lines)))
      (push "" lines))
    (string-join (nreverse lines) "\n")))

(provide 'horizon-ui)
;;; horizon-ui.el ends here
