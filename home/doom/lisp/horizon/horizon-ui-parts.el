;;; horizon-ui-parts.el --- The parts: layout, text, inputs -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The parts a view is put together from, apart from pictures
;; (`horizon-ui-figure') and exercises (`horizon-ui-exercise').  Each is
;; defined with `horizon-ui-define': what it is for (read by the model that
;; composes), its properties, and how it draws itself as a block.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-draw)

(declare-function horizon-ui-held "horizon-ui-view")
(declare-function horizon-ui-hold "horizon-ui-view")
(declare-function horizon-icon-picture "horizon-icon")
(declare-function horizon-icon-problems "horizon-icon")

;;;; Helpers

(defconst horizon-ui-tones
  '((plain nil "") (note horizon-ui-accent "ℹ") (tip horizon-ui-good "✦")
    (warning warning "⚠") (good horizon-ui-good "✓") (bad horizon-ui-bad "✗")
    (example font-lock-string-face "◆") (insight font-lock-type-face "✧")
    (question font-lock-function-name-face "?"))
  "Tones: a name, a face and a sign.")

(defun horizon-ui-tone-face (tone) (nth 1 (assq tone horizon-ui-tones)))
(defun horizon-ui-tone-sign (tone) (or (nth 2 (assq tone horizon-ui-tones)) ""))

(defconst horizon-ui--tone-type
  '(enum plain note tip warning good bad example insight question))

(defun horizon-ui-has-picture-p (block)
  "Non-nil when a line of BLOCK is a picture."
  (cl-some (lambda (line) (text-property-not-all 0 (length line) 'display nil line))
           block))

(defun horizon-ui-number (number)
  "NUMBER as a learner reads it: no needless digits."
  (cond ((not (numberp number)) (format "%s" number))
        ((integerp number) (number-to-string number))
        ((= number (ffloor number)) (number-to-string (truncate number)))
        (t (string-trim-right (string-trim-right (format "%.3f" number) "0+") "\\."))))

(defun horizon-ui-option-lines (node context labels &rest plist)
  "LABELS as lines to choose from, for NODE.
PLIST: :chosen, a function of an index, non-nil when that one is chosen;
:act, a function of an index, the action of a click (nil: none, it is
locked); :mark, a function of an index: nil, `good' or `bad'; :multi,
non-nil for boxes instead of rings; :note, a function of an index: words
shown under the option; :does, words for what a click does; :order, the
indices in the order to show them (the functions above are still given
the index a label has in LABELS)."
  (let ((width (plist-get context :width)) (shown -1) block)
    (dolist (n (or (plist-get plist :order) (number-sequence 0 (1- (length labels)))))
      (cl-incf shown)
      (let* ((label (nth n labels))
             (chosen (funcall (plist-get plist :chosen) n))
             (mark (and (plist-get plist :mark) (funcall (plist-get plist :mark) n)))
             (action (and (plist-get plist :act) (funcall (plist-get plist :act) n)))
             (sign (cond ((eq mark 'good) "✓") ((eq mark 'bad) "✗")
                         ((plist-get plist :multi) (if chosen "☑" "☐"))
                         (t (if chosen "●" "○"))))
             (face (cond ((eq mark 'good) 'horizon-ui-good) ((eq mark 'bad) 'horizon-ui-bad)
                         (chosen 'horizon-ui-chosen)))
             (lines (horizon-ui-wrap (horizon-ui-markup label) (- width 7)))
             (first t))
        (dolist (line lines)
          (let ((text (concat (if first
                                  (concat (if (< shown 9) (horizon-ui-key (number-to-string (1+ shown))) " ")
                                          " " sign " ")
                                "    ")
                              line)))
            (when face (add-face-text-property 0 (length text) face t text))
            (push (if action
                      (horizon-ui-live text node :sub n :act action :plain t
                                       :digit (and (< shown 9) (1+ shown))
                                       :title (format "Option %d" (1+ shown))
                                       :info (substring-no-properties (string-join lines " "))
                                       :text (substring-no-properties label)
                                       :does (or (plist-get plist :does) "choose"))
                    text)
                  block))
          (setq first nil))
        (when-let* ((note (and (plist-get plist :note) (funcall (plist-get plist :note) n))))
          (dolist (line (horizon-ui-wrap (horizon-ui-markup note) (- width 7)))
            (push (concat "    " (propertize line 'face (or face 'horizon-ui-dim))) block)))))
    (nreverse block)))

;;;; Layout

(horizon-ui-define stack
    "Children on top of each other.  The usual root of a view."
  :group layout :children nodes
  :props ((gap integer "Empty lines between the children." :default 1))
  :draw (lambda (node context)
          (horizon-ui-draw-children node context (horizon-ui-prop node :gap 1))))

(defconst horizon-ui-small-parts '(button badge link toggle keys icon)
  "Parts that are a few words or a small picture on one line.
A row sets them one after the other and goes on in the next line, instead
of giving each a column.")

(defun horizon-ui--draw-flow (node context)
  "The children of NODE one after the other, in as many lines as it takes."
  (let ((gap (horizon-ui-prop node :gap 3)) (width (plist-get context :width))
        lines line (used 0))
    (dolist (child (horizon-ui-children node))
      (when-let* ((block (horizon-ui-draw child context))
                  (text (string-join block " "))
                  (wide (horizon-ui-block-width block)))
        (when (and line (> (+ used gap wide) width))
          (push (string-join (nreverse line) (make-string gap ?\s)) lines)
          (push "" lines)
          (setq line nil used 0))
        (setq used (+ used (if line gap 0) wide))
        (push text line)))
    (when line (push (string-join (nreverse line) (make-string gap ?\s)) lines))
    (nreverse lines)))

(defun horizon-ui--draw-beside (node context weights)
  (if (and (null weights) (horizon-ui-children node)
           (cl-every (lambda (child) (memq (horizon-ui-type child) horizon-ui-small-parts))
                     (horizon-ui-children node)))
      (horizon-ui--draw-flow node context)
    (horizon-ui--draw-columns node context weights)))

(defun horizon-ui--draw-columns (node context weights)
  (let* ((children (horizon-ui-children node))
         (gap (horizon-ui-prop node :gap 3))
         (width (plist-get context :width))
         (free (- width (* gap (max 0 (1- (length children))))))
         (weights (or (and (= (length weights) (length children)) weights)
                      (make-list (length children) 1)))
         (total (float (max 1 (apply #'+ weights))))
         (narrow (and children (/ free (length children)))))
    (if (or (null children) (< narrow 18))
        ;; Too many to stand beside each other: as many in a line as fit,
        ;; the lines alike in length, before each gets a line of its own.
        (let* ((fit (/ (+ width gap) (+ 18 gap)))
               (lines (and (> fit 1) (ceiling (length children) (float fit))))
               (each (and lines (ceiling (length children) (float lines)))))
          (if (or (null each) (< each 2) (= (length weights) 0)
                  (not (apply #'= weights)))
              (horizon-ui-draw-children node context 1)
            (let (blocks)
              (dolist (some (seq-partition children each))
                (when blocks (push (list "") blocks))
                (push (horizon-ui--draw-columns
                       (list :type (horizon-ui-type node) :props (plist-get node :props) :children some)
                       context nil)
                      blocks))
              (apply #'append (nreverse blocks)))))
      (let ((blocks (cl-loop for child in children for weight in weights
                             collect (horizon-ui-draw
                                      child (plist-put (copy-sequence context) :width
                                                       (max 12 (floor (* free (/ weight total)))))))))
        ;; A picture is one line of text however tall: beside it, text would
        ;; hang at its foot.  Then the children go on top of each other.
        (if (and (cl-some #'horizon-ui-has-picture-p blocks)
                 (cl-some (lambda (block) (> (length block) 1)) blocks))
            (horizon-ui-draw-children node context 1)
          (horizon-ui-beside blocks gap))))))

(horizon-ui-define row
    "Children side by side, each as wide as the others.  Falls back to a
stack when the window is too narrow.  Good for a picture's controls, for
two things to compare, for a few numbers.  Buttons, badges, links, toggles
and keys are set one after the other instead, however many there are."
  :group layout :children nodes
  :props ((gap integer "Columns between the children." :default 3))
  :draw (lambda (node context) (horizon-ui--draw-beside node context nil)))

(horizon-ui-define columns
    "Children side by side with widths in the given proportion."
  :group layout :children nodes
  :props ((weights (list number) "One number per child: how wide it is beside the others.")
          (gap integer "Columns between the children." :default 3))
  :draw (lambda (node context)
          (horizon-ui--draw-beside node context (horizon-ui-prop node :weights))))

(horizon-ui-define card
    "A frame around its children, with a title.  Sets something apart."
  :group layout :children nodes
  :props ((title string "Words in the top line of the frame." :live t)
          (tone (enum plain note tip warning good bad example insight question)
                "What kind of thing it sets apart; gives the colour." :default plain)
          (icon (object (name string "An icon of the library; see the part icon.")
                        (frames (list string) "The frames of one drawn here; see the part icon.")
                        (move (enum none spin wiggle pulse bounce) "How it moves under the mouse.")
                        (hue integer "Its own colour, 0 to 5.")
                        (text string "What it shows, in words.")
                        (action any "What a click on it does.")
                        (does string "What a click on it does, in words."))
                "A small picture before the title."))
  :draw (lambda (node context)
          (let* ((tone (horizon-ui-prop node :tone 'plain))
                 (title (horizon-ui-value node :title context))
                 (icon (horizon-ui-prop node :icon))
                 (picture (and icon (fboundp 'horizon-icon-picture) (null (horizon-icon-problems icon))
                               (horizon-icon-picture icon node context
                                                     :act (plist-get icon :action)
                                                     :does (plist-get icon :does)
                                                     :title (or title "Icon")))))
            (horizon-ui-frame (horizon-ui-draw-children node (horizon-ui-narrower context 4) 1)
                              (plist-get context :width)
                              (if picture (concat picture " " (or title "")) title)
                              (horizon-ui-tone-face tone)))))

(horizon-ui-define tabs
    "Several bodies in the same place, one shown at a time, chosen by its
label.  Good for the same idea in several forms (words, picture, code)."
  :group layout
  :props ((tabs (list (object (label string "The words on the tab." :required t)
                              (body node "What the tab shows." :required t)))
                "The tabs." :required t)
          (value integer "The tab shown first, counted from 0." :default 0))
  :example (:type tabs :props (:tabs ((:label "In words" :body (:type text :props (:text "A map applies a function to every element.")))
                                      (:label "In code" :body (:type code :props (:language "elisp" :text "(mapcar #'1+ '(1 2 3))"))))))
  :draw (lambda (node context)
          (let* ((tabs (horizon-ui-prop node :tabs))
                 (id (horizon-ui-id node))
                 (now (min (max 0 (or (horizon-ui-state context id) 0)) (1- (length tabs))))
                 (n -1))
            (append
             (list (mapconcat
                    (lambda (tab)
                      (cl-incf n)
                      (horizon-ui-live (format " %s " (plist-get tab :label)) node
                                       :sub n :act (list 'set id n)
                                       :face (if (= n now) 'horizon-ui-chosen 'horizon-ui-dim)
                                       :title "Tab" :info (plist-get tab :label) :does "show it"))
                    tabs " ")
                   (propertize (make-string (plist-get context :width) ?─) 'face 'horizon-ui-border))
             (when-let* ((tab (nth now tabs)))
               (horizon-ui-draw (plist-get tab :body) context))))))

(horizon-ui-define fold
    "Children hidden behind a line that opens and closes them.  For what
only some want: a proof, a detail, a hint, an aside."
  :group layout :children nodes
  :props ((label string "Words on the line that opens it." :required t :live t)
          (value boolean "Open from the start." :default nil))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node)) (open (horizon-ui-state context id)))
            (cons (horizon-ui-live (concat (if open "▾ " "▸ ") (horizon-ui-value node :label context "More"))
                                   node :act (list 'toggle id)
                                   :title "Fold" :info (if open "open" "closed")
                                   :does (if open "close it" "open it"))
                  (and open
                       (horizon-ui-indent (horizon-ui-draw-children node (horizon-ui-narrower context 2) 1)
                                          2))))))

(horizon-ui-define divider
    "A line across."
  :group layout
  :props ((label string "Words in the middle of the line."))
  :draw (lambda (node context)
          (let* ((label (horizon-ui-prop node :label)) (width (plist-get context :width)))
            (list (propertize
                   (if (and label (not (string-empty-p label)))
                       (let ((side (max 2 (/ (- width (string-width label) 2) 2))))
                         (concat (make-string side ?─) " " label " " (make-string side ?─)))
                     (make-string width ?─))
                   'face 'horizon-ui-border)))))

;;;; Text

(declare-function horizon-ui--cell "horizon-ui-figure")

(horizon-ui-define heading
    "A heading.  With `icon' a small picture of the library stands before the
words and says what is headed; it moves under the mouse, and with `action'
a click on it does something."
  :group text
  :props ((text string "The words." :required t :live t)
          (level integer "1 for the top heading, 2 and 3 for smaller ones." :default 1)
          (icon string "An icon of the library before the words, by its name.")
          (action any "What a click on the icon does, if anything.")
          (does string "What the click does, in words.")
          (info string "What the icon says when the mouse is on it.")
          (menu any "More to do about what is headed: a list of (LABEL . ACTION), for the right click on the icon."))
  :example (:type heading :props (:text "Tides" :icon "anchor"))
  :draw (lambda (node context)
          (let* ((top (<= (horizon-ui-prop node :level 1) 1))
                 (words (propertize (horizon-ui-markup (horizon-ui-value node :text context ""))
                                    'face (if top 'horizon-ui-heading 'horizon-ui-subheading)))
                 (picture (when-let* ((name (horizon-ui-prop node :icon))
                                      ((fboundp 'horizon-icon-picture)))
                            (horizon-icon-picture
                             (list :name name) node context
                             :size (round (* (if top 1.7 1.2) (cdr (horizon-ui--cell))))
                             :act (horizon-ui-prop node :action) :does (horizon-ui-prop node :does)
                             :title (substring-no-properties words)
                             :info (or (horizon-ui-prop node :info) (substring-no-properties words))
                             :menu (horizon-ui-prop node :menu)))))
            (list (if picture (concat picture " " words) words)))))

(horizon-ui-define text
    "Running text: paragraphs, lists (lines that start with - or 1.), with
*bold*, /italic/ and `code`.  Keys are drawn as keys: <kbd>C-x C-s</kbd>.
A command is named `M-x its-name`, or \\[its-name] to have the keys it has
in this Emacs.  A formula stands between dollars in LaTeX, $e^{i\\pi} = -1$,
and is set as mathematics; between double dollars on a line of its own it
is set large.  Keep a text to one idea."
  :group text
  :props ((text text "The words." :required t :live t)
          (tone (enum plain dim good bad accent) "How it is set." :default plain)
          (info string "More about it than the words say, for the echo area while the mouse or the keyboard is on it.")
          (action action "What a click on the words does, if anything.")
          (does string "What the click does, in words: said with the info, so nothing happens unannounced.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :draw (lambda (node context)
          (let* ((block (horizon-ui-prose (format "%s" (horizon-ui-value node :text context ""))
                                          (plist-get context :width)))
                 (action (horizon-ui-prop node :action))
                 (menu (horizon-ui-prop node :menu))
                 (face (pcase (horizon-ui-prop node :tone 'plain)
                         ('dim 'horizon-ui-dim) ('good 'horizon-ui-good)
                         ('bad 'horizon-ui-bad) ('accent 'horizon-ui-accent)))
                 (info (horizon-ui-prop node :info))
                 (block (if face
                            (mapcar (lambda (line) (let ((line (copy-sequence line)))
                                                     (add-face-text-property 0 (length line) face t line)
                                                     line))
                                    block)
                          block)))
            ;; With more to say it is a place: the mouse and the keyboard stop on it.
            (if (or action menu (and (stringp info) (not (string-blank-p info))))
                (mapcar (lambda (line)
                          (if (string-blank-p line) line
                            (horizon-ui-live line node :plain t :title "More" :info info
                                             :act action :does (and action (or (horizon-ui-prop node :does) "do it"))
                                             :menu menu)))
                        block)
              block))))

(horizon-ui-define callout
    "A short text set apart with a sign: a note, a tip, a warning, an
example, an insight.  One per screen at most, or none stands out."
  :group text
  :props ((text text "The words." :required t :live t)
          (title string "A word or two before the text.")
          (tone (enum plain note tip warning good bad example insight question)
                "What kind it is." :default note))
  :draw (lambda (node context)
          (let* ((tone (horizon-ui-prop node :tone 'note))
                 (face (horizon-ui-tone-face tone))
                 (bar (propertize "▌ " 'face face))
                 (title (horizon-ui-prop node :title)))
            (mapcar (lambda (line) (concat bar line))
                    (append
                     (list (propertize (string-trim (concat (horizon-ui-tone-sign tone) " "
                                                            (or title (capitalize (symbol-name tone)))))
                                       'face (list 'bold face)))
                     (horizon-ui-prose (format "%s" (horizon-ui-value node :text context ""))
                                       (- (plist-get context :width) 2)))))))

(defconst horizon-ui--modes
  '(("elisp" . emacs-lisp-mode) ("emacs-lisp" . emacs-lisp-mode) ("lisp" . lisp-mode)
    ("python" . python-mode) ("sh" . sh-mode) ("bash" . sh-mode) ("shell" . sh-mode)
    ("c" . c-mode) ("js" . js-mode) ("javascript" . js-mode) ("json" . js-json-mode)
    ("nix" . nix-mode) ("rust" . rust-mode) ("haskell" . haskell-mode) ("org" . org-mode)
    ("lean" . lean4-mode) ("sql" . sql-mode) ("css" . css-mode) ("html" . html-mode))
  "The mode that colours the code of a language.")

(defun horizon-ui-fontify (text language)
  "TEXT coloured as code of LANGUAGE, as far as a mode for it is there."
  (let ((mode (cdr (assoc (downcase (or language "")) horizon-ui--modes))))
    (if (not (and mode (fboundp mode))) text
      (condition-case nil
          (with-temp-buffer
            (insert text)
            ;; A mode that guesses from the text says so; nobody asked.
            (defvar python-indent-guess-indent-offset)
            (let ((inhibit-message t) (python-indent-guess-indent-offset nil))
              (delay-mode-hooks (funcall mode)))
            (font-lock-ensure)
            (buffer-string))
        (error text)))))

(horizon-ui-define code
    "Code or anything else to be read letter by letter, in a box."
  :group text
  :props ((text string "The code." :required t :live t)
          (language string "The language, for the colours: elisp, python, sh, …")
          (title string "Words above it, such as a file's name."))
  :draw (lambda (node context)
          (let* ((text (format "%s" (horizon-ui-value node :text context "")))
                 (lines (split-string (horizon-ui-fontify text (horizon-ui-prop node :language)) "\n"))
                 (inner (- (plist-get context :width) 4)))
            (horizon-ui-frame (mapcar (lambda (line) (truncate-string-to-width line inner nil nil "…"))
                                      lines)
                              (plist-get context :width)
                              (or (horizon-ui-prop node :title) (horizon-ui-prop node :language))))))

(horizon-ui-define formula
    "A formula on a line of its own, written as LaTeX writes it and set as
mathematics.  Inside a text a formula stands between dollars instead."
  :group text
  :props ((tex string "The formula in LaTeX, without dollars: \\frac{a}{b} = c^2." :required t)
          (says string "What it says, in words: for the echo area while the mouse or the keyboard is on it."))
  :example (:type formula :props (:tex "x = \\frac{-b \\pm \\sqrt{b^2 - 4ac}}{2a}"
                                  :says "The two solutions of a quadratic equation"))
  :draw (lambda (node context)
          (let* ((tex (format "%s" (horizon-ui-prop node :tex "")))
                 (says (horizon-ui-prop node :says))
                 (line (horizon-ui-math tex t))
                 (line (if (and (stringp says) (not (string-blank-p says)))
                           (horizon-ui-live line node :plain t :title "Formula" :info says :text tex)
                         line)))
            (list (horizon-ui-pad line (plist-get context :width) 'center)))))

(horizon-ui-define quote
    "Someone's words."
  :group text
  :props ((text text "The words." :required t)
          (by string "Who said them."))
  :draw (lambda (node context)
          (let ((bar (propertize "┃ " 'face 'horizon-ui-border)))
            (append
             (mapcar (lambda (line) (concat bar (propertize line 'face 'italic)))
                     (horizon-ui-prose (horizon-ui-prop node :text "") (- (plist-get context :width) 2)))
             (when-let* ((by (horizon-ui-prop node :by)))
               (list (concat bar (propertize (concat "— " by) 'face 'horizon-ui-dim))))))))

(horizon-ui-define keys
    "Keys to press, drawn as keys, with what they do."
  :group text
  :props ((keys string "The keys as Emacs writes them: C-x C-s, SPC f f." :required t)
          (does string "What they do."))
  :draw (lambda (node _context)
          (list (concat (mapconcat #'horizon-ui-key (split-string (horizon-ui-prop node :keys "") " " t) " ")
                        (when-let* ((does (horizon-ui-prop node :does)))
                          (concat "  " (horizon-ui-markup does)))))))

(horizon-ui-define badge
    "A word or a number in a small coloured box: a state, a count.  With an
action it can be clicked: a key to a picture, say, that shows and hides
what it names; a graph follows the mouse on it by its `spotlight'."
  :group text
  :props ((text string "The word." :required t :live t)
          (tone (enum plain note tip warning good bad example insight question) "Its colour." :default note)
          (action action "What a click does, if anything.")
          (off boolean "Whether what it names is switched off: then it is hollow.")
          (info string "Words for the echo area: what it names and what a click does.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :draw (lambda (node context)
          (let* ((text (format " %s " (horizon-ui-value node :text context "")))
                 (tone (or (horizon-ui-tone-face (horizon-ui-prop node :tone 'note)) 'default))
                 (face (if (horizon-ui-prop node :off)
                           (list :inherit tone :box '(:line-width (-1 . -1)))
                         (list :inherit tone :inverse-video t))))
            (list (if-let* ((action (horizon-ui-prop node :action)))
                      (horizon-ui-live text node :act action :face face :lights t
                                       :title (string-trim text) :info (horizon-ui-prop node :info)
                                       :does (if (horizon-ui-prop node :off) "switch it on" "switch it off")
                                       :menu (horizon-ui-prop node :menu))
                    (propertize text 'face face))))))

(defun horizon-ui--shares (wanted room)
  "Widths for columns that want WANTED columns each, in ROOM altogether.
Who wants little gets it; what is left is shared by those who want more."
  (let* ((count (length wanted)) (widths (make-list count nil)) (left (max room (* 4 count))) (open count))
    ;; Narrow ones first, so that what they leave goes to the wide ones.
    (dolist (n (sort (number-sequence 0 (1- count)) (lambda (a b) (< (nth a wanted) (nth b wanted)))))
      (let ((width (max 4 (min (nth n wanted) (/ left (max 1 open))))))
        (setf (nth n widths) width)
        (setq left (- left width) open (1- open))))
    widths))

(horizon-ui-define table
    "Rows and columns of short texts or numbers."
  :group text
  :props ((columns (list string) "The words at the top of each column." :required t)
          (rows (list (list any)) "The rows: each a list with one entry per column." :required t :live t))
  :example (:type table :props (:columns ("Call" "Result") :rows (("(+ 1 2)" "3") ("(* 2 4)" "8"))))
  :draw (lambda (node context)
          (let* ((columns (horizon-ui-prop node :columns))
                 (rows (mapcar (lambda (row)
                                 (mapcar (lambda (cell)
                                           (horizon-ui-markup (if (numberp cell) (horizon-ui-number cell)
                                                                (format "%s" (or cell "")))))
                                         (if (listp row) row (list row))))
                               (let ((rows (horizon-ui-value node :rows context)))
                                 (and (listp rows) rows))))
                 (count (length columns))
                 (wanted (cl-loop for n below count
                                  collect (apply #'max (string-width (nth n columns))
                                                 (mapcar (lambda (row) (string-width (or (nth n row) "")))
                                                         rows))))
                 (widths (horizon-ui--shares wanted (- (plist-get context :width) (* 3 (1- count)))))
                 (bar (propertize " │ " 'face 'horizon-ui-border))
                 ;; A cell too long for its column goes on in the next line;
                 ;; nothing is cut off.
                 (lines (lambda (cells face)
                          (let* ((wrapped (cl-loop for n below count for width in widths
                                                   collect (or (horizon-ui-wrap (or (nth n cells) "") width)
                                                               (list ""))))
                                 (height (apply #'max 1 (mapcar #'length wrapped))))
                            (cl-loop for at below height
                                     collect
                                     (string-trim-right
                                      (mapconcat
                                       #'identity
                                       (cl-loop for cell in wrapped for width in widths
                                                collect (let ((part (horizon-ui-pad (or (nth at cell) "") width)))
                                                          (if face (propertize part 'face face) part)))
                                       bar)))))))
            (append (funcall lines columns 'bold)
                    (list (propertize (mapconcat (lambda (width) (make-string width ?─)) widths "─┼─")
                                      'face 'horizon-ui-border))
                    (cl-loop for row in rows append (funcall lines row nil))))))

(horizon-ui-define terms
    "Words with what they mean, one under the other."
  :group text
  :props ((items (list (object (term string "The word." :required t)
                               (meaning text "What it means, in a sentence." :required t)))
                 "The words." :required t))
  :draw (lambda (node context)
          (cl-loop for item in (horizon-ui-prop node :items)
                   append (cons (propertize (plist-get item :term) 'face 'horizon-ui-accent)
                                (horizon-ui-indent
                                 (horizon-ui-prose (plist-get item :meaning) (- (plist-get context :width) 2))
                                 2)))))

(horizon-ui-define steps
    "A way worked out step by step, shown one step at a time: the learner
asks for the next one.  For a worked example; let the learner think about
each step before it is shown."
  :group text
  :props ((items (list text) "The steps in order." :required t)
          (value integer "How many steps are shown from the start." :default 1)
          (more string "Words on the button that shows the next step." :default "Next step"))
  :draw (lambda (node context)
          (let* ((items (horizon-ui-prop node :items))
                 (id (horizon-ui-id node))
                 (shown (min (length items) (max 0 (or (horizon-ui-state context id) 1))))
                 (width (- (plist-get context :width) 4)))
            (append
             (cl-loop for item in items for n from 1 to shown
                      append (let ((lines (horizon-ui-prose item width)))
                               (cons (concat (propertize (format "%d. " n) 'face 'horizon-ui-accent)
                                             (car lines))
                                     (horizon-ui-indent (cdr lines) 3))))
             (when (< shown (length items))
               (list (concat "   "
                             (horizon-ui-live (format " %s (%d of %d) " (horizon-ui-prop node :more "Next step")
                                                      (1+ shown) (length items))
                                              node :act (list 'add id 1 0 (length items))
                                              :face 'horizon-ui-chosen :title "Steps"
                                              :info (format "%d of %d shown" shown (length items))
                                              :does "show the next step"))))))))

;;;; Inputs

(horizon-ui-define-action flip (name item)
  "[\"flip\", NAME, ITEM]: ITEM joins the list NAME holds, or leaves it."
  (let ((held (horizon-ui-held name)))
    (horizon-ui-hold name (if (member item held) (remove item held) (append held (list item))))))

(horizon-ui-define-action ask (name prompt)
  "[\"ask\", NAME, PROMPT]: the learner types a text, which NAME then holds."
  (horizon-ui-hold name (read-string (concat prompt ": ") (let ((held (horizon-ui-held name)))
                                                            (and (stringp held) held)))))

(horizon-ui-define-action ask-number (name prompt)
  "[\"ask-number\", NAME, PROMPT]: the learner types a number, which NAME then holds."
  (horizon-ui-hold name (read-number (concat prompt ": ") (let ((held (horizon-ui-held name)))
                                                            (and (numberp held) held)))))

(horizon-ui-define button
    "A button: a click does its action."
  :group input
  :props ((label string "The words on it." :required t :live t)
          (action action "What a click does, such as [\"set\", \"speed\", 0]." :required t)
          (tone (enum plain note tip warning good bad example insight question)
                "Its weight: with a tone it is filled, the one thing to do next; plain it is quiet."
                :default plain)
          (info string "Words for the echo area: what it does.")
          (does string "What the click does, in a few words, where \"do it\" says too little.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :example (:type button :props (:label "Start over" :action (set "speed" 0)))
  :draw (lambda (node context)
          (let ((label (horizon-ui-value node :label context "")))
            (list (horizon-ui-live (format " %s " label) node
                                   :act (horizon-ui-prop node :action)
                                   ;; One filled button says what comes next;
                                   ;; six of them say nothing.
                                   :face (if (memq (horizon-ui-prop node :tone 'plain) '(plain nil))
                                             'horizon-ui-button
                                           'horizon-ui-chosen)
                                   :title label :info (horizon-ui-prop node :info)
                                   :does (or (horizon-ui-prop node :does) "do it")
                                   :menu (horizon-ui-prop node :menu))))))

(horizon-ui-define choice
    "One of several to choose, with no right or wrong: a setting that other
parts follow by an expression, [\"state\", ID], which is the number of the
option counted from 0."
  :group input
  :props ((label string "Words above the options.")
          (options (list string) "The options." :required t)
          (value integer "The option chosen from the start, counted from 0." :default 0))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node)) (now (horizon-ui-state context id)))
            (append (when-let* ((label (horizon-ui-prop node :label)))
                      (list (concat (propertize label 'face 'horizon-ui-subheading)
                                    (horizon-ui-reset-mark node context))))
                    (horizon-ui-option-lines node context (horizon-ui-prop node :options)
                                             :chosen (lambda (n) (eql n now))
                                             :act (lambda (n) (list 'set id n)))))))

(horizon-ui-define checks
    "Any of several to switch on, with no right or wrong.  It holds the
list of the numbers of those that are on."
  :group input
  :props ((label string "Words above the options.")
          (options (list string) "The options." :required t)
          (value (list integer) "Those on from the start, counted from 0."))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node)) (now (horizon-ui-state context id)))
            (append (when-let* ((label (horizon-ui-prop node :label)))
                      (list (concat (propertize label 'face 'horizon-ui-subheading)
                                    (horizon-ui-reset-mark node context))))
                    (horizon-ui-option-lines node context (horizon-ui-prop node :options)
                                             :multi t :does "switch"
                                             :chosen (lambda (n) (member n now))
                                             :act (lambda (n) (list 'flip id n)))))))

(horizon-ui-define toggle
    "Something that is on or off.  It holds true or false."
  :group input
  :props ((label string "What is on or off." :required t)
          (value boolean "On from the start." :default nil))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node)) (on (horizon-ui-state context id)))
            (list (concat
                   (horizon-ui-live (concat (if on (propertize "━━●" 'face 'horizon-ui-good)
                                             (propertize "●━━" 'face 'horizon-ui-dim))
                                           " " (horizon-ui-prop node :label ""))
                                   node :act (list 'toggle id) :plain t
                                   :title (horizon-ui-prop node :label) :info (if on "on" "off")
                                   :menu (horizon-ui-reset-menu node context)
                                   :does (if on "switch off" "switch on"))
                   (horizon-ui-reset-mark node context (if (horizon-ui-prop node :value) "on" "off")))))))

(horizon-ui-define slider
    "A number the learner sets by sliding.  Other parts follow it with the
expression [\"state\", ID]: a text that works something out, a plot that
changes shape.  The strongest way to let someone feel how a quantity
depends on another."
  :group input
  :props ((label string "What the number is." :required t)
          (min number "The smallest value." :default 0)
          (max number "The largest value." :default 10)
          (step number "How much one step changes it." :default 1)
          (value number "The value from the start." :default 0)
          (unit string "A unit written after the number."))
  :example (:type slider :id "rate" :props (:label "Interest rate" :min 0 :max 10 :step 0.5 :value 3 :unit "%"))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node))
                 (low (horizon-ui-prop node :min 0)) (high (horizon-ui-prop node :max 10))
                 (high (if (> high low) high (1+ low)))
                 (step (let ((step (horizon-ui-prop node :step 1))) (if (> step 0) step 1)))
                 (value (let ((held (horizon-ui-state context id)))
                          (min high (max low (if (numberp held) held low)))))
                 (label (horizon-ui-prop node :label ""))
                 (cells (max 10 (min 40 (- (plist-get context :width) (string-width label) 22))))
                 (at (round (* (1- cells) (/ (- value low) (float (- high low))))))
                 (words (concat (horizon-ui-number value)
                                (when-let* ((unit (horizon-ui-prop node :unit))) (concat " " unit))))
                 (keys (list (cons 'left (list 'add id (- step) low high))
                             (cons 'right (list 'add id step low high))))
                 (track (mapconcat
                         (lambda (n)
                           (let ((there (+ low (* (- high low) (/ n (float (1- cells)))))))
                             (horizon-ui-live (cond ((= n at) "●") ((< n at) "━") (t "─")) node
                                              :sub (format "at-%d" n) :skip t
                                              :act (list 'set id (* step (round (/ there step))))
                                              :face (cond ((= n at) 'horizon-ui-accent)
                                                          ((< n at) 'horizon-ui-accent)
                                                          (t 'horizon-ui-dim))
                                              :title label
                                              :info (horizon-ui-number (* step (round (/ there step))))
                                              :does "set it to this")))
                         (number-sequence 0 (1- cells)) "")))
            (list (concat
                   (horizon-ui-live label node :plain t :keys keys :title label :info words
                                    :menu (horizon-ui-reset-menu node context)
                                    :act (list 'ask-number id label) :does "type a number")
                   "  "
                   (horizon-ui-live "◀" node :sub "less" :skip t :act (cdr (assq 'left keys))
                                    :title label :info words :does "less")
                   " " track " "
                   (horizon-ui-live "▶" node :sub "more" :skip t :act (cdr (assq 'right keys))
                                    :title label :info words :does "more")
                   "  " (propertize words 'face 'bold)
                   (horizon-ui-reset-mark
                    node context
                    (concat (horizon-ui-number (min high (max low (horizon-ui-prop node :value 0))))
                            (when-let* ((unit (horizon-ui-prop node :unit))) (concat " " unit)))))))))

(horizon-ui-define field
    "A line the learner types into, with no right or wrong.  It holds the text."
  :group input
  :props ((label string "What is asked for." :required t)
          (value string "The text from the start.")
          (placeholder string "Shown while it is empty." :default "type here"))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node)) (held (horizon-ui-state context id))
                 (label (horizon-ui-prop node :label "")))
            (list (concat label ": "
                          (horizon-ui-live (if (and (stringp held) (not (string-empty-p held)))
                                               (format " %s " held)
                                             (format " %s " (horizon-ui-prop node :placeholder "type here")))
                                           node :act (list 'ask id label)
                                           :face (if (and (stringp held) (not (string-empty-p held)))
                                                     'horizon-ui-chosen 'horizon-ui-slot)
                                           :title label :info (and (stringp held) held) :does "type"))))))

(horizon-ui-define link
    "Words that open a web address."
  :group action
  :props ((text string "The words." :required t)
          (target string "The address, starting with https://." :required t))
  :draw (lambda (node _context)
          (list (horizon-ui-live (concat (horizon-ui-prop node :text "") " ↗") node
                                 :act (list 'open (horizon-ui-prop node :target))
                                 :title "Link" :info (horizon-ui-prop node :target)
                                 :does "open it in the browser"))))

(provide 'horizon-ui-parts)
;;; horizon-ui-parts.el ends here
