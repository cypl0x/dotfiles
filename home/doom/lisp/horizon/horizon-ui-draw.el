;;; horizon-ui-draw.el --- Drawing parts: blocks of lines, put together -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A part draws itself as a *block*: a list of lines, each a string with its
;; faces and with what makes it alive (see `horizon-ui-live').  Blocks are
;; put side by side and on top of each other here, framed, indented and
;; wrapped, so a part never needs to know where it ends up.
;;
;; `horizon-ui-draw' draws a node by asking its part: the function under
;; :draw gets the node and the context and returns a block.  The context is
;; a plist: :width (columns there are), :frontend (`graphical', `terminal'
;; or `org'), :state (a function of a name: what the part of that name
;; holds), :focus (the id of the node the keyboard is on), :hover (the id
;; and sub-part the mouse is over).
;;
;; Text may carry light markup, Org's or Markdown's, since models write
;; both: *bold* **bold**, /italic/, =code= ~code~ `code`, [[target][words]].
;; Keys are drawn as keys (<kbd>C-x C-s</kbd>, or code that can only be
;; keys), a command by its name (`M-x name`) or by the keys it has here
;; (\[name]), a formula as mathematics ($x^2$ or \(x^2\); see
;; horizon-ui-math.el).

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-math)

(defgroup horizon-ui nil "Horizon's views." :group 'horizon :prefix "horizon-ui-")

(defface horizon-ui-heading '((t :inherit bold :height 1.25)) "A heading.")
(defface horizon-ui-subheading '((t :inherit bold)) "A smaller heading.")
(defface horizon-ui-dim '((t :inherit shadow)) "What is beside the point.")
(defface horizon-ui-code '((t :inherit font-lock-constant-face)) "Code inside text.")
(defface horizon-ui-key '((t :inherit help-key-binding)) "A key to press.")
(defface horizon-ui-command '((t :inherit font-lock-function-name-face)) "A command's name.")
(defface horizon-ui-live '((t :inherit link :underline nil)) "What can be clicked.")
(defface horizon-ui-hover '((t :inherit highlight)) "What the mouse is over.")
;; A ring, so that a button keeps its colour under the keyboard: a
;; background of its own made the focused button the dullest one.
(defface horizon-ui-focus '((t :box (:line-width (-2 . -2)) :weight bold))
  "What the keyboard is on.")
(defface horizon-ui-chosen '((t :inherit (bold highlight))) "What is chosen.")
;; Quiet, with a line around it: dim words on the colour of what is
;; chosen could not be read.
(defface horizon-ui-button '((t :inherit horizon-ui-live :weight bold :box (:line-width (-1 . -1))))
  "A button that is one of several: a line around it, no filling.")
(defface horizon-ui-slot '((t :inherit shadow :box (:line-width (-1 . -1))))
  "A place that waits to be filled, a button that cannot be pressed yet.")
(defface horizon-ui-good '((t :inherit success :weight bold)) "Right, done, good.")
(defface horizon-ui-bad '((t :inherit error :weight bold)) "Wrong, missing.")
(defface horizon-ui-accent '((t :inherit font-lock-keyword-face)) "What stands out.")
(defface horizon-ui-border '((t :inherit shadow)) "The line of a frame.")

;;;; Values

(defun horizon-ui-value (node name context &optional default)
  "The property NAME of NODE now: an expression is worked out with the
state of CONTEXT.  DEFAULT when there is none or it goes wrong."
  (horizon-ui-compute (horizon-ui-prop node name default) context default))

(defun horizon-ui-compute (value context &optional default)
  "VALUE now: an expression or Emacs Lisp is worked out with CONTEXT."
  (cond ((horizon-ui-expr-p value)
         (horizon-expr-value (cadr value) (plist-get context :state) nil default))
        ((horizon-ui-lisp-p value)
         (condition-case nil
             (funcall (eval `(lambda (state context) (ignore state context) ,(cadr value)) t)
                      (or (plist-get context :state) #'ignore) context)
           (error default)))
        (t value)))

(defun horizon-ui-state (context name)
  "What the part named NAME holds, by CONTEXT."
  (funcall (or (plist-get context :state) #'ignore) name))

;;;; Lines and blocks

(defun horizon-ui-width (string)
  "How many columns STRING takes.  A picture in it says how many it takes."
  (let ((width (string-width string)) (end (length string)) (at 0))
    (while (setq at (text-property-not-all at end 'horizon-ui-columns nil string))
      (setq width (+ width (1- (get-text-property at 'horizon-ui-columns string)))
            at (1+ at)))
    width))

(defun horizon-ui-block-width (block)
  (if block (apply #'max (mapcar #'horizon-ui-width block)) 0))

(defun horizon-ui-pad (string width &optional align)
  "STRING made WIDTH columns wide; ALIGN is `left', `center' or `right'."
  (let ((space (max 0 (- width (horizon-ui-width string)))))
    (pcase align
      ('right (concat (make-string space ?\s) string))
      ('center (concat (make-string (/ space 2) ?\s) string
                       (make-string (- space (/ space 2)) ?\s)))
      (_ (concat string (make-string space ?\s))))))

(defun horizon-ui-stack (&rest blocks)
  "BLOCKS on top of each other."
  (apply #'append blocks))

(defun horizon-ui--trim-right (string)
  "STRING without the blanks at its end, but for those that are a place.
A place may be wider than its words, so that the mouse finds it."
  (let ((end (length string)))
    (while (and (> end 0) (memq (aref string (1- end)) '(?\s ?\t))
                (not (get-text-property (1- end) 'horizon-ui-place string)))
      (setq end (1- end)))
    (substring string 0 end)))

(defun horizon-ui-beside (blocks &optional gap)
  "BLOCKS side by side, GAP columns between them, tops aligned."
  (let* ((blocks (delq nil blocks))
         (gap (make-string (or gap 2) ?\s))
         (height (if blocks (apply #'max (mapcar #'length blocks)) 0))
         (widths (mapcar #'horizon-ui-block-width blocks)))
    (cl-loop for row from 0 below height
             collect (horizon-ui--trim-right
                      (mapconcat #'identity
                                 (cl-loop for block in blocks for width in widths
                                          collect (horizon-ui-pad (or (nth row block) "") width))
                                 gap)))))

(defun horizon-ui-indent (block columns)
  (let ((space (make-string columns ?\s)))
    (mapcar (lambda (line) (if (string-empty-p line) line (concat space line))) block)))

(defun horizon-ui-frame (block width &optional title face)
  "BLOCK in a frame WIDTH columns wide, with TITLE in its top line."
  (let* ((face (or face 'horizon-ui-border))
         (inner (max 4 (- width 4)))
         (title (and title (not (string-empty-p title)) title))
         ;; A picture at the head of the title is wider than the one
         ;; character it is, and seldom a whole number of columns: a blank
         ;; as wide as what is missing follows it, so that the corner of
         ;; the frame stands above its side.
         (columns (and title (get-text-property 0 'horizon-ui-columns title)))
         (pixels (and columns (get-text-property 0 'horizon-ui-pixels title)))
         (missing (if pixels (- (* columns (if (display-graphic-p) (frame-char-width) 9)) pixels) 0))
         (title (if (> missing 0)
                    (concat (substring title 0 1) (propertize " " 'display `(space :width (,missing)))
                            (substring title 1))
                  title))
         (extra (cond ((null columns) 0) ((> missing 0) (- columns 2)) (t (1- columns))))
         (title (if title
                    (concat " " (truncate-string-to-width title (- inner 2 extra) nil nil "…") " ")
                  ""))
         (wide (+ (string-width title) extra))
         (line (lambda (s) (propertize s 'face face)))
         ;; Beside a picture the line is as high as the picture, and the
         ;; sign for the side of the frame is not: there the side is a
         ;; thin blank in the frame's colour, which is as high as the line.
         (cell (and (display-graphic-p) (frame-char-width)))
         (bar (and cell (if (>= cell 9) 2 1)))
         (colour (and cell (face-foreground face nil t)))
         (tall (lambda (before after)
                 (concat (propertize " " 'display `(space :width (,before)))
                         (propertize " " 'display `(space :width (,bar)) 'face `(:background ,colour))
                         (propertize " " 'display `(space :width (,after)) 'horizon-ui-columns 0)))))
    (append
     (list (concat (funcall line "╭─") title
                   (funcall line (concat (make-string (max 0 (- inner wide)) ?─) "─╮"))))
     (mapcar (lambda (row)
               (if (and colour (text-property-not-all 0 (length row) 'horizon-ui-pixels nil row))
                   (let ((left (/ (- cell bar) 2)))
                     (concat (funcall tall left (- (* 2 cell) left bar))
                             (horizon-ui-pad row inner)
                             (funcall tall (+ cell left) (- cell left bar))))
                 (concat (funcall line "│ ") (horizon-ui-pad row inner) (funcall line " │"))))
             block)
     (list (funcall line (concat "╰" (make-string (+ inner 2) ?─) "╯"))))))

;;;; Text with light markup

(defconst horizon-ui--markup
  '(("\\[\\[\\([^]]+\\)\\]\\[\\([^]]+\\)\\]\\]" 2 link 1)
    ("\\*\\*\\([^*\n]+?\\)\\*\\*" 1 bold)
    ("\\(?:^\\|[^[:alnum:]*]\\)\\(\\*\\([^* \n][^*\n]*?\\)\\*\\)\\(?:$\\|[^[:alnum:]*]\\)" 2 bold 1)
    ("`\\([^`\n]+?\\)`" 1 horizon-ui-code)
    ("\\(?:^\\|[^[:alnum:]=]\\)\\(=\\([^= \n][^=\n]*?\\)=\\)\\(?:$\\|[^[:alnum:]=]\\)" 2 horizon-ui-code 1)
    ("\\(?:^\\|[^[:alnum:]~]\\)\\(~\\([^~ \n][^~\n]*?\\)~\\)\\(?:$\\|[^[:alnum:]~]\\)" 2 horizon-ui-code 1)
    ("\\(?:^\\|[^[:alnum:]/:<]\\)\\(/\\([^/ \n][^/\n]*?\\)/\\)\\(?:$\\|[^[:alnum:]/>]\\)" 2 italic 1))
  "Markup: a regexp, the group that stays, its face, and the group that is
replaced (the whole match when none is given).")

(defconst horizon-ui--key-names
  "SPC\\|RET\\|TAB\\|ESC\\|DEL\\|<[a-z0-9-]+>\\|f[0-9][0-9]?\\|left\\|right\\|up\\|down\\|home\\|end\\|return\\|backspace\\|tab\\|delete\\|escape\\|next\\|prior"
  "The keys that have a name.")

(defun horizon-ui-keys-p (words)
  "Non-nil if WORDS can only be keys: C-x C-s, SPC f f, M-RET.
Single letters alone are not taken for keys: they may be anything."
  (let ((case-fold-search nil) (keys (split-string words "[ \u00a0]+" t)))
    (and keys
         (cl-every (lambda (key)
                     (or (= (length key) 1)
                         (string-match-p
                          (concat "\\`\\(?:[CMSsHA]-\\)*\\(?:" horizon-ui--key-names "\\)\\'"
                                  "\\|\\`\\(?:[CMSsHA]-\\)+.\\'")
                          key)))
                   keys)
         (cl-some (lambda (key) (> (length key) 1)) keys))))

(defun horizon-ui-keys (words)
  "WORDS, keys with spaces between, each drawn as a key and kept on one line."
  (propertize (mapconcat #'horizon-ui-key (split-string words "[ \u00a0]+" t) horizon-ui-tie)
              'horizon-ui-verbatim t))

(defun horizon-ui-command-key (command)
  "The keys COMMAND has here, as Emacs writes them, or nil.
The state a key of evil belongs to is left out."
  (when-let* (((commandp command))
              (key (where-is-internal command nil t)))
    (replace-regexp-in-string "\\`<[a-z]+-state> " "" (key-description key))))

(defun horizon-ui--command-words (name)
  "The command named NAME as M-x and its name."
  (propertize (concat (horizon-ui-key "M-x") horizon-ui-tie
                      (propertize name 'face 'horizon-ui-command))
              'horizon-ui-verbatim t))

(defun horizon-ui--command (name)
  "The command named NAME as the keys it has here, or as M-x and its name."
  (if-let* ((keys (horizon-ui-command-key (intern-soft name))))
      (horizon-ui-keys keys)
    (horizon-ui--command-words name)))

(defun horizon-ui--code (words)
  "WORDS that stood as code: keys where they can only be keys, a command
after M-x, code otherwise.  Nothing in it is marked up again."
  (save-match-data
    (cond ((string-match "\\`M-x[ \u00a0]+\\([^ \u00a0]+\\)\\'" words)
           (horizon-ui--command-words (match-string 1 words)))
          ((horizon-ui-keys-p words) (horizon-ui-keys words))
          (t (propertize words 'face 'horizon-ui-code 'horizon-ui-verbatim t)))))

(defconst horizon-ui--set-apart
  (list
   (list "<kbd>\\([^<\n]+?\\)</kbd>" 0 (lambda () (horizon-ui-keys (match-string 1))))
   (list "\\\\\\[\\([a-zA-Z0-9/+:-]+\\)\\]" 0 (lambda () (horizon-ui--command (match-string 1))))
   (list "\\\\(\\(.+?\\)\\\\)" 0 (lambda () (horizon-ui-math (match-string 1))))
   ;; Between double dollars on a line of its own: set large, as on a board.
   (list "^[ \t]*\\$\\$\\([^$\n]+?\\)\\$\\$[ \t]*$" 0 (lambda () (horizon-ui-math (match-string 1) t)))
   ;; A formula between dollars begins and ends without a blank, and no
   ;; number follows it: "from $5 to $10" is not one.
   (list (concat "\\(?:^\\|[^$\\\\[:alnum:]]\\)"
                 "\\(\\$\\([^$ \n]\\|[^$ \n][^$\n]*?[^$ \n\\\\]\\)\\$\\)"
                 "\\(?:$\\|[^$[:digit:]]\\)")
         1 (lambda () (horizon-ui-math (match-string 2)))))
  "What is taken out of a text before its markup is read: a regexp, the
group that is replaced, and what gives the string that stands there then.")

(defun horizon-ui-markup (text)
  "TEXT with its markup turned into faces and the marks gone."
  (if (or (null text) (not (stringp text))) ""
    (let ((case-fold-search nil))
      (with-temp-buffer
        (insert text)
        ;; Keys, commands and formulas first: what they hold is not markup.
        (pcase-dolist (`(,regexp ,whole ,make) horizon-ui--set-apart)
          (goto-char (point-min))
          (while (re-search-forward regexp nil t)
            (let ((start (match-beginning whole))
                  (words (save-match-data (funcall make))))
              (replace-match words t t nil whole)
              (goto-char (+ start (length words))))))
        (pcase-dolist (`(,regexp ,keep ,face ,whole) horizon-ui--markup)
          (goto-char (point-min))
          (while (re-search-forward regexp nil t)
            (if (text-property-any (match-beginning 0) (match-end 0) 'horizon-ui-verbatim t)
                (goto-char (1+ (match-beginning 0)))
              (let* ((whole (or whole 0))
                     (words (match-string keep))
                     (target (and (eq face 'link) (match-string 1)))
                     (start (match-beginning whole))
                     (new (cond ((eq face 'link)
                                 (propertize words 'face 'horizon-ui-live 'horizon-ui-link target))
                                ((eq face 'horizon-ui-code) (horizon-ui--code words))
                                (t (propertize words 'face face)))))
                (replace-match new t t nil whole)
                (goto-char (+ start (length new)))))))
        (buffer-string)))))

(defun horizon-ui-wrap (string width)
  "STRING, one paragraph, as lines of at most WIDTH columns, faces kept."
  (let ((width (max 8 width)) lines (line "") (words (split-string string "[ \t\n]+" t)))
    (dolist (word words)
      (cond ((string-empty-p line) (setq line word))
            ((<= (+ (horizon-ui-width line) 1 (horizon-ui-width word)) width)
             (setq line (concat line " " word)))
            (t (push line lines) (setq line word)))
      ;; A word longer than the line is cut rather than left to stick out.
      (while (> (string-width line) width)
        (push (truncate-string-to-width line width) lines)
        (setq line (substring line (length (truncate-string-to-width line width))))))
    (unless (string-empty-p line) (push line lines))
    (nreverse lines)))

(defun horizon-ui-prose (text width)
  "TEXT as a block WIDTH columns wide: paragraphs, lists, markup."
  (let (block)
    (dolist (paragraph (split-string (or text "") "\n[ \t]*\n" t))
      (when block (push "" block))
      (let ((lines (split-string (string-trim paragraph) "\n")) plain)
        (cl-flet ((flush ()
                    (when plain
                      (dolist (line (horizon-ui-wrap (horizon-ui-markup (string-join (nreverse plain) " "))
                                                     width))
                        (push line block))
                      (setq plain nil))))
          (dolist (line lines)
            (cond ((string-match "\\`[ \t]*\\([-+•]\\|[0-9]+[.)]\\)[ \t]+\\(.*\\)\\'" line)
                   ;; What matched is taken first: writing out the lines
                   ;; before a list matches other things.
                   (let* ((sign (match-string 1 line)) (rest (match-string 2 line))
                          (mark (if (string-match-p "[0-9]" sign) sign "•"))
                          (wrapped (progn (flush)
                                          (horizon-ui-wrap (horizon-ui-markup rest)
                                                           (- width (string-width mark) 3)))))
                     (push (concat " " (propertize mark 'face 'horizon-ui-dim) " " (car wrapped)) block)
                     (dolist (more (cdr wrapped))
                       (push (concat (make-string (+ 2 (string-width mark)) ?\s) more) block))))
                  ((string-match "\\`#\\{1,6\\}[ \t]+\\(.*\\)\\'" line)
                   (let ((words (match-string 1 line)))
                     (flush)
                     (push (propertize (horizon-ui-markup words)
                                       'face 'horizon-ui-subheading)
                           block)))
                  (t (push line plain))))
          (flush))))
    (nreverse block)))

;;;; What is alive

(defun horizon-ui-live (string node &rest plist)
  "STRING as a place one can act on, belonging to NODE.
PLIST describes the place: :act (what a click or RET does: a list of an
action name and its arguments), :sub (which sub-part of the node this is),
:title and :info (for the echo area: what it is and what it holds), :does
(words for what a click does), :menu (more items for the right-click menu:
a list of (LABEL . ACTION)), :keys (an alist of `left', `right', `up',
`down' to actions), :digit (the digit key that acts on it), :text (what it
says, for a question about it), :face, :plain (non-nil: no face of its own),
:lights (non-nil: other parts follow the mouse and the keyboard on it, so
the view is drawn again when they come and go)."
  (let ((face (or (plist-get plist :face)
                  (and (not (plist-get plist :plain)) 'horizon-ui-live))))
    (apply #'propertize string
           'mouse-face 'horizon-ui-hover
           'pointer 'hand
           'horizon-ui-place (append (list :node (horizon-ui-id node)) plist)
           'help-echo 'horizon-ui--help-echo
           (and face (list 'face face)))))

(defun horizon-ui-reset-mark (node context &optional started)
  "A small place after NODE that puts it back to how it started.
Blank while NODE holds what it held at the start: the room is kept, so
nothing beside it moves when the mark comes.  STARTED: words for the start."
  (if (when-let* ((changed (plist-get context :changed))) (funcall changed (horizon-ui-id node)))
      (concat "  "
              (horizon-ui-live "↺" node :sub "reset" :skip t
                               :act (list 'reset (horizon-ui-id node))
                               :face 'horizon-ui-accent
                               :title (horizon-ui-prop node :label "Changed")
                               :info (if started (format "it started at %s" started) "changed")
                               :does "put it back to how it started"))
    "   "))

(defun horizon-ui-reset-menu (node context)
  "Items for the menu of NODE, a part one sets, that put things back."
  (when-let* ((changed (plist-get context :changed)))
    (append (when (funcall changed (horizon-ui-id node))
              (list (cons "Back to how it started" (list 'reset (horizon-ui-id node)))))
            (list (cons "Everything here back to how it started" '(reset))))))

(defconst horizon-ui-spot-count 300
  "How many places inside pictures one view can have.")

(defun horizon-ui-spot (context node &rest plist)
  "A name for a place inside a picture of NODE, described by PLIST.
PLIST is as for `horizon-ui-live'.  The name goes into the picture's map of
areas; nil when the view has no room for more."
  (when-let* ((cell (plist-get context :spots))
              (n (length (car cell)))
              ((< n horizon-ui-spot-count)))
    (let ((area (intern (format "horizon-ui-spot-%d" n))))
      (push (cons area (append (list :node (horizon-ui-id node) :spot t) plist)) (car cell))
      area)))

(defun horizon-ui-lit-p (node context sub)
  "Non-nil when the mouse or the keyboard is on the sub-part SUB of NODE."
  (let ((id (horizon-ui-id node)))
    (or (equal (plist-get context :hover) (cons id sub))
        (equal (plist-get context :focus) (cons id sub)))))

(defun horizon-ui-key (key)
  "KEY as the picture of a key."
  (propertize key 'face 'horizon-ui-key))

(defun horizon-ui-focused-p (node context &optional sub)
  "Non-nil when the keyboard is on NODE (and on its sub-part SUB)."
  (let ((focus (plist-get context :focus)))
    (and focus (equal (car focus) (horizon-ui-id node))
         (or (null sub) (equal (cdr focus) sub)))))

;;;; Drawing a node

(defvar horizon-ui-draw-errors 'off
  "When a list: what went wrong while parts were drawn, newest first.")

(defun horizon-ui--mark-part (block node)
  "BLOCK with NODE's name on every piece of text no part inside it has drawn.
So the view knows for any character which part wrote it: what the cursor
or the mouse is on can be asked about, a place or not."
  (let ((id (horizon-ui-id node)))
    (if (null id) block
      (mapcar (lambda (row)
                (if (or (not (stringp row)) (string-empty-p row)) row
                  (let ((row (copy-sequence row)) (at 0) (end (length row)))
                    (while (< at end)
                      (let ((next (next-single-property-change at 'horizon-ui-part row end)))
                        (unless (get-text-property at 'horizon-ui-part row)
                          (put-text-property at next 'horizon-ui-part id row))
                        (setq at next)))
                    row)))
              block))))

(defun horizon-ui-draw (node context)
  "NODE as a block, by its part.  A part that fails draws its failure."
  (let* ((part (horizon-ui-part (horizon-ui-type node)))
         (draw (plist-get part :draw)))
    (cond ((null part)
           (list (propertize (format "[no part: %s]" (horizon-ui-type node)) 'face 'horizon-ui-bad)))
          ((not (horizon-expr--truth (horizon-ui-value node :when context t))) nil)
          ((null draw) nil)
          (t (condition-case err
                 (horizon-ui--mark-part (funcall draw node context) node)
               (error
                (when (listp horizon-ui-draw-errors)
                  (push (format "%s: %s" (horizon-ui-type node) (error-message-string err))
                        horizon-ui-draw-errors))
                (list (propertize (format "[%s: %s]" (horizon-ui-type node)
                                          (error-message-string err))
                                  'face 'horizon-ui-bad))))))))

(defun horizon-ui-draw-children (node context &optional gap)
  "The children of NODE on top of each other, GAP empty lines between."
  (let (block)
    (dolist (child (horizon-ui-children node))
      (when-let* ((drawn (horizon-ui-draw child context)))
        (when (and block gap) (dotimes (_ gap) (push "" block)))
        (dolist (line drawn) (push line block))))
    (nreverse block)))

(defun horizon-ui-narrower (context columns)
  "CONTEXT with COLUMNS fewer to draw in."
  (plist-put (copy-sequence context) :width (max 12 (- (plist-get context :width) columns))))

(provide 'horizon-ui-draw)
;;; horizon-ui-draw.el ends here
