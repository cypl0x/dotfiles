;;; horizon-prompt.el --- Writing a prompt for Horizon -*- lexical-binding: t; -*-
;;
;; Wherever Horizon asks for words that go to the model (a new course,
;; something to read, a question to the tutor, a wish for a lesson), they
;; are read here, the same way everywhere:
;;
;;   C-c '      write it in a buffer of its own; C-c C-c takes it, C-c C-k
;;              throws it away
;;   @          keywords, completed with TAB or C-SPC as you type:
;;     @model:NAME      who answers this, and what is made from it
;;     @effort:LEVEL    how hard it thinks
;;     @file:PATH       a file goes along as material (a PDF as its text);
;;                      a link to a file as Org writes it does the same
;;     @buffer:NAME     a buffer goes along
;;     @region          what is selected where you came from goes along
;;     @lang:LANGUAGE   the language everything is written in
;;     @scope:SIZE      how large a course is to be
;;     @pdf             something to read is set as a PDF
;;   C-c m / e / f      pick a model, an effort, a file
;;   C-r        an earlier prompt;  M-p / M-n  through them
;;   C-c ?      all of this, said
;;
;; A keyword is taken out of the words before they are sent.  What @model
;; and @effort say holds for everything the prompt sets off: the questions
;; before a course, its plan and its lessons (`horizon-author-directives').
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-author)

(defvar horizon-scopes)

(defvar horizon-prompt-history nil "What was asked of Horizon before, newest first.")

(defvar horizon-prompt-said nil
  "What the keywords of the prompt read last said, a plist.
:model, :effort, :scope (names), :lang (a string), :files, :buffers,
:region and :pdf (non-nil: asked for) and :material (the text of all that goes
along, or nil).")

(defcustom horizon-prompt-file-limit 400000
  "How many characters of one file or buffer go along with a prompt at most."
  :type 'integer :group 'horizon)

(defun horizon-prompt--models () (mapcar (lambda (entry) (symbol-name (car entry))) horizon-models))
(defun horizon-prompt--efforts () (delq nil (mapcar (lambda (entry) (and (car entry) (symbol-name (car entry)))) horizon-efforts)))
(defun horizon-prompt--scopes () (mapcar (lambda (entry) (symbol-name (car entry))) (bound-and-true-p horizon-scopes)))
(defun horizon-prompt--buffers ()
  (cl-loop for buffer in (buffer-list)
           unless (or (minibufferp buffer) (string-prefix-p " " (buffer-name buffer)))
           collect (buffer-name buffer)))
(defun horizon-prompt--languages () (list "English" "German" "French" "Spanish" "Italian" "Dutch" "Portuguese" "Japanese"))

(defconst horizon-prompt-keywords
  '(("model" "who answers this, and what is made from it" horizon-prompt--models)
    ("effort" "how hard the model thinks about it" horizon-prompt--efforts)
    ("file" "a file goes along as material, read whole and built on" file)
    ("buffer" "a buffer goes along as material" horizon-prompt--buffers)
    ("region" "what is selected where you came from goes along" nil)
    ("lang" "the language everything is written in" horizon-prompt--languages)
    ("scope" "how large a course is to be" horizon-prompt--scopes)
    ("pdf" "something to read is set as a PDF and opened when it is there" nil))
  "The keywords of a prompt: a name, what it does, and what can follow it.
What follows is a function returning the candidates, `file', or nil when
the word stands alone.")

(defconst horizon-prompt--word
  (concat "\\(?:^\\|[ \t\n]\\)\\(@\\(" (regexp-opt (mapcar #'car horizon-prompt-keywords)) "\\)"
          "\\(?::\\(\"[^\"\n]*\"\\|[^ \t\n]*\\)\\)?\\)\\(?:[ \t\n]\\|\\'\\)")
  "A keyword in a prompt, with its value.")

;;;; What a prompt says

(defun horizon-prompt--one-of (word value names)
  "The symbol of NAMES that VALUE means for the keyword WORD.
VALUE may be a part of the name, if only one name has it."
  (let* ((value (or value ""))
         (hits (or (and (member value names) (list value))
                   (and (not (string-empty-p value))
                        (seq-filter (lambda (name) (string-search value name)) names)))))
    (cond ((null hits) (user-error "@%s:%s: one of %s" word value (string-join names ", ")))
          ;; The first is the newest or the default: \"opus\" means that one.
          (t (intern (car hits))))))

(defun horizon-prompt-parse (text)
  "TEXT without its keywords, and what they said: (WORDS . PLIST).
PLIST as `horizon-prompt-said', without :material.  A word with @ that is
no keyword stays where it is."
  (let ((said nil) (rest text) (start 0))
    ;; A link to a file, as Org writes it, is that file going along.
    (while (string-match "\\[\\[\\(?:file:\\)?\\([~/.][^]\n]*?\\)\\(?:::[^]\n]*\\)?\\]\\(?:\\[\\([^]\n]*\\)\\]\\)?\\]" rest start)
      (let ((file (match-string 1 rest)) (name (match-string 2 rest))
            (from (match-beginning 0)) (to (match-end 0)))
        (if (not (file-readable-p (expand-file-name file))) (setq start to)
          (setq said (plist-put said :files (append (plist-get said :files) (list file))))
          (let ((words (or name (file-name-nondirectory file))))
            (setq rest (concat (substring rest 0 from) words (substring rest to))
                  start (+ from (length words)))))))
    (setq start 0)
    (while (string-match horizon-prompt--word rest start)
      (let* ((word (match-string 2 rest))
             (raw (match-string 3 rest))
             (value (and raw (string-trim raw "\"" "\"")))
             (from (match-beginning 1)) (to (match-end 1)))
        (pcase word
          ("model" (setq said (plist-put said :model (horizon-prompt--one-of word value (horizon-prompt--models)))))
          ("effort" (setq said (plist-put said :effort (horizon-prompt--one-of word value (horizon-prompt--efforts)))))
          ("scope" (setq said (plist-put said :scope (horizon-prompt--one-of word value (horizon-prompt--scopes)))))
          ("lang" (if (and value (not (string-empty-p value))) (setq said (plist-put said :lang value))
                    (user-error "@lang: which language? (@lang:German)")))
          ("file" (if (and value (not (string-empty-p value)))
                      (setq said (plist-put said :files (append (plist-get said :files) (list value))))
                    (user-error "@file: which file? (@file:~/notes/tides.org)")))
          ("buffer" (if (and value (not (string-empty-p value)))
                        (setq said (plist-put said :buffers (append (plist-get said :buffers) (list value))))
                      (user-error "@buffer: which buffer?")))
          ("region" (setq said (plist-put said :region t)))
          ("pdf" (setq said (plist-put said :pdf t))))
        (setq rest (concat (substring rest 0 from) (substring rest to))
              start (max 0 (1- from)))))
    (cons (string-trim (replace-regexp-in-string "[ \t]\\{2,\\}" " " rest)) said)))

(defun horizon-prompt--file-text (file)
  "What is in FILE, as text; a PDF by its words."
  (let ((path (expand-file-name file)))
    (unless (file-readable-p path) (user-error "@file: %s cannot be read" file))
    (when (file-directory-p path) (user-error "@file: %s is a directory" file))
    (with-temp-buffer
      (if (string-match-p "\\.pdf\\'" (downcase path))
          (if (executable-find "pdftotext")
              (unless (zerop (call-process "pdftotext" nil t nil "-layout" path "-"))
                (user-error "@file: %s could not be read as a PDF" file))
            (user-error "@file: pdftotext is needed to read %s" file))
        (insert-file-contents path nil 0 (* 4 horizon-prompt-file-limit)))
      (if (> (buffer-size) horizon-prompt-file-limit)
          (concat (buffer-substring-no-properties 1 (1+ horizon-prompt-file-limit)) "\n[cut off here]")
        (buffer-string)))))

(defun horizon-prompt-material (said &optional region)
  "The text of all that goes along by SAID, a plist of the keywords, or nil.
REGION is what was selected where the prompt was asked for."
  (let (parts)
    (dolist (file (plist-get said :files))
      (push (format "## File %s\n%s" (file-name-nondirectory file) (horizon-prompt--file-text file)) parts))
    (dolist (name (plist-get said :buffers))
      (let ((buffer (or (get-buffer name) (user-error "@buffer: no buffer named %s" name))))
        (push (format "## Buffer %s\n%s" name
                      (with-current-buffer buffer
                        (save-restriction
                          (widen)
                          (buffer-substring-no-properties
                           (point-min) (min (point-max) (+ (point-min) horizon-prompt-file-limit))))))
              parts)))
    (when (plist-get said :region)
      (unless (and region (not (string-blank-p region))) (user-error "@region: nothing is selected"))
      (push (concat "## What was selected\n" region) parts))
    (and parts (string-join (nreverse parts) "\n\n"))))

;;;; Completing

(defun horizon-prompt-capf ()
  "Complete a keyword of the prompt, or what follows it."
  (cond
   ((looking-back "@\\([a-z]+\\):\\(\"?\\)\\([^ \t\n\"]*\\)" (line-beginning-position))
    (let* ((entry (assoc (match-string 1) horizon-prompt-keywords))
           (start (match-beginning 3))
           (source (nth 2 entry)))
      (cond ((eq source 'file) (list start (point) #'completion-file-name-table :exclusive 'no))
            ((functionp source) (list start (point) (funcall source) :exclusive 'no)))))
   ((looking-back "\\(?:^\\|[ \t\n]\\)@\\([a-z]*\\)" (line-beginning-position))
    (list (match-beginning 1) (point) (mapcar #'car horizon-prompt-keywords)
          :exclusive 'no
          :annotation-function (lambda (word) (concat "   " (nth 1 (assoc word horizon-prompt-keywords))))
          :exit-function (lambda (word status)
                           (when (and (eq status 'finished) (nth 2 (assoc word horizon-prompt-keywords)))
                             (insert ":")
                             ;; What can follow the colon is offered at once,
                             ;; when the popup of the keyword has gone.
                             (when (bound-and-true-p corfu-mode)
                               (let ((buffer (current-buffer)))
                                 (run-at-time 0 nil (lambda ()
                                                      (when (and (buffer-live-p buffer) (eq buffer (current-buffer))
                                                                 (horizon-prompt-capf))
                                                        (completion-at-point))))))))))))

(defvar horizon-prompt-setup-hook nil
  "Run where a prompt is written, in the minibuffer and in its buffer.
The place to turn on a popup for completions, such as corfu.")

(defun horizon-prompt--offer ()
  "Offer the keywords once an @ is typed, and the values after its colon.
Only where completions are shown in a popup beside the text (corfu); the
list in a window of its own would be in the way while one writes."
  (when (and (bound-and-true-p corfu-mode)
             (memq last-command-event '(?@ ?:))
             (horizon-prompt-capf))
    (completion-at-point)))

(defun horizon-prompt--set-up ()
  "Make the buffer at hand one in which a prompt is written."
  (add-hook 'completion-at-point-functions #'horizon-prompt-capf nil t)
  (add-hook 'post-command-hook #'horizon-prompt--light nil t)
  (add-hook 'post-self-insert-hook #'horizon-prompt--offer nil t)
  (run-hooks 'horizon-prompt-setup-hook))

(defun horizon-prompt--put (word)
  "Put WORD, a keyword with its value, at the end of what is written."
  (save-excursion
    (goto-char (point-max))
    (unless (or (= (point) (minibuffer-prompt-end)) (memq (char-before) '(?\s ?\n))) (insert " "))
    (insert word " ")))

(defun horizon-prompt-pick-model ()
  "Pick who answers the prompt being written."
  (interactive)
  (let* ((enable-recursive-minibuffers t)
         (names (mapcar (lambda (entry) (cons (format "%s  (%s)" (nth 1 entry) (car entry)) (car entry))) horizon-models))
         (choice (completing-read "Model for this: " names nil t)))
    (horizon-prompt--put (format "@model:%s" (cdr (assoc choice names))))))

(defun horizon-prompt-pick-effort ()
  "Pick how hard the model thinks about the prompt being written."
  (interactive)
  (let ((enable-recursive-minibuffers t))
    (horizon-prompt--put (concat "@effort:" (completing-read "How hard it thinks: " (horizon-prompt--efforts) nil t)))))

(defun horizon-prompt-pick-file ()
  "Pick a file that goes along with the prompt being written."
  (interactive)
  (let* ((enable-recursive-minibuffers t)
         (file (abbreviate-file-name (read-file-name "File that goes along: " nil nil t))))
    (horizon-prompt--put (if (string-match-p "[ \t]" file) (format "@file:\"%s\"" file) (concat "@file:" file)))))

(defun horizon-prompt-pick-earlier ()
  "Put an earlier prompt in place of what is written."
  (interactive)
  (unless horizon-prompt-history (user-error "Nothing was asked before"))
  (let* ((enable-recursive-minibuffers t)
         (earlier (completing-read "Earlier: " horizon-prompt-history nil t)))
    (delete-region (if (minibufferp) (minibuffer-prompt-end) (point-min)) (point-max))
    (insert earlier)))

(defun horizon-prompt-help ()
  "Say what a prompt can hold and do."
  (interactive)
  (let ((message-log-max nil))
    (message "%s"
             (concat
              (mapconcat (lambda (entry)
                           (format "@%s%s   %s" (car entry) (if (nth 2 entry) ":…" "") (nth 1 entry)))
                         horizon-prompt-keywords "\n")
              "\nTAB completes   C-c ' a buffer of its own   C-c m model   C-c e effort   C-c f file   C-r earlier"))))

;;;; Showing what is a keyword

(declare-function horizon-indicator-count "horizon-indicator" (number))

(defvar horizon-prompt--region nil
  "What was selected where the prompt being written was asked for, or nil.")

(defvar horizon-prompt--sizes (make-hash-table :test #'equal)
  "How many characters of a file go along: its name to (TIME . CHARACTERS).")

(defun horizon-prompt--file-size (file)
  "How many characters of FILE go along, or nil if it cannot be read.
A PDF is read once to know, and again only when it changed."
  (let* ((path (expand-file-name file)) (attributes (file-attributes path)))
    (when (and attributes (file-readable-p path) (not (file-directory-p path)))
      (if (not (string-match-p "\\.pdf\\'" (downcase path)))
          (min (file-attribute-size attributes) horizon-prompt-file-limit)
        (let ((known (gethash path horizon-prompt--sizes))
              (time (file-attribute-modification-time attributes)))
          (if (equal (car known) time) (cdr known)
            (let ((size (ignore-errors (length (horizon-prompt--file-text path)))))
              (puthash path (cons time size) horizon-prompt--sizes)
              size)))))))

(defun horizon-prompt-footprint (text &optional region)
  "Of what the prompt TEXT is made before it is sent, in characters: a plist.
:words is what was written without its keywords, :files, :buffers and
:region what goes along by them (REGION is what was selected), :about what
the learner said about themselves, which goes with every request, and
:tokens about how many tokens all of it is.  What Horizon tells the model
about the work comes on top and is not in it: that depends on the work."
  (pcase-let* ((`(,words . ,said) (condition-case nil (horizon-prompt-parse text)
                                    ;; A keyword that is being written: all of it is words still.
                                    (user-error (list text))))
               (files (apply #'+ (mapcar (lambda (file) (or (horizon-prompt--file-size file) 0)) (plist-get said :files))))
               (buffers (apply #'+ (mapcar (lambda (name)
                                             (if-let* ((buffer (get-buffer name)))
                                                 (min (buffer-size buffer) horizon-prompt-file-limit)
                                               0))
                                           (plist-get said :buffers))))
               (region (if (plist-get said :region) (length region) 0))
               (about (length (horizon-about-text))))
    (list :words (length words) :files files :buffers buffers :region region :about about
          :count (+ (length (plist-get said :files)) (length (plist-get said :buffers)) (if (> region 0) 1 0))
          :tokens (horizon-author-tokens (+ (length words) files buffers region about)))))

(defun horizon-prompt-footprint-words (footprint)
  "FOOTPRINT of `horizon-prompt-footprint' in a few words.
Nil while nothing is written."
  (require 'horizon-indicator)
  (let ((along (+ (plist-get footprint :files) (plist-get footprint :buffers) (plist-get footprint :region))))
    (when (> (+ (plist-get footprint :words) along) 0)
      (concat (format "≈ %s tokens" (horizon-indicator-count (plist-get footprint :tokens)))
              (when (or (> along 0) (> (plist-get footprint :about) 0))
                (concat ": "
                        (string-join
                         (delq nil
                               (list (format "your words %s" (horizon-indicator-count (horizon-author-tokens (plist-get footprint :words))))
                                     (and (> along 0)
                                          (format "what goes along %s" (horizon-indicator-count (horizon-author-tokens along))))
                                     (and (> (plist-get footprint :about) 0)
                                          (format "about you %s" (horizon-indicator-count (horizon-author-tokens (plist-get footprint :about)))))))
                         ", ")))))))

(defun horizon-prompt--footprint-here ()
  "The footprint of what is written in this buffer or minibuffer, in words."
  (horizon-prompt-footprint-words
   (horizon-prompt-footprint
    (buffer-substring-no-properties (if (minibufferp) (minibuffer-prompt-end) (point-min)) (point-max))
    horizon-prompt--region)))

(defun horizon-prompt--light ()
  "Mark the keywords in what is written; while it is empty, say what can be done.
Once something is written, say at its end how much goes to the model."
  (remove-overlays (point-min) (point-max) 'horizon-prompt t)
  (let ((from (if (minibufferp) (minibuffer-prompt-end) (point-min))))
    (save-excursion
      (goto-char from)
      (while (re-search-forward horizon-prompt--word nil t)
        (let ((overlay (make-overlay (match-beginning 1) (match-end 1))))
          (overlay-put overlay 'horizon-prompt t)
          (overlay-put overlay 'face 'font-lock-keyword-face))
        ;; The blank after it may begin the next one.
        (goto-char (match-end 1))))
    (when (minibufferp)
      (let ((overlay (make-overlay (point-max) (point-max)))
            (words (if (= from (point-max))
                       "  @ model, effort, file…   C-c ' a buffer of its own   C-c ? all of it"
                     (when-let* ((footprint (ignore-errors (horizon-prompt--footprint-here))))
                       (concat "    " footprint)))))
        (overlay-put overlay 'horizon-prompt t)
        (when words
          (overlay-put overlay 'after-string (propertize words 'face 'shadow 'cursor t)))))))

;;;; Reading in the minibuffer, or in a buffer

(defvar horizon-prompt--to-buffer nil "What was written when C-c \\=' asked for a buffer; else nil.")

(defun horizon-prompt-to-buffer ()
  "Go on writing the prompt in a buffer of its own."
  (interactive)
  (setq horizon-prompt--to-buffer (minibuffer-contents-no-properties))
  (exit-minibuffer))

(defvar horizon-prompt-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c m") #'horizon-prompt-pick-model)
    (define-key map (kbd "C-c e") #'horizon-prompt-pick-effort)
    (define-key map (kbd "C-c f") #'horizon-prompt-pick-file)
    (define-key map (kbd "C-c ?") #'horizon-prompt-help)
    (define-key map (kbd "C-r") #'horizon-prompt-pick-earlier)
    (define-key map (kbd "C-SPC") #'completion-at-point)
    map)
  "Keys of a prompt, in the minibuffer and in its buffer alike.")

(defvar horizon-prompt-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap horizon-prompt-map minibuffer-local-map))
    (define-key map (kbd "C-c '") #'horizon-prompt-to-buffer)
    (define-key map (kbd "RET") #'horizon-prompt-send)
    (define-key map (kbd "TAB") #'completion-at-point)
    map)
  "Keys while a prompt is written in the minibuffer.")

(defvar-local horizon-prompt--taken nil "Non-nil once the prompt in this buffer was taken.")
(defvar-local horizon-prompt--at -1 "Which earlier prompt this buffer shows; -1: its own words.")

(defun horizon-prompt--check (words)
  "Say what is wrong with a keyword in WORDS, by an error; else return nil.
So that a slip is mended where it was written, not after it is gone."
  (horizon-prompt-material (cdr (horizon-prompt-parse words)) "-")
  nil)

(defun horizon-prompt-send ()
  "Take what is written in the minibuffer as the prompt."
  (interactive)
  (horizon-prompt--check (minibuffer-contents-no-properties))
  (exit-minibuffer))

(defun horizon-prompt-take ()
  "Take what is written here as the prompt."
  (interactive)
  (horizon-prompt--check (buffer-substring-no-properties (point-min) (point-max)))
  (setq horizon-prompt--taken t)
  (exit-recursive-edit))

(defun horizon-prompt-drop ()
  "Throw away what is written here; nothing is asked."
  (interactive)
  (let ((words (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
    ;; Not lost: it can be had again with C-r.
    (unless (string-empty-p words) (add-to-history 'horizon-prompt-history words)))
  (abort-recursive-edit))

(defun horizon-prompt-earlier (n)
  "Show the Nth earlier prompt in place of what is written."
  (interactive "p")
  (let ((at (+ horizon-prompt--at n)))
    (cond ((>= at (length horizon-prompt-history)) (user-error "No earlier prompt"))
          ((< at -1) (user-error "No later prompt"))
          (t (setq horizon-prompt--at at)
             (erase-buffer)
             (when (>= at 0) (insert (nth at horizon-prompt-history)))))))

(defun horizon-prompt-later (n)
  "Show the Nth later prompt in place of what is written."
  (interactive "p")
  (horizon-prompt-earlier (- n)))

(defvar horizon-prompt-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map (make-composed-keymap horizon-prompt-map text-mode-map))
    (define-key map (kbd "C-c C-c") #'horizon-prompt-take)
    (define-key map (kbd "C-c C-k") #'horizon-prompt-drop)
    (define-key map (kbd "M-p") #'horizon-prompt-earlier)
    (define-key map (kbd "M-n") #'horizon-prompt-later)
    map))

(defun horizon-prompt--button (label command)
  "LABEL as something to click on in the header, doing COMMAND."
  (propertize label 'face 'mode-line-emphasis 'mouse-face 'highlight 'pointer 'hand
              'help-echo (documentation command)
              'local-map (let ((map (make-sparse-keymap)))
                           (define-key map [header-line mouse-1] command)
                           map)))

(define-derived-mode horizon-prompt-mode text-mode "Prompt"
  "Writing a prompt for Horizon in a buffer of its own.
\\{horizon-prompt-mode-map}"
  (horizon-prompt--set-up)
  (visual-line-mode 1))

(defun horizon-prompt--in-buffer (prompt words)
  "Have WORDS written on in a buffer of its own; PROMPT says what for.
Returns what was written, when it is taken."
  (let ((buffer (generate-new-buffer "*horizon prompt*"))
        (windows (current-window-configuration)))
    (unwind-protect
        (progn
          (pop-to-buffer buffer '((display-buffer-below-selected) (window-height . 12)))
          (horizon-prompt-mode)
          (insert words)
          (setq header-line-format
                (list " " (string-trim-right prompt "[: ]+") "   "
                      (horizon-prompt--button "C-c C-c take it" #'horizon-prompt-take) "   "
                      (horizon-prompt--button "C-c C-k throw away" #'horizon-prompt-drop) "   "
                      (horizon-prompt--button "C-c m model" #'horizon-prompt-pick-model) "   "
                      (horizon-prompt--button "C-c f file" #'horizon-prompt-pick-file) "   "
                      (horizon-prompt--button "C-c ? all of it" #'horizon-prompt-help)
                      ;; How much goes to the model, as it is written.
                      '(:eval (when-let* ((footprint (ignore-errors (horizon-prompt--footprint-here))))
                                ;; The sum here, where room is short; the parts when the mouse is on it.
                                (concat "   " (propertize (car (split-string footprint ":")) 'face 'shadow
                                                          'help-echo (concat footprint ".  What Horizon tells the model about the work comes on top.")))))))
          (when (bound-and-true-p evil-local-mode) (ignore-errors (evil-insert-state)))
          (recursive-edit)
          (and (buffer-local-value 'horizon-prompt--taken buffer)
               (with-current-buffer buffer
                 (string-trim (buffer-substring-no-properties (point-min) (point-max))))))
      (when (buffer-live-p buffer) (kill-buffer buffer))
      (set-window-configuration windows))))

(declare-function evil-insert-state "evil-states")

(defun horizon-prompt--over ()
  "The command the prompt was read for is done: its keywords hold no longer."
  (remove-hook 'post-command-hook #'horizon-prompt--over)
  (setq horizon-author-directives nil))

;;;###autoload
(defun horizon-prompt-read (prompt &optional initial apart)
  "Read words for the model with PROMPT, beginning with INITIAL.
Returns them without their keywords; what those said is in
`horizon-prompt-said', and @model and @effort hold for what the command at
hand sends, and for what that sets off.  What goes along (files, buffers,
the region) is put under the words, unless APART is non-nil: then it is
only in `horizon-prompt-said' as :material, for a caller that hands it on
by itself."
  (let* ((region (and (use-region-p) (buffer-substring-no-properties (region-beginning) (region-end))))
         (horizon-prompt--region region)
         (written
          ;; Without a keyboard (a test, a script) the words are simply read.
          (if noninteractive (read-string prompt initial)
            (let ((enable-recursive-minibuffers t))
            (setq horizon-prompt--to-buffer nil)
            (minibuffer-with-setup-hook
                (lambda ()
                  (horizon-prompt--set-up)
                  (horizon-prompt--light))
              (read-from-minibuffer prompt initial horizon-prompt-minibuffer-map nil 'horizon-prompt-history)))))
         (written (if horizon-prompt--to-buffer
                      (prog1 (or (horizon-prompt--in-buffer prompt horizon-prompt--to-buffer) "")
                        (setq horizon-prompt--to-buffer nil))
                    written)))
    (unless (string-blank-p written) (add-to-history 'horizon-prompt-history written))
    (pcase-let* ((`(,words . ,said) (horizon-prompt-parse written))
                 (material (horizon-prompt-material said region)))
      (when material (setq said (plist-put said :material material)))
      (setq horizon-prompt-said said)
      (when (or (plist-get said :model) (plist-get said :effort))
        (setq horizon-author-directives
              (append (and (plist-get said :model) (list :model (plist-get said :model)))
                      (and (plist-get said :effort) (list :effort (plist-get said :effort)))))
        (add-hook 'post-command-hook #'horizon-prompt--over))
      (concat words
              (and (plist-get said :lang) (not (string-blank-p words))
                   (format "\n\nWrite everything in %s." (plist-get said :lang)))
              ;; Marked, so that what a request is made of can be told.
              (and material (not apart)
                   (concat "\n\n# What goes along\n" (propertize material 'horizon-part 'material)))))))

(provide 'horizon-prompt)
;;; horizon-prompt.el ends here
