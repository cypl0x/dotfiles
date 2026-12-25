;;; lisp/+claude-md.el --- CLAUDE.md analytics: is the file earning its place? -*- lexical-binding: t; -*-
;;
;; An instruction file is sent with every request, so every line of it
;; should be doing something.  This looks at one (the buffer you are in, a
;; project's CLAUDE.md, or the global ~/.claude/CLAUDE.md) beside what
;; really happened in your sessions, and says, grounded in those logs:
;;
;;   - a mark out of 100 in five parts, and how it moved since the last look;
;;   - what to change, most worth it first, each with its evidence, a diff
;;     and one key to apply it (to the file itself or to another of the chain);
;;   - what the file weighs, alone and with the files loaded beside it;
;;   - every rule: its age, how often its subject came up, and, where it
;;     names a command, how often that ran before the rule and since;
;;   - what you keep telling the model that no file says;
;;   - how the model worked here, and where the figures are heading.
;;
;; The figures come from +claude-md-data.el, in a batch Emacs of its own
;; (reading the logs takes seconds, and this Emacs is not held up).  A model
;; is asked only on your key: R for a review of the file against the
;; evidence, ? to ask an agent that may read the logs and this Emacs itself.
;;
;; SPC o l C or M-x +claude-md/analytics   (C-u: choose the file)
;;
;;   RET  on a suggestion: its diff; on a rule: go to it in the file
;;   A    apply the suggestion at point (C-u A: to another file of the chain)
;;   x    dismiss it (U brings all dismissed ones back)
;;   n p  next, previous suggestion        TAB  next section
;;   R    review by a model, added to the suggestions (marked ✦)
;;   a    ask an agent about all this; it may use its tools
;;   ?    every key (the keys all analytics pages share: +analytics.el)
;;   s    sessions of this project / of all projects
;;   f    another file             e  the findings as an Org buffer
;;   gr   again                    q  close
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)

(unless (featurep '+claude-md-data)
  (load (expand-file-name "+claude-md-data"
                          (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name)))
        nil t))

(declare-function familiar-request "ext:familiar" (prompt &rest args))
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(declare-function projectile-project-root "ext:projectile" (&optional dir))
(declare-function diff-no-select "diff" (old new &optional switches no-async buf))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function set-popup-rule! "ext:doom" (predicate &rest plist))
(declare-function evil-define-key* "ext:evil-core" (state keymap key def &rest bindings))
(declare-function org-table-align "org-table" ())
(declare-function org-table-map-tables "org-table" (f &optional quietly))
(defvar doom-data-dir)
(defvar doom-user-dir)
;; The data library's, for the compiler (it is loaded above, not required).
(defvar +claude-md-global-file)
(defvar +claude-md-line-budget)
(defvar +claude-md-char-limit)
(defvar +claude-md-quiet-days)
(defvar +claude-md-cache-directory)
(defvar +claude-md-log-directory)
(declare-function +claude-md-chain "+claude-md-data" (root))
(declare-function +claude-md-sources-of "+claude-md-data" (file))
(declare-function +claude-md-suggestions "+claude-md-data" (result))
(declare-function +claude-md-trend "+claude-md-data" (values))
(declare-function +claude-md--iso "+claude-md-data" (time))
(declare-function +claude-md--time "+claude-md-data" (iso))
(declare-function +claude-md--slug "+claude-md-data" (directory))

;;;; Options and state

(defvar +claude-md-state-file
  (expand-file-name "claude-md-state.eld"
                    (or (bound-and-true-p doom-data-dir) user-emacs-directory))
  "Marks of earlier looks and the suggestions you dismissed or applied.")

(defvar +claude-md-review-task 'review
  "familiar's task (and so its tier) for the review by a model.")

(defvar +claude-md-buffer-name "*CLAUDE.md analytics*")

(defvar +claude-md-data-library
  (expand-file-name "+claude-md-data.el"
                    (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name
                                             default-directory)))
  "The file the batch Emacs loads.")

(defconst +claude-md--settings
  '(+claude-md-log-directory +claude-md-cache-directory +claude-md-global-file
    +claude-md-sources +claude-md-line-budget +claude-md-char-limit +claude-md-chars-per-token
    +claude-md-quiet-days +claude-md-checks +claude-md-ignored-entrypoints
    +claude-md-ignored-directories)
  "The options the batch Emacs is told.")

(defvar-local +claude-md--target nil
  "What is analysed: a plist of :file, :buffer (when it has one), :root
\(the project whose sessions count, nil: all) and :label.")
(defvar-local +claude-md--result nil "The figures, as `+claude-md-analyse' returns them.")
(defvar-local +claude-md--model-suggestions nil "What the review by a model added.")
(defvar-local +claude-md--process nil)
(defvar-local +claude-md--note nil "A line under the title: what is going on.")

(defun +claude-md--state ()
  "The state file's plist: :history, :dismissed, :applied."
  (or (and (file-readable-p +claude-md-state-file)
           (ignore-errors (with-temp-buffer
                            (insert-file-contents +claude-md-state-file)
                            (read (current-buffer)))))
      (list :history nil :dismissed nil :applied nil)))

(defun +claude-md--state-put (key value)
  "Set KEY of the state file to VALUE."
  (let ((state (plist-put (+claude-md--state) key value))
        (print-length nil) (print-level nil))
    (make-directory (file-name-directory +claude-md-state-file) t)
    (with-temp-file +claude-md-state-file (prin1 state (current-buffer)))))

(defun +claude-md--remember-mark (file score)
  "Keep FILE's SCORE of today; one mark per day, the last 120."
  (let* ((state (+claude-md--state))
         (history (plist-get state :history))
         (cell (assoc file history))
         (day (format-time-string "%F"))
         (marks (cons (cons day (plist-get score :total))
                      (seq-remove (lambda (m) (equal (car m) day)) (cdr cell)))))
    (+claude-md--state-put
     :history (cons (cons file (seq-take marks 120))
                    (seq-remove (lambda (c) (equal (car c) file)) history)))))

(defun +claude-md--marks (file)
  "FILE's earlier marks: list of (DAY . TOTAL), newest first."
  (cdr (assoc file (plist-get (+claude-md--state) :history))))

;;;; What is analysed

(defun +claude-md--instruction-buffer-p (&optional buffer)
  "Non-nil when BUFFER (default: this one) holds an instruction file."
  (with-current-buffer (or buffer (current-buffer))
    (let ((case-fold-search nil))
      (or (string-match-p "\\`\\(CLAUDE\\(\\.[a-z]+\\)?\\|AGENTS\\)\\.md\\(<.*>\\)?\\'" (buffer-name))
          (and buffer-file-name
               (string-match-p "/\\(CLAUDE\\(\\.[a-z]+\\)?\\.md\\|AGENTS\\.md\\|\\.claude/rules/[^/]+\\.md\\)\\'"
                               buffer-file-name))))))

(defun +claude-md--project-root (&optional dir)
  "The project of DIR (default: here), or DIR itself."
  (let ((default-directory (or dir default-directory)))
    (file-name-as-directory
     (expand-file-name
      (or (and (fboundp 'projectile-project-root) (ignore-errors (projectile-project-root)))
          (locate-dominating-file default-directory ".git")
          default-directory)))))

(defun +claude-md--target-of-file (file)
  "The target for FILE."
  (let* ((file (expand-file-name file))
         ;; Visited through its link (home-manager deploys the global file as
         ;; one into the store), it is the global file all the same.
         (global (or (equal file (expand-file-name +claude-md-global-file))
                     (and (file-exists-p file) (file-exists-p +claude-md-global-file)
                          (equal (file-truename file) (file-truename +claude-md-global-file)))))
         (file (if global (expand-file-name +claude-md-global-file) file))
         (dir (file-name-directory file))
         (root (cond (global nil)
                     ((string-match "\\`\\(.*/\\)\\.claude/\\(rules/\\)?\\'" dir) (match-string 1 dir))
                     (t dir))))
    (list :file file :buffer (or (get-file-buffer file) (find-buffer-visiting file)) :root root
          :label (if global "the global file" (abbreviate-file-name file)))))

(defun +claude-md--target-of-buffer (buffer)
  "The target for BUFFER, which need not visit a file."
  (with-current-buffer buffer
    (if buffer-file-name
        (plist-put (+claude-md--target-of-file buffer-file-name) :buffer buffer)
      (let ((root (+claude-md--project-root)))
        (list :file (expand-file-name (buffer-name) root) :buffer buffer :root root
              :label (format "buffer %s (no file)" (buffer-name)))))))

(defun +claude-md--read-target ()
  "Ask which instruction file to look at."
  (let* ((root (+claude-md--project-root))
         (choices
          (append
           ;; A buffer of text can be an instruction file or a draft of
           ;; one; a page of figures or a listing cannot.
           (and (or buffer-file-name (not (derived-mode-p 'special-mode 'dired-mode 'comint-mode)))
                (list (cons (format "This buffer: %s" (buffer-name)) (current-buffer))))
           (list (cons (format "Global: %s" (abbreviate-file-name +claude-md-global-file))
                       +claude-md-global-file))
           (mapcar (lambda (c) (cons (format "%s: %s" (capitalize (nth 0 c)) (abbreviate-file-name (nth 1 c)))
                                     (nth 1 c)))
                   (seq-remove (lambda (c) (member (nth 0 c) '("global" "memory index")))
                               (+claude-md-chain root)))))
         (choice (cdr (assoc (completing-read "Instruction file: " choices nil t) choices))))
    (if (bufferp choice) (+claude-md--target-of-buffer choice) (+claude-md--target-of-file choice))))

(defun +claude-md--target-text (target)
  "TARGET's content: its buffer's, unsaved edits and all, else the file's."
  (let ((buffer (or (and (buffer-live-p (plist-get target :buffer)) (plist-get target :buffer))
                    (get-file-buffer (plist-get target :file)))))
    (cond (buffer (with-current-buffer buffer
                    (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
          ((file-readable-p (plist-get target :file))
           (with-temp-buffer (insert-file-contents (plist-get target :file)) (buffer-string)))
          (t (user-error "Nothing to read at %s" (plist-get target :file))))))

;;;; Running the analysis

(defun +claude-md--run ()
  "Start the analysis for this buffer's target; draw when it is done."
  (when (process-live-p +claude-md--process) (delete-process +claude-md--process))
  (let* ((target +claude-md--target)
         (buffer (current-buffer))
         (text-file (make-temp-file "claude-md-" nil ".md"))
         (out (make-temp-file "claude-md-" nil ".eld"))
         (log (generate-new-buffer " *claude-md-analysis*"))
         (settings (let ((print-length nil) (print-level nil))
                     (prin1-to-string
                      `(setq ,@(mapcan (lambda (s) (list s (list 'quote (symbol-value s))))
                                       (copy-sequence +claude-md--settings)))))))
    (let ((coding-system-for-write 'utf-8))
      (write-region (+claude-md--target-text target) nil text-file nil 'silent))
    (setq +claude-md--note "Reading the session logs…")
    (+claude-md--render)
    (setq +claude-md--process
          (make-process
           :name "claude-md-analysis" :buffer log :noquery t
           :command (list (expand-file-name invocation-name invocation-directory)
                          "--batch" "-Q" "-l" +claude-md-data-library "--eval" settings
                          "-f" "+claude-md-data-batch"
                          (plist-get target :file) text-file (or (plist-get target :root) "") out)
           :sentinel
           (lambda (proc _event)
             (unless (process-live-p proc)
               (let ((ok (and (eq 0 (process-exit-status proc)) (file-readable-p out)))
                     (tail (and (buffer-live-p log)
                                (with-current-buffer log
                                  (buffer-substring-no-properties
                                   (max (point-min) (- (point-max) 400)) (point-max))))))
                 (when (buffer-live-p buffer)
                   (with-current-buffer buffer
                     (if (not ok)
                         (setq +claude-md--note
                               (format "The analysis failed: %s"
                                       (string-trim (or tail "no output"))))
                       (setq +claude-md--result
                             (with-temp-buffer (insert-file-contents out) (read (current-buffer)))
                             +claude-md--note nil)
                       (+claude-md--remember-mark (plist-get target :file)
                                                  (plist-get +claude-md--result :score)))
                     (let ((point (point)) (window (get-buffer-window buffer)))
                       (+claude-md--render)
                       (goto-char (min point (point-max)))
                       (when window (set-window-point window (point))))))
                 (ignore-errors (delete-file text-file))
                 (ignore-errors (delete-file out))
                 (when (buffer-live-p log) (kill-buffer log)))))))))

;;;; Drawing: tools

(defun +claude-md--graphic-p ()
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun +claude-md--width ()
  "Width of a chart in pixels."
  (let ((window (get-buffer-window (current-buffer))))
    (min 860 (max 460 (- (if window (window-body-width window t) 760) 40)))))

(defun +claude-md--colors ()
  "The theme's colours for the charts."
  (cl-flet ((fg (face fallback)
              (let ((c (face-attribute face :foreground nil t)))
                (if (and (stringp c) (not (string-prefix-p "unspecified" c))) c fallback))))
    (list :fg (fg 'default "#cccccc")
          :dim (fg 'shadow "#777777")
          :good (fg 'success "#98be65")
          :warn (fg 'warning "#ecbe7b")
          :bad (fg 'error "#ff6c6b")
          :accent (fg 'font-lock-keyword-face "#51afef")
          :other (fg 'font-lock-constant-face "#a9a1e1")
          :family (let ((f (face-attribute 'default :family nil t))) (if (stringp f) f "monospace")))))

(defun +claude-md--mark-color (value colors)
  (plist-get colors (cond ((>= value 80) :good) ((>= value 55) :warn) (t :bad))))

(defun +claude-md--svg-text (svg colors text x y &rest args)
  ;; Each attribute once: librsvg refuses an element that has one twice.
  (apply #'svg-text svg text :x x :y y
         (append args
                 (list :font-family (plist-get colors :family))
                 (unless (plist-member args :font-size) (list :font-size 11))
                 (unless (plist-member args :fill) (list :fill (plist-get colors :fg))))))

(defun +claude-md--insert-svg (svg alt)
  (insert "  ")
  (insert-image (svg-image svg :ascent 'center) alt)
  (insert "\n"))

(defun +claude-md--heading (title &optional sub)
  (insert "\n" (propertize title 'face '(:inherit bold :height 1.25) '+claude-md-heading t)
          (if sub (propertize (concat "   " sub) 'face 'shadow) "")
          "\n\n"))

(defun +claude-md--bar (fraction width &optional face)
  (let* ((eighths (round (* 8 width (max 0.0 (min 1.0 fraction)))))
         (full (/ eighths 8)) (part (% eighths 8)))
    (propertize (concat (make-string full ?█)
                        (if (> part 0) (string (aref " ▏▎▍▌▋▊▉" part)) "")
                        (make-string (max 0 (- width full (if (> part 0) 1 0))) ?\s))
                'face (or face 'success))))

(defun +claude-md--spark (values)
  (if (null values) ""
    (let ((mx (apply #'max 1e-9 values)))
      (mapconcat (lambda (v) (if (<= v 0) "▁"
                               (string (aref "▂▃▄▅▆▇█" (min 6 (floor (* 6.99 (/ (float v) mx))))))))
                 values ""))))

(defun +claude-md--k (n)
  (cond ((>= n 1e6) (format "%.1fM" (/ n 1e6)))
        ((>= n 1e4) (format "%.0fk" (/ n 1e3)))
        ((>= n 1e3) (format "%.1fk" (/ n 1e3)))
        (t (format "%d" n))))

(defun +claude-md--day (iso) (if iso (substring iso 0 10) "never"))

(defun +claude-md--age (time now)
  "How long ago TIME (a float) was, seen from NOW."
  (if (null time) "?"
    (let ((days (/ (- now time) 86400.0)))
      (cond ((< days 1) (format "%dh" (max 1 (round (* 24 days)))))
            ((< days 60) (format "%dd" (round days)))
            (t (format "%dmo" (round (/ days 30.44))))))))

(defun +claude-md--days-between (first last)
  "Every day from FIRST to LAST (ISO strings): list of \"YYYY-MM-DD\"."
  (let* ((start (float-time (date-to-time (concat (substring first 0 10) "T12:00:00Z"))))
         (end (float-time (date-to-time (concat (substring last 0 10) "T12:00:00Z"))))
         out)
    (while (<= start (+ end 1))
      (push (format-time-string "%F" start t) out)
      (setq start (+ start 86400)))
    (nreverse out)))

;;;; Drawing: the parts

(defconst +claude-md--mark-names
  '((:adherence "Adherence" "rules with a check that were not broken in the last 30 days")
    (:coverage "Coverage" "of what you told the model for good, how much a file says")
    (:relevance "Relevance" "rules whose subject came up lately")
    (:clarity "Clarity" "rules without vague words, shouting or great length")
    (:economy "Economy" "lines against the 200 Claude Code recommends for one file")))

(defun +claude-md--insert-score (result)
  (let* ((score (plist-get result :score))
         (total (plist-get score :total))
         (marks (+claude-md--marks (plist-get result :file)))
         (before (cdr (seq-find (lambda (m) (not (equal (car m) (format-time-string "%F")))) marks))))
    (if (not (+claude-md--graphic-p))
        (progn
          (insert (format "  %s of 100\n" (propertize (format "%.0f" total) 'face '(:inherit bold :height 1.6))))
          (dolist (m +claude-md--mark-names)
            (insert (format "  %-10s %s %3.0f\n" (nth 1 m)
                            (+claude-md--bar (/ (plist-get score (car m)) 100.0) 24)
                            (plist-get score (car m))))))
      (let* ((colors (+claude-md--colors))
             (w (+claude-md--width)) (h 150)
             (svg (svg-create w h))
             (cx 100) (cy 110) (r 78)
             (theta (* float-pi (- 1 (/ total 100.0)))))
        ;; The dial: a half circle, filled as far as the mark goes.
        (svg-node svg 'path :d (format "M %d %d A %d %d 0 0 1 %d %d" (- cx r) cy r r (+ cx r) cy)
                  :stroke (plist-get colors :dim) :stroke-opacity 0.3 :stroke-width 14
                  :fill "none" :stroke-linecap "round")
        (when (> total 0.5)
          (svg-node svg 'path
                    :d (format "M %d %d A %d %d 0 0 1 %.1f %.1f" (- cx r) cy r r
                               (+ cx (* r (cos theta))) (- cy (* r (sin theta))))
                    :stroke (+claude-md--mark-color total colors) :stroke-width 14
                    :fill "none" :stroke-linecap "round"))
        (+claude-md--svg-text svg colors (format "%.0f" total) cx (- cy 12)
                              :font-size 40 :font-weight "bold" :text-anchor "middle")
        (+claude-md--svg-text svg colors "of 100" cx (+ cy 8) :text-anchor "middle"
                              :fill (plist-get colors :dim))
        (when before
          (let ((delta (- total before)))
            (+claude-md--svg-text
             svg colors (format "%s%.0f since the last look" (if (>= delta 0) "+" "−") (abs delta))
             cx (+ cy 28) :text-anchor "middle"
             :fill (plist-get colors (cond ((> delta 0.5) :good) ((< delta -0.5) :bad) (t :dim))))))
        ;; The five parts.
        ;; Label, bar, figure, and room for what the mark counts (ten-pixel
        ;; type: about sixty characters).
        (let ((x 230) (y 26) (bar (max 90 (- w 230 84 38 370))))
          (dolist (m +claude-md--mark-names)
            (let ((v (plist-get score (car m))))
              (+claude-md--svg-text svg colors (nth 1 m) x (+ y 4) :font-size 12)
              (svg-rectangle svg (+ x 84) (- y 6) bar 11 :rx 5 :fill (plist-get colors :dim) :fill-opacity 0.25)
              (svg-rectangle svg (+ x 84) (- y 6) (max 2 (* bar (/ v 100.0))) 11 :rx 5
                             :fill (+claude-md--mark-color v colors))
              (+claude-md--svg-text svg colors (format "%.0f" v) (+ x 84 bar 8) (+ y 4) :font-size 12
                                    :font-weight "bold")
              (+claude-md--svg-text svg colors (nth 2 m) (+ x 84 bar 38) (+ y 4) :font-size 10
                                    :fill (plist-get colors :dim))
              (setq y (+ y 25)))))
        (+claude-md--insert-svg svg "[mark]")))
    (when (cdr marks)
      (let ((series (reverse (seq-take marks 40))))
        (insert (propertize (format "  marks of the last %d looks  " (length series)) 'face 'shadow)
                (+claude-md--spark (mapcar #'cdr series))
                (propertize (format "  %s … %s\n" (caar series) (car (car (last series)))) 'face 'shadow))))))

(defun +claude-md--all-suggestions ()
  "This buffer's suggestions, computed and the model's, without the ones
dismissed or applied; most worth it first."
  (let* ((state (+claude-md--state))
         (hidden (append (plist-get state :dismissed) (plist-get state :applied))))
    (sort (seq-remove (lambda (s) (member (plist-get s :id) hidden))
                      (append (copy-sequence +claude-md--model-suggestions)
                              (and +claude-md--result (+claude-md-suggestions +claude-md--result))))
          (lambda (a b) (> (plist-get a :impact) (plist-get b :impact))))))

(defun +claude-md--insert-suggestions ()
  (let ((suggestions (+claude-md--all-suggestions))
        (hidden (let ((s (+claude-md--state)))
                  (+ (length (plist-get s :dismissed)) (length (plist-get s :applied)))))
        (n 0))
    (if (null suggestions)
        (insert "  Nothing to change that the logs can show.  R asks a model for a second look.\n")
      (dolist (s suggestions)
        (cl-incf n)
        (let ((start (point))
              (impact (plist-get s :impact)))
          (insert (format " %2d " n)
                  (+claude-md--bar (/ impact 100.0) 6
                                   (cond ((>= impact 60) 'error) ((>= impact 35) 'warning) (t 'shadow)))
                  " "
                  (if (eq (plist-get s :source) 'model) (propertize "✦ " 'face 'font-lock-constant-face) "")
                  (propertize (plist-get s :title) 'face 'bold)
                  (propertize (pcase (plist-get s :op)
                                ('add "   [A: add]") ('replace "   [A: replace]") ('delete "   [A: delete]")
                                (_ "   [yours to word]"))
                              'face 'shadow)
                  "\n")
          (dolist (why (plist-get s :why))
            (insert "            " (propertize (truncate-string-to-width why 150 nil nil "…") 'face 'shadow) "\n"))
          (when (and (plist-get s :new) (memq (plist-get s :op) '(add replace)))
            (insert "            " (propertize "→ " 'face 'success)
                    (truncate-string-to-width
                     (replace-regexp-in-string "[ \t]*\n[ \t]*" " " (plist-get s :new)) 146 nil nil "…")
                    "\n"))
          (put-text-property start (point) '+claude-md-suggestion s))))
    (when (> hidden 0)
      (insert (propertize (format "\n  %d dismissed or applied are not shown (U: show them again).\n" hidden)
                          'face 'shadow)))))

(defun +claude-md--insert-weight (result)
  (let* ((tokens (plist-get result :tokens))
         (chain (plist-get result :chain))
         (file (expand-file-name (plist-get result :file)))
         (chain (or chain (list (list "this file" file tokens (plist-get result :lines)))))
         (total (apply #'+ (mapcar (lambda (c) (nth 2 c)) chain)))
         (calls (plist-get result :calls))
         (first (plist-get result :first)) (last (plist-get result :last))
         (days (if (and first last)
                   (max 1.0 (/ (- (+claude-md--time last) (+claude-md--time first)) 86400.0))
                 1.0))
         ;; The recommended size is in lines; on a bar of tokens it stands
         ;; where this file would be with that many lines of its own length.
         (budget (round (* tokens (/ (float +claude-md-line-budget)
                                     (max 1 (plist-get result :lines)))))))
    (insert (format "  This file: about %s tokens in %d lines (recommended: under %d).  Loaded with it: %s tokens in %d file%s.\n"
                    (propertize (+claude-md--k tokens) 'face 'bold) (plist-get result :lines)
                    +claude-md-line-budget
                    (propertize (+claude-md--k total) 'face 'bold) (length chain)
                    (if (cdr chain) "s" "")))
    (when (+claude-md--graphic-p)
      (let* ((colors (+claude-md--colors))
             (w (+claude-md--width)) (svg (svg-create w 46))
             (scale (/ (float (- w 20)) (max total budget 1)))
             (palette (list (plist-get colors :accent) (plist-get colors :good) (plist-get colors :other)
                            (plist-get colors :warn) (plist-get colors :dim)))
             (x 0) (i 0))
        (dolist (c chain)
          (let ((width (max 2 (* scale (nth 2 c)))))
            (svg-rectangle svg x 6 width 18 :rx 3 :fill (nth (% i 5) palette)
                           :fill-opacity (if (equal (expand-file-name (nth 1 c)) file) 1.0 0.55))
            (when (> width 60)
              (+claude-md--svg-text svg colors (nth 0 c) (+ x 5) 19 :font-size 10 :fill "#111111"))
            (setq x (+ x width 1) i (1+ i))))
        (let ((bx (* scale budget))
              (label (format "the recommended %d lines, as long as this file's: about %s tokens"
                             +claude-md-line-budget (+claude-md--k budget))))
          (svg-line svg bx 0 bx 30 :stroke (plist-get colors :fg) :stroke-width 1 :stroke-dasharray "3,2")
          (+claude-md--svg-text svg colors label
                                (max 0 (min (- w (* 6 (length label)) 10) (+ bx 4))) 42
                                :font-size 10 :fill (plist-get colors :dim)))
        (+claude-md--insert-svg svg "[weight]")))
    (dolist (c chain)
      (insert (format "  %-14s %6s tokens %5d lines  %s\n" (nth 0 c) (+claude-md--k (nth 2 c)) (nth 3 c)
                      (propertize (abbreviate-file-name (nth 1 c)) 'face
                                  (if (equal (expand-file-name (nth 1 c)) file) 'bold 'shadow)))))
    (when (> calls 0)
      (insert (propertize
               (format "\n  Each of the %s tool calls in these logs was a request that carried the file: about %s tokens read\n  from the cache for it alone, %s a day.  A line you cut is cut from every one of them.\n"
                       (+claude-md--k calls) (+claude-md--k (* calls (float tokens)))
                       (+claude-md--k (/ (* calls (float tokens)) days)))
               'face 'shadow)))
    (insert "\n")
    (let* ((sections (plist-get result :sections))
           (mx (apply #'max 1 (mapcar #'cadr sections)))
           ;; The file's one top heading is in every name: it tells nothing apart.
           (top (and (cdr sections)
                     (string-match "\\`\\(.*?\\) › " (car (nth 1 sections)))
                     (let ((head (match-string 1 (car (nth 1 sections)))))
                       (and (seq-every-p (lambda (s) (or (equal (car s) head)
                                                         (string-prefix-p (concat head " › ") (car s))))
                                         sections)
                            head)))))
      (dolist (s sections)
        (insert (format "  %-44s %s %5d tokens  %2d rule%s\n"
                        (truncate-string-to-width
                         (cond ((null top) (nth 0 s))
                               ((equal (nth 0 s) top) "(before the first section)")
                               (t (substring (nth 0 s) (+ 3 (length top)))))
                         44 nil nil "…")
                        (+claude-md--bar (/ (float (nth 1 s)) mx) 18 'font-lock-keyword-face)
                        (nth 1 s) (nth 2 s) (if (= 1 (nth 2 s)) "" "s")))))))

(defun +claude-md--rule-state (rule result)
  "What RULE's evidence amounts to: `broken', `kept', `alive', `quiet' or `fact'."
  (let* ((now (plist-get result :generated))
         (quiet (+claude-md--iso (- now (* +claude-md-quiet-days 86400))))
         (checks (plist-get rule :checks)))
    (cond ((seq-some (lambda (c) (> (nth 2 c) 0)) checks) 'broken)
          ((seq-some (lambda (c) (> (nth 1 c) 0)) checks) 'kept)
          ((eq (plist-get rule :kind) 'fact) 'fact)
          ((and (plist-get rule :last-seen) (string> (plist-get rule :last-seen) quiet)) 'alive)
          (t 'quiet))))

(defun +claude-md--insert-rules (result)
  (let* ((rules (plist-get result :rules))
         (now (plist-get result :generated))
         (sessions (max 1 (plist-get result :sessions)))
         (faces '((broken . error) (kept . success) (alive . default) (quiet . warning) (fact . shadow))))
    (when (+claude-md--graphic-p)
      (let* ((colors (+claude-md--colors))
             (w (+claude-md--width)) (cell 16)
             (per-row (max 1 (/ (- w 10) cell)))
             (rows (1+ (/ (max 0 (1- (length rules))) per-row)))
             (svg (svg-create w (+ (* rows cell) 22)))
             (i 0))
        (dolist (r rules)
          (let ((state (+claude-md--rule-state r result)))
            (svg-rectangle svg (* cell (% i per-row)) (* cell (/ i per-row)) (- cell 3) (- cell 3) :rx 3
                           :fill (plist-get colors (pcase state ('broken :bad) ('kept :good) ('alive :accent)
                                                     ('quiet :warn) (_ :dim)))
                           :fill-opacity (if (eq state 'fact) 0.35 0.95)))
          (cl-incf i))
        (let ((x 0) (y (+ (* rows cell) 14)))
          (dolist (l `((:bad "broken since it was written") (:good "kept: ran before, not since")
                       (:accent "came up lately") (:warn "quiet") (:dim "states a fact")))
            (svg-rectangle svg x (- y 9) 10 10 :rx 2 :fill (plist-get colors (car l)))
            (+claude-md--svg-text svg colors (cadr l) (+ x 14) y :font-size 10 :fill (plist-get colors :dim))
            (setq x (+ x 26 (* 6 (length (cadr l)))))))
        (+claude-md--insert-svg svg "[rules]")))
    (insert (propertize "  ✗ forbids  ✓ asks for  · states;  came up: in how many sessions you wrote about it\n" 'face 'shadow))
    (insert (propertize (format "  %-5s %-3s %-5s %-9s %-10s %s\n" "line" "" "age" "came up" "last" "rule")
                        'face 'shadow))
    (dolist (r rules)
      (let* ((state (+claude-md--rule-state r result))
             (start (point))
             (flags (delq nil (list (and (plist-get r :stale) "stale path")
                                    (and (> (plist-get r :vague) 0) "vague")
                                    (and (> (plist-get r :emphasis) 0) "loud")
                                    (and (> (plist-get r :words) 70) "long")))))
        (insert (format "  %-5d %s  %-5s %s %-10s "
                        (plist-get r :line)
                        (propertize (pcase (plist-get r :kind) ('prohibition "✗") ('obligation "✓") (_ "·"))
                                    'face (alist-get state faces))
                        (+claude-md--age (plist-get r :birth) now)
                        (concat (+claude-md--bar (/ (float (plist-get r :sessions)) sessions) 4
                                                 (alist-get state faces))
                                (format " %-4s" (format "%d×" (plist-get r :sessions))))
                        (+claude-md--day (plist-get r :last-seen)))
                (propertize (truncate-string-to-width (plist-get r :text) 92 nil nil "…")
                            'face (if (memq state '(fact)) 'shadow 'default))
                (if flags (propertize (format "  [%s]" (mapconcat #'identity flags ", ")) 'face 'warning) "")
                "\n")
        (dolist (c (plist-get r :checks))
          (insert (format "        %s %s: %s before the rule, %s since%s\n"
                          (propertize "↳" 'face 'shadow)
                          (propertize (format "%s" (nth 0 c)) 'face 'font-lock-constant-face)
                          (propertize (number-to-string (nth 1 c)) 'face 'bold)
                          (propertize (number-to-string (nth 2 c))
                                      'face (if (> (nth 2 c) 0) 'error 'success))
                          (if (nth 3 c) (format ", last on %s" (+claude-md--day (nth 3 c))) ""))))
        (when-let* ((used (seq-filter (lambda (u) (> (nth 1 u) 0)) (plist-get r :used))))
          (insert (propertize
                   (format "        ↳ ran: %s\n"
                           (mapconcat (lambda (u) (format "%s %d×" (truncate-string-to-width (nth 0 u) 40 nil nil "…")
                                                          (nth 1 u)))
                                      used ",  "))
                   'face 'shadow)))
        (put-text-property start (point) '+claude-md-rule (plist-get r :line))))))

(defun +claude-md--insert-checks (result)
  "The commands the rules forbid, day by day, with the day each rule came."
  (let* ((rules (plist-get result :rules))
         (first (plist-get result :first)) (last (plist-get result :last))
         (checks (sort (cl-loop for r in rules
                                append (mapcar (lambda (c) (cons r c)) (plist-get r :checks)))
                       (lambda (a b) (> (+ (nth 1 (cdr a)) (nth 2 (cdr a)))
                                        (+ (nth 1 (cdr b)) (nth 2 (cdr b))))))))
    (cond
     ((null checks)
      (insert "  No rule of this file names a command that could be looked for in the logs.\n"
              (propertize "  A rule that forbids `some command` in backticks is counted here.\n" 'face 'shadow)))
     ((not (and first last)) (insert "  No sessions in the logs.\n"))
     (t
      (let* ((days (+claude-md--days-between first last))
             (checks (seq-take checks 8)))
        (if (not (+claude-md--graphic-p))
            (dolist (c checks)
              (insert (format "  %-34s %s  %d → %d\n"
                              (truncate-string-to-width (format "%s" (nth 0 (cdr c))) 34 nil nil "…")
                              (+claude-md--spark (mapcar (lambda (d) (or (cdr (assoc d (nth 5 (cdr c)))) 0)) days))
                              (nth 1 (cdr c)) (nth 2 (cdr c)))))
          (let* ((colors (+claude-md--colors))
                 (w (+claude-md--width)) (row 30) (left 230) (right 90)
                 (plot (- w left right))
                 (step (/ (float plot) (max 1 (length days))))
                 (svg (svg-create w (+ (* row (length checks)) 24)))
                 (y 0))
            (dolist (c checks)
              (let* ((rule (car c)) (check (cdr c))
                     (counts (mapcar (lambda (d) (or (cdr (assoc d (nth 5 check))) 0)) days))
                     (mx (apply #'max 1 counts))
                     (birth (and (plist-get rule :birth)
                                 (format-time-string "%F" (plist-get rule :birth) t)))
                     (i 0))
                (+claude-md--svg-text svg colors (truncate-string-to-width (format "%s" (nth 0 check)) 34 nil nil "…")
                                      0 (+ y 17) :font-size 11)
                (svg-line svg left (+ y 24) (+ left plot) (+ y 24) :stroke (plist-get colors :dim)
                          :stroke-opacity 0.4 :stroke-width 1)
                (dolist (n counts)
                  (when (> n 0)
                    (let ((h (max 2 (* 20 (/ (float n) mx))))
                          ;; On the day the rule was written a run is "after" only when
                          ;; the count since says so: the day holds both sides.
                          (after (and birth
                                      (or (string> (nth i days) birth)
                                          (and (equal (nth i days) birth) (> (nth 2 check) 0))))))
                      (svg-rectangle svg (+ left (* i step)) (- (+ y 24) h) (max 1.5 (- step 1)) h
                                     :fill (plist-get colors (if after :bad :dim)))))
                  (cl-incf i))
                (when-let* ((pos (and birth (cl-position birth days :test #'equal))))
                  (svg-line svg (+ left (* pos step)) (+ y 2) (+ left (* pos step)) (+ y 26)
                            :stroke (plist-get colors :good) :stroke-width 1.5))
                (+claude-md--svg-text svg colors (format "%d → %d" (nth 1 check) (nth 2 check))
                                      (+ left plot 8) (+ y 17) :font-size 11 :font-weight "bold"
                                      :fill (plist-get colors (if (> (nth 2 check) 0) :bad :good)))
                (setq y (+ y row))))
            (+claude-md--svg-text svg colors (substring first 0 10) left (+ y 14) :font-size 10
                                  :fill (plist-get colors :dim))
            (+claude-md--svg-text svg colors (substring last 0 10) (+ left plot) (+ y 14) :font-size 10
                                  :text-anchor "end" :fill (plist-get colors :dim))
            (+claude-md--insert-svg svg "[checks]")))
        (insert (propertize "  a bar: how often it ran that day; the green line: the day the rule was written; red: after it.\n  Text in quotes or in a here-document (a commit message, a search) is not counted.\n"
                            'face 'shadow)))))))

(defun +claude-md--insert-said (result)
  (let ((standing (plist-get result :standing))
        (phrases (plist-get result :phrases))
        (corrections (plist-get result :corrections)))
    (insert (propertize "  Told for good (\"always\", \"never\", \"from now on\" …)\n" 'face 'bold))
    (if (null standing)
        (insert (propertize "  nothing of the kind in these sessions\n" 'face 'shadow))
      (dolist (s (seq-take standing 14))
        (insert (format "  %s %s  %s  %s\n"
                        (propertize (format "%d×" (plist-get s :count)) 'face 'bold)
                        (propertize (+claude-md--day (plist-get s :time)) 'face 'shadow)
                        (if (plist-get s :covered)
                            (propertize (format "line %-4d" (plist-get s :covered)) 'face 'success)
                          (propertize "nowhere  " 'face 'error))
                        (truncate-string-to-width (plist-get s :text) 110 nil nil "…")))))
    (insert "\n" (propertize "  Typed again and again (five words or more, in three sessions or more)\n" 'face 'bold))
    (if (null phrases)
        (insert (propertize "  no such phrase\n" 'face 'shadow))
      (dolist (p (seq-take phrases 10))
        (insert (format "  %s  %s  %s\n"
                        (propertize (format "%d sessions" (plist-get p :sessions)) 'face 'bold)
                        (if (plist-get p :covered)
                            (propertize (format "line %-4d" (plist-get p :covered)) 'face 'success)
                          (propertize "nowhere  " 'face 'error))
                        (truncate-string-to-width (plist-get p :phrase) 110 nil nil "…")))))
    (insert "\n" (propertize (format "  Where you corrected the model (%d of %d prompts; the newest)\n"
                                     (plist-get result :corrections-total) (plist-get result :prompts))
                             'face 'bold))
    (if (null corrections)
        (insert (propertize "  none found\n" 'face 'shadow))
      (dolist (c (seq-take corrections 10))
        (insert (format "  %s  %s  %s\n"
                        (propertize (+claude-md--day (plist-get c :time)) 'face 'shadow)
                        (if (plist-get c :covered)
                            (propertize (format "line %-4d" (plist-get c :covered)) 'face 'warning)
                          (propertize "         " 'face 'shadow))
                        (truncate-string-to-width (plist-get c :text) 118 nil nil "…")))))
    (insert (propertize "\n  \"line N\": a rule of the chain is about the same subject.  Found by wording, so read them as leads.\n"
                        'face 'shadow))))

(defun +claude-md--insert-days (result)
  "Prompts a day, and how many of them corrected or stopped the model."
  (let* ((days (plist-get result :days))
         (first (plist-get result :first)) (last (plist-get result :last)))
    (when (and days first last)
      (let* ((all (+claude-md--days-between first last))
             (rows (mapcar (lambda (d) (or (cdr (assoc d days)) (list 0 0 0 0 0))) all))
             (active (seq-filter (lambda (r) (> (nth 0 r) 0)) rows))
             (rates (mapcar (lambda (r) (* 100.0 (/ (float (+ (nth 1 r) (nth 3 r) (nth 4 r))) (nth 0 r))))
                            active))
             (trend (+claude-md-trend rates)))
        (when (+claude-md--graphic-p)
          (let* ((colors (+claude-md--colors))
                 (w (+claude-md--width)) (h 120) (left 34) (bottom 18)
                 (plot-w (- w left 10)) (plot-h (- h bottom 8))
                 (step (/ (float plot-w) (max 1 (length all))))
                 (mx (apply #'max 1 (mapcar #'car rows)))
                 (svg (svg-create w h)) (i 0))
            (svg-line svg left (- h bottom) (+ left plot-w) (- h bottom) :stroke (plist-get colors :dim)
                      :stroke-opacity 0.5)
            (+claude-md--svg-text svg colors (number-to-string mx) 0 14 :font-size 10 :fill (plist-get colors :dim))
            (dolist (r rows)
              (let* ((x (+ left (* i step))) (bw (max 1.5 (- step 1.5)))
                     (unit (/ (float plot-h) mx))
                     (signals (list (cons (nth 1 r) :bad) (cons (nth 3 r) :other) (cons (nth 4 r) :warn)))
                     (y (- h bottom)))
                (when (> (nth 0 r) 0)
                  (svg-rectangle svg x (- y (* unit (nth 0 r))) bw (* unit (nth 0 r))
                                 :fill (plist-get colors :dim) :fill-opacity 0.45))
                (dolist (s signals)
                  (when (> (car s) 0)
                    (let ((hh (* unit (car s))))
                      (svg-rectangle svg x (- y hh) bw hh :fill (plist-get colors (cdr s)))
                      (setq y (- y hh))))))
              (cl-incf i))
            (+claude-md--svg-text svg colors (car all) left (- h 4) :font-size 10 :fill (plist-get colors :dim))
            (+claude-md--svg-text svg colors (car (last all)) (+ left plot-w) (- h 4) :font-size 10
                                  :text-anchor "end" :fill (plist-get colors :dim))
            (+claude-md--insert-svg svg "[days]")))
        (insert (propertize "  grey: prompts a day;  red: corrections;  violet: turns you interrupted;  amber: tool calls you refused\n"
                            'face 'shadow))
        (insert (format "  %d days with prompts; on a day, %s of the prompts corrected or stopped the model (median).\n"
                        (length active)
                        (if rates (format "%.0f%%" (nth (/ (length rates) 2) (sort (copy-sequence rates) #'<)))
                          "none")))
        (cond
         ((null trend)
          (insert (propertize "  Too few days for a trend (three are needed).\n" 'face 'shadow)))
         (t
          (let* ((n (length rates))
                 (now-rate (max 0.0 (+ (cdr trend) (* (car trend) (1- n)))))
                 (then (max 0.0 (+ (cdr trend) (* (car trend) (+ n 9))))))
            (insert (format "  Trend over the %d active days: %s a day (%s).  If it holds, in ten more active days: about %.0f%%.\n"
                            n
                            (propertize (format "%+.1f points" (car trend))
                                        'face (cond ((< (car trend) -0.2) 'success)
                                                    ((> (car trend) 0.2) 'error) (t 'shadow)))
                            (format "the line stands at %.0f%%" now-rate) then)))))))))

(defun +claude-md--insert-work (result)
  (let* ((tools (plist-get result :tools))
         (mx (apply #'max 1 (mapcar #'cdr tools)))
         (prompts (max 1 (plist-get result :prompts))))
    (insert (format "  %s prompts in %s sessions, %s tool calls: %.0f calls for one prompt.\n\n"
                    (propertize (+claude-md--k (plist-get result :prompts)) 'face 'bold)
                    (propertize (number-to-string (plist-get result :sessions)) 'face 'bold)
                    (propertize (+claude-md--k (plist-get result :calls)) 'face 'bold)
                    (/ (float (plist-get result :calls)) prompts)))
    (dolist (tool (seq-take tools 10))
      (insert (format "  %-30s %s %6s\n" (truncate-string-to-width (car tool) 30 nil nil "…")
                      (+claude-md--bar (/ (float (cdr tool)) mx) 28 'font-lock-keyword-face)
                      (+claude-md--k (cdr tool)))))
    (when-let* ((models (plist-get result :models)))
      (insert "\n  " (propertize "models: " 'face 'shadow)
              (mapconcat (lambda (m) (format "%s %s" (car m) (+claude-md--k (cdr m)))) (seq-take models 6) "  ·  ")
              "\n"))))

(defun +claude-md--insert-growth (result)
  (let* ((growth (plist-get result :growth))
         (now (plist-get result :generated))
         (per-line (/ (float (plist-get result :tokens)) (max 1 (plist-get result :lines)))))
    (cond
     ((null growth)
      (insert (propertize "  The file is not in git: no history to draw from.\n" 'face 'shadow)))
     ((< (length growth) 3)
      (insert (format "  %d change%s in git so far (%s); a forecast needs three.\n" (length growth)
                      (if (cdr growth) "s" "")
                      (mapconcat (lambda (g) (format "%s: %d lines" (format-time-string "%F" (car g)) (cdr g)))
                                 growth ", "))))
     (t
      (let* ((t0 (car (car growth)))
             (span (max 1.0 (- (car (car (last growth))) t0)))
             (rate (/ (- (cdr (car (last growth))) (cdr (car growth))) (/ span 86400.0)))
             (in-90 (+ (cdr (car (last growth))) (* rate 90))))
        (insert (format "  %d changes since %s: %s.  %s\n"
                        (length growth) (format-time-string "%F" t0)
                        (+claude-md--spark (mapcar #'cdr growth))
                        (if (> (abs rate) 0.01)
                            (format "It %s %.1f lines a day; at that pace about %d lines (%s tokens) in 90 days."
                                    (if (> rate 0) "grows by" "shrinks by") (abs rate) (max 0 (round in-90))
                                    (+claude-md--k (* per-line (max 0 in-90))))
                          "Its length holds."))))))
    (ignore now)))

;;;; The buffer

(defun +claude-md--render ()
  "Draw this buffer from its figures."
  (let ((inhibit-read-only t)
        (result +claude-md--result)
        (target +claude-md--target))
    (erase-buffer)
    (insert (propertize "CLAUDE.md analytics" 'face '(:inherit bold :height 1.5))
            "   " (propertize (or (plist-get target :label) "") 'face 'font-lock-string-face) "\n")
    (insert (propertize
             (if (plist-get target :root)
                 (format "sessions of %s (s: all projects)" (abbreviate-file-name (plist-get target :root)))
               "sessions of all projects")
             'face 'shadow)
            "\n")
    (when +claude-md--note
      (insert (propertize +claude-md--note 'face 'warning) "\n"))
    (when result
      (insert (propertize
               (if (plist-get result :first)
                   (format "%s prompts in %d sessions from %s to %s; older logs are gone (Claude Code keeps them for a time).\nLeft out: sessions below /tmp and what programs asked.\n"
                           (+claude-md--k (plist-get result :prompts)) (plist-get result :sessions)
                           (+claude-md--day (plist-get result :first)) (+claude-md--day (plist-get result :last)))
                 "No sessions in the logs for this: the file is judged by itself.\n")
               'face 'shadow))
      (+claude-md--heading "Mark")
      (+claude-md--insert-score result)
      (+claude-md--heading "What to change" "most worth it first · RET diff · A apply · x dismiss · R ask a model")
      (+claude-md--insert-suggestions)
      (+claude-md--heading "Weight" "what is sent with every request")
      (+claude-md--insert-weight result)
      (+claude-md--heading "Rules" "RET goes to the line")
      (+claude-md--insert-rules result)
      (+claude-md--heading "What the rules forbid, in the logs")
      (+claude-md--insert-checks result)
      (+claude-md--heading "What you keep telling the model")
      (+claude-md--insert-said result)
      (+claude-md--heading "Day by day")
      (+claude-md--insert-days result)
      (+claude-md--heading "How the model worked here")
      (+claude-md--insert-work result)
      (+claude-md--heading "Where the file is heading")
      (+claude-md--insert-growth result)
      (insert "\n" (propertize
                    "Tokens are estimates (characters / 3.7).  \"Came up\" and \"says the same\" go by shared words, the corrections by\nhow a prompt begins or reads: leads to look at, not verdicts.  Counts of commands are exact for what the logs hold.\n"
                    'face 'shadow)))
    (goto-char (point-min))))

(defvar +claude-md-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+claude-md/act)
    (define-key map (kbd "TAB") #'+claude-md/next-section)
    (define-key map (kbd "<backtab>") #'+claude-md/previous-section)
    map))

(define-derived-mode +claude-md-mode special-mode "CLAUDE.md"
  "CLAUDE.md analytics: the file beside what happened in the sessions."
  :interactive nil
  (setq buffer-read-only t truncate-lines t))

(when (fboundp 'evil-set-initial-state)
  (evil-set-initial-state '+claude-md-mode 'normal)
  (with-eval-after-load 'evil
    (when (fboundp 'evil-define-key*)
      (evil-define-key* 'normal +claude-md-mode-map
        (kbd "RET") #'+claude-md/act
        (kbd "<return>") #'+claude-md/act
        (kbd "TAB") #'+claude-md/next-section
        (kbd "<tab>") #'+claude-md/next-section
        (kbd "<backtab>") #'+claude-md/previous-section
        ;; a (ask), ?, s, f, e, g r: the keys of every analytics page (+analytics.el).
        "A" #'+claude-md/apply
        "x" #'+claude-md/dismiss
        "U" #'+claude-md/undismiss
        "n" #'+claude-md/next-suggestion
        "p" #'+claude-md/previous-suggestion
        "R" #'+claude-md/review
        "a" #'+claude-md/ask
        "s" #'+claude-md/scope
        "f" #'+claude-md/other-file
        "e" #'+claude-md/export
        "gr" #'+claude-md/refresh
        "q" #'quit-window))))

;;;###autoload
(defun +claude-md/analytics (&optional choose file)
  "CLAUDE.md analytics: an instruction file beside your sessions.
In a buffer that holds one (CLAUDE.md, AGENTS.md, a rule file; it need not
visit a file) that buffer is looked at, unsaved edits and all; elsewhere,
or with CHOOSE (\\[universal-argument]), you are asked which.  From Lisp, FILE
names the file."
  (interactive "P")
  (let ((target (cond (file (+claude-md--target-of-file file))
                      ((and (not choose) (+claude-md--instruction-buffer-p))
                       (+claude-md--target-of-buffer (current-buffer)))
                      (t (+claude-md--read-target)))))
    (with-current-buffer (get-buffer-create +claude-md-buffer-name)
      (unless (derived-mode-p '+claude-md-mode) (+claude-md-mode))
      (unless (equal (plist-get target :file) (plist-get +claude-md--target :file))
        (setq +claude-md--result nil +claude-md--model-suggestions nil))
      (setq +claude-md--target target)
      (pop-to-buffer-same-window (current-buffer))
      (+claude-md--run))))

;; A page to read, not a note at the frame's edge: a window of its own.
(defvar display-buffer-alist)
(when (and (fboundp 'set-popup-rule!)
           (not (assoc "^\\*CLAUDE\\.md analytics\\*\\'" display-buffer-alist))) ; loaded again
  (set-popup-rule! "^\\*CLAUDE\\.md analytics\\*\\'" :ignore t))

(defun +claude-md/refresh ()
  "Read the file and the logs again."
  (interactive)
  (+claude-md--run))

(defun +claude-md/scope ()
  "Count the sessions of this file's project only, or of all projects."
  (interactive)
  (let* ((target +claude-md--target)
         (file (plist-get target :file))
         (own (plist-get (if (file-exists-p file) (+claude-md--target-of-file file)
                           (list :root (+claude-md--project-root (file-name-directory file))))
                         :root)))
    (setq +claude-md--target
          (plist-put (copy-sequence target) :root
                     (if (plist-get target :root) nil
                       (or own (+claude-md--project-root (file-name-directory file))))))
    (+claude-md--run)))

(defun +claude-md/other-file ()
  "Look at another instruction file."
  (interactive)
  (let ((target (+claude-md--read-target)))
    (setq +claude-md--target target +claude-md--result nil +claude-md--model-suggestions nil)
    (+claude-md--run)))

(defun +claude-md--move-to (property direction)
  "Go to the next place where PROPERTY changes to non-nil; DIRECTION 1 or -1."
  (let ((pos (point)) found)
    (while (and (not found)
                (setq pos (if (> direction 0)
                              (next-single-property-change pos property)
                            (previous-single-property-change pos property))))
      (when (and (get-text-property pos property)
                 (or (= pos (point-min))
                     (not (equal (get-text-property (1- pos) property) (get-text-property pos property)))))
        (setq found pos)))
    (if found (goto-char found) (message "No more"))))

(defun +claude-md/next-section () (interactive) (+claude-md--move-to '+claude-md-heading 1))
(defun +claude-md/previous-section () (interactive) (+claude-md--move-to '+claude-md-heading -1))
(defun +claude-md/next-suggestion () (interactive) (+claude-md--move-to '+claude-md-suggestion 1))
(defun +claude-md/previous-suggestion () (interactive) (+claude-md--move-to '+claude-md-suggestion -1))

;;;; Acting on a line

(defun +claude-md--edit-buffers ()
  "The buffers a change to the analysed file may go to: its own, or those
of the files it is built from."
  (let* ((target +claude-md--target)
         (file (plist-get target :file)))
    (cond ((and (buffer-live-p (plist-get target :buffer))
                (not (buffer-file-name (plist-get target :buffer))))
           (list (plist-get target :buffer)))
          (t (mapcar #'find-file-noselect (+claude-md-sources-of file))))))

(defun +claude-md--count-in (buffer text)
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen) (goto-char (point-min))
        (let ((n 0)) (while (search-forward text nil t) (cl-incf n)) n)))))

(defun +claude-md--plan (suggestion &optional buffers)
  "Where and how SUGGESTION changes a buffer of BUFFERS: (BUFFER START END NEW).
START and END bound what NEW replaces.  Signals a `user-error' when the
text it names is not there exactly once."
  (let* ((buffers (or buffers (+claude-md--edit-buffers)))
         (op (plist-get suggestion :op))
         (old (plist-get suggestion :old))
         (new (plist-get suggestion :new)))
    (pcase op
      ((or 'replace 'delete)
       (let ((buffer (seq-find (lambda (b) (= 1 (+claude-md--count-in b old))) buffers)))
         (unless buffer
           (user-error "The text to change is not in %s exactly once: the file moved on, or it is deployed from elsewhere"
                       (mapconcat #'buffer-name buffers ", ")))
         (with-current-buffer buffer
           (save-excursion
             (save-restriction
               (widen) (goto-char (point-min)) (search-forward old)
               (let ((start (match-beginning 0)) (end (match-end 0)))
                 (if (eq op 'replace)
                     (list buffer start end new)
                   ;; With its line end, and one of two blank lines it leaves.
                   (goto-char end)
                   (when (eq (char-after) ?\n) (forward-char 1))
                   (when (and (eq (char-after) ?\n)
                              (save-excursion (goto-char start) (or (bobp) (eq (char-before (1- (point))) ?\n))))
                     (forward-char 1))
                   (list buffer start (point) ""))))))))
      ('add
       (let* ((after (plist-get suggestion :after))
              (buffer (or (and after (seq-find (lambda (b) (= 1 (+claude-md--count-in b after))) buffers))
                          (car buffers))))
         (with-current-buffer buffer
           (save-excursion
             (save-restriction
               (widen) (goto-char (point-min))
               (if (and after (search-forward after nil t))
                   (list buffer (point) (point) (concat "\n" new))
                 (goto-char (point-max))
                 (skip-chars-backward " \t\n")
                 ;; A list item after a list item goes on with the list.
                 (let ((item "[ \t]*[-*+] "))
                   (list buffer (point) (point-max)
                         (concat (if (and (string-match-p (concat "\\`" item) new)
                                          (save-excursion
                                            (re-search-backward "^[^ \t\n]" nil t)
                                            (looking-at-p item)))
                                     "\n" "\n\n")
                                 new "\n")))))))))
      (_ (user-error "This one is yours to word: it names no text to put in")))))

(defun +claude-md--suggestion-at-point ()
  (or (get-text-property (point) '+claude-md-suggestion)
      (user-error "No suggestion on this line")))

(defun +claude-md--choose-buffers ()
  "Ask which file of the chain a change goes to: a list of one buffer."
  (let* ((target +claude-md--target)
         (chain (and (plist-get target :root) (+claude-md-chain (plist-get target :root))))
         (files (delete-dups
                 (append (+claude-md-sources-of (plist-get target :file))
                         (+claude-md-sources-of +claude-md-global-file)
                         (cl-loop for c in chain
                                  unless (equal (nth 0 c) "memory index")
                                  append (+claude-md-sources-of (nth 1 c))))))
         (file (completing-read "Change which file: " (mapcar #'abbreviate-file-name files) nil t)))
    (list (find-file-noselect (expand-file-name file)))))

(defun +claude-md/preview (&optional buffers)
  "Show the change of the suggestion at point as a diff.  BUFFERS: where to."
  (interactive)
  (pcase-let* ((suggestion (+claude-md--suggestion-at-point))
               (`(,buffer ,start ,end ,new) (+claude-md--plan suggestion buffers))
               (after (generate-new-buffer " *claude-md-after*")))
    (unwind-protect
        (progn
          (with-current-buffer after
            (insert (with-current-buffer buffer
                      (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
            (goto-char start) (delete-region start end) (insert new))
          (require 'diff)
          (let ((diff (diff-no-select buffer after "-u" t (get-buffer-create "*CLAUDE.md change*"))))
            (with-current-buffer diff
              (let ((inhibit-read-only t))
                (goto-char (point-min))
                (insert (format "# %s\n# to %s    (a in the analytics applies it)\n\n"
                                (plist-get suggestion :title)
                                (abbreviate-file-name (or (buffer-file-name buffer) (buffer-name buffer)))))))
            (display-buffer diff '((display-buffer-reuse-window display-buffer-below-selected)
                                   (window-height . 0.35)))))
      (kill-buffer after))))

(defun +claude-md/apply (&optional choose)
  "Apply the suggestion at point to the file, as one undoable change.
The file is saved when it had no unsaved changes before.  With CHOOSE
\(\\[universal-argument]): to another file of the chain, which you pick."
  (interactive "P")
  (pcase-let* ((suggestion (+claude-md--suggestion-at-point))
               (`(,buffer ,start ,end ,new)
                (+claude-md--plan suggestion (and choose (+claude-md--choose-buffers))))
               (name (abbreviate-file-name (or (buffer-file-name buffer) (buffer-name buffer)))))
    (with-current-buffer buffer
      (when buffer-read-only (user-error "%s is read-only" name))
      (let ((clean (not (buffer-modified-p))))
        (save-excursion
          (save-restriction
            (widen)
            (undo-boundary)
            (goto-char start) (delete-region start end) (insert new)
            (undo-boundary)))
        (when (and clean buffer-file-name) (save-buffer))))
    (+claude-md--state-put :applied (cons (plist-get suggestion :id)
                                          (plist-get (+claude-md--state) :applied)))
    (let ((deployed (not (equal (expand-file-name (or (buffer-file-name buffer) ""))
                                (expand-file-name (plist-get +claude-md--target :file))))))
      (message "Applied to %s (undo there takes it back)%s" name
               (if (and deployed (buffer-file-name buffer))
                   "; the file Claude Code reads changes with the next switch"
                 "")))
    (+claude-md--run)))

(defun +claude-md/dismiss ()
  "Hide the suggestion at point, for good (U brings all back)."
  (interactive)
  (let ((suggestion (+claude-md--suggestion-at-point)) (line (line-number-at-pos)))
    (+claude-md--state-put :dismissed (cons (plist-get suggestion :id)
                                            (plist-get (+claude-md--state) :dismissed)))
    (+claude-md--render)
    (goto-char (point-min)) (forward-line (1- line))))

(defun +claude-md/undismiss ()
  "Show every dismissed or applied suggestion again."
  (interactive)
  (+claude-md--state-put :dismissed nil)
  (+claude-md--state-put :applied nil)
  (+claude-md--render))

(defun +claude-md/act ()
  "On a suggestion: its diff (or the rule it is about).  On a rule: go there."
  (interactive)
  (let ((suggestion (get-text-property (point) '+claude-md-suggestion))
        (line (get-text-property (point) '+claude-md-rule)))
    (cond ((and suggestion (plist-get suggestion :op)) (+claude-md/preview))
          ((or line (plist-get suggestion :line))
           (+claude-md--visit-line (or line (plist-get suggestion :line))))
          (suggestion (message "%s" (mapconcat #'identity (plist-get suggestion :why) "  ")))
          (t (message "Nothing to act on here")))))

(defun +claude-md--visit-line (line)
  "Show LINE of the analysed file (or buffer) in another window."
  (let* ((target +claude-md--target)
         (buffer (or (and (buffer-live-p (plist-get target :buffer)) (plist-get target :buffer))
                     (find-file-noselect (plist-get target :file)))))
    (pop-to-buffer buffer)
    (widen)
    (goto-char (point-min))
    (forward-line (1- line))
    (recenter)))

;;;; A model's review

(defconst +claude-md-review-system
  "You review an instruction file for a coding agent (a CLAUDE.md) against \
evidence from the user's own session logs.  You are given the file with line \
numbers and the evidence as figures and quotes.  Propose changes that the \
evidence supports, and only those: every suggestion names the evidence it \
rests on (a quote, a count, a line).  Do not invent facts about the user, \
their tools or their projects.  Write rules the way a careful colleague \
would say them once: plain sentences, no capitals for emphasis, the reason \
in a clause when it is not obvious, a command in backticks when the rule is \
about one.  Prefer changing or cutting a line to adding one; merge lines \
that say the same.  A rule that was broken wants a sharper wording or the \
advice to enforce it with a hook, not more emphasis.

Reply with JSON only: {\"suggestions\": [{\"title\": one line, \"impact\": 0 \
to 100, \"evidence\": [strings], \"op\": \"add\" | \"replace\" | \"delete\", \
\"old\": the exact text from the file that goes (for replace and delete; \
copy it character for character, whole lines), \"new\": the text that comes \
(for add and replace), \"after\": for add, the exact line it goes after, or \
\"\" for the end}]}.  At most eight, the most worthwhile first."
  "What the reviewing model is told.")

(defun +claude-md--digest (result &optional brief)
  "RESULT's evidence as text for a model.  BRIEF: the short form."
  (let ((rules (plist-get result :rules)))
    (with-temp-buffer
      (insert (format "Sessions looked at: %d prompts in %d sessions, %s to %s, %d tool calls.%s\n"
                      (plist-get result :prompts) (plist-get result :sessions)
                      (+claude-md--day (plist-get result :first)) (+claude-md--day (plist-get result :last))
                      (plist-get result :calls)
                      (if (plist-get result :root) (format "  Project: %s." (plist-get result :root))
                        "  All projects.")))
      (insert (format "The file: about %d tokens, %d lines, %d rules.  Marks (0-100): %s.\n"
                      (plist-get result :tokens) (plist-get result :lines) (length rules)
                      (mapconcat (lambda (m) (format "%s %.0f" (nth 1 m)
                                                     (plist-get (plist-get result :score) (car m))))
                                 +claude-md--mark-names ", ")))
      (when-let* ((chain (plist-get result :chain)))
        (insert "Loaded with it: "
                (mapconcat (lambda (c) (format "%s (%s, %d tokens)" (nth 0 c) (abbreviate-file-name (nth 1 c)) (nth 2 c)))
                           chain "; ")
                ".\n"))
      (insert "\nRules with a command the logs were searched for (before the rule was written / since):\n")
      (dolist (r rules)
        (dolist (c (plist-get r :checks))
          (insert (format "- line %d, %s: %d / %d%s\n" (plist-get r :line) (nth 0 c) (nth 1 c) (nth 2 c)
                          (if (and (> (nth 2 c) 0) (nth 4 c)) (format " (last: %s)" (nth 4 c)) "")))))
      (insert "\nRules whose subject did not come up lately, or never (line: sessions it came up in, last seen):\n")
      (dolist (r rules)
        (when (eq (+claude-md--rule-state r result) 'quiet)
          (insert (format "- line %d: %d, %s\n" (plist-get r :line) (plist-get r :sessions)
                          (+claude-md--day (plist-get r :last-seen))))))
      (insert "\nWhat the user told the model for good (times said, sessions, covered by line or nowhere):\n")
      (dolist (s (seq-take (plist-get result :standing) (if brief 10 25)))
        (insert (format "- said %d×, in %d session(s), %s: \"%s\"\n" (plist-get s :count) (plist-get s :sessions)
                        (if (plist-get s :covered) (format "line %d" (plist-get s :covered)) "nowhere")
                        (plist-get s :text))))
      (insert "\nPhrases typed in three sessions or more:\n")
      (dolist (p (seq-take (plist-get result :phrases) (if brief 6 15)))
        (insert (format "- %d sessions, %s: \"%s\"\n" (plist-get p :sessions)
                        (if (plist-get p :covered) (format "line %d" (plist-get p :covered)) "nowhere")
                        (plist-get p :phrase))))
      (insert (format "\nPrompts that corrected the model (%d of %d; the newest):\n"
                      (plist-get result :corrections-total) (plist-get result :prompts)))
      (dolist (c (seq-take (plist-get result :corrections) (if brief 6 15)))
        (insert (format "- %s: \"%s\"\n" (+claude-md--day (plist-get c :time))
                        (truncate-string-to-width (plist-get c :text) 260 nil nil "…"))))
      (when-let* ((computed (+claude-md-suggestions result)))
        (insert "\nWhat the figures alone already suggest:\n")
        (dolist (s (seq-take computed (if brief 6 12)))
          (insert (format "- %s\n" (plist-get s :title)))))
      (buffer-string))))

(defun +claude-md--numbered (text)
  (let ((n 0))
    (mapconcat (lambda (line) (format "%3d| %s" (cl-incf n) line)) (split-string text "\n") "\n")))

(defun +claude-md--parse-review (response text)
  "RESPONSE (the model's JSON) as suggestions for a file holding TEXT.
One whose old text is not in TEXT exactly once keeps its words but can
no longer be applied by a key."
  (let* ((json (ignore-errors
                 (json-parse-string (replace-regexp-in-string "\\`[^{]*\\|[^}]*\\'" "" response)
                                    :object-type 'plist :array-type 'list :null-object nil)))
         out)
    (dolist (s (plist-get json :suggestions))
      (let* ((op (pcase (plist-get s :op) ("add" 'add) ("replace" 'replace) ("delete" 'delete)))
             (old (plist-get s :old)) (new (plist-get s :new))
             (after (plist-get s :after))
             (count (lambda (needle)
                      (let ((n 0) (start 0))
                        (while (and (stringp needle) (not (string-empty-p needle))
                                    (setq start (string-search needle text start)))
                          (cl-incf n) (setq start (1+ start)))
                        n)))
             (usable (pcase op
                       ((or 'replace 'delete) (= 1 (funcall count old)))
                       ('add (and (stringp new) (not (string-blank-p new))))))
             (title (or (plist-get s :title) "A suggestion")))
        (when (stringp title)
          (push (list :id (substring (secure-hash 'sha1 (format "model %s %s %s" title old new)) 0 12)
                      :kind 'model :source 'model
                      :impact (max 1 (min 100 (round (or (plist-get s :impact) 40))))
                      :title title
                      :why (append (seq-filter #'stringp (plist-get s :evidence))
                                   (and op (not usable)
                                        (list "its text is not in the file as quoted: not to be applied by a key")))
                      :op (and usable op)
                      :old (and usable old) :new new
                      :after (and (stringp after) (= 1 (funcall count after)) after))
                out))))
    (nreverse out)))

(defun +claude-md/review ()
  "Ask a model to review the file against the evidence; its suggestions
join the list, marked ✦.  Sent: the file and the digest of the figures
\(quotes of your prompts among them), to the model familiar is set up with."
  (interactive)
  (unless +claude-md--result (user-error "The figures are not there yet"))
  (unless (fboundp 'familiar-request) (user-error "familiar is not loaded"))
  (let* ((buffer (current-buffer))
         (text (+claude-md--target-text +claude-md--target))
         (prompt (format "The file (%s), with line numbers:\n\n%s\n\nThe evidence:\n\n%s"
                         (plist-get +claude-md--target :label)
                         (+claude-md--numbered text)
                         (+claude-md--digest +claude-md--result))))
    (setq +claude-md--note "A model is reviewing the file…")
    (+claude-md--render)
    (familiar-request
     prompt :task +claude-md-review-task :system +claude-md-review-system
     :callback
     (lambda (response _info)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (cond
            ((stringp response)
             (let ((found (+claude-md--parse-review response text)))
               (setq +claude-md--model-suggestions found
                     +claude-md--note (if found nil "The review came back without a suggestion that could be read."))
               (+claude-md--render)
               (+claude-md--move-to '+claude-md-suggestion 1)
               (message "The review added %d suggestion%s (✦)" (length found) (if (= 1 (length found)) "" "s"))))
            ((null response)
             (setq +claude-md--note "The review failed (see *Messages*).")
             (+claude-md--render)))))))))

;;;; Asking an agent

(defun +claude-md/ask (question)
  "Ask an agent QUESTION about these figures; it may use its tools.
It is told where the logs, their extracts and this buffer are, and to
look for itself instead of answering from the digest alone."
  (interactive (list (progn (autoload-do-load (symbol-function '+analytics-ask))
                            (+analytics-ask-read "Ask about this CLAUDE.md: "))))
  (unless +claude-md--result (user-error "The figures are not there yet"))
  (let ((result +claude-md--result)
        (target +claude-md--target))
    (+analytics-ask
     :title (format "the instruction file %s and how the sessions went with it" (plist-get target :label))
     :question question
     :buffer (current-buffer)
     :digest (+claude-md--digest result t)
     :sources
     (list (cons "the instruction file" (plist-get target :file))
           (cons "what jq took out of each session log, one JSON array a line: [kind, time, session, directory, tool or flag, text, model, entrypoint]; kind P is a prompt, T a tool call (text: the command or file), E a failed call"
                 (concat (file-name-as-directory +claude-md-cache-directory) "*.jsonl"))
           (cons "Claude Code's own session logs (large; JSON lines)"
                 (concat (file-name-as-directory +claude-md-log-directory)
                         (if (plist-get target :root)
                             (concat (+claude-md--slug (plist-get target :root)) "*/*.jsonl")
                           "*/*.jsonl"))))
     :elisp
     '(("(with-current-buffer \"*CLAUDE.md analytics*\" (plist-get +claude-md--result :rules))"
        . "every rule with its evidence (:line :text :kind :birth :sessions :last-seen :checks :used)")
       ("(with-current-buffer \"*CLAUDE.md analytics*\" (plist-get +claude-md--result :standing))"
        . "what the user told the model for good, with counts and the covering line")
       ("(with-current-buffer \"*CLAUDE.md analytics*\" (+claude-md--all-suggestions))"
        . "the suggestions as shown")))))

;;;; The findings as Org

(defun +claude-md/export ()
  "The findings as an Org buffer: the mark, the suggestions, every rule."
  (interactive)
  (unless +claude-md--result (user-error "The figures are not there yet"))
  (let* ((result +claude-md--result)
         (target +claude-md--target)
         (suggestions (+claude-md--all-suggestions))
         (now (plist-get result :generated)))
    (with-current-buffer (get-buffer-create "*CLAUDE.md findings*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "#+title: CLAUDE.md analytics: %s\n#+date: %s\n\n"
                        (plist-get target :label) (format-time-string "[%F %a %R]" now)))
        (insert (format "* Mark: %.0f of 100\n" (plist-get (plist-get result :score) :total)))
        (dolist (m +claude-md--mark-names)
          (insert (format "- %s :: %.0f (%s)\n" (nth 1 m) (plist-get (plist-get result :score) (car m)) (nth 2 m))))
        (insert "\n* What to change\n")
        (dolist (s suggestions)
          (insert (format "** %s  (%d)\n" (plist-get s :title) (plist-get s :impact)))
          (dolist (why (plist-get s :why)) (insert "- " why "\n"))
          (when (plist-get s :new)
            (insert "#+begin_example\n" (plist-get s :new) "\n#+end_example\n")))
        (insert "\n* Rules\n| line | kind | age | came up | last | checks (before/since) | rule |\n|-\n")
        (dolist (r (plist-get result :rules))
          (insert (format "| %d | %s | %s | %d | %s | %s | %s |\n"
                          (plist-get r :line) (plist-get r :kind)
                          (+claude-md--age (plist-get r :birth) now)
                          (plist-get r :sessions) (+claude-md--day (plist-get r :last-seen))
                          (mapconcat (lambda (c) (format "%s %d/%d" (nth 0 c) (nth 1 c) (nth 2 c)))
                                     (plist-get r :checks) "; ")
                          (replace-regexp-in-string "|" "/" (truncate-string-to-width (plist-get r :text) 90 nil nil "…")))))
        (when (fboundp 'org-mode) (org-mode))
        (goto-char (point-min))
        (when (fboundp 'org-table-map-tables) (ignore-errors (org-table-map-tables #'org-table-align t))))
      (pop-to-buffer (current-buffer)))))

(provide '+claude-md)
;;; +claude-md.el ends here
