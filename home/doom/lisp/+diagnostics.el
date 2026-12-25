;;; lisp/+diagnostics.el --- Diagnostics at point, in a popup that fits -*- lexical-binding: t; -*-
;;
;; flycheck's message at point showed through flycheck-popup-tip (popup.el,
;; drawn with overlays in the buffer's own lines): a long message, such as
;; an org-lint finding, wrapped in odd places and the popup jumped above the
;; cursor with a gap.  Now it shows in the echo area (`+diagnostics-where',
;; default), or in a child frame right under the line at the error's column:
;;   - one block per diagnostic: a colored mark for its level, the message
;;     wrapped at word boundaries to fit the window, the checker and rule
;;     dimmed after it
;;   - the completion popup's colors and border, so popups look alike
;;   - gone at the next key; shown only in normal state (Doom's rule: it
;;     mustn't get in the way of typing or a selection)
;;
;;; Code:

(require 'cl-lib)
(require 'color)

(declare-function posframe-show "ext:posframe" (buffer-or-name &rest args))
(declare-function posframe-hide "ext:posframe" (buffer-or-name))
(declare-function posframe-poshandler-point-bottom-left-corner "ext:posframe" (info))
(declare-function flycheck-error-message "ext:flycheck" (err))
(declare-function flycheck-error-level "ext:flycheck" (err))
(declare-function flycheck-error-checker "ext:flycheck" (err))
(declare-function flycheck-error-id "ext:flycheck" (err))
(declare-function flycheck-error-pos "ext:flycheck" (err))
(declare-function evil-normal-state-p "ext:evil" (&optional state))
(declare-function evil-emacs-state-p "ext:evil" (&optional state))
(declare-function flycheck-popup-tip-mode "ext:flycheck-popup-tip" (&optional arg))
(defvar flycheck-display-errors-function)
(defvar flycheck-clear-displayed-errors-function)
(defvar corfu--index)

(defvar +diagnostics-buffer " *+diagnostics*")

(defun +diagnostics--level-face (level)
  (pcase level ('error 'error) ('warning 'warning) (_ 'success)))

(defun +diagnostics--width ()
  "Columns for the text: the window's width from the cursor, at least 40,
at most 90."
  (max 40 (min 90 (- (window-body-width) (current-column) 4))))

(defun +diagnostics--format (errors width)
  (with-temp-buffer
    (let ((fill-column width) (first t))
      (dolist (err errors)
        (unless first (insert "\n"))
        (setq first nil)
        (let ((beg (point)))
          (insert (propertize "● " 'face (+diagnostics--level-face (flycheck-error-level err)))
                  (string-trim (flycheck-error-message err)))
          (let ((source (string-join (delq nil (list (and (flycheck-error-checker err)
                                                          (symbol-name (flycheck-error-checker err)))
                                                     (flycheck-error-id err)
                                                     ;; well-formed fixes every finding
                                                     (and (eq (flycheck-error-checker err) 'well-formed)
                                                          "SPC P x fixes")))
                                     " · ")))
            (unless (string-empty-p source)
              (insert "  " (propertize source 'face 'shadow))))
          ;; Wrap at words, continuation lines under the text, not the mark.
          (let ((fill-prefix "  ") (adaptive-fill-mode nil))
            (fill-region beg (point))))))
    (buffer-string)))

(defcustom +diagnostics-where 'echo
  "Where diagnostics at point show: `echo' (the echo area, as you asked for
2026-11-05: text where the eye already goes for messages) or `popup' (a
child frame under the line)."
  :type '(choice (const echo) (const popup)) :group 'flycheck)

(defun +diagnostics-show (errors)
  "Show ERRORS (flycheck's at point) where `+diagnostics-where' says."
  (when (and errors
             ;; Doom's rule: not while typing, selecting or completing.
             (if (and (bound-and-true-p evil-local-mode) (not (evil-emacs-state-p)))
                 (evil-normal-state-p)
               (and (not (region-active-p))
                    (not (ignore-errors (>= corfu--index 0))))))
    (if (or (eq +diagnostics-where 'echo) (not (display-graphic-p)) (not (require 'posframe nil t)))
        ;; The echo area: as wide as the frame, wrapped there; eldoc waits.
        (let ((message-log-max nil))
          (message "%s" (+diagnostics--format errors (max 40 (- (frame-width) 4)))))
      (let ((text (+diagnostics--format errors (+diagnostics--width))))
        (posframe-show +diagnostics-buffer
                       :string text
                       :position (point)
                       :poshandler #'posframe-poshandler-point-bottom-left-corner
                       :background-color (face-attribute 'corfu-default :background nil 'default)
                       :foreground-color (face-attribute 'default :foreground)
                       :border-width 1
                       :border-color (face-attribute 'corfu-border :background nil 'default)
                       :left-fringe 6 :right-fringe 6
                       :lines-truncate t
                       :accept-focus nil)
        (add-hook 'pre-command-hook #'+diagnostics-hide)))))

(defun +diagnostics-hide ()
  "Hide the diagnostics popup."
  (remove-hook 'pre-command-hook #'+diagnostics-hide)
  (when (fboundp 'posframe-hide)
    (posframe-hide +diagnostics-buffer)))

(with-eval-after-load 'flycheck
  ;; In place of Doom's flycheck-popup-tip.
  (remove-hook 'flycheck-mode-hook '+syntax-init-popups-h)
  (setq-default flycheck-display-errors-function #'+diagnostics-show
                flycheck-clear-displayed-errors-function #'+diagnostics-hide)
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (bound-and-true-p flycheck-popup-tip-mode)
        (funcall 'flycheck-popup-tip-mode -1))
      (kill-local-variable 'flycheck-display-errors-function)
      (kill-local-variable 'flycheck-clear-displayed-errors-function))))


;;;; The look: a tint, not a squiggle

;; Squiggles (wave underlines) are loud, and they sit under the text, so
;; dozens of prose findings make a page look broken.  Each diagnosed piece
;; of text gets a faint tint of its severity's color instead: errors red,
;; warnings amber, suggestions blue (green reads as "fine"), spelling as an
;; error.  The same colors everywhere: flycheck, flymake (eglot), jinx,
;; the fringe.  Hover or move onto it: the message is in the echo area.

(defcustom +diagnostics-style 'subtle
  "How diagnosed text looks:
`subtle'  a faint underline + very light tint, intensified at point
`tint'    a background blend in the severity's color (the previous default)
`line'    a straight underline only
`wave'    the classic squiggle"
  :type '(choice (const subtle) (const tint) (const line) (const wave))
  :group 'flycheck)

(defcustom +diagnostics-tint 0.16
  "How strong the tint is: the share of the severity color in the background."
  :type 'number :group 'flycheck)

(defun +diagnostics--color (face attr fallback)
  (let ((c (face-attribute face attr nil t)))
    (if (and (stringp c) (not (string-prefix-p "unspecified" c))) c fallback)))

(defun +diagnostics--blend (color background alpha)
  "COLOR over BACKGROUND at ALPHA, as #rrggbb."
  (let ((a (color-name-to-rgb color)) (b (color-name-to-rgb background)))
    (if (not (and a b)) color
      (apply #'color-rgb-to-hex
             (append (cl-mapcar (lambda (x y) (+ (* alpha x) (* (- 1 alpha) y))) a b) '(2))))))

(defun +diagnostics-colors ()
  "The severity colors: (ERROR WARNING INFO SPELL), from the theme.
Each derived from a distinct theme face so they auto-adapt.
Chosen faces are maximally apart in hue across both dark and light themes."
  (list (+diagnostics--color 'error :foreground "#ff665c")           ; red
        (+diagnostics--color 'warning :foreground "#FCCE7B")         ; amber
        (+diagnostics--color 'font-lock-keyword-face :foreground "#51afef")  ; blue/purple
        (+diagnostics--color 'success :foreground "#7bc275")))       ; green

(defun +diagnostics--spec (color &optional severity)
  "Face spec for COLOR at SEVERITY (error, warning, info).
The `subtle' style uses a soft tint + thin straight underline that
integrates with the theme rather than shouting over it."
  (let ((bg (+diagnostics--color 'default :background "#242730")))
    (pcase +diagnostics-style
      ('subtle
       ;; Soft tint (8% error, 6% warning, 4% info) + thin straight underline
       ;; at reduced opacity.  The underline color is the severity color
       ;; blended toward the foreground so it doesn't scream.
       (let* ((tint-strength (pcase severity ('error 0.10) ('warning 0.07) (_ 0.04)))
              (underline-color (+diagnostics--blend color bg 0.55)))
         (list :background (+diagnostics--blend color bg tint-strength)
               :underline (list :color underline-color :style 'line :position t))))
      ('tint (list :background (+diagnostics--blend color bg +diagnostics-tint)
                   :underline nil))
      ('line (list :underline (list :color color :style 'line :position t) :background 'unspecified))
      (_ (list :underline (list :color color :style 'wave) :background 'unspecified)))))

(defun +diagnostics-apply-look-h (&rest _)
  "Give every diagnostics face the look of `+diagnostics-style'."
  (pcase-let ((`(,err ,warn ,info ,spell) (+diagnostics-colors)))
    (dolist (triple `((flycheck-error ,err error) (flycheck-warning ,warn warning) (flycheck-info ,info info)
                      (flymake-error ,err error) (flymake-warning ,warn warning) (flymake-note ,info info)
                      (jinx-misspelled ,spell warning)))
      (when (facep (car triple))
        (apply #'set-face-attribute (car triple) nil
               (+diagnostics--spec (cadr triple) (caddr triple)))))
    ;; The fringe marks in the same three colors, blended toward dim for subtlety.
    (let ((blend (pcase +diagnostics-style
                   ('subtle 0.7) (_ 1.0)))
          (bg (+diagnostics--color 'default :background "#242730")))
      (dolist (pair `((flycheck-fringe-error . ,err) (flycheck-fringe-warning . ,warn) (flycheck-fringe-info . ,info)))
        (when (facep (car pair))
          (set-face-attribute (car pair) nil
                              :foreground (if (< blend 1)
                                              (+diagnostics--blend (cdr pair) bg blend)
                                            (cdr pair))))))))

(add-hook 'doom-load-theme-hook #'+diagnostics-apply-look-h 90)
(with-eval-after-load 'flycheck (+diagnostics-apply-look-h))
(with-eval-after-load 'flymake (+diagnostics-apply-look-h))
(with-eval-after-load 'jinx (+diagnostics-apply-look-h))

;;;; Wrapped lines keep their indent ────────────────────────────────────────
;;
;; Flycheck copies the indent of wrapped lines from where a diagnostic starts
;; onto all of it.  One over several lines (a remark on a paragraph) gave each
;; of them the first line's: text after a list item went on too far right.

(defun +diagnostics--keep-indents-a (_err overlay)
  "Take Flycheck's indent off OVERLAY if it goes over several lines."
  (when-let* ((buf (overlay-buffer overlay)))
    (with-current-buffer buf
      (save-excursion
        (goto-char (overlay-start overlay))
        (when (< (line-end-position) (1- (overlay-end overlay)))
          (overlay-put overlay 'wrap-prefix nil)
          (overlay-put overlay 'line-prefix nil))))))

(with-eval-after-load 'flycheck
  (advice-add 'flycheck--setup-highlighting :after #'+diagnostics--keep-indents-a))

;;;; Focus: box the diagnostic at point or under the mouse ────────────────────

;; A thin padded box in the severity's color frames whichever diagnostic
;; the cursor sits on or the mouse hovers.  Move away → box gone.  Every
;; diagnostic is treated the same (flycheck, flymake, jinx, well-formed);
;; they differ only in their severity color.

(defvar +diagnostics--focus-ov nil "The current focus box overlay.")
(defvar +diagnostics--focus-pos nil "(BUFFER . POS) of the current focus, to avoid flicker.")

(defun +diagnostics--diag-p (ov)
  "Non-nil if OV is a diagnostic overlay."
  (or (overlay-get ov 'flycheck-overlay)
      (overlay-get ov 'flycheck-error)
      (overlay-get ov 'flymake-overlay)
      (overlay-get ov 'flymake-diagnostic)
      (eq (overlay-get ov 'category) 'jinx-overlay)))

(defun +diagnostics--diags-at (pos &optional buffer)
  "All diagnostic overlays at POS in BUFFER, smallest first."
  (with-current-buffer (or buffer (current-buffer))
    (sort (seq-filter #'+diagnostics--diag-p (overlays-at pos))
          (lambda (a b) (< (- (overlay-end a) (overlay-start a))
                           (- (overlay-end b) (overlay-start b)))))))

(defun +diagnostics--diag-at (pos &optional buffer)
  "The SMALLEST diagnostic overlay at POS in BUFFER.
Prefers narrow overlays (a word) over wide ones (a sentence) so the
focus box frames only the word at point, not an entire sentence."
  (car (+diagnostics--diags-at pos buffer)))

(defvar +diagnostics--cycle-index 0 "Current index in the diagnostic cycle.")
(defvar +diagnostics--cycle-pos nil "Position where cycling started.")
(defvar +diagnostics-focus-map)         ; defined below, with its commands
(defvar +diagnostics-focus-mode)        ; the minor mode, below
(declare-function flymake-show-diagnostic "flymake" (pos &optional other-window))
(declare-function flycheck-display-error-at-point "ext:flycheck" ())

(defun +diagnostics/cycle ()
  "Cycle the focus box through overlapping diagnostics at point.
First call shows the smallest; each subsequent call shows the next larger."
  (interactive)
  (let ((diags (+diagnostics--diags-at (point))))
    (if (null diags)
        (message "No diagnostics at point")
      ;; Reset cycle if position changed
      (unless (equal +diagnostics--cycle-pos (point))
        (setq +diagnostics--cycle-index 0
              +diagnostics--cycle-pos (point)))
      (setq +diagnostics--cycle-index
            (mod +diagnostics--cycle-index (length diags)))
      (let* ((diag (nth +diagnostics--cycle-index diags))
             (color (or (+diagnostics--severity-color diag)
                        (car (+diagnostics-colors))))
             (beg (save-excursion (goto-char (overlay-start diag))
                                  (skip-syntax-backward "w_") (point)))
             (end (save-excursion (goto-char (overlay-end diag))
                                  (skip-syntax-forward "w_") (point))))
        ;; Remove old focus box
        (+diagnostics--focus-clear)
        ;; Show new
        (let ((ov (make-overlay beg end nil nil t)))
          (overlay-put ov 'face `(:box (:line-width (-1 . -1) :color ,color)))
          (overlay-put ov 'keymap +diagnostics-focus-map)
          (overlay-put ov 'priority 200)
          (overlay-put ov 'evaporate t)
          (overlay-put ov '+diagnostics-focus t)
          (setq +diagnostics--focus-ov ov
                +diagnostics--focus-pos (cons (current-buffer) (point))))
        (message "Diagnostic %d/%d: %s"
                 (1+ +diagnostics--cycle-index) (length diags)
                 (let ((cat (overlay-get diag 'category)))
                   (pcase cat
                     ('jinx-overlay "spelling")
                     ('flycheck-error-overlay "error")
                     ('flycheck-warning-overlay "warning")
                     ('flycheck-info-overlay "info/suggestion")
                     (_ (or (and cat (symbol-name cat)) "diagnostic"))))))
      (cl-incf +diagnostics--cycle-index))))

(defun +diagnostics--severity-color (ov)
  "Underline color from OV's face, with robust fallback."
  (or (when-let* ((face (overlay-get ov 'face)))
        (let ((ul (ignore-errors (face-attribute face :underline nil t))))
          (cond ((and (listp ul) (plist-get ul :color)) (plist-get ul :color))
                ((let ((fg (ignore-errors (face-attribute face :foreground nil t))))
                   (and (stringp fg)
                        (not (string-prefix-p "unspecified" fg))
                        fg))))))
      ;; Fallback: determine from overlay category, all from theme
      (pcase (overlay-get ov 'category)
        ('flycheck-error-overlay (nth 0 (+diagnostics-colors)))
        ('flycheck-warning-overlay (nth 1 (+diagnostics-colors)))
        ('flycheck-info-overlay (nth 2 (+diagnostics-colors)))
        ('jinx-overlay (nth 3 (+diagnostics-colors)))
        (_ (nth 1 (+diagnostics-colors))))))

(declare-function jinx-correct "ext:jinx" (&optional all))
(declare-function jinx--get-overlays "ext:jinx" (start end))
(declare-function well-formed-fix "ext:well-formed" ())
(declare-function flycheck-overlay-errors-at "ext:flycheck" (pos))

(defun +diagnostics/fix-at-point ()
  "Fix the diagnostic at point: jinx → correct, well-formed → fix,
flycheck → display error.  Works from the focus box or anywhere on
a diagnostic overlay."
  (interactive)
  (let ((diag (+diagnostics--diag-at (point))))
    (cond
     ;; Jinx misspelling
     ((and diag (eq (overlay-get diag 'category) 'jinx-overlay)
           (fboundp 'jinx-correct))
      (jinx-correct))
     ;; Flycheck (well-formed goes through flycheck)
     ((and (fboundp 'flycheck-overlay-errors-at)
           (flycheck-overlay-errors-at (point)))
      (if (fboundp 'well-formed-fix) (well-formed-fix)
        (flycheck-display-error-at-point)))
     ;; Flymake
     ((and (bound-and-true-p flymake-mode) (flymake-diagnostics (point)))
      (flymake-show-diagnostic (point)))
     (t (message "No fixable diagnostic at point")))))

(defvar +diagnostics-focus-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+diagnostics/fix-at-point)
    (define-key map [mouse-1] #'+diagnostics/fix-at-point)
    (define-key map (kbd "TAB") #'+diagnostics/cycle)
    map)
  "Keymap active on the focus box overlay: RET fixes, TAB cycles.")

(defun +diagnostics--focus-show (pos &optional buffer)
  "Show focus box at POS in BUFFER.  No-op if already showing there."
  (let ((buf (or buffer (current-buffer))))
    ;; Skip if same position (avoids flicker from repeated calls)
    (when (or (not +diagnostics--focus-ov)
              (not (overlay-buffer +diagnostics--focus-ov))
              (not (equal +diagnostics--focus-pos (cons buf pos))))
      ;; Remove old
      (when (and +diagnostics--focus-ov (overlay-buffer +diagnostics--focus-ov))
        (delete-overlay +diagnostics--focus-ov))
      (setq +diagnostics--focus-ov nil +diagnostics--focus-pos nil)
      ;; Show new — snap to word boundaries so the box frames whole words
      (when-let* ((diag (+diagnostics--diag-at pos buf))
                  (beg (overlay-start diag))
                  (end (overlay-end diag)))
        (let* ((color (or (+diagnostics--severity-color diag)
                          (car (+diagnostics-colors))))
               ;; Extend to word boundaries (some overlays start/end mid-word)
               (snap-beg (with-current-buffer buf
                           (save-excursion (goto-char beg)
                                           (skip-syntax-backward "w_") (point))))
               (snap-end (with-current-buffer buf
                           (save-excursion (goto-char end)
                                           (skip-syntax-forward "w_") (point))))
               (ov (make-overlay snap-beg snap-end buf nil t)))
          (overlay-put ov 'face `(:box (:line-width (-1 . -1) :color ,color)))
          (overlay-put ov 'keymap +diagnostics-focus-map)
          (overlay-put ov 'priority 200)
          (overlay-put ov 'evaporate t)
          (overlay-put ov '+diagnostics-focus t)
          (setq +diagnostics--focus-ov ov
                +diagnostics--focus-pos (cons buf pos)))))))

(defun +diagnostics--focus-clear ()
  "Remove the focus box."
  (when (and +diagnostics--focus-ov (overlay-buffer +diagnostics--focus-ov))
    (delete-overlay +diagnostics--focus-ov))
  (setq +diagnostics--focus-ov nil +diagnostics--focus-pos nil))

(defvar +diagnostics--cursor-on-diag nil "Non-nil when cursor is on a diagnostic.")
(defvar +diagnostics--misspelled-said nil
  "(BUFFER . START) of the misspelling the echo area last spoke of.")

(defun +diagnostics--focus-cursor-h ()
  "Focus box at point.  For jinx overlays, show a hint in the echo area
so it isn't drowned out by org heading breadcrumbs."
  (let ((diag (+diagnostics--diag-at (point))))
    (if diag
        (progn (setq +diagnostics--cursor-on-diag t)
               (+diagnostics--focus-show (point))
               ;; Jinx: show the misspelled word in the echo area (org heading
               ;; breadcrumbs otherwise hide that anything is misspelled here).
               ;; Once per word, and not into *Messages*: said at every
               ;; command it filled the log and overwrote what else spoke.
               (when (eq (overlay-get diag 'category) 'jinx-overlay)
                 (let ((here (cons (current-buffer) (overlay-start diag))))
                   (unless (equal here +diagnostics--misspelled-said)
                     (setq +diagnostics--misspelled-said here)
                     (let ((message-log-max nil))
                       (message "\"%s\" misspelled — RET corrects, z= alternatives"
                                (buffer-substring-no-properties
                                 (overlay-start diag) (overlay-end diag))))))))
      (setq +diagnostics--cursor-on-diag nil
            +diagnostics--misspelled-said nil)
      (+diagnostics--focus-clear))))

(defvar +diagnostics--mouse-timer nil)
(defvar +diagnostics--mouse-last nil "Last mouse buffer-position to avoid redundant work.")

(defvar +diagnostics--mouse-point nil
  "(WHERE . ANSWER) of the last `+diagnostics--mouse-point' that looked.")

(defun +diagnostics--mouse-point ()
  "(BUFFER . POSITION) of the text under the mouse, or nil.
In pixels throughout: `mouse-position' counts character cells, which
`posn-at-x-y' read as pixels, so the answer was always some place in
the window's top left corner."
  (pcase-let ((`(,frame ,x . ,y) (mouse-pixel-position)))
    (when (and (framep frame) (numberp x) (numberp y))
      (when-let* ((win (window-at-x-y x y frame))
                  ((not (window-minibuffer-p win))))
        ;; The mouse rests most of the time, and `posn-at-x-y' five times a
        ;; second was 2 % of a day's CPU samples: while neither the mouse
        ;; nor what the window shows has moved, the last answer stands.
        (let ((where (list frame x y win (window-buffer win) (window-start win)
                           (buffer-chars-modified-tick (window-buffer win)))))
          (if (equal where (car +diagnostics--mouse-point))
              (cdr +diagnostics--mouse-point)
            (let ((at (when-let* ((edges (window-inside-pixel-edges win))
                                  (posn (ignore-errors
                                          (posn-at-x-y (- x (nth 0 edges)) (- y (nth 1 edges)) win)))
                                  (pos (posn-point posn))
                                  ;; over text, not past a line's end or below the last line
                                  ((not (posn-area posn))))
                        (cons (window-buffer win) pos))))
              (setq +diagnostics--mouse-point (cons where at))
              at)))))))

(defun +diagnostics--focus-mouse-tick ()
  "Poll mouse position and show/hide focus box."
  (when +diagnostics-focus-mode
    (let ((at (+diagnostics--mouse-point)))
      (unless (equal at +diagnostics--mouse-last)
        (setq +diagnostics--mouse-last at)
        (if (and at (+diagnostics--diag-at (cdr at) (car at)))
            (+diagnostics--focus-show (cdr at) (car at))
          ;; Mouse not on diagnostic — keep box if cursor is on one
          (unless +diagnostics--cursor-on-diag
            (+diagnostics--focus-clear)))))))

(defun +diagnostics--emacs-focused-p ()
  "Non-nil when a frame of Emacs has the focus, or may have it.
A frame that cannot tell (a terminal's) counts as focused."
  (seq-some (lambda (frame) (frame-focus-state frame)) (frame-list)))

(defun +diagnostics--focus-mouse-poll (&rest _)
  "Poll the mouse while the mode is on and Emacs has the focus, else not.
The poll is 5 wake-ups a second.  With another program in front nobody
points at a diagnostic in Emacs, so the timer is stopped and comes back
with the focus."
  (let ((wanted (and +diagnostics-focus-mode (+diagnostics--emacs-focused-p))))
    (cond ((and wanted (not (timerp +diagnostics--mouse-timer)))
           ;; Not an idle timer: that fires once per idle, the mouse moves on.
           (setq +diagnostics--mouse-timer
                 (run-with-timer 0.5 0.2 #'+diagnostics--focus-mouse-tick)))
          ((and (not wanted) (timerp +diagnostics--mouse-timer))
           (cancel-timer +diagnostics--mouse-timer)
           (setq +diagnostics--mouse-timer nil)))))

(define-minor-mode +diagnostics-focus-mode
  "Box the diagnostic at point and under the mouse."
  :global t :group 'flymake
  (if +diagnostics-focus-mode
      (progn
        ;; Global is enough: a buffer with its own `post-command-hook' runs
        ;; the global one too (its t).  A second, local copy ran it twice.
        (add-hook 'post-command-hook #'+diagnostics--focus-cursor-h)
        (add-function :after after-focus-change-function #'+diagnostics--focus-mouse-poll)
        (+diagnostics--focus-mouse-poll))
    (remove-hook 'post-command-hook #'+diagnostics--focus-cursor-h)
    (remove-function after-focus-change-function #'+diagnostics--focus-mouse-poll)
    (+diagnostics--focus-mouse-poll)
    (+diagnostics--focus-clear)))

(unless noninteractive (+diagnostics-focus-mode 1))

;;;; Calm: suggestions only where you are

;; In prose a page can hold a hundred suggestions (info level).  With
;; `+diagnostics-calm-mode' (on in text buffers) they are tinted only in the
;; paragraph at point; elsewhere only the fringe shows them.  Errors and
;; warnings stay visible everywhere.

(defface +diagnostics-calm '((t))
  "Suggestions away from point: nothing (the fringe still marks them)."
  :group (quote flycheck))

(defvar-local +diagnostics--calm-region nil "(BEG . END) where suggestions show now.")
(defvar-local +diagnostics--calm-point nil "Point at the last paragraph check.")
(defvar +diagnostics-calm-mode)

(defun +diagnostics--paragraph ()
  (save-excursion
    (cons (progn (backward-paragraph) (point)) (progn (forward-paragraph 1) (point)))))

(defun +diagnostics--calm-overlay-p (ov)
  (and (overlay-get ov 'flycheck-overlay)
       (memq (overlay-get ov 'category) '(flycheck-info-overlay))))

(defun +diagnostics--own-face (ov)
  "The face OV's category gives it.
Flycheck's overlays get their face from the category.  A `face' of nil
on the overlay itself does not mean \"as the category says\": it hides
that, so \"shown\" has to be the category's face, put there."
  (get (overlay-get ov 'category) 'face))

(defun +diagnostics-calm-update (&rest _)
  "Show suggestions in the paragraph at point, calm them elsewhere."
  (when (and +diagnostics-calm-mode
             (not (eql (point) +diagnostics--calm-point)))
    (setq +diagnostics--calm-point (point))
    (let ((here (+diagnostics--paragraph)))
      (unless (equal here +diagnostics--calm-region)
        (setq +diagnostics--calm-region here)
        (dolist (ov (overlays-in (point-min) (point-max)))
          (when (+diagnostics--calm-overlay-p ov)
            (overlay-put ov 'face (if (and (< (overlay-start ov) (cdr here))
                                           (> (overlay-end ov) (car here)))
                                      (+diagnostics--own-face ov)
                                    '+diagnostics-calm))))))))

(defun +diagnostics-calm-recheck-h ()
  "New overlays after a check: calm them too."
  ;; Both: with only the region forgotten, the update saw point unmoved and
  ;; left every new suggestion shown until the next motion.
  (setq +diagnostics--calm-region nil
        +diagnostics--calm-point nil)
  (+diagnostics-calm-update))

(define-minor-mode +diagnostics-calm-mode
  "Prose suggestions tinted only in the paragraph at point."
  :lighter nil
  (if +diagnostics-calm-mode
      (progn (add-hook 'post-command-hook #'+diagnostics-calm-update nil t)
             (add-hook 'flycheck-after-syntax-check-hook #'+diagnostics-calm-recheck-h nil t)
             (+diagnostics-calm-recheck-h))
    (remove-hook 'post-command-hook #'+diagnostics-calm-update t)
    (remove-hook 'flycheck-after-syntax-check-hook #'+diagnostics-calm-recheck-h t)
    (dolist (ov (overlays-in (point-min) (point-max)))
      (when (+diagnostics--calm-overlay-p ov)
        (overlay-put ov 'face (+diagnostics--own-face ov))))
    (setq +diagnostics--calm-region nil)))

(add-hook 'text-mode-hook #'+diagnostics-calm-mode)

;;;; Read-only buffers: no diagnostics

;; The lock in the mode line means the buffer is read-only (a file you may
;; not write, a manual, a buffer put in read-only or view mode): there is
;; nothing to fix, so the checkers, the spelling and the AI review pause
;; there, and come back when it becomes writable (C-x C-q).

(defvar-local +diagnostics--paused nil "Modes paused here because the buffer is read-only.")

(defconst +diagnostics-pausable '(flycheck-mode flymake-mode jinx-mode)
  "Diagnostics modes that pause in read-only buffers.")

(defun +diagnostics-read-only-h (&rest _)
  "Pause diagnostics while this buffer is read-only; resume when writable."
  (cond
   ((and buffer-read-only (not +diagnostics--paused))
    (dolist (mode +diagnostics-pausable)
      (when (and (boundp mode) (symbol-value mode))
        (push mode +diagnostics--paused)
        (funcall mode -1))))
   ((and (not buffer-read-only) +diagnostics--paused)
    (let ((modes +diagnostics--paused))
      (setq +diagnostics--paused nil)
      (dolist (mode modes) (funcall mode 1))))))

(add-hook 'read-only-mode-hook #'+diagnostics-read-only-h)
(add-hook 'view-mode-hook #'+diagnostics-read-only-h)
(add-hook 'find-file-hook #'+diagnostics-read-only-h 90)
;; Global modes turn themselves on after a major mode starts; pause again.
(defun +diagnostics-read-only-later-h ()
  "A diagnostics mode came on in a read-only buffer: pause it, after this hook."
  (when (and buffer-read-only (not +diagnostics--paused))
    (let ((buf (current-buffer)))
      (run-at-time 0 nil (lambda () (when (buffer-live-p buf)
                                      (with-current-buffer buf (+diagnostics-read-only-h))))))))
(dolist (hook '(flycheck-mode-hook jinx-mode-hook flymake-mode-hook))
  (add-hook hook #'+diagnostics-read-only-later-h))
(provide '+diagnostics)
;;; +diagnostics.el ends here
