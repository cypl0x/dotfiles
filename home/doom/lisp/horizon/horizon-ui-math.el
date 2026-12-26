;;; horizon-ui-math.el --- Formulas, set as mathematics -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; A formula is written as LaTeX writes it: \frac{a}{b}, x^2, \sum_{i=1}^n.
;; `horizon-ui-math' gives the string that shows it.
;;
;; It is shown in two ways.  At once, and everywhere (a terminal, a machine
;; without LaTeX), as words: Unicode has most of what a formula needs, so
;; x^2 becomes x², \alpha α, \frac{a}{b} a⁄b.  And as a picture where the
;; frame can show one and `latex' and `dvisvgm' are there: LaTeX sets it
;; in the background, the picture is kept in `horizon-ui-math-directory'
;; (named by what the formula says, so each is set once, ever), and the
;; views that show it are drawn again when it is ready
;; (`horizon-ui-math-ready-hook').  Until then, and when LaTeX finds a
;; mistake in it, the words stay.
;;
;; The picture takes the colour of the text and the size of the font, and
;; sits on the line of the text around it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup horizon-ui-math nil "Formulas in Horizon's views." :group 'horizon)

(defcustom horizon-ui-math-pictures t
  "Non-nil: a formula is set by LaTeX and shown as a picture where that can be.
Nil: as words made of Unicode's signs, everywhere."
  :type 'boolean)

(defcustom horizon-ui-math-directory
  (expand-file-name "horizon/math/" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Where the pictures of formulas are kept.  Can be emptied at any time."
  :type 'directory)

(defcustom horizon-ui-math-preamble "\\usepackage{amsmath,amssymb}"
  "What LaTeX is told before a formula: the packages its signs come from."
  :type 'string)

(defface horizon-ui-math '((t :inherit font-lock-variable-name-face :slant italic))
  "A formula shown as words.")

(defconst horizon-ui-tie (propertize (string #xa0) 'display " ")
  "A blank at which no line is broken, and which looks like any blank.")

(defvar horizon-ui-math-ready-hook nil
  "Run when the picture of a formula that was shown as words is ready.")

;;;; As words

(defconst horizon-ui-math--signs
  '(("alpha" . "α") ("beta" . "β") ("gamma" . "γ") ("delta" . "δ") ("epsilon" . "ε")
    ("varepsilon" . "ε") ("zeta" . "ζ") ("eta" . "η") ("theta" . "θ") ("vartheta" . "ϑ")
    ("iota" . "ι") ("kappa" . "κ") ("lambda" . "λ") ("mu" . "μ") ("nu" . "ν") ("xi" . "ξ")
    ("pi" . "π") ("rho" . "ρ") ("sigma" . "σ") ("tau" . "τ") ("upsilon" . "υ") ("phi" . "φ")
    ("varphi" . "φ") ("chi" . "χ") ("psi" . "ψ") ("omega" . "ω")
    ("Gamma" . "Γ") ("Delta" . "Δ") ("Theta" . "Θ") ("Lambda" . "Λ") ("Xi" . "Ξ") ("Pi" . "Π")
    ("Sigma" . "Σ") ("Phi" . "Φ") ("Psi" . "Ψ") ("Omega" . "Ω")
    ("cdot" . "·") ("times" . "×") ("div" . "÷") ("pm" . "±") ("mp" . "∓") ("ast" . "∗")
    ("le" . "≤") ("leq" . "≤") ("ge" . "≥") ("geq" . "≥") ("ne" . "≠") ("neq" . "≠")
    ("approx" . "≈") ("equiv" . "≡") ("sim" . "∼") ("simeq" . "≃") ("propto" . "∝")
    ("ll" . "≪") ("gg" . "≫") ("infty" . "∞") ("partial" . "∂") ("nabla" . "∇")
    ("sum" . "∑") ("prod" . "∏") ("int" . "∫") ("oint" . "∮")
    ("to" . "→") ("rightarrow" . "→") ("leftarrow" . "←") ("leftrightarrow" . "↔")
    ("Rightarrow" . "⇒") ("Leftarrow" . "⇐") ("Leftrightarrow" . "⇔") ("implies" . "⇒")
    ("iff" . "⇔") ("mapsto" . "↦") ("uparrow" . "↑") ("downarrow" . "↓")
    ("in" . "∈") ("notin" . "∉") ("ni" . "∋") ("subset" . "⊂") ("subseteq" . "⊆")
    ("supset" . "⊃") ("supseteq" . "⊇") ("cup" . "∪") ("cap" . "∩") ("setminus" . "∖")
    ("emptyset" . "∅") ("varnothing" . "∅") ("forall" . "∀") ("exists" . "∃")
    ("neg" . "¬") ("lnot" . "¬") ("land" . "∧") ("wedge" . "∧") ("lor" . "∨") ("vee" . "∨")
    ("oplus" . "⊕") ("otimes" . "⊗") ("circ" . "∘") ("bullet" . "•") ("perp" . "⊥")
    ("parallel" . "∥") ("angle" . "∠") ("degree" . "°") ("prime" . "′")
    ("ldots" . "…") ("dots" . "…") ("cdots" . "⋯") ("vdots" . "⋮")
    ("langle" . "⟨") ("rangle" . "⟩") ("lfloor" . "⌊") ("rfloor" . "⌋")
    ("lceil" . "⌈") ("rceil" . "⌉") ("ell" . "ℓ") ("hbar" . "ℏ") ("Re" . "ℜ") ("Im" . "ℑ")
    ("aleph" . "ℵ") ("quad" . "  ") ("qquad" . "    ") ("lbrace" . "{") ("rbrace" . "}")
    ("mid" . "|") ("vert" . "|") ("Vert" . "‖"))
  "What the names of LaTeX are as signs.")

(defconst horizon-ui-math--up
  '((?0 . ?⁰) (?1 . ?¹) (?2 . ?²) (?3 . ?³) (?4 . ?⁴) (?5 . ?⁵) (?6 . ?⁶) (?7 . ?⁷)
    (?8 . ?⁸) (?9 . ?⁹) (?+ . ?⁺) (?- . ?⁻) (?= . ?⁼) (?\( . ?⁽) (?\) . ?⁾)
    (?a . ?ᵃ) (?b . ?ᵇ) (?c . ?ᶜ) (?d . ?ᵈ) (?e . ?ᵉ) (?f . ?ᶠ) (?g . ?ᵍ) (?h . ?ʰ)
    (?i . ?ⁱ) (?j . ?ʲ) (?k . ?ᵏ) (?l . ?ˡ) (?m . ?ᵐ) (?n . ?ⁿ) (?o . ?ᵒ) (?p . ?ᵖ)
    (?r . ?ʳ) (?s . ?ˢ) (?t . ?ᵗ) (?u . ?ᵘ) (?v . ?ᵛ) (?w . ?ʷ) (?x . ?ˣ) (?y . ?ʸ)
    (?z . ?ᶻ) (?T . ?ᵀ) (?′ . ?′) (?∗ . ?*))
  "Signs that stand higher.")

(defconst horizon-ui-math--down
  '((?0 . ?₀) (?1 . ?₁) (?2 . ?₂) (?3 . ?₃) (?4 . ?₄) (?5 . ?₅) (?6 . ?₆) (?7 . ?₇)
    (?8 . ?₈) (?9 . ?₉) (?+ . ?₊) (?- . ?₋) (?= . ?₌) (?\( . ?₍) (?\) . ?₎)
    (?a . ?ₐ) (?e . ?ₑ) (?h . ?ₕ) (?i . ?ᵢ) (?j . ?ⱼ) (?k . ?ₖ) (?l . ?ₗ) (?m . ?ₘ)
    (?n . ?ₙ) (?o . ?ₒ) (?p . ?ₚ) (?r . ?ᵣ) (?s . ?ₛ) (?t . ?ₜ) (?u . ?ᵤ) (?v . ?ᵥ)
    (?x . ?ₓ))
  "Signs that stand lower.")

(defconst horizon-ui-math--sets
  '((?R . "ℝ") (?N . "ℕ") (?Z . "ℤ") (?Q . "ℚ") (?C . "ℂ") (?P . "ℙ") (?E . "𝔼"))
  "The letters that name sets of numbers.")

(defun horizon-ui-math--shift (words table mark)
  "WORDS with the signs of TABLE; where one is missing, after MARK in brackets."
  (if (cl-every (lambda (char) (assq char table)) words)
      (apply #'string (mapcar (lambda (char) (cdr (assq char table))) words))
    (if (= (length words) 1) (concat mark words) (concat mark "(" words ")"))))

(defun horizon-ui-math--group (words)
  "WORDS in brackets, unless they are one thing already."
  (if (string-match-p "\\`\\(?:[[:alnum:]]+\\|(.*)\\)\\'" words) words (concat "(" words ")")))

(defun horizon-ui-math-words (tex)
  "The formula TEX, written in LaTeX, as words with Unicode's signs."
  (let ((case-fold-search nil))
    (with-temp-buffer
      (insert (string-trim tex))
      (cl-flet ((each (regexp function)
                  (goto-char (point-min))
                  (while (re-search-forward regexp nil t)
                    (replace-match (save-match-data (funcall function)) t t))))
        ;; What only arranges: gone.
        (each "\\\\\\(?:left\\|right\\|big\\|Big\\|bigg\\|Bigg\\|displaystyle\\|textstyle\\|limits\\|nolimits\\)\\b\\.?"
              (lambda () ""))
        (each "\\\\[,;:! ]" (lambda () " "))
        (each "\\\\\\\\" (lambda () "; "))
        (each "\\\\[{}%&$#_]" (lambda () (substring (match-string 0) 1)))
        ;; The names that are signs.
        (each "\\\\\\([A-Za-z]+\\)"
              (lambda () (or (cdr (assoc (match-string 1) horizon-ui-math--signs)) (match-string 0))))
        ;; Names with one thing in braces, from the innermost outwards.
        (let ((inner "{\\([^{}]*\\)}") (again t) (rounds 0))
          (while (and again (< (cl-incf rounds) 40))
            (setq again nil)
            (cl-flet ((turn (regexp function)
                        (goto-char (point-min))
                        (while (re-search-forward regexp nil t)
                          (setq again t)
                          (replace-match (save-match-data (funcall function)) t t))))
              (turn (concat "\\\\[dt]?frac" inner inner)
                    (lambda () (concat (horizon-ui-math--group (match-string 1)) "⁄"
                                       (horizon-ui-math--group (match-string 2)))))
              (turn (concat "\\\\binom" inner inner)
                    (lambda () (format "C(%s, %s)" (match-string 1) (match-string 2))))
              (turn (concat "\\\\sqrt\\[\\([^]]*\\)\\]" inner)
                    (lambda () (concat (horizon-ui-math--shift (match-string 1) horizon-ui-math--up "^")
                                       "√" (horizon-ui-math--group (match-string 2)))))
              (turn (concat "\\\\sqrt" inner)
                    (lambda () (concat "√" (horizon-ui-math--group (match-string 1)))))
              (turn (concat "\\\\mathbb" inner)
                    (lambda () (let ((words (match-string 1)))
                                 (or (and (= (length words) 1)
                                          (cdr (assq (aref words 0) horizon-ui-math--sets)))
                                     words))))
              (turn (concat "\\\\\\(?:vec\\|overrightarrow\\)" inner)
                    (lambda () (concat (match-string 1) "⃗")))
              (turn (concat "\\\\\\(?:hat\\|widehat\\)" inner) (lambda () (concat (match-string 1) "̂")))
              (turn (concat "\\\\\\(?:bar\\|overline\\)" inner) (lambda () (concat (match-string 1) "̄")))
              (turn (concat "\\\\\\(?:tilde\\|widetilde\\)" inner) (lambda () (concat (match-string 1) "̃")))
              (turn (concat "\\\\dot" inner) (lambda () (concat (match-string 1) "̇")))
              (turn (concat "\\\\\\(?:text\\|textrm\\|textbf\\|textit\\|mathrm\\|mathbf\\|mathit\\|mathsf\\|mathtt\\|mathcal\\|operatorname\\|boldsymbol\\|mbox\\)"
                            inner)
                    (lambda () (match-string 1)))
              (turn (concat "\\^" inner)
                    (lambda () (horizon-ui-math--shift (match-string 1) horizon-ui-math--up "^")))
              (turn (concat "_" inner)
                    (lambda () (horizon-ui-math--shift (match-string 1) horizon-ui-math--down "_"))))))
        ;; The names that are words (\sin).
        (each "\\\\\\([A-Za-z]+\\)" (lambda () (match-string 1)))
        ;; One sign higher or lower, without braces.
        (each "\\^\\([^{}^_ (]\\)"
              (lambda () (horizon-ui-math--shift (match-string 1) horizon-ui-math--up "^")))
        (each "_\\([^{}^_ (]\\)"
              (lambda () (horizon-ui-math--shift (match-string 1) horizon-ui-math--down "_")))
        (each "[{}]" (lambda () ""))
        (each "[ \t\n]+" (lambda () " ")))
      (string-trim (buffer-string)))))

;;;; As a picture

(defvar horizon-ui-math--made (make-hash-table :test #'equal)
  "The pictures in use: (NAME COLOUR HEIGHT) to (IMAGE . COLUMNS).")
(defvar horizon-ui-math--failed (make-hash-table :test #'equal)
  "Names of formulas LaTeX could not set, in this Emacs.")
(defvar horizon-ui-math--running nil "Names of the formulas that are being set.")
(defvar horizon-ui-math--waiting nil "What waits to be set: (NAME TEX DISPLAY), the next first.")
(defvar horizon-ui-math--timer nil "The timer that says that pictures are ready.")

(defun horizon-ui-math-can-p ()
  "Non-nil if formulas can be shown as pictures here."
  (and horizon-ui-math-pictures
       (display-graphic-p) (image-type-available-p 'svg)
       (executable-find "latex") (executable-find "dvisvgm") t))

(defun horizon-ui-math--name (tex display)
  "The name the picture of TEX has; DISPLAY: set on a line of its own."
  (sha1 (concat (if display "D" "I") horizon-ui-math-preamble "\n" (string-trim tex))))

(defun horizon-ui-math--file (name) (expand-file-name (concat name ".svg") horizon-ui-math-directory))

(defun horizon-ui-math--source (tex display)
  "What LaTeX is given for TEX.
It says the width, height and depth of the formula too, so that it can be
put on the line of the text around it."
  (format "\\documentclass{article}\n%s\n\\pagestyle{empty}\n\\newsavebox\\hzbox\n\\begin{document}\n\\sbox\\hzbox{$%s%s$}\n\\typeout{HORIZON:\\the\\wd\\hzbox,\\the\\ht\\hzbox,\\the\\dp\\hzbox}\n\\usebox\\hzbox\n\\end{document}\n"
          horizon-ui-math-preamble (if display "\\displaystyle " "") (string-trim tex)))

(defun horizon-ui-math--start ()
  "Set the next formulas that wait: two at a time at most."
  (while (and horizon-ui-math--waiting (< (length horizon-ui-math--running) 2))
    (pcase-let* ((`(,name ,tex ,display) (pop horizon-ui-math--waiting))
                 (directory (make-temp-file "horizon-math" t))
                 (file (horizon-ui-math--file name)))
      (make-directory horizon-ui-math-directory t)
      (let ((coding-system-for-write 'utf-8))
        (write-region (horizon-ui-math--source tex display) nil (expand-file-name "f.tex" directory)
                      nil 'silent))
      (push name horizon-ui-math--running)
      (condition-case nil
          (let ((default-directory (file-name-as-directory directory)))
            (make-process
             :name "horizon-math" :noquery t
             :buffer (generate-new-buffer " *horizon-math*")
             :command (list shell-file-name shell-command-switch
                            "latex -interaction=nonstopmode -halt-on-error f.tex && dvisvgm --no-fonts --exact-bbox -o f.svg f.dvi")
             :sentinel
             (lambda (process _event)
               (unless (process-live-p process)
                 (let ((sizes (with-current-buffer (process-buffer process)
                                (goto-char (point-min))
                                (and (re-search-forward
                                      "HORIZON:\\([0-9.]+\\)pt,\\([0-9.]+\\)pt,\\([0-9.]+\\)pt" nil t)
                                     (mapcar #'string-to-number
                                             (list (match-string 1) (match-string 2) (match-string 3))))))
                       (made (expand-file-name "f.svg" directory)))
                   (if (and sizes (zerop (process-exit-status process)) (file-exists-p made))
                       (with-temp-buffer
                         (insert-file-contents made)
                         ;; What LaTeX measured goes along in the picture.
                         (goto-char (point-min))
                         (when (search-forward "<svg " nil t)
                           (insert (format "data-horizon='%s,%s,%s' " (nth 0 sizes) (nth 1 sizes) (nth 2 sizes))))
                         (let ((coding-system-for-write 'utf-8))
                           (write-region nil nil file nil 'silent)))
                     (puthash name t horizon-ui-math--failed))
                   (kill-buffer (process-buffer process))
                   (ignore-errors (delete-directory directory t))
                   (setq horizon-ui-math--running (delete name horizon-ui-math--running))
                   (horizon-ui-math--start)
                   ;; Several that are ready together are told of once.
                   (unless horizon-ui-math--timer
                     (setq horizon-ui-math--timer
                           (run-at-time 0.2 nil (lambda ()
                                                  (setq horizon-ui-math--timer nil)
                                                  (run-hooks 'horizon-ui-math-ready-hook))))))))))
        (error (puthash name t horizon-ui-math--failed)
               (setq horizon-ui-math--running (delete name horizon-ui-math--running)))))))

(defun horizon-ui-math--picture (name)
  "The picture of the formula named NAME and the room it takes, or nil.
A list (IMAGE COLUMNS MISSING): it takes COLUMNS columns when MISSING
pixels of blank follow it; the rest of the blank it needs for that is
around it already, half on each side.  Nil when the picture is not made."
  (let* ((colour (let ((colour (face-attribute 'default :foreground nil t)))
                   (if (and (stringp colour) (color-defined-p colour))
                       (apply #'format "#%02x%02x%02x"
                              (mapcar (lambda (part) (ash part -8)) (color-values colour)))
                     "#000000")))
         (high (frame-char-height))
         (key (list name colour high)))
    (or (gethash key horizon-ui-math--made)
        (let ((file (horizon-ui-math--file name)))
          (when (file-exists-p file)
            (with-temp-buffer
              (insert-file-contents file)
              (goto-char (point-min))
              (when (re-search-forward
                     "<svg data-horizon='\\([0-9.]+\\),\\([0-9.]+\\),\\([0-9.]+\\)' " nil t)
                (let* ((height (string-to-number (match-string 2)))
                       (depth (string-to-number (match-string 3)))
                       ;; Ten points of LaTeX are the letters of the frame:
                       ;; pixels for a point.
                       (scale (* high 0.095))
                       (wide (and (re-search-forward "width='\\([0-9.]+\\)pt'" nil t)
                                  (string-to-number (match-string 1))))
                       (tall (and (re-search-forward "height='\\([0-9.]+\\)pt'" nil t)
                                  (string-to-number (match-string 1)))))
                  (when (and wide tall (> wide 0) (> tall 0))
                    (goto-char (point-min))
                    (search-forward "<svg ")
                    (insert (format "fill='%s' " colour))
                    (let ((pixels (max 1 (round (* wide scale)))))
                      (puthash key
                               (let* ((columns (max 1 (ceiling pixels (float (frame-char-width)))))
                                      (missing (max 0 (- (* columns (frame-char-width)) pixels))))
                                 (list (list 'image :type 'svg :scale 1
                                             :width pixels :margin (cons (/ missing 2) 0)
                                             :ascent (max 0 (min 100 (round (* 100 (/ height (max 0.01 (+ height depth)))))))
                                             :data (encode-coding-string (buffer-string) 'utf-8))
                                       columns
                                       (- missing (* 2 (/ missing 2)))))
                               horizon-ui-math--made)))))))))))

(defun horizon-ui-math (tex &optional display)
  "The string that shows the formula TEX, written in LaTeX.
DISPLAY non-nil: set as on a line of its own, with room.  A picture where
one can be shown and is made; words otherwise, and the picture is made
then for the next time the view is drawn."
  (let* ((words (propertize (mapconcat #'identity (split-string (horizon-ui-math-words tex) " ") horizon-ui-tie)
                            'face 'horizon-ui-math 'horizon-ui-verbatim t))
         (name (and (horizon-ui-math-can-p) (horizon-ui-math--name tex display)))
         (picture (and name (not (gethash name horizon-ui-math--failed))
                       (ignore-errors (horizon-ui-math--picture name)))))
    (cond (picture
           ;; The picture and the blank after it take whole columns
           ;; together: what stands to its right stays in line.
           (propertize (concat (propertize "*" 'display (nth 0 picture)
                                           'horizon-ui-columns (max 1 (1- (nth 1 picture))))
                               (propertize (string #xa0) 'display `(space :width (,(nth 2 picture)))))
                       'horizon-ui-verbatim t 'horizon-ui-says (substring-no-properties words)))
          (t
           (when (and name (not (gethash name horizon-ui-math--failed))
                      (not (member name horizon-ui-math--running))
                      (not (assoc name horizon-ui-math--waiting))
                      (not (file-exists-p (horizon-ui-math--file name))))
             (setq horizon-ui-math--waiting
                   (append horizon-ui-math--waiting (list (list name tex display))))
             (horizon-ui-math--start))
           words))))

(provide 'horizon-ui-math)
;;; horizon-ui-math.el ends here
