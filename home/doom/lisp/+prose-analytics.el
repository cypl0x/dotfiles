;;; lisp/+prose-analytics.el --- How a text, a project or everything you wrote reads -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics page about prose (M-x +prose/analytics, SPC P a, key 7 on
;; the other pages).  Its scope (s) is
;;
;;   section     the heading point is in
;;   buffer      the whole text
;;   project     every prose file of the project
;;   vault       every prose file under `+prose-analytics-vault'
;;   everything  every prose file in your home directory
;;
;; One text:  figures, suggestions (the most worth it first), its sections
;; compared, how it changed over the days, then the report of well-formed
;; (scores, readability, tone, sentence lengths, findings, words).
;;
;; Many texts: figures, suggestions, which files need work, which rules
;; come up most, how the score went by month, and the folders compared.
;; Those come from the index of lisp/+prose-index.el, which an Emacs of its
;; own fills in the background; the page shows what is known already.
;;
;; What a suggestion is worth is counted, not guessed: the score the text
;; would have without the findings it is about, minus the score it has.
;;
;; RET on a suggestion, a section or a file goes there; x dismisses a
;; suggestion, U brings the dismissed back; r limits many texts to those
;; changed lately; c checks what changed, K stops that; a asks an agent;
;; T asks a model for the one tip (M-x +prose/tip).
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(require 'outline)
(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+prose-index (expand-file-name "+prose-index" directory))
    (require '+analytics-suggest (expand-file-name "+analytics-suggest" directory))))

(declare-function well-formed-report-data "well-formed-report" (&optional beg end))
(declare-function well-formed-report-insert "well-formed-report" (data))
(declare-function well-formed--scores "well-formed-report" (findings words))
(declare-function well-formed--readability "well-formed-report" (words sentences lang))
(declare-function well-formed--score-face "well-formed-report" (score))
(declare-function well-formed--bar "well-formed-report" (fraction width &optional face))
(declare-function well-formed--ease-band "well-formed-report" (ease))
(declare-function well-formed--words "well-formed" (text))
(declare-function well-formed--rule "well-formed" (id))
(declare-function well-formed-rule-doc "well-formed" (rule) t)
(declare-function well-formed-para-beg "well-formed" (para) t)
(declare-function well-formed-para-text "well-formed" (para) t)
(declare-function well-formed-para-kind "well-formed" (para) t)
(declare-function well-formed-fix-all "well-formed" (rule))
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(declare-function familiar-request "ext:familiar" (prompt &rest args))
(declare-function project-root "project" (project))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(defvar familiar-models)

(defvar +prose-analytics-vault "~/vault"
  "The directory of the scope \"vault\".")

(defun +prose-analytics--cache (name)
  "The path of the file NAME in the cache directory."
  (expand-file-name name (or (bound-and-true-p doom-cache-dir) user-emacs-directory)))

(defvar +prose-analytics-dismissed-file (+prose-analytics--cache "prose-suggestions.eld")
  "Where the ids of dismissed suggestions are kept.")

(defvar +prose-analytics-history-file (+prose-analytics--cache "prose-history.eld")
  "Where the figures of each text are kept, one line a text and day.")

(defvar +prose-analytics-ask-above 3000000
  "Checking more than this many bytes in the background is asked about first.")

(defconst +prose-analytics-scopes
  '((section . "the heading point is in") (buffer . "the whole text")
    (project . "every prose file of the project") (vault . "every prose file in the vault")
    (everything . "every prose file in your home directory"))
  "The scopes and what they are.")

(defvar-local +prose-analytics--scope 'buffer "The page's scope.")
(defvar-local +prose-analytics--source nil "The buffer the page is about.")
(defvar-local +prose-analytics--place nil "A marker in it: where point was.")
(defvar-local +prose-analytics--days nil "Many texts: those changed in so many days; nil: all.")
(defvar-local +prose-analytics--data nil "What the page shows, as a plist.")

;;;; What to say about a rule

(defconst +prose-analytics--titles
  '((long-sentence . "Split %d long sentence%s") (hard-sentence . "Simplify %d sentence%s")
    (passive . "Say who does it: %d passive%s") (repeated-word . "Remove %d doubled word%s")
    (overused . "Vary %d word%s used too often") (wordy . "Shorten %d wordy phrase%s")
    (sentence-variety . "Vary the length of the sentences in %d place%s")
    (rhythm . "Vary the length of the sentences in %d place%s")
    (adverb . "Drop or replace %d adverb%s") (weasel . "Be definite: %d vague word%s")
    (cliche . "Replace %d worn phrase%s") (redundant . "Cut %d redundant word%s")
    (monotonous-start . "Begin %d sentence%s differently") (hedge . "Say it plainly: %d hedge%s")
    (complex-word . "Use a simpler word in %d place%s") (bland . "Find a stronger word in %d place%s")
    (vague-this . "Say what “this” is in %d place%s") (jargon . "Explain or replace %d technical word%s"))
  "What to do about a rule's findings: a format for the number and an s.")

(defun +prose-analytics--rule-title (id count)
  "What to do about COUNT findings of the rule ID."
  (format (or (alist-get id +prose-analytics--titles)
              (concat (upcase-initials (substring (symbol-name id) 0 1))
                      (string-replace "-" " " (substring (symbol-name id) 1)) ": look at %d place%s"))
          count (if (= count 1) "" "s")))

(defun +prose-analytics--rule-why (id)
  "What the rule ID is about, one sentence, or nil."
  (when-let* ((rule (well-formed--rule id)) (doc (well-formed-rule-doc rule)))
    ;; Without the names it quotes for `describe-function'.
    (let ((text (string-clean-whitespace doc)))
      (if (string-match "[.?!]\\(?: \\|\\'\\)" text) (substring text 0 (1+ (match-beginning 0))) text))))

(defun +prose-analytics--files (n)
  "N files, in words."
  (format "%d file%s" n (if (= n 1) "" "s")))

(defun +prose-analytics--weight-score (weight words)
  "The score of WORDS words whose findings weigh WEIGHT, as well-formed counts."
  (* 100 (exp (- (* 0.25 (/ (* 100.0 weight) (max 50 words)))))))

(defun +prose-analytics--impact (gain)
  "GAIN in points as a worth from 0 to 100: 10 points are worth 50."
  (round (* 100 (/ (float gain) (+ gain 10)))))

(defun +prose-analytics--quote (text)
  "TEXT as a short quotation on one line."
  (format "“%s”" (truncate-string-to-width (string-clean-whitespace text) 90 nil nil "…")))

;;;; One text

(defun +prose-analytics--jump (buffer pos)
  "Show BUFFER at POS in another window."
  (unless (buffer-live-p buffer) (user-error "The text's buffer is gone"))
  (pop-to-buffer buffer)
  (unless (<= (point-min) pos (point-max)) (widen))
  (goto-char pos)
  (when (and (derived-mode-p 'org-mode) (fboundp 'org-fold-show-context)) (org-fold-show-context))
  (recenter))

(defun +prose-analytics--level (para)
  "How deep the heading PARA is, or nil when it is none; in its buffer."
  (when (eq (well-formed-para-kind para) 'heading)
    (save-excursion
      (goto-char (well-formed-para-beg para))
      (forward-line 0)
      (if (looking-at "[*#]+") (- (match-end 0) (match-beginning 0)) 1))))

(defun +prose-analytics-sections (data)
  "The sections of the text of DATA (`well-formed-report-data').
Each is a plist :title :pos :words :ease :score :findings.  They are split at
the highest level that has two headings or more."
  (with-current-buffer (plist-get data :buf)
    (save-restriction
      (widen)
      (let* ((heads (cl-loop for p in (plist-get data :paras)
                             for level = (+prose-analytics--level p)
                             when level collect (list level (well-formed-para-beg p)
                                                      (string-clean-whitespace
                                                       (string-replace "\0" "" (well-formed-para-text p))))))
             (level (cl-loop for l in (sort (delete-dups (mapcar #'car heads)) #'<)
                             when (cdr (seq-filter (lambda (h) (= (car h) l)) heads)) return l))
             (heads (and level (seq-filter (lambda (h) (<= (car h) level)) heads)))
             (prose (plist-get data :prose)) (sentences (plist-get data :sentences))
             (findings (plist-get data :findings)))
        (cl-loop
         for (head . rest) on heads
         for beg = (nth 1 head) for end = (if rest (nth 1 (car rest)) (plist-get data :end))
         for in = (lambda (pos) (and (>= pos beg) (< pos end)))
         for words = (cl-loop for p in prose when (funcall in (well-formed-para-beg p))
                              append (mapcar #'car (well-formed--words (well-formed-para-text p))))
         for found = (seq-filter (lambda (f) (funcall in (car f))) findings)
         when words collect
         (list :title (nth 2 head) :pos beg :words (length words) :findings (length found)
               :ease (alist-get 'ease (well-formed--readability
                                       words (max 1 (seq-count (lambda (s) (funcall in (car s))) sentences))
                                       (plist-get data :lang)))
               :score (alist-get 'overall (well-formed--scores found (length words)))))))))

(defun +prose-analytics--spread (numbers)
  "The standard deviation of NUMBERS as a share of their mean."
  (let* ((n (max 1 (length numbers))) (mean (/ (float (apply #'+ numbers)) n)))
    (/ (sqrt (/ (cl-loop for x in numbers sum (expt (- x mean) 2)) (float n))) (max 1 mean))))

(defun +prose-analytics-suggestions (data)
  "What to do about the text of DATA, the most worth it first."
  (let* ((buf (plist-get data :buf)) (findings (plist-get data :findings))
         (nwords (length (plist-get data :words)))
         (now (alist-get 'overall (plist-get data :scores)))
         (sections (plist-get data :sections)) (sentences (plist-get data :sentences))
         (ease (alist-get 'ease (plist-get data :read)))
         (name (or (buffer-file-name buf) (buffer-name buf)))
         out)
    (cl-flet ((add (id impact title does do &rest why)
                (push (list :id (format "%s:%s" id name) :impact impact :title title
                            :does does :do do :why (delq nil why))
                      out))
              (go (pos) (lambda () (+prose-analytics--jump buf pos))))
      (pcase-dolist (`(,id . ,found) (seq-group-by (lambda (f) (nth 2 f)) findings))
        (let* ((gain (- (alist-get 'overall (well-formed--scores (seq-remove (lambda (f) (eq (nth 2 f) id)) findings)
                                                                 nwords))
                        now))
               (fixable (seq-count (lambda (f) (nth 5 f)) found))
               (longest (car (sort (copy-sequence found) (lambda (a b) (> (- (cadr a) (car a)) (- (cadr b) (car b)))))))
               (examples (if (> (- (cadr longest) (car longest)) 60) (list longest) (seq-take found 3))))
          (add id (+prose-analytics--impact (max gain 0.3))
               (format "%s: the score goes from %d to %d"
                       (+prose-analytics--rule-title id (length found)) now (+ now gain))
               (if (> fixable (/ (length found) 2)) "walk through the fixes" "go to the example")
               (if (> fixable (/ (length found) 2))
                   (lambda () (+prose-analytics--jump buf (car (car found))) (well-formed-fix-all id))
                 (go (car (car examples))))
               (+prose-analytics--rule-why id)
               (concat "For example "
                       (mapconcat (lambda (f)
                                    (concat (+prose-analytics--quote
                                             (with-current-buffer buf
                                               (save-restriction (widen)
                                                                 (buffer-substring-no-properties (car f) (cadr f)))))
                                            (pcase (car (nth 5 f))
                                              ((and (pred stringp) fix (guard (not (string-empty-p fix))))
                                               (format " → “%s”" fix))
                                              ;; A change of the whole sentence: (:edit LABEL …).
                                              (`(:edit ,label . ,_) (format " → %s" label))
                                              (_ ""))))
                                  examples ", ")
                       (format " (line %d)." (with-current-buffer buf (line-number-at-pos (car (car examples)) t)))))))
      (when-let* ((long (cl-loop for p in (plist-get data :prose)
                                 for n = (length (well-formed--words (well-formed-para-text p)))
                                 when (> n 150) collect (cons n p)))
                  (worst (car (sort (copy-sequence long) (lambda (a b) (> (car a) (car b)))))))
        (add 'long-paragraph (min 70 (+ 20 (* 8 (length long))))
             (format "Break up %d paragraph%s of more than 150 words" (length long) (if (cdr long) "s" ""))
             "go to the longest" (go (well-formed-para-beg (cdr worst)))
             (format "The longest has %d words and starts %s" (car worst)
                     (+prose-analytics--quote (string-replace "\0" "" (well-formed-para-text (cdr worst)))))
             "One thought a paragraph lets a reader skip and come back."))
      (when-let* ((hard (car (sort (seq-filter (lambda (s) (>= (plist-get s :words) 80)) sections)
                                   (lambda (a b) (< (plist-get a :ease) (plist-get b :ease))))))
                  (gap (- ease (plist-get hard :ease)))
                  ((>= gap 12)))
        (add 'hard-section (min 80 (round (+ 15 gap)))
             (format "Make “%s” as easy to read as the rest" (plist-get hard :title))
             "go to the section" (go (plist-get hard :pos))
             (format "Its reading ease is %.0f, the whole text's is %.0f (higher is easier); it has %d words."
                     (plist-get hard :ease) ease (plist-get hard :words))))
      (when (and (>= (length sentences) 12)
                 (< (+prose-analytics--spread (mapcar #'cadr sentences)) 0.35))
        (add 'even 30 "Mix short sentences with long ones" nil nil
             (format "The %d sentences are nearly all the same length, about %d words: that reads like a list."
                     (length sentences) (round (/ (float nwords) (length sentences))))))
      (when-let* (((>= (length sections) 4)) ((>= nwords 800))
                  (big (car (sort (copy-sequence sections) (lambda (a b) (> (plist-get a :words) (plist-get b :words))))))
                  (share (/ (float (plist-get big :words)) nwords))
                  ((> share 0.5)))
        (add 'one-section (round (* 60 share))
             (format "Divide “%s”, or move parts of it" (plist-get big :title))
             "go to the section" (go (plist-get big :pos))
             (format "It holds %.0f%% of the words; the other %d sections share the rest."
                     (* 100 share) (1- (length sections)))))
      (when (and (null sections) (>= nwords 700)
                 (not (seq-some (lambda (p) (eq (well-formed-para-kind p) 'heading)) (plist-get data :paras))))
        (add 'no-headings 35 "Give the text headings" nil nil
             (format "%d words without one: about %d minutes of reading with nothing to hold on to."
                     nwords (max 1 (round nwords 238))))))
    (seq-take (+analytics-suggest-sort out) 10)))

(defun +prose-analytics--history (&optional put)
  "The history: an alist of file to ((DAY WORDS SCORE EASE) …), newest first.
PUT, (FILE WORDS SCORE EASE), is noted for today first."
  (let ((all (and (file-readable-p +prose-analytics-history-file)
                  (ignore-errors (with-temp-buffer (insert-file-contents +prose-analytics-history-file)
                                                   (read (current-buffer)))))))
    (when put
      (let* ((day (format-time-string "%F")) (entry (assoc (car put) all))
             (days (seq-remove (lambda (d) (equal (car d) day)) (cdr entry)))
             (print-length nil) (print-level nil))
        (setq all (cons (cons (car put) (seq-take (cons (cons day (cdr put)) days) 400))
                        (delq entry all)))
        (make-directory (file-name-directory +prose-analytics-history-file) t)
        (with-file-modes #o600
          (with-temp-file +prose-analytics-history-file (prin1 all (current-buffer))))))
    all))

(defun +prose-analytics-text-data (buffer scope place)
  "Everything about BUFFER (or, SCOPE `section', the heading at PLACE)."
  (require 'well-formed-report)
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let (beg end title)
          (when (eq scope 'section)
            (goto-char (or place (point)))
            (unless (ignore-errors (outline-back-to-heading t) t)
              (user-error "Point is under no heading there"))
            (setq beg (point) title (string-trim (buffer-substring-no-properties
                                                  (point) (line-end-position))
                                                 "[*# \t]+")
                  end (progn (outline-end-of-subtree) (point))))
          (let* ((data (well-formed-report-data beg end))
                 (data (append (list :title title :scope scope) data)))
            (setq data (plist-put data :sections (+prose-analytics-sections data)))
            (plist-put data :suggestions (+prose-analytics-suggestions data))))))))

;;;; Many texts

(defun +prose-analytics--root (scope source)
  "The directory of SCOPE, seen from the buffer SOURCE."
  (pcase scope
    ('vault (expand-file-name +prose-analytics-vault))
    ('everything (expand-file-name "~/"))
    ('project (with-current-buffer (if (buffer-live-p source) source (current-buffer))
                (if-let* ((project (project-current))) (expand-file-name (project-root project))
                  (user-error "%s is in no project" (buffer-name)))))))

(defvar +prose-analytics--index nil "(TIME-OF-FILE . TABLE), the index as last read.")

(defun +prose-analytics--table ()
  "The index, read anew only when its file has changed."
  (let ((time (file-attribute-modification-time (file-attributes +prose-index-file))))
    (unless (and +prose-analytics--index (equal (car +prose-analytics--index) time))
      (setq +prose-analytics--index (cons time (+prose-index-read))))
    (cdr +prose-analytics--index)))

(defun +prose-analytics-many-suggestions (sum records)
  "What to do about the texts of RECORDS, whose SUM is `+prose-index-sum'."
  (let (out)
    ;; Ten at most in the end: a longer list is not read.
    (cl-flet ((visit (file &optional line)
                (lambda ()
                  (find-file-other-window file)
                  (when line (goto-char (point-min)) (forward-line (1- line))))))
      ;; A rule: how much the mean score would rise without it.
      (pcase-dolist (`(,id ,count ,level ,files (,file ,line ,text)) (seq-take (plist-get sum :rules) 10))
        (let ((gain (/ (cl-loop for r in records
                                for words = (plist-get r :words) for rules = (plist-get r :rules)
                                for all = (cl-loop for rule in rules sum (+prose-index-weight rule))
                                for own = (if-let* ((rule (assq id rules))) (+prose-index-weight rule) 0)
                                sum (* words (- (+prose-analytics--weight-score (- all own) words)
                                                (+prose-analytics--weight-score all words))))
                       (float (max 1 (plist-get sum :words))))))
          (when (>= gain 0.5)
            (push (list :id (format "many:%s" id) :impact (+prose-analytics--impact gain)
                        :title (format "%s in %s: %+.0f points on average"
                                       (+prose-analytics--rule-title id count) (+prose-analytics--files files) gain)
                        :does (format "the most are in %s" (file-name-nondirectory file))
                        :do (visit file line)
                        :why (delq nil (list (+prose-analytics--rule-why id)
                                             (unless (string-empty-p text)
                                               (format "For example %s (%s, line %d)."
                                                       (+prose-analytics--quote text)
                                                       (file-name-nondirectory file) line))
                                             (and (eq level 'error) "These are mistakes, not matters of style."))))
                  out))))
      ;; A file: weak, long, and still being worked on.
      (let ((month (- (float-time) (* 30 86400))))
        (dolist (r (seq-take (sort (seq-filter (lambda (r) (and (>= (plist-get r :words) 200)
                                                                (< (plist-get r :score) 50)
                                                                (> (plist-get r :mtime) month)))
                                               records)
                                   (lambda (a b) (> (* (- 100 (plist-get a :score)) (sqrt (plist-get a :words)))
                                                    (* (- 100 (plist-get b :score)) (sqrt (plist-get b :words))))))
                             3))
          (push (list :id (format "file:%s" (plist-get r :file))
                      :impact (min 75 (round (* (- 100 (plist-get r :score)) 0.6)))
                      :title (format "Revise %s: score %d with %d words" (file-name-nondirectory (plist-get r :file))
                                     (plist-get r :score) (plist-get r :words))
                      :does "open its own page"
                      :do (let ((file (plist-get r :file))) (lambda () (+prose-analytics--open-file file)))
                      :why (list (format "Changed %s, so you are still at it.  Most of all: %s."
                                         (format-time-string "%F" (plist-get r :mtime))
                                         (mapconcat (lambda (rule) (format "%d× %s" (nth 1 rule) (nth 0 rule)))
                                                    (seq-take (sort (copy-sequence (plist-get r :rules))
                                                                    (lambda (a b) (> (+prose-index-weight a) (+prose-index-weight b))))
                                                              3)
                                                    ", "))))
                out)))
      (when-let* ((hard (car (sort (seq-filter (lambda (r) (>= (plist-get r :words) 300)) records)
                                   (lambda (a b) (< (plist-get a :ease) (plist-get b :ease))))))
                  (gap (- (plist-get sum :ease) (plist-get hard :ease)))
                  ((and (cdr records) (>= gap 20))))
        (push (list :id (format "hard:%s" (plist-get hard :file)) :impact (min 45 (round gap))
                    :title (format "%s is much harder to read than the rest" (file-name-nondirectory (plist-get hard :file)))
                    :does "open its own page"
                    :do (let ((file (plist-get hard :file))) (lambda () (+prose-analytics--open-file file)))
                    :why (list (format "Reading ease %d; the average is %.0f (higher is easier)."
                                       (plist-get hard :ease) (plist-get sum :ease))))
              out)))
    (seq-take (+analytics-suggest-sort out) 10)))

(defun +prose-analytics-many-data (scope source &optional days)
  "Everything about the texts of SCOPE seen from SOURCE, changed in DAYS days."
  (require 'well-formed-report)
  (let* ((root (+prose-analytics--root scope source))
         (files (+prose-index-files root)) (table (+prose-analytics--table))
         (records (+prose-index-records files table (and days (- (float-time) (* days 86400)))))
         (sum (+prose-index-sum records)))
    (list :scope scope :root root :files files :stale (+prose-index-stale files table)
          :known (seq-count (lambda (f) (gethash f table)) files)
          :records records :sum sum :suggestions (+prose-analytics-many-suggestions sum records))))

(defun +prose-analytics--groups (records key)
  "RECORDS by KEY, a function: ((NAME WORDS SCORE FILES) …), means by words."
  (mapcar (lambda (group)
            (let ((words (apply #'+ (mapcar (lambda (r) (plist-get r :words)) (cdr group)))))
              (list (car group) words
                    (/ (cl-loop for r in (cdr group) sum (* (plist-get r :words) (plist-get r :score)))
                       (float (max 1 words)))
                    (length (cdr group)))))
          (seq-group-by key records)))

;;;; Drawing

(defun +prose-analytics--heading (text)
  "Insert the heading TEXT."
  (insert "\n" (propertize text 'face '(:inherit (bold font-lock-keyword-face) :height 1.15)) "\n\n"))

(defun +prose-analytics--figure (value label)
  "Insert VALUE large and LABEL beside it."
  (insert (propertize (format "%10s" value) 'face '(:inherit bold :height 1.3))
          "  " (propertize label 'face 'shadow) "\n"))

(defun +prose-analytics--number (n)
  "N with commas between the thousands."
  (let ((s (number-to-string (round n))))
    (while (string-match "\\`\\(-?[0-9]+\\)\\([0-9]\\{3\\}\\)" s)
      (setq s (replace-match "\\1,\\2" nil nil s)))
    s))

(defun +prose-analytics--row (name score words more do)
  "Insert a row: NAME, SCORE as a bar, WORDS, MORE; RET there calls DO."
  (let ((start (point)))
    (insert "  " (string-pad (truncate-string-to-width name 38 nil nil "…") 39)
            (propertize (format "%3d " score) 'face (well-formed--score-face score))
            (string-pad (well-formed--bar (/ score 100.0) 14 (well-formed--score-face score)) 15)
            (format "%10s words" (+prose-analytics--number words))
            (propertize (concat "   " more) 'face 'shadow) "\n")
    (when do (put-text-property start (point) '+analytics-suggestion (list :do do)))))

(defun +prose-analytics--spark (values &optional low high)
  "VALUES as a line of blocks between LOW and HIGH."
  (let* ((low (or low (apply #'min values))) (high (or high (apply #'max values)))
         (span (max 1e-9 (- high low))))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (max 0 (min 7 (floor (* 7.999 (/ (- v low) (float span)))))))))
               values "")))

(defun +prose-analytics--insert-text (data)
  "Insert the page about one text, DATA."
  (let* ((buf (plist-get data :buf)) (words (length (plist-get data :words)))
         (score (alist-get 'overall (plist-get data :scores)))
         (ease (alist-get 'ease (plist-get data :read)))
         (sentences (plist-get data :sentences)) (sections (plist-get data :sections))
         (file (buffer-file-name buf)))
    (if (zerop words)
        (insert "\n  No prose here: headings, code and tables do not count.  s: another scope, f: another file.\n")
      (+prose-analytics--heading "Figures")
      (+prose-analytics--figure (format "%d" score) "of 100: the overall score")
      (+prose-analytics--figure (+prose-analytics--number words)
                                (format "words in %d sentences, about %d min to read" (length sentences)
                                        (max 1 (round words 238))))
      (+prose-analytics--figure (format "%.0f" ease) (format "reading ease (%s)" (well-formed--ease-band ease)))
      (+prose-analytics--figure (format "%.0f" (/ (float words) (max 1 (length sentences))))
                                (format "words a sentence; %d of more than 30"
                                        (seq-count (lambda (s) (> (cadr s) 30)) sentences)))
      (+prose-analytics--figure (format "%.1f" (/ (* 100.0 (length (plist-get data :findings))) words))
                                (format "findings in 100 words (%d in all)" (length (plist-get data :findings))))
      (+prose-analytics--heading "Suggestions")
      (+analytics-suggest-insert (plist-get data :suggestions))
      (when (cdr sections)
        (+prose-analytics--heading "Sections compared")
        (dolist (s sections)
          (+prose-analytics--row (plist-get s :title) (plist-get s :score) (plist-get s :words)
                                 (format "ease %3.0f · %d finding%s" (plist-get s :ease) (plist-get s :findings)
                                         (if (= (plist-get s :findings) 1) "" "s"))
                                 (let ((pos (plist-get s :pos))) (lambda () (+prose-analytics--jump buf pos))))))
      (when-let* (((eq (plist-get data :scope) 'buffer)) (file)
                  (days (reverse (cdr (assoc file (+prose-analytics--history
                                                   (list file words score (round ease)))))))
                  ((cdr days)))
        (+prose-analytics--heading "Over the days you looked")
        (pcase-dolist (`(,label ,index ,low ,high) '(("words" 1 0 nil) ("score" 2 0 100) ("reading ease" 3 0 100)))
          (let ((values (mapcar (lambda (d) (nth index d)) (last days 60))))
            (insert (format "  %-13s %s  %s → %s\n" label
                            (propertize (+prose-analytics--spark values low high) 'face 'success)
                            (+prose-analytics--number (car values))
                            (+prose-analytics--number (car (last values)))))))
        (insert (propertize (format "  %s to %s\n" (caar (last days 60)) (caar (last days))) 'face 'shadow)))
      (insert "\n")
      (well-formed-report-insert data))))

(defun +prose-analytics--status (data)
  "What of the texts of DATA is checked, in a line."
  (let ((stale (length (plist-get data :stale))))
    (propertize
     (cond (+prose-index-progress
           (format "Checking in the background: %d of %d files.  K stops it; what is done stays."
                   (car +prose-index-progress) (cdr +prose-index-progress)))
          ((zerop stale) "Every file is checked as it is now.")
          (t (format "%d file%s new or changed since the last check.  c checks them."
                     stale (if (= stale 1) " is" "s are"))))
     'face (if (or +prose-index-progress (> stale 0)) 'warning 'shadow)
     '+prose-analytics-status t)))

(defun +prose-analytics--insert-many (data)
  "Insert the page about many texts, DATA."
  (let* ((sum (plist-get data :sum)) (records (plist-get data :records)) (root (plist-get data :root))
         (sentences (max 1 (plist-get sum :sentences))) (words (plist-get sum :words))
         (open (lambda (file) (lambda () (+prose-analytics--open-file file)))))
    (insert "\n  " (+prose-analytics--status data) "\n")
    (if (zerop words)
        (insert "\n  Nothing to show yet.\n")
      (+prose-analytics--heading "Figures")
      (+prose-analytics--figure (+prose-analytics--number (plist-get sum :files))
                                (format "texts with prose (of %s files; the same text twice counts once)"
                                        (+prose-analytics--number (length (plist-get data :files)))))
      (+prose-analytics--figure (+prose-analytics--number words)
                                (if (< words 14000) (format "words, about %d min to read" (max 1 (round words 238)))
                                  (format "words, about %.0f h to read" (/ words 238.0 60))))
      (+prose-analytics--figure (format "%.0f" (plist-get sum :score)) "of 100: the score of the average word")
      (+prose-analytics--figure (format "%.0f" (plist-get sum :ease))
                                (format "reading ease (%s)" (well-formed--ease-band (plist-get sum :ease))))
      (+prose-analytics--figure (format "%.0f" (/ (float words) sentences))
                                (format "words a sentence; %.0f%% have more than 30"
                                        (/ (* 100.0 (plist-get sum :long)) sentences)))
      (+prose-analytics--heading "Suggestions")
      (+analytics-suggest-insert (plist-get data :suggestions))
      (+prose-analytics--heading "Texts that need work most (RET: the text's own page)")
      (dolist (r (seq-take (sort (seq-filter (lambda (r) (>= (plist-get r :words) 50)) records)
                                 (lambda (a b) (> (* (- 100 (plist-get a :score)) (sqrt (plist-get a :words)))
                                                  (* (- 100 (plist-get b :score)) (sqrt (plist-get b :words))))))
                           12))
        (+prose-analytics--row (file-relative-name (plist-get r :file) root) (plist-get r :score) (plist-get r :words)
                               (format "ease %3d · changed %s" (plist-get r :ease)
                                       (format-time-string "%F" (plist-get r :mtime)))
                               (funcall open (plist-get r :file))))
      (+prose-analytics--heading "What comes up most")
      (let* ((rules (seq-take (sort (copy-sequence (plist-get sum :rules)) (lambda (a b) (> (nth 1 a) (nth 1 b)))) 12))
             (top (max 1 (or (nth 1 (car rules)) 1))))
        (pcase-dolist (`(,id ,count ,_ ,files . ,_) rules)
          (insert (format "  %-22s %7s " id (+prose-analytics--number count))
                  (string-pad (well-formed--bar (/ (float count) top) 24) 25)
                  (propertize (format "%5.1f in 1,000 words · %s\n" (/ (* 1000.0 count) words)
                                      (+prose-analytics--files files))
                              'face 'shadow))))
      (let ((months (sort (+prose-analytics--groups
                           records (lambda (r) (format-time-string "%Y-%m" (plist-get r :mtime))))
                          (lambda (a b) (string< (car a) (car b))))))
        (when (cdr months)
          (+prose-analytics--heading "By month of the last change")
          (pcase-dolist (`(,month ,words ,score ,files) (last months 12))
            (+prose-analytics--row month (round score) words (+prose-analytics--files files) nil))))
      (let ((folders (sort (+prose-analytics--groups
                            records (lambda (r)
                                      (let ((parts (split-string (file-relative-name (plist-get r :file) root) "/")))
                                        (if (cdr parts) (concat (car parts) "/") "(at the top)"))))
                           (lambda (a b) (> (nth 1 a) (nth 1 b))))))
        (when (cdr folders)
          (+prose-analytics--heading "Folders")
          (pcase-dolist (`(,folder ,words ,score ,files) (seq-take folders 12))
            (+prose-analytics--row folder (round score) words (+prose-analytics--files files) nil)))))))

(defun +prose-analytics--read ()
  "Work out what the page shows, for its scope."
  (setq +prose-analytics--data
        (if (memq +prose-analytics--scope '(section buffer))
            (progn
              (unless (buffer-live-p +prose-analytics--source) (user-error "The text's buffer is gone (f: another file)"))
              (+prose-analytics-text-data +prose-analytics--source +prose-analytics--scope +prose-analytics--place))
          (+prose-analytics-many-data +prose-analytics--scope +prose-analytics--source +prose-analytics--days))))

(defun +prose-analytics--name (data)
  "What DATA is about, for the page's title."
  (if-let* ((root (plist-get data :root)))
      (concat (abbreviate-file-name root)
              (if +prose-analytics--days (format ", changed in the last %d days" +prose-analytics--days) ""))
    (concat (buffer-name (plist-get data :buf))
            (if-let* ((title (plist-get data :title))) (format ": %s" title) ""))))

(defun +prose-analytics--render ()
  "Fill the page."
  (let ((data (+prose-analytics--read)) (inhibit-read-only t))
    (erase-buffer)
    (insert (propertize "Prose analytics" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (format "%s · %s · local only\n" +prose-analytics--scope (+prose-analytics--name data))
                        'face 'shadow))
    (if (plist-get data :root) (+prose-analytics--insert-many data) (+prose-analytics--insert-text data))
    (goto-char (point-min))))

(defvar-keymap +prose-analytics-mode-map
  :parent special-mode-map)

(define-derived-mode +prose-analytics-mode special-mode "Prose Analytics"
  "Figures and suggestions about a text or many."
  :interactive nil
  (setq truncate-lines t
        +analytics-suggest-file +prose-analytics-dismissed-file
        +analytics-suggest-refresh #'+prose-analytics-refresh))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+prose-analytics-mode 'normal)))

(defun +prose-analytics-refresh ()
  "Read everything again and redraw, staying on the line."
  (interactive)
  (let ((line (line-number-at-pos)))
    (+prose-analytics--render)
    (forward-line (1- line))))

;;;; Checking what changed

(defvar +prose-analytics--timer nil "Shows how far the check is while it runs.")

(defun +prose-analytics--page-buffer ()
  "The page's buffer, or nil."
  (get-buffer "*prose analytics*"))

(defun +prose-analytics--tick ()
  "Write into the page how far the check is; stop when it has ended."
  (let ((page (+prose-analytics--page-buffer)))
    (if (not (and +prose-index-progress page))
        (when (timerp +prose-analytics--timer) (cancel-timer +prose-analytics--timer))
      (when (get-buffer-window page 'visible)
        (with-current-buffer page
          (when-let* (((plist-get +prose-analytics--data :root))
                      (pos (text-property-any (point-min) (point-max) '+prose-analytics-status t))
                      (inhibit-read-only t))
            (save-excursion
              (goto-char pos)
              (delete-region pos (next-single-property-change pos '+prose-analytics-status nil (point-max)))
              (insert (+prose-analytics--status +prose-analytics--data)))))))))

(defun +prose-analytics-check (&optional ask)
  "Check the files that are new or changed, in the background.
With ASK, more than `+prose-analytics-ask-above' bytes only after a yes."
  (interactive)
  (let* ((stale (or (plist-get +prose-analytics--data :stale)
                    (user-error "Nothing has changed since the last check")))
         (bytes (cl-loop for f in stale sum (or (file-attribute-size (file-attributes f)) 0)))
         (page (current-buffer)))
    (when (or (not ask) (< bytes +prose-analytics-ask-above)
              ;; About 100 KB a second, measured on the thinkpad.
              (y-or-n-p (format "Check %d files (%.0f MB)?  Up to %d min in the background, at low priority "
                                (length stale) (/ bytes 1e6) (max 1 (round bytes 6000000)))))
      (+prose-index-update
       stale
       (lambda (worked)
         (when (buffer-live-p page)
           (with-current-buffer page
             (when (plist-get +prose-analytics--data :root) (+prose-analytics-refresh))))
         (message (if worked "The prose files are checked (+prose/analytics)"
                    "The check of the prose files was stopped; what was done stays"))))
      (when (timerp +prose-analytics--timer) (cancel-timer +prose-analytics--timer))
      (setq +prose-analytics--timer (run-with-timer 1 2 #'+prose-analytics--tick))
      (+prose-analytics--tick))))

(defun +prose-analytics--show ()
  "Draw the page; many texts: check what changed too."
  (+prose-analytics--render)
  (when (and (plist-get +prose-analytics--data :stale) (not +prose-index-progress))
    (+prose-analytics-check t)))

;;;; Commands

(defun +prose-analytics-scope (scope)
  "Show SCOPE: a section, the buffer, the project, the vault or everything."
  (interactive
   (list (let ((completion-extra-properties
                (list :display-sort-function #'identity
                      :annotation-function
                      (lambda (s) (concat "  " (alist-get (intern s) +prose-analytics-scopes))))))
           (intern (completing-read "Scope: " (mapcar (lambda (s) (symbol-name (car s))) +prose-analytics-scopes)
                                    nil t)))))
  (let ((before +prose-analytics--scope))
    (setq +prose-analytics--scope scope)
    (condition-case err (+prose-analytics--show)
      (user-error (setq +prose-analytics--scope before) (signal (car err) (cdr err))))))

(defun +prose-analytics-range (days)
  "Many texts: only those changed in the last DAYS days (nil: all)."
  (interactive
   (progn
     (unless (plist-get +prose-analytics--data :root)
       (user-error "The range is for many texts (s: project, vault or everything)"))
     (let ((ranges '(("7 days" . 7) ("30 days" . 30) ("90 days" . 90) ("a year" . 365) ("all"))))
       (list (cdr (assoc (completing-read "Changed in the last: " ranges nil t) ranges))))))
  (setq +prose-analytics--days days)
  (+prose-analytics--render))

(defun +prose-analytics--open-file (file)
  "Show the page of the text in FILE."
  (setq +prose-analytics--source (find-file-noselect file) +prose-analytics--place nil
        +prose-analytics--scope 'buffer)
  (+prose-analytics--render))

(defun +prose-analytics-file (file)
  "Show the page of another text, in FILE."
  (interactive
   (list (if-let* ((files (plist-get +prose-analytics--data :files))
                   (root (plist-get +prose-analytics--data :root)))
             (expand-file-name (completing-read "Text: " (mapcar (lambda (f) (file-relative-name f root)) files) nil t)
                               root)
           (read-file-name "Text: " nil nil t))))
  (+prose-analytics--open-file file))

(defun +prose-analytics--digest (&optional data)
  "DATA, by default the page's, as plain text for a question."
  (let ((data (or data +prose-analytics--data)))
    (concat
     (if-let* ((sum (plist-get data :sum)))
         (format "%d texts under %s, %d words, mean score %.0f of 100, reading ease %.0f, %d of %d sentences longer than 30 words.\nMost frequent findings: %s\n"
                 (plist-get sum :files) (abbreviate-file-name (plist-get data :root)) (plist-get sum :words)
                 (plist-get sum :score) (plist-get sum :ease) (plist-get sum :long) (plist-get sum :sentences)
                 (mapconcat (lambda (r) (format "%s %d" (nth 0 r) (nth 1 r))) (seq-take (plist-get sum :rules) 10) ", "))
       (format "%s: %d words, score %d of 100, reading ease %.0f, %d sentences, %s.\nSections: %s\n"
               (buffer-name (plist-get data :buf)) (length (plist-get data :words))
               (alist-get 'overall (plist-get data :scores)) (alist-get 'ease (plist-get data :read))
               (length (plist-get data :sentences)) (if (equal (plist-get data :lang) "de") "German" "English")
               (or (mapconcat (lambda (s) (format "%s (%d words, score %d, ease %.0f)" (plist-get s :title)
                                                  (plist-get s :words) (plist-get s :score) (plist-get s :ease)))
                              (seq-take (plist-get data :sections) 20) "; ")
                   "none")))
     "\nSuggestions counted from the text:\n"
     (mapconcat (lambda (s) (format "- (%d) %s  %s" (plist-get s :impact) (plist-get s :title)
                                    (string-join (plist-get s :why) " ")))
                (seq-take (plist-get data :suggestions) 12) "\n"))))

(defun +prose-analytics-ask (question)
  "Ask an agent QUESTION about the text or texts; it can read them itself."
  (interactive (list (progn (autoload-do-load (symbol-function '+analytics-ask))
                            (+analytics-ask-read "Ask about this prose: "))))
  (let* ((data +prose-analytics--data) (root (plist-get data :root))
         (source (plist-get data :buf)) (file (and source (buffer-file-name source))))
    (+analytics-ask
     :title "how the user's prose reads (structure, clarity, style); judge the text itself, not only its figures, and show each change as before and after"
     :question question :buffer (current-buffer) :digest (+prose-analytics--digest)
     :sources (delq nil
                    (list (and source (cons (format "the text, as it is in Emacs now: buffer_text on \"%s\"; its file"
                                                    (buffer-name source))
                                            (or file "none")))
                          (and root (cons "the texts (org, md, txt, tex, rst, adoc)" root))
                          (and root (cons "the figures of each file, one Lisp plist a line" +prose-index-file))))
     :elisp (if root '(("(+prose-index-sum (+prose-index-records (+prose-index-files DIRECTORY) (+prose-index-read)))"
                        . "the figures of all texts under DIRECTORY"))
              (list (cons (format "(with-current-buffer %S (well-formed-check))" (buffer-name source))
                          "the findings: (BEG END RULE LEVEL MESSAGE FIXES ORIGINAL)"))))))

;;;; The one tip

(defvar +prose-tips-file (+prose-analytics--cache "prose-tips.eld")
  "Where the tips given so far are kept, so that none comes twice.")

(defun +prose--tips ()
  "The tips given so far, newest first: ((TIME . TEXT) …)."
  (and (file-readable-p +prose-tips-file)
       (ignore-errors (with-temp-buffer (insert-file-contents +prose-tips-file) (read (current-buffer))))))

(defun +prose-tip-prompt (data)
  "What a model is asked for the one tip about DATA."
  (concat "You are an editor.  Below are the figures of somebody's prose with quotes from it"
          (if (plist-get data :buf) ", and the start of the text itself" "") ".\n"
          "Give the ONE change that would improve the writing most, as a habit to take on.  Rest it on the "
          "figures or a quote, and show it on one of their own sentences: before, then after.  At most 60 words, "
          "plain text on one line, no preamble, no praise.  Answer in English; keep quotes in their language.\n"
          (when-let* ((tips (seq-take (+prose--tips) 8)))
            (concat "Not again what these said:\n" (mapconcat (lambda (tip) (concat "- " (cdr tip))) tips "\n") "\n"))
          "\n<figures>\n" (+prose-analytics--digest data) "\n</figures>\n"
          (when-let* ((buf (plist-get data :buf)))
            (concat "<text>\n"
                    (with-current-buffer buf
                      (save-restriction
                        (widen)
                        (buffer-substring-no-properties
                         (plist-get data :beg) (min (plist-get data :end) (+ (plist-get data :beg) 6000)))))
                    "\n</text>\n"))))

;;;###autoload
(defun +prose/tip (&optional list)
  "One tip for your writing, from the text you are in (or the page's scope).
With prefix arg LIST, the tips given so far instead.  The figures, quotes
and the start of the text go to the model."
  (interactive "P")
  (if list
      (let ((tips (or (+prose--tips) (user-error "No tips yet"))))
        (with-current-buffer (get-buffer-create "*prose tips*")
          (let ((inhibit-read-only t))
            (erase-buffer)
            (pcase-dolist (`(,time . ,text) tips)
              (insert (propertize time 'face 'shadow) "  " text "\n\n")))
          (goto-char (point-min))
          (special-mode)
          (visual-line-mode 1)
          (pop-to-buffer (current-buffer))))
    (unless (require 'familiar nil t) (user-error "familiar isn't available"))
    (let* ((data (if (derived-mode-p '+prose-analytics-mode) +prose-analytics--data
                   (+prose-analytics-text-data (current-buffer) 'buffer nil)))
           (words (or (plist-get (plist-get data :sum) :words) (length (plist-get data :words))))
           (model (alist-get 'smart familiar-models)))
      (when (< words 40) (user-error "Too little prose here for a tip"))
      (message "✦ Looking for the one tip…")
      (familiar-request
       (+prose-tip-prompt data) :task 'review :model model
       :callback (lambda (response _info)
                   (if (not (stringp response)) (message "No tip: the request failed")
                     (let ((text (string-trim response)) (print-length nil) (print-level nil)
                           (message-truncate-lines nil))
                       (make-directory (file-name-directory +prose-tips-file) t)
                       (with-file-modes #o600
                         (with-temp-file +prose-tips-file
                           (prin1 (seq-take (cons (cons (format-time-string "%F %R") text) (+prose--tips)) 100)
                                  (current-buffer))))
                       (message "%s %s" (propertize (format "✦ Tip (%s):" model) 'face 'shadow) text))))))))

;;;; Opening it

(defun +prose-analytics--text-buffer ()
  "The buffer to look at: this one if it holds prose, else the latest that does."
  (seq-find (lambda (b) (with-current-buffer b
                          (and (derived-mode-p 'text-mode) (not (string-prefix-p " " (buffer-name))))))
            (cons (current-buffer) (buffer-list))))

;;;###autoload
(defun +prose/analytics (&optional scope)
  "How the text you are in reads, with what to do about it, the most worth
it first.  SCOPE (or s on the page) is one of `+prose-analytics-scopes'."
  (interactive)
  (let* ((here (current-buffer)) (source (+prose-analytics--text-buffer))
         (place (and source (with-current-buffer source (point-marker))))
         (page (get-buffer-create "*prose analytics*")))
    (with-current-buffer page
      (unless (derived-mode-p '+prose-analytics-mode) (+prose-analytics-mode))
      ;; From the page itself (key 7): the text it is about stays.
      (unless (and (eq here page) (buffer-live-p +prose-analytics--source))
        (setq +prose-analytics--source source +prose-analytics--place place
              +prose-analytics--scope (if source 'buffer 'vault)))
      (when scope (setq +prose-analytics--scope scope))
      (pop-to-buffer page)
      (+prose-analytics--show))))

(provide '+prose-analytics)
;;; +prose-analytics.el ends here
