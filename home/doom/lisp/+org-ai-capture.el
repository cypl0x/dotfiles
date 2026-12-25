;;; lisp/+org-ai-capture.el --- Write it down; an agent files it -*- lexical-binding: t; -*-
;;
;;   SPC n x      write entries for the vault, from anywhere (a selection is
;;                put in); C-c C-c files them, C-c C-k cancels
;;   SPC n X      the Org item at point: to where it belongs in the vault
;;   SPC m C      write entries for this Org buffer only
;;
;; How it goes:
;;
;; 1. C-c C-c puts what you wrote into the inbox at once, with the time, as
;;    org-capture would.  From there nothing can be lost: not by a failed
;;    request, not by a closed Emacs.
;; 2. In the background familiar asks a model where each entry belongs.  It
;;    gets the vault's own rules (the sections Tasks and Places of the vault's
;;    CLAUDE.md), the open headings, the tags in use and where you were when
;;    you wrote.  It can look things up: read a heading, search the texts.
;; 3. The entry is moved there, or stays; it may get a state and tags, only
;;    ones in use.  Your text stays as you wrote it.
;; 4. *Filed into the vault* says what went where and why, and names what the
;;    vault holds already on the same thing.  Every line can be changed: go
;;    there, another place (yours, or in words for the model), the inbox, out.
;;
;; Who answers is familiar's choice for the task `capture': a coding agent on
;; the subscription (`familiar-request-via'), or the API.  C-c C-a in the
;; capture buffer takes the other one for this time, C-u C-c C-c a stronger
;; model.
;;
;; Reading the vault visits no file: the texts are scanned, so Emacs does not
;; stop, and only the file something is filed into is opened.  A buffer you
;; have unsaved edits in gets its entry and stays unsaved.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defvar org-directory)
(defvar org-todo-keywords)
(defvar org-inhibit-logging)
(defvar gptel-tools)
(defvar evil-state)
(defvar familiar-task-tiers)
(defvar familiar-task-effort)
(declare-function familiar-request "ext:familiar" (prompt &rest args))
(declare-function familiar-via "ext:familiar" (task))
(declare-function familiar--model "ext:familiar" (task &optional escalate))
(declare-function gptel-make-tool "ext:gptel" (&rest slots))
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function org-get-tags "org" (&optional epom local))
(declare-function org-get-todo-state "org" ())
(declare-function org-set-tags "org" (tags))
(declare-function org-todo "org" (&optional arg))
(declare-function org-current-level "org" ())
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading element))
(declare-function org-end-of-meta-data "org" (&optional full))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-reveal "org" (&optional siblings))
(declare-function org-store-link "ol" (arg &optional interactive?))
(declare-function org-link-display-format "ol" (s))
(declare-function org-id-new "org-id" (&optional prefix))
(declare-function evil-make-overriding-map "ext:evil-core" (keymap &optional state copy))
(declare-function evil-insert-state "ext:evil-states" (&optional arg))

(defgroup +vault-capture nil "Captures that a model files." :group 'org)

(defcustom +vault-capture-exclude
  "\\`\\(?:archive\\|agent\\|lisp\\|test\\|roam/daily\\)/\\|\\(?:\\`\\|/\\)[.#]\\|[~#]\\'"
  "Vault files nothing is filed into (a regexp on the name in the vault).
Finished tasks, reports by agents, the journal, code."
  :type 'regexp)

(defcustom +vault-capture-max-depth 3
  "Heading levels the model is shown."
  :type 'natnum)

(defcustom +vault-capture-max-headings 60
  "Files with more headings than this side by side are shown without them.
Flashcards, a list of questions: a new entry there is one more, not a part
of one.  The inbox is always shown whole."
  :type 'natnum)

(defcustom +vault-capture-rules '("CLAUDE.md" "Tasks" "Places")
  "Where the vault's own rules are: a Markdown file and the sections to send."
  :type '(cons file (repeat string)))

(defun +vault-capture--inbox () (expand-file-name "inbox.org" org-directory))

(defmacro +vault-capture--wide (&rest body)
  "Run BODY in the whole buffer, then be where one was."
  (declare (indent 0) (debug t))
  `(save-excursion (save-restriction (widen) ,@body)))

;;;; Reading Org texts without visiting them

(cl-defstruct (+vault-item (:constructor +vault-item-create))
  "A place: a file or buffer (LEVEL 0) or a heading of one.
SOURCE is the file name or the buffer, LINE the heading's line as it is
written and POSITION where it was; STATE its keyword."
  source level title line position state tags)

(defun +vault-capture--keywords ()
  "Todo keywords, as (ALL . DONE)."
  (let (all done)
    (dolist (sequence (default-value 'org-todo-keywords))
      (let* ((words (mapcar (lambda (w) (if (consp w) (car w) w)) (if (stringp (car sequence)) sequence (cdr sequence))))
             (words (mapcar (lambda (w) (replace-regexp-in-string "(.*)\\'" "" w)) words))
             (bar (cl-position "|" words :test #'equal)))
        (setq done (append done (if bar (nthcdr (1+ bar) words) (last words)))
              all (append all (remove "|" words)))))
    (cons all done)))

(defun +vault-capture--text (source)
  "The text of SOURCE, a file or a buffer; of a visited file as it is in Emacs."
  (if-let* ((buffer (if (bufferp source) source (find-buffer-visiting source))))
      (with-current-buffer buffer
        (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))
    (if (file-readable-p source)
        (with-temp-buffer (insert-file-contents source) (buffer-string))
      "")))

(defun +vault-capture--scan (source &optional title)
  "The places in SOURCE: itself, then its open headings, in order.
What is done or archived is left out with everything under it.  TITLE is
the source's name when its text gives none."
  (let* ((keywords (+vault-capture--keywords))
         (state-re (concat "\\`" (regexp-opt (car keywords) t) "\\(?: \\|\\'\\)"))
         (case-fold-search t)
         items closed)
    (with-temp-buffer
      (insert (+vault-capture--text source))
      (goto-char (point-min))
      (push (+vault-item-create
             :source source :level 0 :position 1
             :title (or (save-excursion
                          (and (re-search-forward "^#\\+title:[ \t]*\\(.+\\)$" 4000 t)
                               (string-trim (match-string 1))))
                        title (if (bufferp source) (buffer-name source) (file-name-base source)))
             :tags (save-excursion
                     (and (re-search-forward "^#\\+filetags:[ \t]*:\\(.+\\):" 4000 t)
                          (split-string (match-string 1) ":" t))))
            items)
      (setq case-fold-search nil)
      (while (re-search-forward "^\\(\\*+\\) +\\(.*\\)$" nil t)
        (let* ((level (length (match-string 1)))
               (line (match-string 0)) (position (match-beginning 0))
               (rest (string-trim (match-string 2)))
               (state (and (string-match state-re rest)
                           (prog1 (match-string 1 rest) (setq rest (substring rest (match-end 0))))))
               (tags (and (string-match "\\(?:\\`\\|[ \t]\\):\\([[:alnum:]_@#%:]+\\):\\'" rest)
                          (prog1 (split-string (match-string 1 rest) ":" t)
                            (setq rest (string-trim (substring rest 0 (match-beginning 0))))))))
          (when (and closed (<= level closed)) (setq closed nil))
          (cond (closed nil)
                ((or (member state (cdr keywords)) (member "ARCHIVE" tags)) (setq closed level))
                (t (push (+vault-item-create
                          :source source :level level :line line :position position :state state :tags tags
                          :title (replace-regexp-in-string "\\`\\[#.\\][ \t]*" "" rest))
                         items))))))
    (nreverse items)))

(defun +vault-capture--files ()
  "The vault's Org files that entries may go into, the inbox first."
  (let* ((root (file-name-as-directory (expand-file-name org-directory)))
         (taken (lambda (file) (not (string-match-p +vault-capture-exclude (file-relative-name file root)))))
         (files (and (file-directory-p root)
                     (seq-filter taken (directory-files-recursively
                                        root "\\.org\\'" nil
                                        (lambda (dir) (funcall taken (file-name-as-directory dir)))))))
         (inbox (+vault-capture--inbox)))
    (cons inbox (delete inbox files))))

(defun +vault-capture--places (scope)
  "Every place in SCOPE: the symbol `vault', or an Org buffer."
  (if (bufferp scope)
      (+vault-capture--scan scope)
    (mapcan #'+vault-capture--scan (+vault-capture--files))))

(defun +vault-capture--source-name (source)
  (if (bufferp source) (buffer-name source) (file-relative-name source org-directory)))

(defun +vault-capture--shown (places)
  "Those of PLACES the model is shown, numbered by their order here."
  (cl-loop for (source . items) in (seq-group-by #'+vault-item-source places)
           for headings = (seq-filter (lambda (i) (<= 1 (+vault-item-level i) +vault-capture-max-depth)) items)
           append (if (and (stringp source) (not (equal source (+vault-capture--inbox)))
                           (> (length headings) +vault-capture-max-headings))
                      (list (car items))
                    (cons (car items) headings))))

(defun +vault-capture--without (places origins)
  "PLACES without the subtrees that start at the markers ORIGINS.
What is being filed must not be offered as its own new place."
  (let ((ranges (cl-loop for m in origins when (marker-buffer m)
                         collect (with-current-buffer (marker-buffer m)
                                   (+vault-capture--wide
                                    (goto-char m)
                                    (list (or (buffer-file-name) (current-buffer)) (point)
                                          (progn (org-end-of-subtree t t) (point))))))))
    (seq-remove (lambda (item)
                  (and (> (+vault-item-level item) 0)
                       (cl-some (pcase-lambda (`(,source ,beg ,end))
                                  (and (if (bufferp source) (eq source (+vault-item-source item))
                                         (and (stringp (+vault-item-source item))
                                              (or (equal source (+vault-item-source item))
                                                  (file-equal-p source (+vault-item-source item)))))
                                       (<= beg (+vault-item-position item)) (< (+vault-item-position item) end)))
                                ranges)))
                places)))

;;;; Asking

;; Compared on eight entries (2026-12-25): sonnet looked things up, kept the
;; vault's rules and saw what was there already, in 11 s with low effort;
;; haiku never looked and put some under headings that only sounded right.
(with-eval-after-load 'familiar
  (unless (assq 'capture familiar-task-tiers) (push '(capture . smart) familiar-task-tiers))
  (unless (assq 'capture familiar-task-effort) (push '(capture . low) familiar-task-effort)))

(defconst +vault-capture-system
  "You file entries that the user just wrote into their Org notes.

You get the places there are, each with a number: [N] is a file, and indented under it its \
open headings.  For every new entry, numbered {K}, decide where it belongs: under the heading or \
file whose subject it is.  Judge by meaning.  Keep to the rules of these notes, if they are given; \
they outrank your taste.  An entry that is only loosely related to a heading does not go under it: \
then the file itself is the place.  When unsure, leave it in the inbox, at the top of its file.

Before you decide, look up what the titles do not tell: `vault_read' gives a heading's text, \
`vault_search' finds words in all texts.  Look also whether the same thing is there already.  A few \
look-ups are enough.

Answer with JSON only, no text around it:
{\"placements\": [{\"entry\": K, \"under\": N, \"why\": \"a few words\"}, …]}
one object per entry, and in it, only where it applies:
  \"heading\": \"Title\"   a new heading to make under N for it (rarely)
  \"note\": {\"name\": \"short-name\", \"title\": \"Title\", \"tags\": [\"tag\"]}   instead of \
\"under\": a new note file, when it is a subject of its own that others will link to (rarely)
  \"state\": \"TODO\" or \"IDEA\"   when the entry has no state and is clearly a task or an idea; a \
note or a fact gets none
  \"tags\": [\"tag\"]   at most three that fit, only from the tags in use
  \"same\": N   a heading that is about the same thing already
\"why\" is read by the user in one line: at most twelve words, in the language of the entry."
  "What the model is told about filing.")

(defun +vault-capture--rules ()
  "The vault's own rules on where things go, or nil."
  (let ((file (expand-file-name (car +vault-capture-rules) org-directory)))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((parts (cl-loop for section in (cdr +vault-capture-rules)
                              do (goto-char (point-min))
                              when (re-search-forward (format "^## +%s[ \t]*$" (regexp-quote section)) nil t)
                              collect (let ((beg (line-beginning-position)))
                                        (string-trim (buffer-substring
                                                      beg (if (re-search-forward "^## " nil t)
                                                              (line-beginning-position)
                                                            (point-max))))))))
          (and parts (string-join parts "\n\n")))))))

(defun +vault-capture--tags (places)
  "Tags in PLACES as (TAG . COUNT), the most used first."
  (let ((counts (make-hash-table :test #'equal)) all)
    (dolist (item places)
      (dolist (tag (+vault-item-tags item)) (cl-incf (gethash tag counts 0))))
    (maphash (lambda (tag n) (push (cons tag n) all)) counts)
    (sort all (lambda (a b) (if (= (cdr a) (cdr b)) (string< (car a) (car b)) (> (cdr a) (cdr b)))))))

(cl-defun +vault-capture--prompt (shown entries &key rules tags from hint)
  "The question where ENTRIES (texts) belong among the places SHOWN.
RULES are the vault's, TAGS those in use, FROM says where the user was, and
HINT is what they say about the place."
  (concat
   (and rules (format "The rules of these notes, written for agents that work in them:\n\n%s\n\n" rules))
   (and tags (format "Tags in use: %s\n\n" (mapconcat #'car (take 60 tags) " ")))
   "The places:\n"
   (cl-loop for item in shown for n from 1
            concat (if (= 0 (+vault-item-level item))
                       (format "[%d] %s: %s\n" n (+vault-capture--source-name (+vault-item-source item))
                               (+vault-item-title item))
                     (format "%s[%d] %s%s%s\n" (make-string (* 2 (+vault-item-level item)) ?\s) n
                             (if (+vault-item-state item) (concat (+vault-item-state item) " ") "")
                             (truncate-string-to-width (+vault-item-title item) 140 nil nil "…")
                             (if (+vault-item-tags item)
                                 (format " :%s:" (string-join (+vault-item-tags item) ":")) ""))))
   "\nNew entries:\n"
   (cl-loop for entry in entries for k from 1
            concat (format "{%d} %s\n" k (replace-regexp-in-string "\n" "\n    " (string-trim entry))))
   (and from (format "\nWritten while the user was in: %s\n" from))
   (and hint (format "\nThe user says where it belongs, and that decides: %s\n" hint))))

(defun +vault-capture--subtree-text (item)
  "The text of ITEM's subtree (or the start of its file) as it is now."
  (with-temp-buffer
    (insert (+vault-capture--text (+vault-item-source item)))
    (goto-char (point-min))
    (if (= 0 (+vault-item-level item))
        (buffer-string)
      (if (not (+vault-capture--find-line item))
          "It is gone."
        (let ((beg (point)))
          (forward-line 1)
          (buffer-substring beg (if (re-search-forward (format "^\\*\\{1,%d\\} " (+vault-item-level item)) nil t)
                                    (line-beginning-position)
                                  (point-max))))))))

(defun +vault-capture--find-line (item)
  "Go to the heading of ITEM in this buffer, the one nearest to where it was.
Return point, or nil when no heading reads like it any more."
  (let ((re (concat "^" (regexp-quote (+vault-item-line item)) "$")) (case-fold-search nil) best)
    (goto-char (point-min))
    (while (re-search-forward re nil t)
      (let ((at (match-beginning 0)))
        (when (or (null best)
                  (< (abs (- at (+vault-item-position item))) (abs (- best (+vault-item-position item)))))
          (setq best at))))
    (and best (goto-char best))))

(defun +vault-capture--search (words shown)
  "Lines on the places in SHOWN whose own text or title holds all WORDS."
  (let ((words (split-string (downcase words) "[ \t\n]+" t)) found)
    (unless words (error "No words given"))
    (cl-loop for (_ . numbered) in (seq-group-by (lambda (c) (+vault-item-source (cdr c)))
                                                 (cl-loop for i in shown for n from 1 collect (cons n i)))
             do (let ((text (+vault-capture--text (+vault-item-source (cdar numbered)))))
                  (cl-loop for ((n . item) . more) on numbered
                           do (let* ((beg (min (1- (+vault-item-position item)) (length text)))
                                     (end (if more (min (1- (+vault-item-position (cdar more))) (length text))
                                            (length text)))
                                     (own (substring text beg (max beg end)))
                                     (low (downcase own)))
                                (when (cl-every (lambda (w) (string-search w low)) words)
                                  (let ((at (string-search (car words) low)))
                                    (push (format "[%d] %s: …%s…" n
                                                  (truncate-string-to-width (+vault-item-title item) 90 nil nil "…")
                                                  (string-trim (replace-regexp-in-string
                                                                "[ \t\n]+" " "
                                                                (substring own (max 0 (- at 60))
                                                                           (min (length own) (+ at 120))))))
                                          found)))))))
    (if found
        (concat (string-join (take 25 (nreverse found)) "\n")
                (if (> (length found) 25) "\n[more: use more words]" ""))
      "Nothing found.")))

(defun +vault-capture--tools (shown)
  "Read-only tools for looking things up in the places SHOWN."
  (list
   (gptel-make-tool
    :name "vault_read" :category "vault-capture"
    :description "The text of a place by its number: a heading with everything under it, or a file."
    :args (list '(:name "number" :type integer :description "The N of [N]"))
    :function (lambda (number)
                (let ((item (and (integerp number) (> number 0) (nth (1- number) shown))))
                  (unless item (error "There is no place [%s]" number))
                  (let ((text (+vault-capture--subtree-text item)))
                    (if (> (length text) 4000) (concat (substring text 0 4000) "\n[cut here]") text)))))
   (gptel-make-tool
    :name "vault_search" :category "vault-capture"
    :description "Places whose text holds all the given words (in any case): number, title, an excerpt."
    :args (list '(:name "words" :type string :description "Words with spaces between"))
    :function (lambda (words) (+vault-capture--search words shown)))))

(defun +vault-capture--parse (answer)
  "The placements in ANSWER, the model's text; nil when it holds none."
  (when-let* ((beg (string-search "{" answer))
              (end (cl-position ?} answer :from-end t)))
    (plist-get (ignore-errors (json-parse-string (substring answer beg (1+ end))
                                                 :object-type 'plist :array-type 'list
                                                 :null-object nil :false-object nil))
               :placements)))

;;;; Moving

(defun +vault-capture--at-level (tree level)
  "The subtree TREE with its first heading at LEVEL, those under it moved along."
  (let ((by (- level (if (string-match "\\`\\*+" tree) (match-end 0) 1))))
    (replace-regexp-in-string
     "^\\*+ " (lambda (stars)
               (concat (make-string (max 1 (+ (1- (length stars)) by)) ?*) " "))
     (string-trim-right tree) t t)))

(defun +vault-capture--insert (tree where)
  "Put the subtree TREE under WHERE and return a marker at it.
WHERE is a marker at a heading, or a buffer: then at its end, on top level."
  (with-current-buffer (if (markerp where) (marker-buffer where) where)
    (+vault-capture--wide
     (let ((level 1))
       (if (markerp where)
           (progn (goto-char where)
                  (setq level (1+ (org-current-level)))
                  ;; Before the blank lines that part it from what follows.
                  (org-end-of-subtree t t)
                  (when (bolp) (skip-chars-backward " \t\n") (forward-line 1)))
         (goto-char (point-max)))
       (unless (bolp) (insert "\n"))
       ;; Entries of a file stand apart, as org-capture leaves them.
       (when (and (= level 1) (not (bobp)) (not (looking-back "\n\n" (- (point) 2))))
         (insert "\n"))
       (let ((beg (point)))
         ;; Not `org-paste-subtree', which looks for a place of its own.
         (insert (+vault-capture--at-level tree level) "\n")
         ;; Insertion type t: something put in right before it later leaves
         ;; the marker on this heading.
         (copy-marker beg t))))))

(defun +vault-capture--subtree (marker)
  "The bounds of the subtree at MARKER, in its buffer (which is current)."
  (goto-char marker)
  (org-back-to-heading t)
  (cons (point) (save-excursion (org-end-of-subtree t t) (point))))

(defun +vault-capture--cut (marker)
  "Take the subtree at MARKER out of its buffer, which is current; return it.
The blank lines around it are left as they were without it."
  (+vault-capture--wide
    (pcase-let* ((`(,beg . ,end) (+vault-capture--subtree marker))
                 (text (string-trim-right (buffer-substring beg end)))
                 (apart (save-excursion (goto-char beg) (or (bobp) (looking-back "\n\n" (- beg 2))))))
      (cond
       ;; The last one: the blank line before it parted it from the rest.
       ((= end (point-max))
        (setq beg (save-excursion (goto-char beg) (skip-chars-backward "\n") (min beg (if (bobp) beg (1+ (point)))))))
       ;; Not parted from what is before it: the blank lines after it are not its own.
       ((not apart)
        (setq end (save-excursion (goto-char end) (skip-chars-backward " \t\n") (min end (1+ (point)))))))
      (delete-region beg end)
      text)))

(defun +vault-capture--move (marker where)
  "Move the subtree at MARKER under WHERE; return its new marker.
It is put in at the new place first and only then taken out of the old
one.  The kill ring is not touched."
  (let* ((buffer (marker-buffer marker))
         (tree (with-current-buffer buffer
                 (+vault-capture--wide
                  (pcase-let ((`(,beg . ,end) (+vault-capture--subtree marker)))
                    (buffer-substring-no-properties beg end)))))
         (new (+vault-capture--insert tree where)))
    (with-current-buffer buffer (+vault-capture--cut marker))
    (set-marker marker nil)
    new))

(defun +vault-capture--slug (name)
  "NAME as the base name of a note."
  (let ((slug (string-trim (replace-regexp-in-string "[^[:alnum:]_-]+" "-" (string-remove-suffix ".org" (file-name-nondirectory name)))
                           "-+" "-+")))
    (if (string-empty-p slug) "note" slug)))

(defun +vault-capture--new-note (note)
  "Make the note NOTE, a plist of :name, :title and :tags; return its file.
In roam/ with an ID, as the notes there are; an existing one is taken as
it is."
  (require 'org-id)
  (let* ((default-directory org-directory) ; `org-id-new' runs uuidgen, where you are may be gone
         (roam (expand-file-name "roam/" org-directory))
         (name (+vault-capture--slug (or (plist-get note :name) (plist-get note :title) "note")))
         (file (expand-file-name (concat name ".org") (if (file-directory-p roam) roam org-directory)))
         (tags (seq-filter #'+vault-capture--tag-p (plist-get note :tags))))
    (unless (or (file-exists-p file) (find-buffer-visiting file))
      (with-temp-file file
        (insert ":PROPERTIES:\n:ID:       " (org-id-new) "\n:END:\n"
                "#+title: " (or (plist-get note :title) name) "\n"
                (if tags (format "#+filetags: :%s:\n" (string-join tags ":")) "")
                "\n")))
    file))

(defun +vault-capture--tag-p (tag)
  (and (stringp tag) (string-match-p "\\`[[:alnum:]_@#%]+\\'" tag)))

(defun +vault-capture--open (item)
  "ITEM as `+vault-capture--insert' takes it, its file visited; nil if gone."
  (let* ((source (+vault-item-source item))
         (buffer (if (bufferp source) source (find-file-noselect source))))
    (if (= 0 (+vault-item-level item))
        buffer
      (with-current-buffer buffer
        (+vault-capture--wide
         (and (+vault-capture--find-line item) (copy-marker (point) t)))))))

(defun +vault-capture--place-name (marker)
  "Where the entry at MARKER is: its file and the headings above it."
  (with-current-buffer (marker-buffer marker)
    (+vault-capture--wide
     (goto-char marker)
     (let ((level (org-current-level)) above)
       (while (and (> level 1)
                   (re-search-backward (format "^\\*\\{1,%d\\} " (1- level)) nil t))
         (push (substring-no-properties (org-get-heading t t t t)) above)
         (setq level (org-current-level)))
       (string-join (cons (if (buffer-file-name)
                              (+vault-capture--source-name (buffer-file-name))
                            (buffer-name))
                          (mapcar (lambda (h) (truncate-string-to-width h 60 nil nil "…")) above))
                    " › ")))))

(defmacro +vault-capture--saving (scope &rest body)
  "Run BODY, then save the vault files it changed, if SCOPE is the vault.
Not those that had unsaved edits before: they are the user's to save."
  (declare (indent 1) (debug t))
  `(let ((before (cl-loop for b in (buffer-list) when (buffer-file-name b)
                          collect (cons b (cons (buffer-modified-p b) (buffer-chars-modified-tick b))))))
     (prog1 (progn ,@body)
       (dolist (b (buffer-list))
         (when (and (eq ,scope 'vault) (buffer-file-name b) (buffer-modified-p b)
                    (file-in-directory-p (buffer-file-name b) org-directory))
           (let ((was (cdr (assq b before))))
             (unless (car was)
               (unless (eql (cdr was) (buffer-chars-modified-tick b))
                 (with-current-buffer b (save-buffer))))))))))

;;;; Filing

(cl-defstruct (+vault-filed (:constructor +vault-filed-create))
  "An entry and what became of it.
SCOPE is `vault' or an Org buffer, MARKER where the entry is, AS-WAS its
text when it was asked about; STATUS is `asking', `filed', `kept' (it
stays), `failed' or `out'; ADDED what it got (a string), SAME a place that
holds the same already."
  scope marker title as-was status why added same from via)

(defun +vault-capture--entry-text (marker)
  (with-current-buffer (marker-buffer marker)
    (+vault-capture--wide
     (pcase-let ((`(,beg . ,end) (+vault-capture--subtree marker)))
       (buffer-substring-no-properties beg end)))))

(defun +vault-capture--enrich (marker placement tags)
  "Give the entry at MARKER the state and TAGS of PLACEMENT; say what was new.
A state it has stays; TAGS are those in use, no other is taken."
  (with-current-buffer (marker-buffer marker)
    (+vault-capture--wide
     (goto-char marker)
     (let* ((state (plist-get placement :state))
            (state (and (stringp state) (not (org-get-todo-state))
                        (member state (seq-difference (car (+vault-capture--keywords))
                                                      (cdr (+vault-capture--keywords))))
                        state))
            (has (org-get-tags nil t))
            (new (take 3 (seq-filter (lambda (tag) (and (+vault-capture--tag-p tag) (assoc tag tags)
                                                        (not (member tag has))))
                                     (ensure-list (plist-get placement :tags))))))
       (when state (let ((org-inhibit-logging t)) (org-todo state)))
       (when new (org-set-tags (append has new)))
       (string-join (delq nil (list state (and new (format ":%s:" (string-join new ":"))))) " ")))))

(defun +vault-capture--settle (filed placement shown tags)
  "Do for the entry FILED what PLACEMENT says; SHOWN and TAGS as it was asked."
  (let* ((marker (+vault-filed-marker filed))
         (item (lambda (n) (and (integerp n) (> n 0) (nth (1- n) shown))))
         (vault (eq (+vault-filed-scope filed) 'vault))
         (under (funcall item (plist-get placement :under)))
         (note (and vault (not under) (plist-get placement :note)))
         (heading (plist-get placement :heading)))
    (setf (+vault-filed-why filed) (and (stringp (plist-get placement :why))
                                        (replace-regexp-in-string "[ \t\n]+" " " (plist-get placement :why)))
          (+vault-filed-same filed) (funcall item (plist-get placement :same)))
    (cond
     ((not (and marker (marker-buffer marker)))
      (setf (+vault-filed-status filed) 'out))
     ;; Edited since it was asked about: it is being worked on where it is.
     ((not (equal (+vault-capture--entry-text marker) (+vault-filed-as-was filed)))
      (setf (+vault-filed-status filed) 'kept
            (+vault-filed-why filed) "you changed it meanwhile, so it stays"))
     (t
      (setf (+vault-filed-added filed) (+vault-capture--enrich marker placement tags))
      (let ((where (cond (under (+vault-capture--open under))
                         ((consp note) (find-file-noselect (+vault-capture--new-note note))))))
        (when (and where under (stringp heading) (not (string-blank-p heading)))
          (setq where (+vault-capture--heading heading where)))
        (cond
         ((or (null where) (+vault-capture--there-p marker where))
          (setf (+vault-filed-status filed) 'kept))
         (t (setf (+vault-filed-marker filed) (+vault-capture--move marker where)
                  (+vault-filed-status filed) 'filed))))))
    (when (and (+vault-filed-marker filed) (marker-buffer (+vault-filed-marker filed)))
      (setf (+vault-filed-as-was filed) (+vault-capture--entry-text (+vault-filed-marker filed))))))

(defun +vault-capture--heading (title where)
  "The heading TITLE directly under WHERE, made if there is none; a marker."
  (let ((title (string-trim (replace-regexp-in-string "[ \t\n]+" " " title))))
    (or (with-current-buffer (if (markerp where) (marker-buffer where) where)
          (+vault-capture--wide
           (goto-char (if (markerp where) where (point-min)))
           (let ((level (if (markerp where) (1+ (org-current-level)) 1))
                 (end (if (markerp where) (save-excursion (org-end-of-subtree t t) (point)) (point-max))))
             (catch 'found
               (while (re-search-forward (format "^\\*\\{%d\\} " level) end t)
                 (when (equal (org-get-heading t t t t) title)
                   (throw 'found (copy-marker (line-beginning-position) t))))))))
        (+vault-capture--insert (concat "* " title) where))))

(defun +vault-capture--there-p (marker where)
  "Whether the entry at MARKER is directly under WHERE already."
  (with-current-buffer (marker-buffer marker)
    (+vault-capture--wide
     (goto-char marker)
     (if (markerp where)
         (and (eq (marker-buffer where) (current-buffer))
              (> (org-current-level) 1)
              (re-search-backward (format "^\\*\\{1,%d\\} " (1- (org-current-level))) nil t)
              (= (point) (marker-position where)))
       (and (eq where (current-buffer)) (= 1 (org-current-level)))))))

(cl-defun +vault-capture--ask (batch &key escalate via hint)
  "Find a place for the entries of BATCH, a list of `+vault-filed'.
ESCALATE takes a stronger model, VIA says who answers (`agent' or `api'),
HINT is what the user says about the place."
  (let* ((scope (+vault-filed-scope (car batch)))
         (vault org-directory)
         (via (or via (+vault-filed-via (car batch))))
         (places (+vault-capture--without (+vault-capture--places scope) (mapcar #'+vault-filed-marker batch)))
         (shown (+vault-capture--shown places))
         (tags (+vault-capture--tags shown)))
    (dolist (filed batch)
      (setf (+vault-filed-status filed) 'asking
            (+vault-filed-as-was filed) (+vault-capture--entry-text (+vault-filed-marker filed))))
    (require 'gptel nil t)
    (familiar-request
     (+vault-capture--prompt shown (mapcar #'+vault-filed-as-was batch)
                             :rules (and (eq scope 'vault) (+vault-capture--rules))
                             :tags tags :from (+vault-filed-from (car batch)) :hint hint)
     :task 'capture :system +vault-capture-system :escalate escalate :via via
     :reads (and (fboundp 'gptel-make-tool) (+vault-capture--tools shown))
     :callback
     (lambda (response _info)
       (when (or (stringp response) (memq response '(nil abort)))
         (let* ((org-directory vault)
                (placements (and (stringp response) (+vault-capture--parse response))))
           (if (not placements)
               (dolist (filed batch)
                 (setf (+vault-filed-status filed) 'failed
                       (+vault-filed-why filed) (if (stringp response) "the answer could not be read" "no answer")))
             (+vault-capture--saving scope
               (cl-loop for filed in batch for k from 1
                        do (+vault-capture--settle
                            filed (seq-find (lambda (p) (eql (plist-get p :entry) k)) placements)
                            shown tags))))
           (+vault-capture-report batch)))))))

;;;; Writing

(defvar-local +vault-capture--scope nil "What the capture buffer files into: `vault' or an Org buffer.")
(defvar-local +vault-capture--from nil "Where the user was when they began: (TEXT . MARKER).")
(defvar-local +vault-capture--via nil "Who answers, `agent' or `api'; nil: as familiar is set.")

(defvar-keymap +org-ai-capture-mode-map
  "C-c C-c" #'+org-ai-capture-finish
  "C-c C-k" #'+org-ai-capture-cancel
  "C-c C-a" #'+org-ai-capture-other-backend
  "C-c C-l" #'+org-ai-capture-link-back)

(define-minor-mode +org-ai-capture-mode
  "Writing entries that a model files."
  :keymap +org-ai-capture-mode-map)

(defun +org-ai-capture--header ()
  "The capture buffer's top line."
  (let ((via (or +vault-capture--via (if (fboundp 'familiar-via) (familiar-via 'capture) 'api))))
    (concat " " (if (bufferp +vault-capture--scope) (format "For %s" (buffer-name +vault-capture--scope)) "For the vault")
            (propertize (format " · %s" (if (eq via 'agent) "agent, subscription" "API, billed")) 'face 'shadow)
            (substitute-command-keys
             (concat "   \\<+org-ai-capture-mode-map>\\[+org-ai-capture-finish] file · "
                     "\\[+org-ai-capture-cancel] cancel · "
                     "\\[+org-ai-capture-link-back] link back · "
                     "\\[+org-ai-capture-other-backend] ask " (if (eq via 'agent) "the API" "the agent"))))))

(defun +org-ai-capture--where ()
  "Where the user is, for the model: the file or buffer, and its heading."
  (let ((name (if (buffer-file-name) (abbreviate-file-name (buffer-file-name)) (buffer-name))))
    (if (and (derived-mode-p 'org-mode) (not (org-before-first-heading-p)))
        (format "%s, under \"%s\"" name (org-get-heading t t t t))
      (format "%s (%s)" name (string-remove-suffix "-mode" (symbol-name major-mode))))))
(declare-function org-before-first-heading-p "org" ())

(defun +org-ai-capture--open (scope name)
  "Open the capture buffer NAME for SCOPE."
  (let ((from (cons (+org-ai-capture--where) (point-marker)))
        (buffer (get-buffer-create name)))
    (pop-to-buffer buffer)
    (unless (derived-mode-p 'org-mode) (org-mode))
    (+org-ai-capture-mode 1)
    (unless (eq (marker-buffer (cdr from)) buffer) (setq +vault-capture--from from))
    (setq +vault-capture--scope scope
          header-line-format '((:eval (replace-regexp-in-string "%" "%%" (+org-ai-capture--header)))))
    (when (fboundp 'evil-insert-state) (evil-insert-state))))

;;;###autoload
(defun +vault/ai-capture (&optional beg end)
  "Write entries for the vault; a model files each where it belongs.
With a selection BEG..END, its text is put in to look over first."
  (interactive (and (use-region-p) (list (region-beginning) (region-end))))
  (let ((text (and beg (buffer-substring-no-properties beg end))))
    (+org-ai-capture--open 'vault "*capture → vault*")
    (when text
      (goto-char (point-max))
      (unless (bolp) (insert "\n"))
      (let ((start (point)))
        (insert (if (string-match-p "\\`[ \t\n]*\\*+ " text) (string-trim text) (concat "* " (string-trim text))) "\n")
        (goto-char start)
        (end-of-line)))))

;;;###autoload
(defun +org/ai-capture ()
  "Write entries for this Org buffer; a model puts each where it belongs."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Not an Org buffer"))
  (+org-ai-capture--open (or (buffer-base-buffer) (current-buffer)) (format "*capture → %s*" (buffer-name))))

(defun +org-ai-capture-cancel ()
  "Throw away what is written here."
  (interactive)
  (quit-window t))

(defun +org-ai-capture-other-backend ()
  "Let the other one answer this time: the agent or the API."
  (interactive)
  (setq +vault-capture--via
        (if (eq 'agent (or +vault-capture--via (familiar-via 'capture))) 'api 'agent))
  (force-mode-line-update))

(defun +org-ai-capture-link-back ()
  "Insert a link to where you were when you began to write."
  (interactive)
  (let ((marker (cdr +vault-capture--from)))
    (unless (and marker (marker-buffer marker)) (user-error "Where you were is gone"))
    (unless (or (bolp) (memq (char-before) '(?\s ?\t))) (insert " "))
    (insert (or (with-current-buffer (marker-buffer marker)
                  (save-excursion (goto-char marker)
                                  (let ((this-command 'org-capture)) (org-store-link nil))))
                (user-error "There is no link to that place")))))

(defun +org-ai-capture--entries (text)
  "TEXT split into Org subtrees, at the level of its first heading.
Lines without stars become headings of their own, up to the first heading."
  (let ((text (string-trim text)))
    (if (string-match "\\`\\(\\*+\\) " text)
        (let ((re (format "^\\*\\{1,%d\\} " (length (match-string 1 text)))) (end (length text)) parts start)
          (setq start (cl-loop with at = 0 while (string-match re text at)
                               collect (match-beginning 0) do (setq at (match-end 0))))
          (dolist (beg (nreverse start))
            (push (string-trim-right (substring text beg end)) parts)
            (setq end beg))
          parts)
      (let* ((stars (string-match "^\\*+ " text))
             (plain (substring text 0 (or stars (length text)))))
        (append (mapcar (lambda (line) (concat "* " (string-trim line)))
                        (seq-remove #'string-blank-p (split-string plain "\n")))
                (and stars (+org-ai-capture--entries (substring text stars))))))))

(defun +org-ai-capture--stamp (entry)
  "ENTRY with the time under its heading, unless it holds one."
  (if (string-match-p "[[<][0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]" entry)
      entry
    (with-temp-buffer
      (insert entry)
      (goto-char (point-min))
      (end-of-line)
      (while (looking-at "\n[ \t]*\\(?:\\(?:SCHEDULED\\|DEADLINE\\|CLOSED\\):\\|:PROPERTIES:\\)")
        (if (looking-at "\n[ \t]*:PROPERTIES:")
            (unless (re-search-forward "^[ \t]*:END:[ \t]*$" nil t) (goto-char (point-max)))
          (forward-line 1) (end-of-line)))
      (insert (format-time-string "\n[%Y-%m-%d %a %H:%M]"))
      (unless (or (eobp) (looking-at "\n[ \t]*\n")) (insert "\n"))
      (buffer-string))))

(defun +org-ai-capture-finish (&optional escalate)
  "File what is written here; with ESCALATE (\\[universal-argument]), by a stronger model."
  (interactive "P")
  (let* ((entries (+org-ai-capture--entries (buffer-substring-no-properties (point-min) (point-max))))
         (scope +vault-capture--scope) (from (car +vault-capture--from)) (via +vault-capture--via)
         (vault (eq scope 'vault)))
    (unless entries (user-error "Nothing written"))
    (unless (or vault (buffer-live-p scope)) (user-error "The Org buffer is gone"))
    (let ((batch (+vault-capture--saving scope
                   (let ((home (if vault (find-file-noselect (+vault-capture--inbox)) scope)))
                     (cl-loop for entry in entries
                              collect (+vault-filed-create
                                       :scope scope :from from :via via
                                       :marker (+vault-capture--insert
                                                (if vault (+org-ai-capture--stamp entry) entry) home)))))))
      (quit-window t)
      (message "%d %s in %s; finding the place…" (length batch) (if (cdr batch) "entries are" "entry is")
               (if vault "the inbox" (buffer-name scope)))
      (+vault-capture--ask batch :escalate escalate))))

;;;###autoload
(defun +vault/ai-refile (&optional escalate)
  "Move the Org item at point, with its subtree, to where it belongs in the vault.
With prefix ESCALATE, a stronger model decides."
  (interactive "P")
  (unless (derived-mode-p 'org-mode) (user-error "Not in Org"))
  (let ((buffer (or (buffer-base-buffer) (current-buffer))) (at (point)))
    (with-current-buffer buffer
      (+vault-capture--wide
       (goto-char at)
       (org-back-to-heading t)
       (message "Finding the place of \"%s\"…" (org-get-heading t t t t))
       (+vault-capture--ask (list (+vault-filed-create :scope 'vault :marker (copy-marker (point) t)))
                            :escalate escalate)))))

;;;; What went where

(defconst +vault-capture--report-name "*Filed into the vault*")

(defun +vault-capture--filed-title (filed)
  "The heading of the entry FILED, as it is now if it can be read."
  (let ((marker (+vault-filed-marker filed)))
    (or (and marker (marker-buffer marker)
             (setf (+vault-filed-title filed)
                   (with-current-buffer (marker-buffer marker)
                     (+vault-capture--wide (goto-char marker) (org-link-display-format (substring-no-properties (org-get-heading t nil t t)))))))
        (+vault-filed-title filed) "")))

(defun +vault-capture--report-lines (filed)
  "Insert the lines on FILED."
  (let* ((status (+vault-filed-status filed)) (marker (+vault-filed-marker filed))
         (live (and marker (marker-buffer marker))) (beg (point)))
    (insert (pcase status
              ('asking (propertize " … " 'face 'shadow))
              ('failed (propertize " ! " 'face 'warning))
              ('out (propertize " ✗ " 'face 'shadow))
              (_ (propertize " ✓ " 'face 'success)))
            (propertize (+vault-capture--filed-title filed) 'face (if (eq status 'out) 'shadow 'bold)) "\n     "
            (pcase status
              ('asking "finding its place…")
              ('out "taken out")
              (_ (concat (pcase status ('filed "→ ") ('failed "is in ") (_ "stays in "))
                         (if live (+vault-capture--place-name marker) "?"))))
            (if (and (+vault-filed-added filed) (not (string-empty-p (+vault-filed-added filed))))
                (propertize (concat "   + " (+vault-filed-added filed)) 'face 'font-lock-doc-face) "")
            (if (and (+vault-filed-why filed) (memq status '(filed kept failed)))
                (propertize (concat "   " (+vault-filed-why filed)) 'face 'shadow) "")
            "\n")
    (when-let* ((same (+vault-filed-same filed)))
      (insert "     " (propertize "≈ there already: " 'face 'warning)
              (truncate-string-to-width (+vault-item-title same) 80 nil nil "…")
              (propertize (format "  (%s; s goes there)" (+vault-capture--source-name (+vault-item-source same))) 'face 'shadow)
              "\n"))
    (add-text-properties beg (point) (list '+vault-filed filed 'mouse-face 'highlight
                                           'help-echo "RET or click: go there"))))

(defvar-local +vault-capture--batches nil "What this report shows: ((TIME . FILED-LIST) …), newest first.")

(defun +vault-capture--draw ()
  "Draw the report again, point on the same entry."
  (let ((inhibit-read-only t) (at (get-text-property (point) '+vault-filed)))
    (erase-buffer)
    (dolist (batch +vault-capture--batches)
      (insert (propertize (car batch) 'face 'shadow) "\n")
      (mapc #'+vault-capture--report-lines (cdr batch))
      (insert "\n"))
    (goto-char (point-min))
    (when-let* ((place (and at (text-property-any (point-min) (point-max) '+vault-filed at))))
      (goto-char place))
    (unless (get-text-property (point) '+vault-filed)
      (goto-char (or (next-single-property-change (point) '+vault-filed) (point-min))))))

(defun +vault-capture-report (batch)
  "Show what became of BATCH, a list of `+vault-filed'."
  (with-current-buffer (get-buffer-create +vault-capture--report-name)
    (unless (derived-mode-p '+vault-capture-report-mode) (+vault-capture-report-mode))
    (let ((vault org-directory)) (setq-local org-directory vault))
    (unless (cl-some (lambda (b) (memq (car batch) (cdr b))) +vault-capture--batches)
      (setq +vault-capture--batches
            (take 20 (cons (cons (format-time-string "%H:%M") batch) +vault-capture--batches))))
    (+vault-capture--draw)
    (unless (get-buffer-window (current-buffer) t) (display-buffer (current-buffer)))
    (when-let* ((window (get-buffer-window (current-buffer) t))) (set-window-point window (point)))
    (let ((failed (cl-count 'failed batch :key #'+vault-filed-status)))
      (message "%s" (if (> failed 0)
                        (format "No place found for %d; nothing is lost (r in the report tries again)" failed)
                      (mapconcat (lambda (f)
                                   (concat (if (eq (+vault-filed-status f) 'filed) "→ " "stays in ")
                                           (if (and (+vault-filed-marker f) (marker-buffer (+vault-filed-marker f)))
                                               (+vault-capture--place-name (+vault-filed-marker f)) "?")))
                                 batch ", "))))))

(defun +vault-capture--here ()
  "The entry at point in the report."
  (or (get-text-property (point) '+vault-filed) (user-error "No entry on this line")))

(defun +vault-capture--here-live ()
  "The entry at point, which must still be somewhere."
  (let ((filed (+vault-capture--here)))
    (when (eq 'asking (+vault-filed-status filed)) (user-error "Its place is being looked for"))
    (unless (and (+vault-filed-marker filed) (marker-buffer (+vault-filed-marker filed)))
      (user-error "It is not there any more"))
    filed))

(defun +vault-capture--show (marker)
  "Go to MARKER in another window."
  (pop-to-buffer (marker-buffer marker))
  (widen)
  (goto-char marker)
  (org-reveal)
  (recenter 3))

(defun +vault-capture-report-visit ()
  "Go to the entry."
  (interactive)
  (+vault-capture--show (+vault-filed-marker (+vault-capture--here-live))))

(defun +vault-capture-report-visit-same ()
  "Go to what the vault holds on the same thing already."
  (interactive)
  (let* ((item (or (+vault-filed-same (+vault-capture--here)) (user-error "Nothing the same was found")))
         (where (or (+vault-capture--open item) (user-error "It is gone"))))
    (+vault-capture--show (if (markerp where) where (with-current-buffer where (point-min-marker))))))

(defun +vault-capture-report-remove ()
  "Take the entry out; it is on the kill ring then."
  (interactive)
  (let ((filed (+vault-capture--here-live)))
    (when (y-or-n-p (format "Take out \"%s\"? " (+vault-capture--filed-title filed)))
      (+vault-capture--saving (+vault-filed-scope filed)
        (with-current-buffer (marker-buffer (+vault-filed-marker filed))
          (kill-new (concat (+vault-capture--cut (+vault-filed-marker filed)) "\n"))))
      (set-marker (+vault-filed-marker filed) nil)
      (setf (+vault-filed-status filed) 'out)
      (+vault-capture--draw)
      (message "Taken out (it is on the kill ring: p puts it back)"))))

(defun +vault-capture-report-again (words &optional escalate)
  "Let the model choose again, with WORDS from you on where it belongs.
With prefix ESCALATE, a stronger one."
  (interactive (progn (+vault-capture--here-live)
                      (list (read-string "Where does it belong, in your words (empty: choose again): ")
                            current-prefix-arg)))
  (let ((filed (+vault-capture--here-live)))
    (+vault-capture--ask (list filed) :escalate escalate :hint (and (not (string-blank-p words)) words))
    (+vault-capture--draw)))

(defun +vault-capture--move-to (filed where)
  "Move the entry FILED under WHERE and say so."
  (unless (+vault-capture--there-p (+vault-filed-marker filed) where)
    (+vault-capture--saving (+vault-filed-scope filed)
      (setf (+vault-filed-marker filed) (+vault-capture--move (+vault-filed-marker filed) where))))
  (setf (+vault-filed-status filed) 'filed (+vault-filed-why filed) "you said so")
  (+vault-capture--draw))

(defun +vault-capture-report-move ()
  "Choose the entry's place yourself."
  (interactive)
  (let* ((filed (+vault-capture--here-live)) (above nil)
         (places (+vault-capture--without (+vault-capture--places (+vault-filed-scope filed))
                                          (list (+vault-filed-marker filed))))
         (choices (mapcar (lambda (item)
                            (let ((level (+vault-item-level item)))
                              (setq above (cons (cons level (if (= 0 level)
                                                                (+vault-capture--source-name (+vault-item-source item))
                                                              (+vault-item-title item)))
                                                (seq-drop-while (lambda (a) (>= (car a) level)) above)))
                            (cons (mapconcat #'cdr (reverse above) " › ") item)))
                          places))
         (choice (completing-read "Under: " (lambda (string pred action)
                                              (if (eq action 'metadata)
                                                  '(metadata (display-sort-function . identity))
                                                (complete-with-action action choices string pred)))
                                  nil t)))
    (+vault-capture--move-to filed (or (+vault-capture--open (cdr (assoc choice choices))) (user-error "It is gone")))))

(defun +vault-capture-report-inbox ()
  "Put the entry into the inbox (of a single buffer: at its end)."
  (interactive)
  (let ((filed (+vault-capture--here-live)))
    (+vault-capture--move-to filed (if (eq 'vault (+vault-filed-scope filed))
                                       (find-file-noselect (+vault-capture--inbox))
                                     (+vault-filed-scope filed)))))

(defun +vault-capture-report-next (&optional n)
  "Go to the next entry; with N, that many on."
  (interactive "p")
  (dotimes (_ (abs (or n 1)))
    (let* ((back (< (or n 1) 0))
           (filed (get-text-property (point) '+vault-filed))
           (match (if back (save-excursion
                             (when filed (goto-char (or (previous-single-property-change (1+ (point)) '+vault-filed) (point-min))))
                             (text-property-search-backward '+vault-filed nil (lambda (_ v) v)))
                    (save-excursion
                      (when filed (goto-char (or (next-single-property-change (point) '+vault-filed) (point-max))))
                      (text-property-search-forward '+vault-filed nil (lambda (_ v) v))))))
      (if match (goto-char (prop-match-beginning match)) (user-error "No more entries")))))

(defun +vault-capture-report-previous (&optional n)
  "Go to the previous entry; with N, that many back."
  (interactive "p")
  (+vault-capture-report-next (- (or n 1))))

(defvar-keymap +vault-capture-report-mode-map
  :parent special-mode-map
  "RET" #'+vault-capture-report-visit
  "<mouse-1>" #'+vault-capture-report-visit
  "n" #'+vault-capture-report-next
  "p" #'+vault-capture-report-previous
  "TAB" #'+vault-capture-report-next
  "<backtab>" #'+vault-capture-report-previous
  "m" #'+vault-capture-report-move
  "r" #'+vault-capture-report-again
  "i" #'+vault-capture-report-inbox
  "s" #'+vault-capture-report-visit-same
  "x" #'+vault-capture-report-remove)

(define-derived-mode +vault-capture-report-mode special-mode "Filed"
  "What became of your captures; each can be moved, sent back or taken out."
  (setq-local truncate-lines t)
  (setq header-line-format
        " RET go there · m another place · r let it choose again (say where) · i inbox · s the same · x take out · q close")
  (setq-local revert-buffer-function (lambda (&rest _) (+vault-capture--draw)))
  (when (fboundp 'evil-make-overriding-map)
    (evil-make-overriding-map +vault-capture-report-mode-map 'normal)))

;; evil-snipe takes s before the mode's keys.
(defvar evil-snipe-disabled-modes)
(with-eval-after-load 'evil-snipe
  (add-to-list 'evil-snipe-disabled-modes '+vault-capture-report-mode))

;;;; Keys

(map! :leader
      :desc "Capture into the vault (AI files it)" "n x" #'+vault/ai-capture
      :desc "Refile: AI moves this item in the vault" "n X" #'+vault/ai-refile)
(map! :after org :map org-mode-map :localleader
      :desc "Refile (AI places it)" "R" #'+vault/ai-refile
      :desc "Capture (AI files it)" "C" #'+org/ai-capture)

(provide '+org-ai-capture)
;;; +org-ai-capture.el ends here
