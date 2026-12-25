;;; familiar-mention.el --- Files, ranges and headings named in a prompt -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; What a prompt names with @ goes along with it, read when it is sent:
;;
;;   @~/notes.org            a file; also /abs, ./rel, ../rel, $VAR/x, ~user/x,
;;                           file:///x, /ssh:host:/x, or a name beside the
;;                           buffer's file or in the project's root
;;   @~/notes.org:10-20      lines 10 to 20 (:10 one line; #L10-20 too)
;;   @~/notes.org::*Tasks    the subtree under a heading (::#custom-id, ::text,
;;                           ::/regexp/ as in Org's links)
;;   @~/paper.pdf:3-8        pages 3 to 8 of a PDF; without them all of it
;;                           (familiar-document.el)
;;   @"~/My notes.org":3-8   a name with spaces; with a heading that has some:
;;                           @"~/notes.org::*Two words"
;;   @~/src/                 a directory's listing
;;   @*Messages*:10-20       a buffer without a file
;;   @id:UUID                an Org entry by its ID
;;   [[file:…]] [[id:…]]     Org's own links, with its search options
;;
;; An @word that is a modifier (@fast, @echo) stays one, and what names
;; nothing (@types/node, user@host) stays text; @./fast is the file.  An open
;; buffer's text wins over the file on disk.  What can't be read, or was cut,
;; is said to you and to the model.
;;
;; `familiar-mention-parse' finds them, `familiar-mention-resolve' reads one;
;; `familiar-mention-capf' completes them.  familiar-ask.el uses all three on
;; what you typed, never on text from buffers or answers.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-util)
(require 'familiar-document)

(declare-function org-mode "org" ())
(declare-function org-get-heading "org" (&optional no-tags no-todo no-priority no-comment))
(declare-function org-get-outline-path "org" (&optional with-self use-cache))
(declare-function org-end-of-subtree "org" (&optional invisible-ok to-heading element))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-before-first-heading-p "org" ())
(declare-function org-find-property "org" (property &optional value))
(declare-function org-link-search "ol" (s &optional avoid-pos stealth))
(declare-function org-element-link-parser "org-element" ())
(declare-function org-element-property "org-element-ast" (property node))
(declare-function org-id-find "org-id" (id &optional markerp))
(declare-function org-id-find-id-in-file "org-id" (id file &optional markerp))
(declare-function org-roam-db-query "ext:org-roam-db" (sql &rest args))
(declare-function project-root "project" (project))
(declare-function project-files "project" (project &optional dirs))
(defvar org-inhibit-startup)
(defvar org-link-search-must-match-exact-headline)
(defvar org-id-locations)
(defvar tramp-connection-timeout)

(defgroup familiar-mention nil
  "Files, ranges and headings named in a prompt."
  :group 'familiar)

(defcustom familiar-mention-max-chars 100000
  "What goes along with one mention at most; the rest is cut, and said so."
  :type 'integer)

(defcustom familiar-mention-max-entries 200
  "Names in a directory's listing at most."
  :type 'integer)

(defcustom familiar-mention-remote-timeout 10
  "Seconds a remote file may take before it is given up."
  :type 'integer)

(defface familiar-mention '((t :inherit link :underline nil))
  "A file, range or heading named in a prompt.")

(defface familiar-mention-region '((t :inherit region :extend nil))
  "The selected region, as a prompt names it.")

(defface familiar-mention-unknown '((t :inherit warning))
  "A mention that names nothing there is.")

;;;; Finding them

(defconst familiar-mention--start "\\(?:\\`\\|[ \t\n([{\"'‘“„«]\\)"
  "What may be before an @ that starts a mention.")

(defconst familiar-mention--suffix
  "\\(?:::\\([^\n]+\\)\\|:\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?\\|#L\\([0-9]+\\)\\(?:-L?\\([0-9]+\\)\\)?\\)"
  "What may follow a name: a search (1), or lines (2 to 3, 4 to 5).")

(defun familiar-mention--path-like-p (name)
  "Whether NAME can only be meant as a path."
  (string-match-p "\\`\\(?:[/~$]\\|\\.\\.?/\\|file:/\\)" name))

(defun familiar-mention--remote-p (name)
  "Whether NAME is a remote one, by its form alone."
  (string-match-p "\\`/[^/:\n]+:[^/\n]*:" name))

(defun familiar-mention-connected-p (file)
  "Whether FILE is here, or on a host there is a connection to."
  (or (not (familiar-mention--remote-p file))
      (and (ignore-errors (file-remote-p file nil t)) t)))

(defun familiar-mention--expand (name directory)
  "NAME as an absolute file name, seen from DIRECTORY."
  (let ((name (if (string-prefix-p "file:" name)
                  (url-unhex-string (replace-regexp-in-string "\\`file:\\(?://\\(?:localhost\\)?\\)?" "" name) t)
                name)))
    ;; Not `substitute-in-file-name' for all: it takes the // of a remote
    ;; name for a new start.
    (setq name (if (string-search "$" name) (substitute-env-vars name t) name))
    (if (familiar-mention--remote-p name) name
      (expand-file-name name directory))))

(defun familiar-mention--project-root (directory)
  "The root of the project DIRECTORY is in, or nil; local ones only."
  (and (not (file-remote-p directory))
       (when-let* ((project (let ((default-directory directory)) (ignore-errors (project-current nil directory)))))
         (expand-file-name (project-root project)))))

(defun familiar-mention--file (name directory)
  "The file NAME stands for, seen from DIRECTORY, or nil.
A bare name is looked for beside the buffer's file, then in the project's
root.  A remote name is taken at its word: looking would open a connection."
  (cond
   ((string-empty-p name) nil)
   ((familiar-mention--path-like-p name)
    (let ((file (ignore-errors (familiar-mention--expand name directory))))
      (and file (or (familiar-mention--remote-p file) (file-exists-p file) (get-file-buffer file)) file)))
   ((file-remote-p directory) nil)
   (t (seq-some (lambda (root)
                  (let ((file (and root (expand-file-name name root))))
                    ;; A bare word that is a directory is more likely a word.
                    (and file (file-exists-p file)
                         (or (string-suffix-p "/" name) (not (file-directory-p file)))
                         file)))
                (list directory (familiar-mention--project-root directory))))))

(defun familiar-mention--split (text)
  "TEXT as (NAME . PLACE): what it names, and :search or :from and :to."
  (if (string-match (concat "\\`\\(.+?\\)\\(?:::\\([^\n]+\\)\\)\\'") text)
      (let ((name (match-string 1 text)) (search (match-string 2 text)))
        (cons name
              (cond ((string-match "\\`\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?\\'" search)
                     (list :from (string-to-number (match-string 1 search))
                           :to (string-to-number (or (match-string 2 search) (match-string 1 search)))))
                    (t (list :search search)))))
    (if (string-match "\\`\\(.+?\\)\\(?::\\([0-9]+\\)\\(?:-\\([0-9]+\\)\\)?\\|#L\\([0-9]+\\)\\(?:-L?\\([0-9]+\\)\\)?\\)\\'" text)
        (let ((from (or (match-string 2 text) (match-string 4 text)))
              (to (or (match-string 3 text) (match-string 5 text))))
          (cons (match-string 1 text)
                (list :from (string-to-number from) :to (string-to-number (or to from)))))
      (list text))))

(defun familiar-mention--word (text directory names)
  "What the TEXT after an @ is, seen from DIRECTORY, or nil for just text.
NAMES are the modifiers'.  Returns a plist without its place in the prompt."
  (let ((word (and (string-match "\\`\\([[:alnum:]-]+\\)\\(?::\\|\\'\\)" text) (match-string 1 text))))
    (cond
     ((string-prefix-p "id:" text)
      (pcase-let ((`(,id . ,place) (familiar-mention--split (substring text 3))))
        (append (list :kind 'id :id id) place)))
     ((and word (member word names)) nil)
     (t
      (pcase-let* ((whole (and (not (familiar-mention--remote-p text)) (familiar-mention--file text directory)))
                   (`(,name . ,place) (if whole (list text) (familiar-mention--split text)))
                   (file (or whole (familiar-mention--file name directory))))
        (cond (file (append (list :kind 'file :file file) place))
              ((familiar-mention--path-like-p name)
               (list :kind 'missing :file (or (ignore-errors (familiar-mention--expand name directory)) name)))))))))

(defun familiar-mention--org-link (text)
  "What the Org link TEXT names, or nil if familiar can't read it."
  (require 'org-element)
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (when-let* ((link (ignore-errors (org-element-link-parser))))
      (let ((type (org-element-property :type link)) (path (org-element-property :path link))
            (option (org-element-property :search-option link)))
        (pcase type
          ("file" (cons path (and option (cdr (familiar-mention--split (concat "x::" option))))))
          ("id" (pcase-let ((`(,id . ,place) (familiar-mention--split path)))
                  (append (list :kind 'id :id id)
                          (or place (and option (cdr (familiar-mention--split (concat "x::" option)))))))))))))

(defun familiar-mention-parse (text &optional directory names region)
  "The mentions in TEXT, in order, seen from DIRECTORY.
NAMES are words that are modifiers after an @, REGION the token that stands
for the selection.  Each is a plist: :beg and :end (its place in TEXT),
:text, :kind (`file', `buffer', `id', `region' or `missing'), what it names
\(:file, :buffer, :id), and the part of it, :from and :to (lines) or :search."
  (let ((directory (or directory default-directory)) (from 0) found
        (case-fold-search nil))
    (cl-flet ((add (beg end mention)
                (push (append (list :beg beg :end end :text (substring-no-properties text beg end)) mention) found)
                (setq from end)))
      (while (string-match (concat familiar-mention--start "\\(@\\)\\|\\(\\[\\[\\)") text from)
        (let ((at (or (match-beginning 1) (match-beginning 2))) (link (match-beginning 2)))
          (setq from (1+ at))
          (cond
           (link
            (when-let* (((eql (string-match "\\[\\[[^]\n]+\\]\\(?:\\[[^]\n]*\\]\\)?\\]" text at) at))
                        (end (match-end 0))
                        (named (familiar-mention--org-link (substring-no-properties text at end))))
              (if (stringp (car named))
                  (let ((file (familiar-mention--file
                               (if (familiar-mention--path-like-p (car named)) (car named) (concat "./" (car named)))
                               directory)))
                    (add at end (if file (append (list :kind 'file :file file) (cdr named))
                                  (list :kind 'missing :file (expand-file-name (car named) directory)))))
                (add at end named))))
           ((and region (eql (compare-strings region nil nil text at (min (length text) (+ at (length region)))) t)
                 ;; Not the start of a longer name or range.
                 (not (eql (string-match "[[:alnum:]-]" text (+ at (length region))) (+ at (length region)))))
            (add at (+ at (length region)) (list :kind 'region)))
           ;; @"a name":3-8
           ((eql (string-match "@\"\\([^\"\n]+\\)\"" text at) at)
            (let* ((name (match-string-no-properties 1 text)) (end (match-end 0))
                   (after (and (eql (string-match "\\(?:::[^] \t\n]+\\|:[0-9]+\\(?:-[0-9]+\\)?\\|#L[0-9]+\\(?:-L?[0-9]+\\)?\\)" text end) end)
                               (match-string-no-properties 0 text)))
                   (path (if (familiar-mention--path-like-p name) name (concat "./" name)))
                   (named (familiar-mention--word (concat path after) directory nil)))
              (add at (+ end (length after)) named)))
           ;; @*Messages*:10-20
           ((eql (string-match "@\\(\\*[^*\n]+\\*\\(?:<[0-9]+>\\)?\\)\\(:[0-9]+\\(?:-[0-9]+\\)?\\)?" text at) at)
            (let ((name (match-string-no-properties 1 text)) (range (match-string-no-properties 2 text)) (end (match-end 0)))
              (when (get-buffer name)
                (add at end (append (list :kind 'buffer :buffer name)
                                    (cdr (familiar-mention--split (concat "x" range))))))))
           ((eql (string-match "@\\([^] \t\n\"]+\\)" text at) at)
            (let* ((word (match-string-no-properties 1 text))
                   ;; What ends a sentence is not in the name, unless it is.
                   (bare (replace-regexp-in-string "[].,;:!?)}'’”»]+\\'" "" word))
                   (named (or (and (not (equal word bare)) (not (familiar-mention--remote-p word))
                                   (familiar-mention--file word directory)
                                   (familiar-mention--word word directory names))
                              (and (not (string-empty-p bare))
                                   (progn (setq word bare) (familiar-mention--word word directory names))))))
              (when named (add at (+ at 1 (length word)) named))))))))
    (nreverse found)))

;;;; Reading them

(defun familiar-mention--language (file)
  "The name of FILE's language for a source block."
  (let ((mode (and file (cdr (seq-find (lambda (entry) (string-match-p (car entry) file)) auto-mode-alist)))))
    (when (consp mode) (setq mode (car mode)))
    (if (and mode (symbolp mode))
        (replace-regexp-in-string "\\(?:-ts\\)?-mode\\'" "" (symbol-name mode))
      "text")))

(defun familiar-mention--insert (file)
  "Insert FILE's text, from its buffer if one is open.
Return nil, or what keeps it from being sent."
  (let ((open (if (familiar-mention--remote-p file) (get-file-buffer file) (find-buffer-visiting file))))
    (cond
     ((and open (with-current-buffer open
                  (and enable-multibyte-characters (not (derived-mode-p 'image-mode 'doc-view-mode 'pdf-view-mode)))))
      (insert (with-current-buffer open (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
      nil)
     ((not (file-readable-p file)) "it can't be read")
     ((not (file-regular-p file)) "it is no regular file")
     (t
      ;; A look at the start first: a film is not read to say it is binary.
      (insert-file-contents file nil 0 8000)
      (if (save-excursion (goto-char (point-min)) (search-forward "\0" nil t))
          (progn (erase-buffer) "it is binary")
        (erase-buffer)
        ;; Four bytes a character at most; lines further on are not lost to it.
        (insert-file-contents file)
        nil)))))

(defun familiar-mention--cut (text &optional tail)
  "TEXT within `familiar-mention-max-chars', and what was cut or nil.
Whole lines, from its start or, with TAIL, its end."
  (if (<= (length text) familiar-mention-max-chars) (list text nil)
    (let* ((lines (split-string text "\n")) (all (length lines)) (size 0)
           (kept (cl-loop for line in (if tail (reverse lines) lines)
                          do (cl-incf size (1+ (length line)))
                          while (<= size familiar-mention-max-chars) collect line)))
      (if kept
          (list (string-join (if tail (reverse kept) kept) "\n")
                (format "only the %s %d of %d lines went along" (if tail "last" "first") (length kept) all))
        (list (substring text 0 familiar-mention-max-chars)
              (format "only the first %d characters went along" familiar-mention-max-chars))))))

(defun familiar-mention--lines (from to)
  "The lines FROM to TO of the current buffer: (TEXT FROM TO NOTE), or an error."
  (let* ((last (max 1 (- (line-number-at-pos (point-max) t)
                         (if (and (> (point-max) (point-min)) (eq (char-before (point-max)) ?\n)) 1 0))))
         (note (and (> from to) (format "%d-%d read as %d-%d" from to to from)))
         (first (max 1 (min from to))) (end (max from to)))
    (if (> first last) (error "It has %d lines only" last)
      (when (> end last)
        (setq note (string-join (delq nil (list note (format "it ends at line %d" last))) "; ") end last))
      (goto-char (point-min))
      (forward-line (1- first))
      (list (buffer-substring-no-properties (point) (progn (forward-line (- end first)) (line-end-position)))
            first end note))))

(defun familiar-mention--heading (name)
  "Go to the heading NAME of this Org buffer; return a note if others have it."
  (cl-flet ((plain (s) (downcase (string-clean-whitespace (or s "")))))
    (let ((wanted (plain name)) found)
      (goto-char (point-min))
      (while (re-search-forward "^\\*+ " nil t)
        (when (equal wanted (plain (org-get-heading t t t t))) (push (line-beginning-position) found)))
      (setq found (nreverse found))
      (unless found (error "No heading “%s”" name))
      (goto-char (car found))
      (when (cdr found)
        (format "%d headings have this name (lines %s); this is the first" (length found)
                (mapconcat (lambda (p) (number-to-string (line-number-at-pos p t))) found ", "))))))

(defun familiar-mention--search (search org)
  "Go to SEARCH, as in an Org link, here; ORG: this is an Org buffer.
Return (NOTE . SUBTREE): something to say, and whether a heading was found."
  (goto-char (point-min))
  (cond
   ((string-match "\\`/\\(.+\\)/\\'" search)
    (unless (re-search-forward (match-string 1 search) nil t) (error "Nothing matches %s" search))
    (forward-line 0) (list nil))
   ((and org (string-prefix-p "*" search)) (cons (familiar-mention--heading (string-trim (substring search 1))) t))
   ((and org (string-prefix-p "#" search))
    (goto-char (or (org-find-property "CUSTOM_ID" (substring search 1)) (error "No CUSTOM_ID “%s”" (substring search 1))))
    (cons nil t))
   (org
    (let ((org-link-search-must-match-exact-headline nil) (inhibit-message t))
      (condition-case nil (org-link-search search) (error (error "“%s” is not in it" search))))
    (cons nil (looking-at-p "^\\*+ ")))
   (t (let ((case-fold-search t))
        (unless (re-search-forward (replace-regexp-in-string "[ \t]+" "[ \t\n]+" (regexp-quote search)) nil t)
          (error "“%s” is not in it" search)))
      (goto-char (match-beginning 0)) (forward-line 0) (list nil))))

(defun familiar-mention--around (subtree)
  "The text to send from point: the SUBTREE, else the paragraph.
\(TEXT FROM TO OUTLINE)."
  (let* ((outline (and subtree (string-join (org-get-outline-path t) " / ")))
         (beg (if subtree (point)
                (save-excursion (if (looking-at-p "[ \t]*$") (point)
                                  (forward-line 1) (backward-paragraph) (skip-chars-forward "\n") (min (point) (pos-bol))))))
         (end (save-excursion (if subtree (org-end-of-subtree t) (forward-paragraph))
                              (skip-chars-backward " \t\n") (max beg (point)))))
    (list (buffer-substring-no-properties beg end) (line-number-at-pos beg t) (line-number-at-pos end t) outline)))

(defun familiar-mention--part (mention)
  "What MENTION wants of the current buffer: (TEXT FROM TO NOTE OUTLINE).
FROM is nil for the whole."
  (let ((search (plist-get mention :search)) (from (plist-get mention :from)) (at (plist-get mention :at)))
    (cond
     (from (familiar-mention--lines from (plist-get mention :to)))
     ((or search at)
      (let* ((org (or at (string-suffix-p ".org" (or (plist-get mention :file) "") t)
                      (string-suffix-p ".org_archive" (or (plist-get mention :file) "") t)))
             note subtree)
        (when org (let ((org-inhibit-startup t)) (ignore org-inhibit-startup) (delay-mode-hooks (org-mode))))
        (when at
          (goto-char (min at (point-max)))
          (if (org-before-first-heading-p) (setq subtree 'file)
            (org-back-to-heading t) (setq subtree t)))
        (when search
          ;; After an ID: within its entry.
          (when (eq subtree t) (narrow-to-region (point) (save-excursion (org-end-of-subtree t) (point))))
          (pcase-setq `(,note . ,subtree) (familiar-mention--search search org))
          (widen))
        (if (eq subtree 'file) (list (buffer-string) nil nil nil nil)
          (pcase-let ((`(,text ,a ,b ,outline) (familiar-mention--around subtree)))
            (list text a b note outline)))))
     (t (list (buffer-string) nil nil nil nil)))))

(defun familiar-mention--id-place (id)
  "Where the Org entry ID is: (FILE . POSITION), or nil."
  (or (and (featurep 'org-roam) (fboundp 'org-roam-db-query)
           (ignore-errors
             (when-let* ((row (car (org-roam-db-query [:select [file pos] :from nodes :where (= id $s1)] id)))
                         ((file-exists-p (car row))))
               ;; The database may lag behind an edit: the file says where.
               (or (progn (require 'org-id) (org-id-find-id-in-file id (car row)))
                   (cons (car row) (cadr row))))))
      (progn (require 'org-id) (let ((inhibit-message t)) (ignore-errors (org-id-find id))))))

(defun familiar-mention--directory (directory)
  "The listing of DIRECTORY, and a note if it was cut."
  (let* ((names (seq-difference (directory-files directory) '("." "..")))
         (shown (seq-take names familiar-mention-max-entries)))
    (list (mapconcat (lambda (n) (if (file-directory-p (expand-file-name n directory)) (concat n "/") n)) shown "\n")
          (and (nthcdr familiar-mention-max-entries names)
               (format "only %d of its %d names are listed" (length shown) (length names))))))

(defun familiar-mention--image-p (file)
  "Whether FILE is an image that can be shown to a model."
  (member (downcase (or (file-name-extension file) "")) '("png" "jpg" "jpeg" "gif" "webp")))

(defun familiar-mention--resolve (mention)
  "`familiar-mention-resolve' for MENTION, errors not caught."
  (pcase (plist-get mention :kind)
    ('missing (error "There is no such file"))
    ('buffer
     (with-current-buffer (or (get-buffer (plist-get mention :buffer)) (error "There is no such buffer"))
       (let ((lang (replace-regexp-in-string "-mode\\'" "" (symbol-name major-mode))))
         (save-excursion
           (save-restriction
             (widen)
             (pcase-let* ((`(,text ,from ,to ,note)
                           (if (plist-get mention :from) (familiar-mention--part mention)
                             ;; Not the copy: a log can be long, and its end is what counts.
                             (list (buffer-substring-no-properties (point-min) (point-max)))))
                          (`(,text ,cut) (familiar-mention--cut text (null from))))
               (list :title (format "Buffer %s" (buffer-name)) :name (buffer-name)
                     :from from :to to :lang lang :text text
                     :note (string-join (delq nil (list note cut)) "; "))))))))
    ('id
     (let ((place (or (familiar-mention--id-place (plist-get mention :id)) (error "No Org entry has this ID"))))
       (familiar-mention--resolve
        (append (list :kind 'file :file (car place) :at (cdr place)) mention))))
    ('file
     (let ((file (plist-get mention :file)))
       (cond
        ((and (file-directory-p file) (not (plist-get mention :search)))
         (pcase-let ((`(,text ,note) (familiar-mention--directory file)))
           (list :title (format "Directory %s" (directory-file-name file)) :name file :file file :directory t
                 :lang "text" :text text :note (or note ""))))
        ((not (or (file-exists-p file) (get-file-buffer file))) (error "There is no such file"))
        ((familiar-document-p file) (familiar-document-resolve mention))
        ((and (familiar-mention--image-p file) (not (plist-get mention :from)))
         (list :title file :file file :note ""
               :image (if (file-remote-p file) (file-local-copy file) file)))
        (t
         (with-temp-buffer
           (when-let* ((why (familiar-mention--insert file))) (error "Left out: %s" why))
           (goto-char (point-min))
           (pcase-let* ((`(,text ,from ,to ,note ,outline) (familiar-mention--part mention))
                        (`(,text ,cut) (familiar-mention--cut text)))
             (list :title (concat "File " file (if outline (format ", heading “%s”" outline) ""))
                   :name (file-name-nondirectory file) :file file :from from :to to
                   :whole (and (null from) (null cut)) :outline outline
                   :lang (familiar-mention--language file) :text text
                   :note (string-join (delq nil (list note cut)) "; "))))))))))

(defun familiar-mention-resolve (mention)
  "Read what MENTION names; return a plist.
:mention is its text, :title says what it is, with its lines; :text and
:lang are the content, or :image a picture's file; :note is something to
say about it (\"\": nothing), :error why there is no content."
  (let* ((file (plist-get mention :file)) (remote (and file (familiar-mention--remote-p file)))
         (tramp-connection-timeout familiar-mention-remote-timeout)
         (part (condition-case err
                   (if (not remote) (familiar-mention--resolve mention)
                     (with-timeout (familiar-mention-remote-timeout
                                    (list :error (format "The host did not answer within %d seconds" familiar-mention-remote-timeout)))
                       (familiar-mention--resolve mention)))
                 (error (list :error (error-message-string err))))))
    (ignore tramp-connection-timeout)
    (when-let* ((from (plist-get part :from)))
      (setq part (plist-put part :title (format (if (= from (plist-get part :to)) "%s, line %d" "%s, lines %d-%d")
                                                (plist-get part :title) from (plist-get part :to)))))
    (append (list :mention (plist-get mention :text)) part)))

;;;; In the prompt

(defun familiar-mention-region-token (buffer region)
  "How a prompt names the selection REGION, (BEG . END), of BUFFER."
  (with-current-buffer buffer
    (save-excursion
      (save-restriction
        (widen)
        (let* ((from (line-number-at-pos (car region) t))
               (end (cdr region))
               (to (line-number-at-pos (if (and (> end (car region)) (eq (char-before end) ?\n)) (1- end) end) t))
               (lines (if (= from to) (format ":%d" from) (format ":%d-%d" from to)))
               (file buffer-file-name))
          (cond (file (let ((name (abbreviate-file-name file)))
                        (concat "@" (if (string-search " " name) (format "\"%s\"" name) name) lines)))
                ((string-match-p "\\`\\*[^*\n]+\\*\\'" (buffer-name)) (concat "@" (buffer-name) lines))
                (t "@region")))))))

(defun familiar-mention-face (mention)
  "The face for MENTION while it is typed, by its form alone."
  (pcase (plist-get mention :kind)
    ('region 'familiar-mention-region)
    ('missing 'familiar-mention-unknown)
    (_ 'familiar-mention)))

(defun familiar-mention-help (mention)
  "The tooltip for MENTION."
  (pcase (plist-get mention :kind)
    ('region "The selection; delete this and it stays out")
    ('missing (format "No such file: %s" (abbreviate-file-name (plist-get mention :file))))
    ('buffer "This buffer's text goes along")
    ('id "This Org entry goes along")
    (_ (format "%s goes along" (abbreviate-file-name (plist-get mention :file))))))

;;;; Completion

(defvar-local familiar-mention--files nil "(ROOT . FILES) of the project, kept while a prompt is open.")

(defun familiar-mention-project-files (directory)
  "The files of the project DIRECTORY is in, relative to its root."
  (let ((root (familiar-mention--project-root directory)))
    (unless (and familiar-mention--files (equal (car familiar-mention--files) root))
      (setq familiar-mention--files
            (cons root (and root
                            ;; A home folder under version control is no project to list.
                            (not (file-equal-p root "~"))
                            (ignore-errors
                              (mapcar (lambda (f) (file-relative-name f root))
                                      (project-files (project-current nil directory))))))))
    (cdr familiar-mention--files)))

(defun familiar-mention--quote-h (start)
  "An exit function that puts a finished name with spaces into quotes.
START is where the name begins, after the @."
  (let ((start (copy-marker start)))
    (lambda (_ status)
      (when (memq status '(finished exact sole))
        (let ((name (buffer-substring-no-properties start (point))))
          (when (and (string-search " " name) (not (eq (char-before start) ?\")))
            (save-excursion (goto-char start) (insert "\""))
            (unless (string-suffix-p "/" name) (insert "\""))))))))

(defun familiar-mention--headings (file prefix)
  "The headings of FILE, each after PREFIX."
  (with-temp-buffer
    (unless (familiar-mention--insert file)
      (let ((org-inhibit-startup t) found) (ignore org-inhibit-startup)
        (delay-mode-hooks (org-mode))
        (goto-char (point-min))
        (while (re-search-forward "^\\*+ " nil t) (push (concat prefix (org-get-heading t t t t)) found))
        (delete-dups (nreverse found))))))

(defun familiar-mention--nodes ()
  "Org-roam's nodes by title and alias: ((TITLE . ID) …)."
  (when (and (featurep 'org-roam) (fboundp 'org-roam-db-query))
    (ignore-errors
      (mapcar (lambda (row) (cons (cadr row) (car row)))
              (append (org-roam-db-query [:select [id title] :from nodes])
                      (org-roam-db-query [:select [node-id alias] :from aliases]))))))

(defun familiar-mention--capf-id ()
  "Complete an Org-roam node after @id: at point, by its title."
  (when-let* ((beg (match-beginning 0)) (start (match-beginning 1)) (nodes (familiar-mention--nodes)))
    (let ((beg (copy-marker beg)))
      (list start (point) nodes
            :annotation-function (lambda (_) "  Org-roam")
            :exit-function
            (lambda (title status)
              (when-let* (((memq status '(finished sole exact)))
                          (id (cdr (assoc (substring-no-properties title) nodes))))
                (delete-region beg (point))
                (insert (format "[[id:%s][%s]]" id
                                ;; A link's text can't hold these.
                                (replace-regexp-in-string "[][]" "" (substring-no-properties title))))))))))

(defun familiar-mention-capf ()
  "Complete a path, heading or node after an @ in a prompt.
Bare words are left to the modifiers' completion
\(`familiar-ask--keywords-capf'), which offers the project's files as well."
  (let ((bol (line-beginning-position)) (case-fold-search nil))
    (cond
     ((looking-back "@id:\\([^][\n]*\\)" bol t) (familiar-mention--capf-id))
     ;; @file.org::*Heading, spaces in quotes only.
     ((or (looking-back "@\"\\([^\"\n]+\\)\"?::\\(\\*[^\"\n]*\\)" bol t)
          (looking-back "@\\([^\" \t\n]+\\)::\\(\\*[^ \t\n]*\\)" bol t))
      (let* ((start (copy-marker (1+ (match-beginning 0)))) (from (match-beginning 2))
             (name (match-string-no-properties 1))
             (file (familiar-mention--file name default-directory)))
        (when (and file (familiar-mention-connected-p file))
          (list from (point) (familiar-mention--headings file "*")
                :annotation-function (lambda (_) "  heading")
                :exit-function
                (lambda (heading status)
                  (when (memq status '(finished exact sole))
                    ;; One pair of quotes around all of it, if any is needed.
                    (let ((whole (concat name "::" (substring-no-properties heading))))
                      (delete-region start (if (eq (char-after) ?\") (1+ (point)) (point)))
                      (insert (if (string-search " " whole) (format "\"%s\"" whole) whole)))))))))
     ;; After a range nothing is offered: numbers follow.
     ((and (looking-back "@\\([^ \t\n]+\\)\\(?::[0-9-]*\\|#L[0-9L-]*\\)" bol t)
           (not (familiar-mention--remote-p (concat (match-string 1) ":")))
           (familiar-mention--file (string-trim (match-string-no-properties 1) "\"" "\"") default-directory))
      (list (point) (point) nil))
     ((or (looking-back "@\"\\([^\"\n]*\\)" bol t)
          (looking-back "@\\(\\(?:[/~$]\\|\\.\\.?/\\|file:/\\)[^\" \t\n]*\\)" bol t))
      (let* ((start (match-beginning 1)) (typed (match-string-no-properties 1))
             (uri (and (string-match "\\`file:\\(?://\\)?" typed) (match-end 0))))
        ;; While you type, no connection is opened; asked for with a key, and
        ;; with the host already there, it is.
        (when (or (familiar-mention-connected-p typed) (memq this-command '(completion-at-point complete-symbol)))
          (list (+ start (or uri 0)) (point) #'read-file-name-internal
                :annotation-function (lambda (c) (if (string-suffix-p "/" c) "  directory" ""))
                :company-kind (lambda (c) (if (string-suffix-p "/" c) 'folder 'file))
                :exit-function (familiar-mention--quote-h start)
                :exclusive 'no)))))))

(provide 'familiar-mention)
;;; familiar-mention.el ends here
