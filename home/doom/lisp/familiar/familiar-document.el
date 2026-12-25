;;; familiar-document.el --- Talk about PDF documents, with pages cited -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; A PDF is asked about like anything else, with `familiar-ask':
;;
;;   from its buffer        "this" is the selection or the page on screen; the
;;                          model knows the contents and reads what it needs
;;   @paper.pdf             the whole text goes along, page by page
;;   @paper.pdf:3-8         these pages
;;   @paper.pdf::some words the pages that say so
;;   @a.pdf … @b.pdf        several documents in one question
;;
;; What is too long to go along whole is cut, and the model has tools for the
;; rest: document_outline, document_search and document_read, for the
;; documents this conversation is about and no others.  The coding agent can
;; also look at a page as a picture (view_image): figures, scans.
;;
;; Answers cite pages as [p. 3].  Once an answer is complete these become
;; links to the page; a page the document does not have stays plain text.
;;
;; `familiar-document-ask' asks the usual things (summarize, review,
;; translate, …) about one document or several.
;;
;; The text comes from Poppler's pdftotext, the contents from its pdftohtml,
;; pictures from its pdftoppm; nothing else is needed.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function gptel-make-tool "ext:gptel" (&rest slots))
(declare-function dired-get-marked-files "dired" (&optional localp arg filter distinguish-one-marked error))
(declare-function familiar-ask "familiar-ask" (prompt &optional fresh origin model))
(declare-function familiar-ask--capture "familiar-ask" ())
(declare-function familiar-ask--settle "familiar-ask" (origin text))
(declare-function familiar-ask--agent-property "familiar-ask" (name &optional value))
(declare-function org-in-block-p "org" (names))
(defvar familiar-ask--buffer-name)
(defvar familiar-ask-context-functions)
(defvar familiar-ask-turn-tools-functions)
(defvar familiar-ask-answer-functions)
(defvar familiar-mention-max-chars)

(defgroup familiar-document nil
  "Questions about PDF documents."
  :group 'familiar)

(defcustom familiar-document-tool-max-chars 30000
  "Longest text one call of document_read returns, in characters."
  :type 'natnum)

(defcustom familiar-document-link-function #'familiar-document-docview-link
  "Makes the target of a link to a page.
Called with the file and the page, counted from 1."
  :type 'function)

(defvar familiar-document-buffer-functions nil
  "Functions returning the PDF file the current buffer shows, or nil.
For readers whose buffers don't visit the file.")

(defvar familiar-document-page-functions nil
  "Functions returning the page on screen (from 1) in a PDF's buffer, or nil.")

(defvar familiar-document-selection-functions nil
  "Functions returning the text selected in a PDF's buffer, or nil.
The reader must also tell the model, in `familiar-ask-context-functions'.")

(defvar familiar-document-extra-functions nil
  "Functions returning more about a page than its text, or nil.
Each is called with the file and the page (from 1): annotations, say.")

;;;; Reading a document

(defvar familiar-document--cache nil
  "Documents read, the latest first: (FILE STAMP . DOCUMENT).")

(defconst familiar-document--cache-size 8
  "How many documents are kept.")

(defun familiar-document-p (file)
  "Whether FILE is a document read page by page."
  (and (stringp file) (string-match-p "\\.pdf\\'" (downcase file))))

(defun familiar-document--call (program &rest args)
  "The output of Poppler's PROGRAM run with ARGS, or an error saying why not."
  (unless (executable-find program) (error "%s (Poppler) is not installed" program))
  (let ((errors (make-temp-file "familiar-document")) (coding-system-for-read 'utf-8-unix)
        (default-directory temporary-file-directory))
    (unwind-protect
        (with-temp-buffer
          (let ((status (apply #'call-process program nil (list t errors) nil args)))
            (unless (eql status 0)
              (error "%s" (with-temp-buffer
                            (insert-file-contents errors)
                            (if (string-match-p "[Ii]ncorrect password" (buffer-string))
                                "It is locked with a password"
                              (let ((said (string-trim (buffer-string))))
                                (if (string-empty-p said) (format "%s failed (%s)" program status)
                                  (car (last (split-string said "\n")))))))))
            (buffer-string)))
      (delete-file errors))))

(defun familiar-document--pages (file)
  "The text of each page of FILE, a vector."
  (let ((text (familiar-document--call "pdftotext" "-enc" "UTF-8" file "-")))
    (dolist (ligature '(("ﬀ" . "ff") ("ﬁ" . "fi") ("ﬂ" . "fl") ("ﬃ" . "ffi") ("ﬄ" . "ffl")))
      (setq text (string-replace (car ligature) (cdr ligature) text)))
    ;; Each page ends with a form feed, the last one too.
    (vconcat (mapcar #'string-trim-right (split-string (string-remove-suffix "\f" text) "\f")))))

(defun familiar-document--outline (file)
  "The table of contents of FILE: a list of (DEPTH TITLE PAGE), or nil."
  (when (executable-find "pdftohtml")
    (let ((depth -1) found)
      (with-temp-buffer
        (insert (or (ignore-errors
                      (familiar-document--call "pdftohtml" "-xml" "-i" "-stdout" "-f" "1" "-l" "1" file))
                    ""))
        (goto-char (point-min))
        (while (re-search-forward "<\\(/?\\)outline>\\|<item page=\"\\([0-9]+\\)\">\\([^<]*\\)</item>" nil t)
          (if (match-string 2)
              (push (list (max 0 depth)
                          (familiar-document--unescape (string-trim (match-string 3)))
                          (string-to-number (match-string 2)))
                    found)
            (cl-incf depth (if (equal (match-string 1) "/") -1 1)))))
      (nreverse found))))

(defun familiar-document--unescape (text)
  "TEXT without XML's escapes."
  (dolist (pair '(("&lt;" . "<") ("&gt;" . ">") ("&quot;" . "\"") ("&#39;" . "'") ("&apos;" . "'") ("&amp;" . "&")) text)
    (setq text (string-replace (car pair) (cdr pair) text))))

(defun familiar-document-read (file)
  "The document in FILE: a plist (:file :pages :outline).
:pages is a vector of texts.  Read again only when the file has changed."
  (let* ((file (expand-file-name file))
         (attributes (or (file-attributes (file-truename file)) (error "There is no such file")))
         (stamp (list (file-attribute-modification-time attributes) (file-attribute-size attributes)))
         (known (assoc file familiar-document--cache)))
    (unless (and known (equal (cadr known) stamp))
      (let* ((copy (and (file-remote-p file) (file-local-copy file))) (local (or copy file)))
        (setq known (unwind-protect
                        (cons file (cons stamp (list :file file
                                                     :pages (familiar-document--pages local)
                                                     :outline (familiar-document--outline local))))
                      (when copy (delete-file copy))))))
    (setq familiar-document--cache
          (seq-take (cons known (seq-remove (lambda (entry) (equal (car entry) file)) familiar-document--cache))
                    familiar-document--cache-size))
    (cddr known)))

(defun familiar-document--scan-p (document)
  "Whether DOCUMENT has pages but next to no text on them."
  (let ((pages (plist-get document :pages)))
    (< (cl-loop for page across pages sum (length (string-trim page))) (* 10 (length pages)))))

(defun familiar-document--page (document number)
  "Page NUMBER of DOCUMENT, marked, with what else is known about it."
  (let ((extra (delq nil (mapcar (lambda (fn) (ignore-errors (funcall fn (plist-get document :file) number)))
                                 familiar-document-extra-functions))))
    (format "[page %d]\n%s\n" number
            (string-join (cons (aref (plist-get document :pages) (1- number)) extra) "\n"))))

(defun familiar-document--join (document numbers max)
  "The pages NUMBERS of DOCUMENT within MAX characters: (TEXT . LEFT).
LEFT are the pages there was no room for.  The first is there in any case,
cut if it must be."
  (let ((size 0) texts)
    (while (and numbers
                (let ((text (familiar-document--page document (car numbers))))
                  (cl-incf size (length text))
                  (when (or (<= size max) (null texts))
                    (push (if (<= size max) text (concat (substring text 0 max) "\n[the rest of this page is cut]\n")) texts))))
      (setq numbers (cdr numbers)))
    (cons (string-join (nreverse texts) "\n") numbers)))

(defun familiar-document--ranges (numbers)
  "NUMBERS, ascending, as people write them: \"1-3, 7\"."
  (let (ranges)
    (dolist (n numbers)
      (if (and ranges (= n (1+ (cdar ranges)))) (setcdr (car ranges) n) (push (cons n n) ranges)))
    (mapconcat (lambda (r) (if (= (car r) (cdr r)) (number-to-string (car r)) (format "%d-%d" (car r) (cdr r))))
               (nreverse ranges) ", ")))

(defun familiar-document--contents (document)
  "The table of contents of DOCUMENT as text.
Without one: how each page begins."
  (if-let* ((outline (plist-get document :outline)))
      (mapconcat (pcase-lambda (`(,depth ,title ,page)) (format "%s%s (p. %d)" (make-string (* 2 depth) ?\s) title page))
                 outline "\n")
    (concat "It has no table of contents.  How its pages begin:\n"
            (string-join
             (seq-map-indexed
              (lambda (text i)
                (format "p. %d: %s" (1+ i)
                        (truncate-string-to-width (string-clean-whitespace (substring text 0 (min 200 (length text)))) 80 nil nil "…")))
              (plist-get document :pages))
             "\n"))))

;;;; Named in a prompt (familiar-mention.el)

(defconst familiar-document--cite
  "cite pages as [p. 3], or [NAME.pdf, p. 3] when several documents are discussed; the numbers are those of the [page N] marks"
  "How the model is asked to cite.")

(defun familiar-document--title (document)
  "What DOCUMENT is, for the model."
  (let ((n (length (plist-get document :pages))))
    (format "PDF %s, %d page%s (%s)" (plist-get document :file) n (if (= n 1) "" "s") familiar-document--cite)))

(defun familiar-document-resolve (mention)
  "What MENTION, of a PDF, names: a plist as `familiar-mention-resolve' has.
Its :from and :to are pages, its :search is looked for on all of them."
  (let* ((document (familiar-document-read (plist-get mention :file)))
         (last (length (plist-get document :pages)))
         (from (plist-get mention :from)) (to (plist-get mention :to)) (search (plist-get mention :search))
         (numbers (cond
                   (from (when (> (min from to) last) (error "It has %d pages only" last))
                         (number-sequence (max 1 (min from to)) (min last (max from to))))
                   (search (or (sort (mapcar #'car (familiar-document--find document search)) #'<)
                               (error "“%s” is not in it" search)))
                   (t (number-sequence 1 last))))
         (joined (familiar-document--join document numbers familiar-mention-max-chars))
         (sent (seq-difference numbers (cdr joined)))
         (scan (familiar-document--scan-p document)))
    (list :title (concat (familiar-document--title document)
                         (if (equal numbers (number-sequence 1 last)) ""
                           (format ", page%s %s" (if (cdr numbers) "s" "") (familiar-document--ranges numbers))))
          :name (file-name-nondirectory (plist-get document :file))
          :file (plist-get document :file) :document t :lang "text"
          :text (if (cdr joined)
                    (concat (car joined) "\n[contents of the whole document]\n" (familiar-document--contents document))
                  (car joined))
          :note (cond (scan "it has no text, only pictures of pages: OCR adds it, view_image shows a page")
                      ((cdr joined)
                       (format "only page%s %s went along, the rest can be read with document_search and document_read"
                               (if (cdr sent) "s" "") (familiar-document--ranges sent)))
                      (t "")))))

;;;; Finding text

(defun familiar-document--fold (text)
  "TEXT to be searched: lower case, lines and divided words joined."
  (let ((case-fold-search nil))
    (downcase (replace-regexp-in-string
               "[ \t\n]+" " "
               (replace-regexp-in-string "\\([[:alpha:]]\\)[-­]\n\\([[:lower:]]\\)" "\\1\\2" text)))))

(defun familiar-document--count (needle text)
  "How often NEEDLE is in TEXT."
  (let ((n 0) (from 0))
    (while (setq from (string-search needle text from))
      (cl-incf n) (cl-incf from (length needle)))
    n))

(defun familiar-document--find (document query)
  "The pages of DOCUMENT where QUERY is, the best first: ((PAGE . SNIPPET) …).
Pages with the words as they stand; if there are none, those with most of the
words, rare ones counting more."
  (let* ((query (string-trim (familiar-document--fold query)))
         (words (seq-uniq (seq-filter (lambda (w) (> (length w) 1)) (split-string query "[^[:alnum:]]+" t))))
         (pages (or (plist-get document :folded)
                    (let ((folded (vconcat (mapcar #'familiar-document--fold (plist-get document :pages)))))
                      ;; The cache holds this very list.
                      (nconc document (list :folded folded))
                      folded)))
         (score (lambda (needles)
                  (let* ((counts (mapcar (lambda (needle)
                                           (let ((c (mapcar (lambda (p) (familiar-document--count needle p)) pages)))
                                             (cons (log (/ (+ 1.0 (length pages)) (+ 0.5 (cl-count-if #'cl-plusp c)))) c)))
                                         needles)))
                    (cl-loop for i below (length pages)
                             for s = (cl-loop for (weight . c) in counts for n = (nth i c)
                                              when (> n 0) sum (* weight (+ 1 (log n))))
                             when (> s 0) collect (cons s (1+ i))))))
         (exact (and (not (string-empty-p query)) (funcall score (list query))))
         (found (or exact (and (cdr words) (funcall score words)))))
    (mapcar (lambda (hit)
              (cons (cdr hit)
                    (familiar-document--snippet
                     (aref pages (1- (cdr hit)))
                     (if exact query (seq-find (lambda (w) (string-search w (aref pages (1- (cdr hit)))))
                                               (seq-sort-by #'length #'> words))))))
            (seq-sort-by #'car #'> found))))

(defun familiar-document--snippet (text needle)
  "What stands around NEEDLE in TEXT."
  (let* ((at (or (string-search needle text) 0))
         (beg (max 0 (- at 120))) (end (min (length text) (+ at (length needle) 180))))
    (concat (if (> beg 0) "…" "") (string-trim (substring text beg end)) (if (< end (length text)) "…" ""))))

;;;; The documents of a conversation

(defvar-local familiar-document--named nil
  "The files this conversation is about; the tools read no others.")

(defvar-local familiar-document--turn nil
  "Those among `familiar-document--named' the last question was about.")

(defun familiar-document-buffer-file (&optional buffer)
  "The PDF seen in BUFFER (default: the current one), or nil."
  (with-current-buffer (or buffer (current-buffer))
    (let ((file (or (run-hook-with-args-until-success 'familiar-document-buffer-functions)
                    buffer-file-name)))
      (and (familiar-document-p file) (expand-file-name file)))))

(defun familiar-document--known ()
  "The documents of the conversation in the current buffer.
A conversation opened again has them in its file."
  (or familiar-document--named
      (setq familiar-document--named
            (when-let* ((kept (ignore-errors (familiar-ask--agent-property "FAMILIAR_DOCUMENTS")))
                        (files (ignore-errors (car (read-from-string kept)))))
              (and (proper-list-p files) (seq-every-p #'familiar-document-p files) files)))))

(defun familiar-document--note (origin)
  "Remember in this conversation what the question asked at ORIGIN is about."
  (let* ((buffer (plist-get origin :buffer))
         (shown (and (buffer-live-p buffer) (familiar-document-buffer-file buffer)))
         (files (seq-uniq (delq nil (append (mapcar (lambda (part) (and (plist-get part :document) (plist-get part :file)))
                                                    (plist-get origin :attached))
                                            (list shown)))))
         (known (familiar-document--known)))
    (when files
      (setq familiar-document--turn files)
      (unless (seq-every-p (lambda (file) (member file known)) files)
        (setq familiar-document--named (seq-uniq (append known files)))
        (familiar-ask--agent-property "FAMILIAR_DOCUMENTS" (let ((print-length nil)) (prin1-to-string familiar-document--named)))))
    familiar-document--named))

(defun familiar-document--choose (name files)
  "The file among FILES that NAME means, or an error the model can use.
Without NAME there has to be only one."
  (let* ((plain (lambda (file) (downcase (file-name-sans-extension (file-name-nondirectory file)))))
         (hits (if (member name '(nil ""))
                   files
                 (or (seq-filter (lambda (file) (equal file (expand-file-name name))) files)
                     (seq-filter (lambda (file) (equal (funcall plain file) (funcall plain name))) files)))))
    (if (and hits (null (cdr hits))) (car hits)
      (error "Say which document: %s" (mapconcat #'file-name-nondirectory files ", ")))))

(defun familiar-document--numbers (text last)
  "The pages TEXT names (\"3-8, 12\") of a document with LAST pages."
  (let (numbers)
    (dolist (part (split-string text "[,; ]+" t))
      (unless (string-match "\\`\\([0-9]+\\)\\(?:[-–]\\([0-9]+\\)\\)?\\'" part)
        (error "Pages are given like 3-8, 12"))
      (let ((from (string-to-number (match-string 1 part)))
            (to (string-to-number (or (match-string 2 part) (match-string 1 part)))))
        ;; Never further than the document goes: a model may say 1-99999.
        (setq numbers (append numbers (number-sequence (max 1 (min from to)) (min last (max from to)))))))
    (or (seq-uniq numbers) (error "It has %d pages only" last))))

(defun familiar-document--tools (files)
  "Tools that read FILES."
  (let ((which (list :name "document" :type 'string :optional t
                     :description (format "Its name; needed with several. Here: %s"
                                          (mapconcat #'file-name-nondirectory files ", ")))))
    (list
     (gptel-make-tool
      :name "document_outline" :category "documents" :include t
      :description "Table of contents of a PDF this conversation is about, with page numbers, and how many pages it has."
      :args (list which)
      :function (lambda (&optional document)
                  (let ((doc (familiar-document-read (familiar-document--choose document files))))
                    (concat (familiar-document--title doc) "\n" (familiar-document--contents doc)))))
     (gptel-make-tool
      :name "document_search" :category "documents" :include t
      :description "Find where the PDFs of this conversation speak of something: the best pages with a snippet each. A phrase is looked for as it stands, else its words. Search in the document's language, and with synonyms if nothing is found."
      :args (list '(:name "query" :type string :description "A phrase or a few words")
                  (append '(:name "document") (list :type 'string :optional t :description "Only in this one (default: all)")))
      :function (lambda (query &optional document)
                  (mapconcat
                   (lambda (file)
                     (let* ((doc (familiar-document-read file)) (hits (familiar-document--find doc query)))
                       (format "%s: %s" (file-name-nondirectory file)
                               (cond ((familiar-document--scan-p doc) "it has no text, only pictures of pages")
                                     ((null hits) "nothing found")
                                     (t (concat (format "%d page%s\n" (length hits) (if (cdr hits) "s" ""))
                                                (mapconcat (lambda (hit) (format "[page %d] %s" (car hit) (cdr hit)))
                                                           (seq-take hits 10) "\n")))))))
                   (if (member document '(nil "")) files (list (familiar-document--choose document files)))
                   "\n\n")))
     (gptel-make-tool
      :name "document_read" :category "documents" :include t
      :description (format "Text of pages of a PDF this conversation is about. When you use it, %s." familiar-document--cite)
      :args (list '(:name "pages" :type string :description "Like 3-8, 12") which)
      :function (lambda (pages &optional document)
                  (let* ((doc (familiar-document-read (familiar-document--choose document files)))
                         (numbers (familiar-document--numbers (format "%s" pages) (length (plist-get doc :pages))))
                         (joined (familiar-document--join doc numbers familiar-document-tool-max-chars)))
                    (concat (car joined)
                            (and (cdr joined)
                                 (format "\n[no room for page%s %s: ask again for them]" (if (cddr joined) "s" "")
                                         (familiar-document--ranges (cdr joined)))))))))))

(defun familiar-document-turn-tools (_keywords origin)
  "Tools for the documents of the running conversation, asked at ORIGIN."
  (when-let* ((buffer (get-buffer familiar-ask--buffer-name))
              (files (with-current-buffer buffer (familiar-document--note origin))))
    (familiar-document--tools files)))

(defun familiar-document-context ()
  "What the model is told of the PDF seen in this buffer."
  (when-let* ((file (familiar-document-buffer-file)))
    (condition-case err
        (let ((document (familiar-document-read file)))
          (list :title (concat (familiar-document--title document)
                               (if-let* ((page (run-hook-with-args-until-success 'familiar-document-page-functions)))
                                   (format ", page %d is on screen" page) "")
                               "; read what you need of it with document_search and document_read")
                :primary t
                :text (if (familiar-document--scan-p document) "It has no text, only pictures of pages."
                        (let ((contents (familiar-document--contents document)))
                          (substring contents 0 (min 6000 (length contents)))))))
      (error (list :title (format "PDF %s" file) :text (format "Its text can't be read: %s" (error-message-string err)))))))

;;;; Pages cited in an answer

(defun familiar-document-docview-link (file page)
  "The target of a link to PAGE of FILE in DocView."
  (format "docview:%s::%d" (abbreviate-file-name file) page))

(defun familiar-document--cited (text files default)
  "TEXT, from between brackets, as links to pages of FILES, or nil.
DEFAULT is the document meant when TEXT names none.  nil too if one of the
pages does not exist: a link that goes elsewhere is worse than none."
  (let ((case-fold-search t) (file default) links)
    (when (catch 'no
            (dolist (part (split-string text "[ \t]*;[ \t]*" t) t)
              (unless (string-match "\\`\\(?:\\(.+?\\),?[ \t]+\\)?\\(?:pp?\\.\\|pages?\\|S\\.\\|Seiten?\\)[ \t ]*\\([0-9][-–0-9, \t]*\\)\\'" part)
                (throw 'no nil))
              (let ((name (match-string 1 part)) (numbers (match-string 2 part)))
                (when name (setq file (ignore-errors (familiar-document--choose name files))))
                (unless file (throw 'no nil))
                (let ((last (length (plist-get (or (ignore-errors (familiar-document-read file)) (throw 'no nil)) :pages))))
                  (dolist (range (split-string numbers "[, \t]+" t))
                    (let ((page (string-to-number range)))
                      (unless (<= 1 page last) (throw 'no nil))
                      (push (format "[[%s][%sp. %s]]" (funcall familiar-document-link-function file page)
                                    (if name (concat (replace-regexp-in-string "[][]" "" name) ", ") "") range)
                            links)))))))
      (string-join (nreverse links) ", "))))

(defun familiar-document-link-citations (beg end)
  "Make links of the pages cited between BEG and END, an answer."
  (when-let* ((files (familiar-document--known)))
    (let ((default (cond ((null (cdr files)) (car files))
                         ((and familiar-document--turn (null (cdr familiar-document--turn))) (car familiar-document--turn)))))
      (save-excursion
        (goto-char beg)
        (setq end (copy-marker end t))
        (while (re-search-forward "\\[\\([^][\n]+\\)\\]" end t)
          (let ((from (match-beginning 0)) (to (match-end 0)) (text (match-string-no-properties 1)))
            (unless (or (memq (char-before from) '(?\[ ?\])) (memq (char-after to) '(?\[ ?\] ?\())
                        (save-match-data (org-in-block-p '("src" "example" "tool"))))
              (when-let* ((links (familiar-document--cited text files default)))
                (let ((properties (text-properties-at from)))
                  (goto-char from)
                  (delete-region from to)
                  ;; Still the answer's text, to all that looks for it.
                  (insert (apply #'propertize links properties)))))))
        (set-marker end nil)))))

;;;; A page as a picture

(defcustom familiar-document-image-resolution 110
  "Dots per inch of a page shown to the model as a picture."
  :type 'natnum)

(defun familiar-document-image (file page)
  "A picture (PNG) of PAGE of FILE, a file that is deleted in a minute."
  (let* ((file (expand-file-name file)) (base (make-temp-file "familiar-page")) (image (concat base ".png")))
    (when (file-remote-p file) (error "It is on another host"))
    (unwind-protect
        (familiar-document--call "pdftoppm" "-png" "-singlefile" "-r" (number-to-string familiar-document-image-resolution)
                                 "-f" (number-to-string page) "-l" (number-to-string page) file base)
      (delete-file base))
    (unless (file-exists-p image) (error "It has no page %d" page))
    (run-at-time 60 nil (lambda () (ignore-errors (delete-file image))))
    image))

;;;; The usual questions

(defcustom familiar-document-actions
  '(("Summarize" . "Summarize %s: what it is about, its main points in the order of the document, its conclusion. Cite the pages.")
    ("Key points" . "List the most important points, results and figures of %s, one line each, every one with its page.")
    ("Explain" . "Explain %s to someone new to the field: the idea first, then how it works, with an example. Say what every term means the first time. Cite the pages.")
    ("Review" . "Review %s critically: the claims and how well each is supported, gaps, errors and contradictions, what is missing, what is good. Quote briefly and cite the page for each point.")
    ("Translate" . "Translate %s into {Language}. Keep the structure; leave code, formulas and names as they are. Only the translation.")
    ("Glossary" . "Make a table of the terms and abbreviations %s defines or relies on: the term, what it means there, the page.")
    ("Quiz" . "Write ten questions that test whether one has understood %s, from easy to hard; the answers with their pages after all the questions.")
    ("Tasks and dates" . "List every obligation, deadline, amount and date in %s: who has to do what until when, each with its page.")
    ("References" . "Which works %s relies on most, and for what? A table: the work, what it is used for, the page.")
    ("Compare" . "Compare %s: what they agree on, where they differ or contradict each other, what only one of them has. A table first, then the most important differences. Cite document and page."))
  "Questions `familiar-document-ask' offers: (NAME . PROMPT).
%s stands for what is asked about.  {Something} is read from you."
  :type '(alist :key-type string :value-type string))

(defvar familiar-document--fill-history nil "What was filled into the usual questions.")

(defun familiar-document--fill (prompt)
  "PROMPT with each {Something} asked for."
  (while (string-match "{\\([^{}\n]+\\)}" prompt)
    (let* ((beg (match-beginning 0)) (end (match-end 0)) (name (match-string 1 prompt))
           (last (car familiar-document--fill-history))
           (value (read-string (format-prompt name last) nil 'familiar-document--fill-history last)))
      (setq prompt (concat (substring prompt 0 beg) value (substring prompt end)))))
  prompt)

(defun familiar-document--open ()
  "The PDFs shown in buffers, the latest first."
  (seq-uniq (delq nil (mapcar (lambda (buffer) (ignore-errors (familiar-document-buffer-file buffer))) (buffer-list)))))

(defun familiar-document--pick (several)
  "The files to ask about: the one shown here, those marked in Dired, or read.
SEVERAL: choose among the open ones in any case."
  (let ((here (familiar-document-buffer-file)))
    (cond
     ((and here (not several)) (list here))
     ((and (derived-mode-p 'dired-mode) (not several)
           (seq-filter #'familiar-document-p (dired-get-marked-files))))
     (t
      (let* ((names (mapcar #'abbreviate-file-name (familiar-document--open)))
             (picked (and names
                          (completing-read-multiple "PDFs (comma between them, empty: a file): " names nil t
                                                    nil nil (and here (abbreviate-file-name here))))))
        (or (mapcar #'expand-file-name (delete "" picked))
            (list (expand-file-name
                   (read-file-name "PDF: " nil nil t nil
                                   (lambda (f) (or (file-directory-p f) (familiar-document-p f))))))))))))

(defun familiar-document--scope (file)
  "Ask which part of FILE is meant: `selection', or what follows its name."
  (let* ((here (equal file (familiar-document-buffer-file)))
         (selected (and here (run-hook-with-args-until-success 'familiar-document-selection-functions)))
         (page (and here (run-hook-with-args-until-success 'familiar-document-page-functions)))
         (choices (delq nil (list (and selected "the selection") "the whole document"
                                  (and page (format "page %d" page)) "pages…")))
         (choice (completing-read "About: "
                                  (lambda (string predicate action)
                                    (if (eq action 'metadata) '(metadata (display-sort-function . identity))
                                      (complete-with-action action choices string predicate)))
                                  nil t nil nil (car choices))))
    (cond ((equal choice "the selection") 'selection)
          ((equal choice "the whole document") "")
          ((equal choice "pages…")
           (let ((range (string-trim (read-string "Pages (like 3-8): "))))
             (unless (string-match-p "\\`[0-9]+\\(?:-[0-9]+\\)?\\'" range) (user-error "Not a range of pages: %s" range))
             (concat ":" range)))
          (t (format ":%d" page)))))

;;;###autoload
(defun familiar-document-ask (files action &optional scope)
  "Ask one of the usual questions about FILES, PDFs.
ACTION is a name in `familiar-document-actions'; SCOPE is `selection', or
the pages, written as after a name in a prompt (\":3-8\"; \"\": all).
Interactively: the PDF of this buffer, those marked in Dired, or chosen; a
prefix argument chooses among the open ones, several with a comma between.
Any other question: `familiar-ask' from the PDF, or name it with @."
  (interactive
   (let* ((files (familiar-document--pick current-prefix-arg))
          (actions (if (cdr files) (cons (assoc "Compare" familiar-document-actions)
                                         (remove (assoc "Compare" familiar-document-actions) familiar-document-actions))
                     (remove (assoc "Compare" familiar-document-actions) familiar-document-actions)))
          (action (completing-read
                   (format "%s: " (if (cdr files) (format "%d PDFs" (length files)) (file-name-nondirectory (car files))))
                   (lambda (string predicate what)
                     (if (eq what 'metadata) '(metadata (display-sort-function . identity))
                       (complete-with-action what (delq nil actions) string predicate)))
                   nil t)))
     (list files action (if (cdr files) "" (familiar-document--scope (car files))))))
  (require 'familiar-ask)
  (let* ((prompt (or (cdr (assoc action familiar-document-actions)) (user-error "No such question: %s" action)))
         (what (if (eq scope 'selection) "the selected text (\"this\")"
                 (concat
                  ;; The pages in words too: ":3" alone was read as a hint.
                  (if (member scope '(nil "")) ""
                    (format "only page%s %s of " (if (string-search "-" scope) "s" "") (substring scope 1)))
                  (mapconcat (lambda (file) (format "@\"%s\"%s" (abbreviate-file-name file) (or scope ""))) files " and "))))
         (text (familiar-document--fill (string-replace "%s" what prompt))))
    (familiar-ask text nil (familiar-ask--settle (familiar-ask--capture) text))))

(add-hook 'familiar-ask-turn-tools-functions #'familiar-document-turn-tools)
(add-hook 'familiar-ask-answer-functions #'familiar-document-link-citations)
;; After a reader's own parts, which say what "this" is.
(add-hook 'familiar-ask-context-functions #'familiar-document-context 95)

(provide 'familiar-document)
;;; familiar-document.el ends here
