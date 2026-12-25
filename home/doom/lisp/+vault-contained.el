;;; lisp/+vault-contained.el --- How much of the vault is in the vault -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; A note is only as safe as what it links.  This counts what the vault's
;; notes need and how much of it is in the vault, says what would help most,
;; and brings things in.
;;
;;   SPC n r S   the page: the degree, suggestions (the most worth it first,
;;               RET does it), what lies outside, which notes need most
;;   SPC n r a   the link at point into the vault: a file is copied, a web
;;               page saved as one HTML file; away from a link: all of this
;;               note.  C-u on a link to a text file: its text goes here
;;
;; What is counted, each target once:
;;
;;   files (weight 3)      in the vault, or elsewhere on this computer
;;   web pages (weight 1)  linked only, or with a copy beside the link
;;   notes (weight 1)      links to other notes that work, or don't
;;
;; Projects, folders, hidden files and other hosts are references, not parts
;; of a note: they are listed, not counted, and never copied (~/.authinfo is
;; linked in one note, and the vault has a remote).
;;
;; A saved page is .attach/web/HOST-TITLE.html: styles and pictures inside,
;; scripts removed, and a policy in it that keeps a browser from loading
;; anything else.  The link stays; its copy stands after it:
;;
;;   [[https://x.org/a][A]]  →  [[https://x.org/a][A]] ([[file:.attach/web/x.org-a.html][copy]])
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'url-expand)
(require 'url-parse)
(require 'url-util)

(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+analytics-suggest (expand-file-name "+analytics-suggest" directory))))

(declare-function +org-graph--root "+org-graph" ())
(declare-function +org-vault--files "+org-vault" ())
(declare-function +org-vault--collect-target "+org-vault" (file))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(defvar +org-vault-collect-dir)
(defvar +org-vault-collect-on-save)
(defvar org-inhibit-startup)

(defvar +vault-contained-references
  '("~/dotfiles/" "~/dev/" "/etc/" "/nix/" "/run/" "/proc/" "/sys/" "/usr/" "/var/")
  "Folders whose files are referred to, not part of a note; never copied.
Nor is anything with a hidden folder or file in its path.")

(defvar +vault-contained-bases '("~/dev/" "~/")
  "Where a relative link may have led before its note moved into the vault.")

(defvar +vault-contained-files-dir ".attach/files/"
  "Where files go, relative to the vault's root.")

(defvar +vault-contained-web-dir ".attach/web/"
  "Where web pages go, relative to the vault's root.")

(defvar +vault-contained-max-bytes (* 50 1000 1000)
  "A file larger than this is copied only after a question.")

(defvar +vault-contained-page-max-bytes (* 25 1000 1000)
  "What one web page may load, all together.")

(defvar +vault-contained-dismissed-file
  (expand-file-name "vault-contained-dismissed.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "The suggestions you dismissed.")

(defconst +vault-contained--weights '((file . 3) (web . 1) (note . 1))
  "What a target of each kind counts.")

;;;; What a note links

(defun +vault-contained--skipped ()
  "The parts of this buffer whose links are text: (BEG . END), in order.
Blocks, drawers, comments and verbatim."
  (let ((case-fold-search t) parts)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*\\(?:#\\+begin_\\(src\\|example\\|export\\|comment\\)\\|:\\([[:alnum:]_-]+\\):[ \t]*$\\|# \\)\\|\\(?:^\\|[ \t(\"'{]\\)\\([=~]\\)[^ \t\n]" nil t)
        (let ((beg (match-beginning 0)) (block (match-string 1)) (drawer (match-string 2)) (mark (match-string 3)))
          (cond (block (unless (re-search-forward (format "^[ \t]*#\\+end_%s" (regexp-quote block)) nil t) (end-of-line)))
                (drawer (let ((next (save-excursion (re-search-forward "^\\*+ " nil t))))
                          (unless (re-search-forward "^[ \t]*:end:[ \t]*$" next t) (setq beg nil) (end-of-line))))
                (mark (if (re-search-forward (format "%s\\(?:$\\|[^[:alnum:]]\\)" mark) (line-end-position) t)
                          ;; The space after it may be before the next.
                          (goto-char (1+ (match-beginning 0)))
                        (setq beg nil)))
                (t (end-of-line)))
          (when beg (push (cons beg (point)) parts)))))
    (nreverse parts)))

(defun +vault-contained-links ()
  "The links of this buffer: plists of :raw (what it links), :beg and :end."
  (let ((skipped (+vault-contained--skipped)) found)
    (save-excursion
      (goto-char (point-min))
      (while (re-search-forward
              "\\[\\[\\([^][\n]+\\)\\]\\(?:\\[[^\n]*?\\]\\)?\\]\\|\\(https?://[^][<>\" \t\n|]+\\)" nil t)
        (let ((beg (match-beginning 0)) (end (match-end 0)) (raw (or (match-string-no-properties 1) (match-string-no-properties 2))))
          (while (and skipped (<= (cdar skipped) beg)) (setq skipped (cdr skipped)))
          (if (and skipped (<= (caar skipped) beg)) (goto-char (max end (cdar skipped)))
            (unless (match-beginning 1)
              ;; What ends a sentence is not in the address.
              (let ((bare (replace-regexp-in-string "[.,;:!?'’”»]+\\'" "" raw)))
                ;; Nor the bracket the address stands in.
                (while (and (string-suffix-p ")" bare) (> (cl-count ?\) bare) (cl-count ?\( bare)))
                  (setq bare (substring bare 0 -1)))
                (setq end (- end (- (length raw) (length bare))) raw bare)))
            (push (list :raw raw :beg beg :end end) found)))))
    (nreverse found)))

(defun +vault-contained--file-of (raw)
  "The file name in the link RAW, or nil if it links none."
  (cond ((string-match "\\`\\(?:file\\|vellumory\\|docview\\|pdf\\|image\\)\\(?:\\+[a-z]+\\)?:\\(.+\\)\\'" raw)
         (car (split-string (match-string 1 raw) "::")))
        ((string-match-p "\\`\\(?:[~/]\\|\\.\\.?/\\)" raw) (car (split-string raw "::")))))

(defun +vault-contained--reference-p (file)
  "Whether FILE is something a note refers to, not a part of it."
  (or (file-directory-p file)
      (string-match-p "/\\.[^/]" file)
      (seq-some (lambda (dir) (string-prefix-p (expand-file-name dir) file)) +vault-contained-references)
      ;; A file of a project under version control.
      (and (locate-dominating-file file ".git") t)))

(defun +vault-contained--classify (raw directory root ids)
  "What RAW, linked by a note in DIRECTORY, is: (KIND STATE TARGET), or nil.
KIND is `file', `web' or `note'; STATE `inside', `outside', `missing' or
`reference'.  ROOT is the vault's, IDS a table of the IDs in it."
  (cond
   ((string-match-p "\\`https?://" raw) (list 'web 'outside raw))
   ((string-prefix-p "id:" raw)
    (let ((id (car (split-string (substring raw 3) "::"))))
      (list 'note (if (gethash id ids) 'inside 'missing) raw)))
   ((+vault-contained--file-of raw)
    (let ((name (+vault-contained--file-of raw)))
      (if (string-match-p "\\`/[^/:]+:" name) (list 'file 'reference name)
        (let* ((file (directory-file-name (expand-file-name name directory)))
               (kind (if (string-match-p "\\.org\\(?:_archive\\)?\\'" file) 'note 'file)))
          (cond ((string-prefix-p root (file-name-as-directory file))
                 (unless (equal root (file-name-as-directory file))
                   (list kind (if (file-exists-p file) 'inside 'missing) file)))
                ((not (file-exists-p file))
                 (list 'file (if (string-match-p "/\\." file) 'reference 'missing) file))
                ((+vault-contained--reference-p file) (list 'file 'reference file))
                (t (list 'file 'outside file)))))))))

(defun +vault-contained--copy-after ()
  "The copy of a web page linked right after point, or nil."
  (and (looking-at " (\\[\\[file:\\([^]\n]+\\.[a-z0-9]+\\)\\]\\[copy\\]\\])") (match-string-no-properties 1)))

(defun +vault-contained-read (&optional files)
  "What the notes FILES (default: all of the vault) link.
A plist: :root, :notes (how many) and :targets, a list of plists (:kind
:state :target :places), a place being (NOTE . LINE); :copy is a web page's."
  (let* ((root (file-name-as-directory (expand-file-name (+org-graph--root))))
         (all (+org-vault--files)) (files (or files all))
         (ids (make-hash-table :test #'equal)) (table (make-hash-table :test #'equal)) order)
    (with-temp-buffer
      (dolist (file all)
        (erase-buffer)
        (insert-file-contents file)
        (while (re-search-forward "^[ \t]*:ID:[ \t]+\\(\\S-+\\)" nil t) (puthash (match-string 1) file ids)))
      (dolist (file files)
        (erase-buffer)
        ;; As you see it, unsaved edits too.
        (if-let* ((open (find-buffer-visiting file)))
            (insert (with-current-buffer open (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
          (insert-file-contents file))
        (dolist (link (+vault-contained-links))
          (pcase (+vault-contained--classify (plist-get link :raw) (file-name-directory file) root ids)
            (`(,kind ,state ,target)
             (let ((item (or (gethash target table)
                             (let ((new (list :kind kind :state state :target target :places nil :copy nil)))
                               (push target order) (puthash target new table))))
                   (copy (and (eq kind 'web) (progn (goto-char (plist-get link :end)) (+vault-contained--copy-after)))))
               (when (and copy (file-exists-p (expand-file-name copy (file-name-directory file))))
                 (plist-put item :state 'inside)
                 (plist-put item :copy (expand-file-name copy (file-name-directory file))))
               (plist-put item :places (cons (cons file (line-number-at-pos (plist-get link :beg))) (plist-get item :places)))))))))
    (let ((targets (mapcar (lambda (target) (gethash target table)) (nreverse order))))
      (dolist (item targets) (plist-put item :places (nreverse (plist-get item :places))))
      (+vault-contained--mark-ignored targets root)
      (list :root root :notes (length files) :targets targets))))

(defun +vault-contained--mark-ignored (targets root)
  "Mark those of TARGETS in the vault at ROOT that git leaves out: `ignored'.
They are here, but do not travel with the vault."
  (let ((default-directory root)
        (inside (seq-filter (lambda (item) (and (eq (plist-get item :state) 'inside) (file-name-absolute-p (plist-get item :target))))
                            targets)))
    (when (and inside (file-exists-p (expand-file-name ".git" root)) (executable-find "git"))
      (with-temp-buffer
        (insert (mapconcat (lambda (item) (plist-get item :target)) inside "\0"))
        (call-process-region nil nil "git" t '(t nil) nil "check-ignore" "-z" "--stdin")
        (let ((ignored (split-string (buffer-string) "\0" t)))
          (dolist (item inside)
            (when (member (plist-get item :target) ignored) (plist-put item :state 'ignored))))))))

;;;; The degree

(defun +vault-contained--weight (item)
  "What ITEM counts; a reference nothing."
  (if (eq (plist-get item :state) 'reference) 0
    (alist-get (plist-get item :kind) +vault-contained--weights)))

(defun +vault-contained-degree (data)
  "How self-contained DATA (`+vault-contained-read') is, 0 to 100."
  (let ((all 0) (inside 0))
    (dolist (item (plist-get data :targets))
      (let ((weight (+vault-contained--weight item)))
        (cl-incf all weight)
        (when (eq (plist-get item :state) 'inside) (cl-incf inside weight))))
    (if (zerop all) 100.0 (/ (* 100.0 inside) all))))

(defun +vault-contained--gain (items data)
  "How many points DATA's degree would gain with ITEMS in the vault."
  (let ((all (cl-loop for item in (plist-get data :targets) sum (+vault-contained--weight item))))
    (if (zerop all) 0.0
      (/ (* 100.0 (cl-loop for item in items sum (+vault-contained--weight item))) all))))

(defun +vault-contained--in (items kind &rest states)
  "Those of ITEMS that are of KIND (nil: any) and in one of STATES."
  (seq-filter (lambda (item) (and (or (null kind) (eq (plist-get item :kind) kind)) (memq (plist-get item :state) states))) items))

(defun +vault-contained--size (file)
  "FILE's size in bytes, or 0."
  (or (file-attribute-size (file-attributes file)) 0))

(defun +vault-contained--names (items &optional n)
  "The names of the first N (3) of ITEMS."
  (let ((names (mapcar (lambda (item) (let ((target (plist-get item :target)))
                                        (if (eq (plist-get item :kind) 'web) (url-host (url-generic-parse-url target))
                                          (file-name-nondirectory target))))
                       items))
        (n (or n 3)))
    (setq names (delete-dups names))
    (concat (string-join (seq-take names n) ", ") (if (nthcdr n names) (format " and %d more" (- (length names) n)) ""))))

(defun +vault-contained--twin (item root)
  "A file in the vault at ROOT named like ITEM's missing one, or nil.
Only if its folder is still there: the file was moved then.  A README of a
project that never was in the vault is not the vault's README."
  (let* ((name (file-name-nondirectory (plist-get item :target)))
         (found (and (not (string-empty-p name)) (file-name-absolute-p (plist-get item :target))
                     (file-directory-p (file-name-directory (plist-get item :target)))
                     (directory-files-recursively root (format "\\`%s\\'" (regexp-quote name)) nil
                                                  (lambda (dir) (not (string-match-p "/\\.git\\'" dir)))))))
    (and found (null (cdr found)) (car found))))

(defun +vault-contained--before-move (item root)
  "The file ITEM's link led to before its note moved into the vault at ROOT."
  (let ((target (plist-get item :target)))
    (and (string-prefix-p root target)
         (seq-some (lambda (base) (let ((file (expand-file-name (substring target (length root)) base)))
                                    (and (file-exists-p file) (not (string-prefix-p root file)) file)))
                   +vault-contained-bases))))

(defun +vault-contained-suggestions (data)
  "What would make DATA's vault more self-contained, as suggestions."
  (let* ((items (plist-get data :targets)) (missing-points (max 0.1 (- 100 (+vault-contained-degree data)))) out)
    (cl-flet ((add (id items title why does do)
                (when items
                  (let ((gain (+vault-contained--gain items data)))
                    (push (list :id id :impact (min 100 (max 1 (round (* 100 gain) missing-points)))
                                :title title :why (cons (format "+%.1f points." gain) why) :does does :do do)
                          out)))))
      ;; Files elsewhere on this computer, by folder.
      (pcase-dolist (`(,dir . ,files) (seq-group-by (lambda (item) (file-name-directory (plist-get item :target)))
                                                    (+vault-contained--in items 'file 'outside)))
        (add (concat "files:" dir) files
             (format "Copy %d file%s from %s into the vault" (length files) (if (cdr files) "s" "") (abbreviate-file-name dir))
             (list (format "%s (%s)." (+vault-contained--names files)
                           (file-size-human-readable (cl-loop for f in files sum (+vault-contained--size (plist-get f :target))) 'si " " "B")))
             "copy, fix the links" (lambda () (+vault-contained-copy-files files))))
      ;; Links to what is gone, when the vault has a file of that name.
      (let* ((missing (+vault-contained--in items nil 'missing))
             (twins (delq nil (mapcar (lambda (item) (when-let* ((twin (+vault-contained--twin item (plist-get data :root)))) (cons item twin)))
                                      missing)))
             (moved (delq nil (mapcar (lambda (item) (when-let* (((not (assq item twins)))
                                                                 (file (+vault-contained--before-move item (plist-get data :root))))
                                                       (cons item file)))
                                      missing)))
             (lost (seq-difference missing (mapcar #'car (append twins moved)))))
        (add "moved" (mapcar #'car moved)
             (format "Mend %d link%s that broke when the note moved into the vault" (length moved) (if (cdr moved) "s" ""))
             (list (format "%s: still there, in %s." (+vault-contained--names (mapcar #'car moved))
                           (string-join (seq-uniq (mapcar (lambda (m) (string-join (seq-take (split-string (abbreviate-file-name (cdr m)) "/") 3) "/")) moved)) ", ")))
             "fix the links"
             (lambda () (+vault-contained--relink moved) (+vault-contained--redraw)))
        (add "relink" (mapcar #'car twins)
             (format "Point %d broken link%s to the file of that name in the vault" (length twins) (if (cdr twins) "s" ""))
             (list (format "%s." (+vault-contained--names (mapcar #'car twins)))) "fix the links"
             (lambda () (+vault-contained--relink twins) (+vault-contained--redraw)))
        (add "lost" lost
             (format "%d link%s to nothing: correct or remove %s" (length lost) (if (cdr lost) "s lead" " leads") (if (cdr lost) "them" "it"))
             (list (format "%s." (+vault-contained--names lost))) "list them"
             (lambda () (+vault-contained-list lost "Links that lead to nothing"))))
      ;; Web pages, by note.
      (pcase-dolist (`(,note . ,pages) (seq-group-by (lambda (item) (caar (plist-get item :places)))
                                                     (+vault-contained--in items 'web 'outside)))
        (add (concat "web:" note) pages
             (format "Save the %s %s links" (if (cdr pages) (format "%d web pages" (length pages)) "web page")
                     (file-relative-name note (plist-get data :root)))
             (list (format "%s.  Pages change and vanish; a copy stays." (+vault-contained--names pages))) "save them"
             (lambda () (+vault-contained-save-pages (mapcar (lambda (page) (plist-get page :target)) pages)))))
      (let ((ignored (+vault-contained--in items nil 'ignored)))
        (add "ignored" ignored
             (format "%d linked file%s in the vault but not in git" (length ignored) (if (cdr ignored) "s are" " is"))
             (list (format "%s.  .gitignore leaves %s out: on another machine %s missing."
                           (+vault-contained--names ignored) (if (cdr ignored) "them" "it") (if (cdr ignored) "they are" "it is")))
             "open .gitignore" (lambda () (find-file-other-window (expand-file-name ".gitignore" (plist-get data :root)))))))
    (nreverse out)))

;;;; Changing links

(defun +vault-contained--in-note (note function)
  "Call FUNCTION in NOTE's buffer and save it, unless it had unsaved edits."
  (let* ((open (find-buffer-visiting note))
         (buffer (or open (let ((org-inhibit-startup t) (enable-local-variables nil)) (ignore org-inhibit-startup)
                               (find-file-noselect note t)))))
    (with-current-buffer buffer
      (let ((modified (buffer-modified-p)))
        (save-excursion (save-restriction (widen) (funcall function)))
        (when (and (buffer-modified-p) (not modified))
          ;; Only what was asked for: the hook would copy more.
          (let ((+org-vault-collect-on-save nil)) (ignore +org-vault-collect-on-save) (save-buffer)))))
    (unless (or open (buffer-modified-p buffer)) (kill-buffer buffer))))

(defun +vault-contained--relink (pairs)
  "Make the links to each ITEM of PAIRS, ((ITEM . FILE) …), point to its FILE.
Relative to the note in the vault, by its full name elsewhere.  Each note is
opened and saved once."
  (dolist (note (seq-uniq (mapcan (lambda (pair) (mapcar #'car (plist-get (car pair) :places))) pairs)))
    (+vault-contained--in-note
     note
     (lambda ()
       ;; From the end: what is before keeps its place.
       (dolist (link (nreverse (+vault-contained-links)))
         (when-let* ((name (+vault-contained--file-of (plist-get link :raw)))
                     (target (directory-file-name (expand-file-name name (file-name-directory note))))
                     (file (cdr (seq-find (lambda (pair) (equal (plist-get (car pair) :target) target)) pairs))))
           (goto-char (+ 2 (plist-get link :beg)))
           (let ((new (concat (if (looking-at-p "[a-z+]+:") "" "file:")
                              (if (file-in-directory-p file (+org-graph--root)) (file-relative-name file (file-name-directory note))
                                (abbreviate-file-name file)))))
             (search-forward name)
             (replace-match new t t))))))))

(defun +vault-contained-copy-files (items)
  "Copy the files ITEMS stand for into the vault and fix the links to them."
  (let ((copied 0) (bytes 0) pairs)
    (dolist (item items)
      (let ((file (plist-get item :target)))
        (when (or (< (+vault-contained--size file) +vault-contained-max-bytes)
                  (y-or-n-p (format "%s has %s.  Copy it? " (file-name-nondirectory file)
                                    (file-size-human-readable (+vault-contained--size file) 'si " " "B"))))
          (let ((+org-vault-collect-dir +vault-contained-files-dir))
            (ignore +org-vault-collect-dir)
            (pcase-let ((`(,target . ,copy) (+org-vault--collect-target file)))
              (when copy
                (make-directory (file-name-directory target) t)
                (copy-file file target nil t)
                (cl-incf copied) (cl-incf bytes (+vault-contained--size target)))
              (push (cons item target) pairs))))))
    (+vault-contained--relink pairs)
    (message "Vault: %d file%s copied (%s), the links point there" copied (if (= copied 1) "" "s")
             (file-size-human-readable bytes 'si " " "B"))
    (+vault-contained--redraw)))

(defun +vault-contained-list (items title)
  "List where ITEMS are linked, under TITLE; RET goes there."
  (with-current-buffer (get-buffer-create "*vault links*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert title "\n\n")
      (dolist (item items)
        (pcase-dolist (`(,note . ,line) (plist-get item :places))
          (insert (format "%s:%d: %s\n" (abbreviate-file-name note) line (abbreviate-file-name (plist-get item :target)))))))
    (grep-mode)
    (goto-char (point-min))
    (pop-to-buffer (current-buffer))))

;;;; Web pages

(defun +vault-contained--fetch (urls callback)
  "Load URLS side by side; then CALLBACK gets a list of plists.
Each has :url, :file (where it is now), :type, :final (after redirects); what
could not be loaded is not in it.  CALLBACK deletes the files."
  (let* ((dir (make-temp-file "vault-web" t)) (config (expand-file-name "curl" dir)) (n 0)
         (files (mapcar (lambda (url) (cons (expand-file-name (number-to-string (cl-incf n)) dir) url)) urls)))
    (with-temp-file config
      (pcase-dolist (`(,file . ,url) files)
        ;; Quoted for curl's file; an address has no line breaks.
        (insert (format "url = \"%s\"\noutput = \"%s\"\n" (replace-regexp-in-string "[\\\"]" "\\\\\\&" url) file))))
    (make-process
     :name "vault-web" :buffer (generate-new-buffer " *vault-web*") :noquery t
     :connection-type 'pipe
     :command (list "curl" "--config" config "--parallel" "--parallel-max" "6" "--location" "--silent" "--globoff" "--fail"
                    "--proto" "=http,https" "--proto-redir" "=http,https" "--max-time" "40" "--compressed"
                    "--max-filesize" (number-to-string +vault-contained-page-max-bytes)
                    "--user-agent" "Mozilla/5.0 (X11; Linux x86_64) Gecko/20100101 Firefox/140.0"
                    "--write-out" "%{filename_effective}\\t%{exitcode}\\t%{content_type}\\t%{url_effective}\\n")
     :sentinel
     (lambda (process _event)
       (when (memq (process-status process) '(exit signal))
         (let ((lines (with-current-buffer (process-buffer process) (split-string (buffer-string) "\n" t))) got)
           (kill-buffer (process-buffer process))
           (delete-file config)
           (dolist (line lines)
             (pcase (split-string line "\t")
               (`(,file "0" ,type ,final)
                (when (file-exists-p file)
                  (push (list :url (cdr (assoc file files)) :file file :type (downcase type) :final final) got)))))
           (unwind-protect (funcall callback (nreverse got))
             (ignore-errors (delete-directory dir t)))))))))

(defun +vault-contained--bytes (file)
  "The bytes of FILE."
  (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally file) (buffer-string)))

(defun +vault-contained--data-url (resource)
  "RESOURCE, as `+vault-contained--fetch' gives it, as a data: address."
  (format "data:%s;base64,%s" (car (split-string (plist-get resource :type) ";"))
          (base64-encode-string (+vault-contained--bytes (plist-get resource :file)) t)))

(defun +vault-contained--decode (bytes type)
  "BYTES, a page served as TYPE, as text."
  (let* ((case-fold-search t)
         (name (or (and (string-match "charset=[\"']?\\([a-z0-9_-]+\\)" type) (match-string 1 type))
                   (let ((head (substring bytes 0 (min 2048 (length bytes)))))
                     (and (string-match "charset=[\"']?\\([a-z0-9_-]+\\)" head) (match-string 1 head)))))
         (coding (and name (intern (downcase name)))))
    (decode-coding-string bytes (if (coding-system-p coding) coding 'utf-8))))

(defun +vault-contained--attribute (tag name)
  "The value of the attribute NAME in TAG, or nil."
  (let ((case-fold-search t))
    (when (string-match (format "[ \t\n\"']%s[ \t\n]*=[ \t\n]*\\(?:\"\\([^\"]*\\)\"\\|'\\([^']*\\)'\\|\\([^ \t\n\"'>]+\\)\\)" name) tag)
      (string-replace "&amp;" "&" (string-trim (or (match-string 1 tag) (match-string 2 tag) (match-string 3 tag)))))))

(defun +vault-contained--absolute (url base)
  "URL seen from BASE, if it is one to load; else nil."
  (and url (not (string-empty-p url)) (not (string-match-p "\\`\\(?:data\\|blob\\|about\\|javascript\\|mailto\\|#\\)" url))
       (let ((full (ignore-errors (url-expand-file-name (replace-regexp-in-string "[ \t\n]" "%20" url) base))))
         (and full (string-match-p "\\`https?://" full) (car (split-string full "#"))))))

(defconst +vault-contained--css-url "url([ \t\n]*[\"']?\\([^\"')]+\\)[\"']?[ \t\n]*)" "An address in a style sheet.")

(defun +vault-contained--page-wants (html base)
  "What the page HTML at BASE shows: (STYLES . PICTURES), addresses."
  (let ((case-fold-search t) (from 0) styles pictures)
    (while (string-match "<\\(link\\|img\\)[ \t\n][^>]*>" html from)
      (let ((tag (match-string 0 html)) (link (string-equal-ignore-case (match-string 1 html) "link")))
        (setq from (match-end 0))
        (if link
            (when (string-match-p "stylesheet" (or (+vault-contained--attribute tag "rel") ""))
              (when-let* ((url (+vault-contained--absolute (+vault-contained--attribute tag "href") base))) (push url styles)))
          (when-let* ((url (+vault-contained--picture tag base))) (push url pictures)))))
    (setq from 0)
    (while (string-match +vault-contained--css-url html from)
      (setq from (match-end 0))
      (when-let* ((url (+vault-contained--absolute (match-string 1 html) base))) (push url pictures)))
    (cons (seq-uniq (nreverse styles)) (seq-uniq (nreverse pictures)))))

(defun +vault-contained--picture (tag base)
  "The address of the picture the img TAG shows, seen from BASE."
  ;; Loaded late, the real address is beside a placeholder.
  (or (+vault-contained--absolute (+vault-contained--attribute tag "data-src") base)
      (+vault-contained--absolute (+vault-contained--attribute tag "src") base)))

(defun +vault-contained--css (text base resources)
  "The style sheet TEXT from BASE with the pictures among RESOURCES in it."
  (replace-regexp-in-string
   +vault-contained--css-url
   (lambda (whole)
     ;; An older Emacs (31 too) still needs the match data afterwards.
     (save-match-data
       (string-match +vault-contained--css-url whole)
       (let ((url (match-string 1 whole)))
         (if (string-prefix-p "data:" url) whole
           (let ((got (gethash (+vault-contained--absolute url base) resources)))
             (if (and got (string-prefix-p "image/" (plist-get got :type)))
                 (format "url(\"%s\")" (+vault-contained--data-url got))
               "url(\"data:,\")"))))))
   ;; What it imports would be loaded from outside.
   (replace-regexp-in-string "@import[^;]*;" "" text) t t))

(defun +vault-contained-inline (html base resources url)
  "The page HTML at BASE as one file, with RESOURCES (address → plist) in it.
URL is what was asked for."
  (let ((case-fold-search t))
    (with-temp-buffer
      (insert html)
      (cl-flet ((each (regexp function)
                  (goto-char (point-min))
                  (while (re-search-forward regexp nil t)
                    (let* ((beg (match-beginning 0)) (end (match-end 0)) (new (save-match-data (funcall function (match-string 0)))))
                      (when new (delete-region beg end) (goto-char beg) (insert new)))))
                (cut (open close)
                  (goto-char (point-min))
                  (while (re-search-forward open nil t)
                    (let ((beg (match-beginning 0)))
                      (delete-region beg (if (re-search-forward close nil t) (point) (point-max)))))))
        (cut "<script\\b" "</script[ \t\n]*>")
        (cut "<!--" "-->")
        (each "</?\\(?:noscript\\|source\\|base\\)\\b[^>]*>" (lambda (_) ""))
        (each "<meta[ \t\n][^>]*>" (lambda (tag) (if (string-match-p "charset\\|http-equiv" tag) "" nil)))
        (each "<iframe[ \t\n][^>]*>"
              (lambda (tag) (if-let* ((to (+vault-contained--absolute (+vault-contained--attribute tag "src") base)))
                                (format "<a href=\"%s\">[embedded: %s]</a>" (url-insert-entities-in-string to) (url-host (url-generic-parse-url to)))
                              "")))
        (each "</iframe[ \t\n]*>" (lambda (_) ""))
        ;; Styles that stand in the page, before the others come into it.
        (goto-char (point-min))
        (while (re-search-forward "<style[^>]*>" nil t)
          (let* ((beg (point)) (end (if (re-search-forward "</style[ \t\n]*>" nil t) (match-beginning 0) (point-max)))
                 (css (+vault-contained--css (buffer-substring beg end) base resources)))
            (delete-region beg end) (goto-char beg) (insert css)))
        (each "<link[ \t\n][^>]*>"
              (lambda (tag)
                (let* ((to (and (string-match-p "stylesheet" (or (+vault-contained--attribute tag "rel") ""))
                                (+vault-contained--absolute (+vault-contained--attribute tag "href") base)))
                       (got (and to (gethash to resources))) (media (+vault-contained--attribute tag "media")))
                  (if (not got) ""
                    (format "<style%s>\n%s\n</style>" (if media (format " media=\"%s\"" media) "")
                            ;; Nothing in it may end the element.
                            (string-replace "</" "<\\/" (+vault-contained--css (+vault-contained--decode (+vault-contained--bytes (plist-get got :file))
                                                                                                         (plist-get got :type))
                                                                               (or (plist-get got :final) to) resources)))))))
        (each "<img[ \t\n][^>]*>"
              (lambda (tag)
                (let* ((to (+vault-contained--picture tag base)) (got (and to (gethash to resources)))
                       (keep (cl-loop for name in '("alt" "width" "height" "class" "style" "title")
                                      for value = (+vault-contained--attribute tag name)
                                      when value concat (format " %s=\"%s\"" name (url-insert-entities-in-string value)))))
                  (cond (got (format "<img src=\"%s\"%s>" (+vault-contained--data-url got) keep))
                        (to (format "<img%s data-missing=\"%s\">" keep (url-insert-entities-in-string to)))))))
        ;; Links go where they went.
        (each "<a[ \t\n][^>]*>"
              (lambda (tag)
                (let* ((href (+vault-contained--attribute tag "href"))
                       (to (and href (not (string-prefix-p "#" href)) (ignore-errors (url-expand-file-name href base)))))
                  (and to (string-match-p "\\`\\(?:https?\\|mailto\\):" to)
                       (string-match "\\([ \t\n\"']href[ \t\n]*=[ \t\n]*\\)\\(?:\"[^\"]*\"\\|'[^']*'\\|[^ \t\n>]+\\)" tag)
                       (replace-match (concat (match-string 1 tag) "\"" (url-insert-entities-in-string to) "\"") t t tag)))))
        (goto-char (point-min))
        (let ((head (concat "<meta charset=\"utf-8\">\n"
                            "<meta http-equiv=\"Content-Security-Policy\" content=\"default-src 'none'; img-src data:; style-src 'unsafe-inline'\">\n")))
          (if (re-search-forward "<head\\b[^>]*>" nil t) (insert "\n" head)
            (insert "<head>" head "</head>\n")))
        (goto-char (point-min))
        ;; Before the doctype a comment would change how it is laid out.
        (when (looking-at "[ \t\n]*<!doctype[^>]*>") (goto-char (match-end 0)))
        (insert (format "\n<!-- saved from %s on %s -->\n" (string-replace "--" "%2D%2D" url) (format-time-string "%F %R"))))
      (buffer-string))))

(defun +vault-contained--title (html)
  "The title of the page HTML, or nil."
  (let ((case-fold-search t))
    (when (string-match "<title[^>]*>\\([^<]*\\)</title>" html) (string-clean-whitespace (match-string 1 html)))))

(defun +vault-contained--page-file (url title extension)
  "Where the page at URL, called TITLE, is saved, with EXTENSION."
  (let* ((parsed (url-generic-parse-url url))
         (slug (lambda (s) (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase (or s ""))) "-+" "-+")))
         (name (funcall slug (if (member title '(nil "")) (url-unhex-string (car (url-path-and-query parsed)) t) title))))
    (expand-file-name (format "%s%s-%s.%s" (string-remove-prefix "www." (url-host parsed))
                              (if (string-empty-p name) "" (concat "-" (string-trim-right (substring name 0 (min 60 (length name))) "-+")))
                              ;; Two pages may have one title.
                              (substring (secure-hash 'sha1 url) 0 6) extension)
                      (expand-file-name +vault-contained-web-dir (+org-graph--root)))))

(defun +vault-contained--empty-p (html)
  "Whether HTML has next to no text of its own: scripts would write it."
  (let ((case-fold-search t))
    (with-temp-buffer
      (insert html)
      (dolist (pair '(("<script\\b" . "</script[^>]*>") ("<style\\b" . "</style[^>]*>") ("<head\\b" . "</head[^>]*>")))
        (goto-char (point-min))
        (while (re-search-forward (car pair) nil t)
          (let ((beg (match-beginning 0))) (delete-region beg (if (re-search-forward (cdr pair) nil t) (point) (point-max))))))
      (goto-char (point-min))
      (while (re-search-forward "<[^>]*>" nil t) (replace-match " "))
      (< (length (string-clean-whitespace (buffer-string))) 200))))

(defun +vault-contained--render (url callback)
  "Let Chromium write the page at URL; CALLBACK gets its HTML, or nil."
  (if-let* ((browser (or (executable-find "chromium") (executable-find "google-chrome"))))
      (let ((profile (make-temp-file "vault-chromium" t)))
        (make-process
         :name "vault-chromium" :buffer (generate-new-buffer " *vault-chromium*") :noquery t :stderr (get-buffer-create " *vault-chromium-errors*")
         :command (list "timeout" "40" browser "--headless" "--disable-gpu" (concat "--user-data-dir=" profile)
                        "--virtual-time-budget=8000" "--dump-dom" url)
         :sentinel (lambda (process _event)
                     (when (memq (process-status process) '(exit signal))
                       (let ((html (with-current-buffer (process-buffer process) (buffer-string))))
                         (kill-buffer (process-buffer process))
                         (ignore-errors (delete-directory profile t))
                         (funcall callback (and (string-match-p "<body" html) html)))))))
    (funcall callback nil)))

(defun +vault-contained-save-page (url callback)
  "Save the page at URL into the vault; CALLBACK gets (FILE . ERROR).
What is no page (a PDF, a picture) is saved as it is."
  (+vault-contained--fetch
   (list url)
   (lambda (got)
     (let* ((page (car got)) (type (or (plist-get page :type) "")))
       (cond
        ((null page) (funcall callback (cons nil "it could not be loaded")))
        ((not (string-match-p "html" type))
         (let ((file (+vault-contained--page-file url nil (or (file-name-extension (car (url-path-and-query (url-generic-parse-url (plist-get page :final)))))
                                                              (car (last (split-string (car (split-string type ";")) "[/+]"))) "bin"))))
           (make-directory (file-name-directory file) t)
           (copy-file (plist-get page :file) file t)
           (funcall callback (cons file nil))))
        (t
         (let* ((final (plist-get page :final))
                (html (+vault-contained--decode (+vault-contained--bytes (plist-get page :file)) type)))
           (if (not (+vault-contained--empty-p html)) (+vault-contained--finish url final html callback)
             (+vault-contained--render url (lambda (rendered) (+vault-contained--finish url final (or rendered html) callback)))))))))))

(defun +vault-contained--finish (url final html callback)
  "Load what HTML, from URL and in the end FINAL, shows; write it; CALLBACK."
  (let* ((base (or (let ((case-fold-search t))
                     (and (string-match "<base[ \t\n][^>]*>" html)
                          (+vault-contained--absolute (+vault-contained--attribute (match-string 0 html) "href") final)))
                   final))
         (wants (+vault-contained--page-wants html base)) (resources (make-hash-table :test #'equal)) (size 0)
         (keep (lambda (got)
                 ;; Its file is gone when the callback returns.
                 (dolist (resource got)
                   (let ((bytes (+vault-contained--size (plist-get resource :file))))
                     (when (< (cl-incf size bytes) +vault-contained-page-max-bytes)
                       (let ((copy (make-temp-file "vault-part")))
                         (copy-file (plist-get resource :file) copy t)
                         (puthash (plist-get resource :url) (plist-put (copy-sequence resource) :file copy) resources)))))))
         (write (lambda ()
                  (let (result)
                    (unwind-protect
                        (setq result
                              (condition-case err
                                  (let ((file (+vault-contained--page-file url (+vault-contained--title html) "html"))
                                        (coding-system-for-write 'utf-8-unix))
                                    (make-directory (file-name-directory file) t)
                                    (write-region (+vault-contained-inline html base resources url) nil file nil 'quiet)
                                    (cons file nil))
                                (error (cons nil (error-message-string err)))))
                      (maphash (lambda (_ resource) (ignore-errors (delete-file (plist-get resource :file)))) resources))
                    (funcall callback result)))))
    (let ((all (append (car wants) (cdr wants))))
      (if (null all) (funcall write)
        (+vault-contained--fetch
         all
         (lambda (got)
           (funcall keep got)
           ;; Pictures the style sheets show.
           (let (more)
             (dolist (resource got)
               (when (string-search "css" (plist-get resource :type))
                 (let ((css (+vault-contained--decode (+vault-contained--bytes (plist-get resource :file)) (plist-get resource :type))) (from 0))
                   (while (string-match +vault-contained--css-url css from)
                     (setq from (match-end 0))
                     (when-let* ((to (+vault-contained--absolute (match-string 1 css) (plist-get resource :final)))
                                 ((not (gethash to resources)))
                                 ((string-match-p "\\.\\(?:png\\|jpe?g\\|gif\\|webp\\|svg\\|avif\\)\\(?:\\?\\|\\'\\)" to)))
                       (push to more))))))
             (if (null more) (funcall write)
               (+vault-contained--fetch (seq-take (seq-uniq more) 60) (lambda (got) (funcall keep got) (funcall write)))))))))))

(defun +vault-contained--add-copy (url file)
  "Put a link to FILE, the copy of URL, after every link to it."
  (let ((data (+vault-contained-read)))
    (dolist (item (plist-get data :targets))
      (when (equal (plist-get item :target) url)
        (dolist (note (seq-uniq (mapcar #'car (plist-get item :places))))
          (+vault-contained--in-note
           note
           (lambda ()
             (dolist (link (nreverse (+vault-contained-links)))
               (when (equal (plist-get link :raw) url)
                 (goto-char (plist-get link :end))
                 (unless (+vault-contained--copy-after)
                   (insert (format " ([[file:%s][copy]])" (file-relative-name file (file-name-directory note))))))))))))))

(defvar +vault-contained--saving nil "The addresses still to be saved.")

(defun +vault-contained-save-pages (urls &optional yes)
  "Save the web pages at URLS, one after the other, in the background.
More than one only after a question, or with YES."
  (when (or yes (null (cdr urls))
            (y-or-n-p (format "Load and save %d web pages?  Often 1 to 5 MB each " (length urls))))
    (let ((idle (null +vault-contained--saving)))
      (setq +vault-contained--saving (seq-uniq (append +vault-contained--saving urls)))
      (when idle (+vault-contained--save-next (length +vault-contained--saving) 0 nil)))))

(defun +vault-contained--save-next (all done failed)
  "Save the next page of ALL; DONE are, and FAILED are the addresses that failed."
  (if-let* ((url (car +vault-contained--saving)))
      (progn
        (message "Vault: saving %s (%d of %d)…" (url-host (url-generic-parse-url url)) (1+ (+ done (length failed)))
                 (max all (+ done (length failed) (length +vault-contained--saving))))
        (+vault-contained-save-page
         url
         (lambda (result)
           (when (car result) (+vault-contained--add-copy url (car result)))
           (pop +vault-contained--saving)
           (+vault-contained--save-next all (if (car result) (1+ done) done) (if (car result) failed (cons (cons url (cdr result)) failed))))))
    (+vault-contained--redraw)
    (message "Vault: %d page%s saved in %s%s" done (if (= done 1) "" "s") +vault-contained-web-dir
             (if failed (format "; not saved: %s" (mapconcat (lambda (f) (format "%s (%s)" (car f) (cdr f))) failed ", ")) ""))))

;;;; The link at point

(defun +vault-contained--inline-text (item)
  "Put the text of the file ITEM stands for below this paragraph."
  (let* ((file (plist-get item :target)) (size (+vault-contained--size file))
         (text (with-temp-buffer (insert-file-contents file)
                                 (when (save-excursion (goto-char (point-min)) (search-forward "\0" nil t)) (user-error "It is no text"))
                                 (string-trim-right (buffer-string))))
         (mode (cdr (seq-find (lambda (entry) (string-match-p (car entry) file)) auto-mode-alist)))
         (language (if (and mode (symbolp mode)) (replace-regexp-in-string "\\(?:-ts\\)?-mode\\'" "" (symbol-name mode)) "text")))
    (when (or (< size 20000) (y-or-n-p (format "It has %s.  Put all of it here? " (file-size-human-readable size 'si " " "B"))))
      (end-of-line)
      (insert (format "\n#+caption: %s, %s\n#+begin_src %s\n%s\n#+end_src" (file-name-nondirectory file) (format-time-string "%F") language
                      ;; As Org quotes a line that would be a heading.
                      (replace-regexp-in-string "^\\(,*\\)\\(\\*\\|#\\+\\)" "\\1,\\2" text))))))

;;;###autoload
(defun +vault/import (&optional inline)
  "Bring what the link at point links into the vault.
A file is copied, a web page saved as one HTML file.  With INLINE (a prefix
argument) the text of a text file goes into this note.  Away from a link:
everything this note links."
  (interactive "P")
  (unless (and buffer-file-name (derived-mode-p 'org-mode)) (user-error "Not a note"))
  (unless (file-in-directory-p buffer-file-name (+org-graph--root)) (user-error "This note is not in the vault"))
  (let* ((link (seq-find (lambda (link) (<= (plist-get link :beg) (point) (plist-get link :end))) (+vault-contained-links)))
         (items (plist-get (+vault-contained-read (list buffer-file-name)) :targets))
         (root (file-name-as-directory (expand-file-name (+org-graph--root))))
         (target (and link (nth 2 (+vault-contained--classify (plist-get link :raw) (file-name-directory buffer-file-name) root (make-hash-table)))))
         (item (and target (seq-find (lambda (item) (equal (plist-get item :target) target)) items))))
    (cond
     ((and item inline (eq (plist-get item :kind) 'file) (file-regular-p target)
           ;; Text of a hidden file is a secret as often as not.
           (not (string-match-p "/\\.[^/]" (string-remove-prefix root target))))
      (+vault-contained--inline-text item))
     (inline (user-error "No text file is linked here"))
     (item
      (pcase (list (plist-get item :kind) (plist-get item :state))
        ('(web outside) (+vault-contained-save-pages (list target)))
        ('(file outside) (+vault-contained-copy-files (list item)))
        (`(,_ inside) (message "It is in the vault already"))
        (`(,_ ignored) (message "It is in the vault, but .gitignore leaves it out"))
        (`(,_ missing) (user-error "It leads to nothing"))
        (_ (user-error "A reference to a folder, project, hidden file or another host: not copied"))))
     (link (user-error "Nothing to bring in here"))
     (t
      (let ((files (+vault-contained--in items 'file 'outside)) (pages (+vault-contained--in items 'web 'outside)))
        (unless (or files pages) (user-error "All this note links is in the vault"))
        (when (y-or-n-p (format "Bring in %d file(s) and %d web page(s) this note links? " (length files) (length pages)))
          (when files (+vault-contained-copy-files files))
          (when pages (+vault-contained-save-pages (mapcar (lambda (page) (plist-get page :target)) pages) t))))))))

;;;; The page

(defvar-local +vault-contained--data nil "What this page shows.")

(defun +vault-contained-tables ()
  "The page's data for the export: every target, and the suggestions."
  (let ((data (or +vault-contained--data (user-error "Not the vault's page"))))
    (list (list "targets" '("kind" "state" "target" "links" "first_note")
                (mapcar (lambda (item) (list (symbol-name (plist-get item :kind)) (symbol-name (plist-get item :state)) (plist-get item :target)
                                             (length (plist-get item :places)) (caar (plist-get item :places))))
                        (plist-get data :targets)))
          (list "suggestions" '("worth" "suggestion" "evidence")
                (mapcar (lambda (s) (list (plist-get s :impact) (plist-get s :title) (string-join (plist-get s :why) " ")))
                        (plist-get data :suggestions))))))

(defun +vault-contained--place-button (place root)
  "Insert a button to PLACE, (NOTE . LINE), named from ROOT."
  (insert-text-button (format "%s:%d" (file-relative-name (car place) root) (cdr place))
                      'follow-link t
                      'action (lambda (_)
                                (find-file-other-window (car place))
                                (goto-char (point-min)) (forward-line (1- (cdr place)))
                                (when (and (derived-mode-p 'org-mode) (fboundp 'org-fold-show-context)) (org-fold-show-context)))))

(defun +vault-contained--render-page ()
  "Read the vault and draw the page."
  (let* ((data (+vault-contained-read)) (items (plist-get data :targets)) (root (plist-get data :root)) (inhibit-read-only t))
    (setq data (plist-put data :suggestions (+vault-contained-suggestions data)) +vault-contained--data data)
    (erase-buffer)
    (insert (propertize "The vault" 'face '(:inherit bold :height 1.4)) (propertize (format "   %s, %d notes\n" (abbreviate-file-name root) (plist-get data :notes)) 'face 'shadow))
    (+analytics-suggest-heading "How self-contained it is")
    (+analytics-suggest-figure (format "%.0f %%" (+vault-contained-degree data)) "of what the notes need is in the vault")
    (insert (propertize "            each target once; a file counts 3, a web page or another note 1; references nothing\n\n" 'face 'shadow))
    (insert (propertize (format "  %-12s %8s %8s %8s %8s\n" "" "inside" "outside" "missing" "not in git") 'face 'shadow))
    (pcase-dolist (`(,kind . ,name) '((file . "files") (web . "web pages") (note . "notes")))
      (insert (format "  %-12s %8d %8d %8d %8d\n" name
                      (length (+vault-contained--in items kind 'inside)) (length (+vault-contained--in items kind 'outside))
                      (length (+vault-contained--in items kind 'missing)) (length (+vault-contained--in items kind 'ignored)))))
    (+analytics-suggest-heading "Suggestions, by how much each would add")
    (+analytics-suggest-insert (plist-get data :suggestions))
    (let ((notes (make-hash-table :test #'equal)) rows)
      (dolist (item (+vault-contained--in items nil 'outside 'missing 'ignored))
        (dolist (note (seq-uniq (mapcar #'car (plist-get item :places))))
          (cl-incf (gethash note notes 0) (+vault-contained--weight item))))
      (maphash (lambda (note n) (push (cons note n) rows)) notes)
      (when rows
        (+analytics-suggest-heading "Notes that need most from outside")
        (pcase-dolist (`(,note . ,n) (seq-take (sort rows (lambda (a b) (> (cdr a) (cdr b)))) 10))
          (insert (format "  %5d  " n))
          (+vault-contained--place-button (cons note 1) root)
          (insert "\n"))))
    (when-let* ((references (+vault-contained--in items nil 'reference)))
      (+analytics-suggest-heading "References, not counted and never copied")
      (dolist (item references)
        (insert (format "  %-60s " (truncate-string-to-width (abbreviate-file-name (plist-get item :target)) 60 nil nil "…")))
        (+vault-contained--place-button (car (plist-get item :places)) root)
        (insert "\n")))
    (goto-char (point-min))))

(defvar-keymap +vault-contained-mode-map
  :parent special-mode-map)

(define-derived-mode +vault-contained-mode special-mode "Vault"
  "How self-contained the vault is, and what would help."
  :interactive nil
  (setq truncate-lines t
        +analytics-suggest-file +vault-contained-dismissed-file
        +analytics-suggest-refresh #'+vault-contained-refresh))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+vault-contained-mode 'normal)))

(defun +vault-contained-refresh ()
  "Read the vault again and redraw, staying on the line."
  (interactive)
  (let ((line (line-number-at-pos)))
    (+vault-contained--render-page)
    (forward-line (1- line))))

(defun +vault-contained--redraw ()
  "Draw the page again if it is there."
  (when-let* ((page (get-buffer "*vault*")))
    (with-current-buffer page (+vault-contained-refresh))))

;;;###autoload
(defun +vault/analytics ()
  "How self-contained the vault is, and what would make it more so."
  (interactive)
  (with-current-buffer (get-buffer-create "*vault*")
    (unless (derived-mode-p '+vault-contained-mode) (+vault-contained-mode))
    (+vault-contained--render-page)
    (pop-to-buffer-same-window (current-buffer))))

(provide '+vault-contained)
;;; +vault-contained.el ends here
