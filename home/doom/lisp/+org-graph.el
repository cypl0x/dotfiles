;;; lisp/+org-graph.el --- The vault as a graph, in Emacs -*- lexical-binding: t; -*-
;;
;; Obsidian's graph view, in a buffer, and more: notes as discs that settle,
;; give way when one is dragged and open at a click.  Three files:
;;
;;   +org-graph.el        reads the vault: notes, links, tags, tasks, mentions
;;   +org-graph-view.el   the picture: forces, drawing, mouse and keyboard
;;   +org-graph-menu.el   settings, what one can do with notes, the assistant
;;
;;   SPC n r g   the graph around this note (C-u: the whole vault); ? in it
;;               lists everything
;;
;; The vault itself is read, not org-roam's database: that one records
;; id: links only, and most links here are file: links.  A note is an Org
;; file; a link is an id: link (resolved through org-roam) or a file: link
;; to another note.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar org-roam-directory)
(declare-function org-roam-db-query "ext:org-roam-db" (sql &rest args))

(defvar +org-graph-directory nil "The vault; nil: `org-roam-directory'.")

;;;; Reading the vault

(defun +org-graph--root ()
  (file-name-as-directory (expand-file-name (or +org-graph-directory (bound-and-true-p org-roam-directory) "~/vault/"))))

(defvar +org-graph--scans (make-hash-table :test #'equal)
  "File to (TIME SIZE . PLIST), what `+org-graph--scan' read in it.")

(defun +org-graph--born (file)
  "When the note FILE, whose text is current, was begun, as far as it says.
That is a date in its name, its #+date, or the first date in it; else when it
was last changed."
  (goto-char (point-min))
  (let ((date (cond ((string-match "\\`\\([0-9]\\{4\\}\\)-?\\([01][0-9]\\)-?\\([0-3][0-9]\\)" (file-name-nondirectory file))
                     (mapcar (lambda (n) (string-to-number (match-string n (file-name-nondirectory file)))) '(3 2 1)))
                    ((or (re-search-forward "^#\\+date:.*?\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)" nil t)
                         (re-search-forward "[[<]\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)" nil t))
                     (mapcar (lambda (n) (string-to-number (match-string n))) '(3 2 1))))))
    (or (ignore-errors (float-time (encode-time (append '(0 0 12) date '(nil -1 nil)))))
        (float-time (file-attribute-modification-time (file-attributes file))))))

(defun +org-graph--scan (file)
  "What the note FILE says of itself, read again only when it was changed.
A plist: :title, :tags, :words, :open and :done (tasks), :text (how it
begins), :born and :time (when it was begun and changed), and :links, a list
of (TYPE . TARGET)."
  (let* ((attributes (file-attributes file)) (known (gethash file +org-graph--scans))
         (time (file-attribute-modification-time attributes)) (size (file-attribute-size attributes)))
    (if (and known (equal time (car known)) (eql size (cadr known))) (cddr known)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((case-fold-search t) title tags links text (open 0) (done 0))
          (cl-flet ((from (regexp &optional end) (goto-char (point-min)) (re-search-forward regexp end t)))
            (when (from "^#\\+title:[ \t]*\\(.+\\)$" 4000) (setq title (string-trim (match-string 1))))
            (when (from "^#\\+filetags:[ \t]*\\(.+\\)$" 4000)
              (setq tags (split-string (match-string 1) "[: \t]+" t)))
            (when (from "^[^#:*\n \t|].\\{3,\\}") (setq text (match-string 0)))
            (goto-char (point-min))
            (while (re-search-forward "\\[\\[\\(id\\|file\\):\\([^]:][^]]*?\\)\\(?:::[^]]*\\)?\\]" nil t)
              (push (cons (match-string 1) (match-string 2)) links))
            (setq case-fold-search nil)
            (goto-char (point-min))
            (while (re-search-forward "^\\*+ \\(TODO\\|STRT\\|WAIT\\|NEXT\\|\\(DONE\\)\\) " nil t)
              (if (match-beginning 2) (cl-incf done) (cl-incf open))))
          (let ((plist (list :title (or title (file-name-base file)) :tags tags :words (count-words (point-min) (point-max))
                             :open open :done done :text (and text (truncate-string-to-width text 160 nil nil "…"))
                             :born (+org-graph--born file) :time (float-time time) :links (nreverse links))))
            (puthash file (cons time (cons size plist)) +org-graph--scans)
            plist))))))

(defun +org-graph--ids ()
  "org-roam's ID → file, when org-roam is there."
  (let ((h (make-hash-table :test #'equal)))
    (when (fboundp 'org-roam-db-query)
      (ignore-errors
        (dolist (row (org-roam-db-query [:select [id file] :from nodes]))
          (puthash (car row) (expand-file-name (cadr row)) h))))
    h))

(defun +org-graph-read (&optional root)
  "The vault under ROOT as (NODES . EDGES).
NODES: hash FILE → plist (:title :group :kind, and of a note all that
`+org-graph--scan' says); EDGES: list of (A . B)."
  (let* ((root (or root (+org-graph--root)))
         (files (directory-files-recursively root "\\.org\\'" nil
                                             (lambda (d) (not (string-match-p "/\\.git\\'" d)))))
         (ids (+org-graph--ids))
         (nodes (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal))
         edges)
    (dolist (f files)
      (let* ((rel (file-relative-name f root)) (scan (+org-graph--scan f))
             (folder (if (string-search "/" rel) (car (split-string rel "/")) "")))
        ;; Its first tag, else its folder: top-level notes had one color.
        (puthash f (append (list :group (or (car (plist-get scan :tags)) folder) :folder folder :kind 'note) scan)
                 nodes)))
    (dolist (f files)
      (pcase-dolist (`(,type . ,target) (plist-get (gethash f nodes) :links))
        (let ((dest (if (equal type "id") (gethash target ids)
                      (expand-file-name target (file-name-directory f)))))
          (when (and dest (not (equal dest f)))
            (unless (gethash dest nodes)
              (puthash dest (list :title (abbreviate-file-name dest) :group "" :kind 'file) nodes))
            (unless (gethash (cons f dest) seen)
              (puthash (cons f dest) t seen)
              (push (cons f dest) edges))))))
    (cons nodes edges)))

(defvar +org-graph--named (make-hash-table :test #'equal)
  "File to (TIME TITLES . FILES), what `+org-graph--mentions-in' found in it.")

(defun +org-graph--mentions-in (file titles &optional known)
  "The files whose title the note FILE names.
TITLES is a list of (FILE . TITLE).  Searched again only when FILE or TITLES
changed; with KNOWN never: `unknown' is returned where it would be."
  (let ((time (file-attribute-modification-time (file-attributes file)))
        (before (gethash file +org-graph--named)))
    (cond ((and before (equal (car before) time) (equal (cadr before) titles)) (cddr before))
          (known 'unknown)
          (t (let (found (case-fold-search t))
               (with-temp-buffer
                 (when (file-readable-p file) (insert-file-contents file))
                 (pcase-dolist (`(,g . ,title) titles)
                   (goto-char (point-min))
                   (when (and (not (equal file g))
                              (re-search-forward (concat "\\b" (regexp-quote title) "\\b") nil t))
                     (push g found))))
               (puthash file (cons time (cons titles found)) +org-graph--named)
               found)))))

(defun +org-graph--titles (graph)
  "The notes of GRAPH with a title of four letters or more: (FILE . TITLE)."
  (let (titles)
    (maphash (lambda (f n) (when (and (eq (plist-get n :kind) 'note) (>= (length (plist-get n :title)) 4))
                             (push (cons f (plist-get n :title)) titles)))
             (car graph))
    (sort titles (lambda (a b) (string< (car a) (car b))))))

(defun +org-graph-mentions (graph &optional known)
  "Unlinked mentions in GRAPH: (A . B) where note A's text names note B's
title (four letters or more) and doesn't link to it.  The links to make.
KNOWN: only what needs no search; `unknown' while a note is to be searched."
  (let ((titles (+org-graph--titles graph)) (linked (make-hash-table :test #'equal)) out)
    (dolist (e (cdr graph)) (puthash e t linked))
    (catch 'unknown
      (maphash
       (lambda (f n)
         (when (eq (plist-get n :kind) 'note)
           (let ((found (+org-graph--mentions-in f titles known)))
             (when (eq found 'unknown) (throw 'unknown 'unknown))
             (dolist (g found)
               (unless (or (gethash (cons f g) linked) (gethash (cons g f) linked))
                 (push (cons f g) out))))))
       (car graph))
      out)))

(defun +org-graph-local (graph center depth &optional files)
  "GRAPH cut to the notes within DEPTH links of CENTER (either way); FILES:
keep linked files that aren't notes."
  (pcase-let ((`(,nodes . ,edges) graph))
    (let ((keep (make-hash-table :test #'equal)) (frontier (list center)))
      (puthash center t keep)
      (dotimes (_ depth)
        (let (next)
          (dolist (e edges)
            (dolist (pair (list (cons (car e) (cdr e)) (cons (cdr e) (car e))))
              (when (and (member (car pair) frontier) (not (gethash (cdr pair) keep)))
                (puthash (cdr pair) t keep) (push (cdr pair) next))))
          (setq frontier next)))
      (+org-graph--filter graph (lambda (f) (and (gethash f keep) (or files (eq (plist-get (gethash f nodes) :kind) 'note) (equal f center))))))))

(defun +org-graph--filter (graph pred)
  "GRAPH with the nodes PRED keeps, and the edges between them."
  (pcase-let ((`(,nodes . ,edges) graph))
    (let ((kept (make-hash-table :test #'equal)))
      (maphash (lambda (k v) (when (funcall pred k) (puthash k v kept))) nodes)
      (cons kept (seq-filter (lambda (e) (and (gethash (car e) kept) (gethash (cdr e) kept))) edges)))))

;;;; Opening it

(defconst +org-graph--directory
  (file-name-directory (or load-file-name buffer-file-name))
  "Where these files are.")

(autoload '+org/graph (expand-file-name "+org-graph-menu" +org-graph--directory)
  "The graph around this note." t)

(map! :leader :desc "Graph of the vault" "n r g" #'+org/graph)

(provide '+org-graph)
;;; +org-graph.el ends here
