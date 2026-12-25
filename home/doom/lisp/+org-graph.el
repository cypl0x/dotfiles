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
;; Read by headings (`+org-graph-read-headings'), a heading that links or is
;; linked is a node of its own: links by id:, to *Heading, #custom-id, a
;; heading's text or roam:Title lead to the heading meant, not only its note.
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

;;;; Reading it by headings

(defvar org-todo-keywords)

(defsubst +org-graph-key-file (key)
  "The file of the node KEY: a note's file, or FILE::HEADING."
  (if-let* ((at (string-search "::" key))) (substring key 0 at) key))

(defun +org-graph--states ()
  "The words for a task's state, as (ALL . DONE); Org's when it is loaded."
  (let (all done)
    (dolist (row (if (bound-and-true-p org-todo-keywords) org-todo-keywords
                   '((sequence "TODO" "STRT" "WAIT" "NEXT" "|" "DONE" "KILL"))))
      (let ((words (mapcar (lambda (w) (replace-regexp-in-string "(.*\\'" "" w)) (cdr row))))
        (setq all (append all (remove "|" words))
              done (append done (if (member "|" words) (cdr (member "|" words)) (last words))))))
    (cons (delete-dups all) done)))

(defun +org-graph--link-of (target)
  "What the link TARGET leads to: (TYPE WHAT SEARCH), or nil for the web.
TYPE is `id', `file' (SEARCH: what follows ::), `heading', `custom', `text'
(a title anywhere, roam:) or `fuzzy' (words in the same note)."
  (save-match-data
    (cond ((string-match "\\`id:\\([^:]+\\)" target) (list 'id (string-trim (match-string 1 target))))
          ((string-match "\\`roam:\\(.+\\)\\'" target) (list 'text (match-string 1 target)))
          ((string-match "\\`\\(?:file\\(?:\\+[a-z]+\\)?:\\)\\(.*?\\)\\(?:::\\(.*\\)\\)?\\'" target)
           (list 'file (match-string 1 target) (match-string 2 target)))
          ((string-match "\\`\\(\\(?:\\.\\.?\\|~\\)?/.*?\\)\\(?:::\\(.*\\)\\)?\\'" target)
           (list 'file (match-string 1 target) (match-string 2 target)))
          ((string-match "\\`\\*+[ \t]*\\(.+\\)\\'" target) (list 'heading (match-string 1 target)))
          ((string-match "\\`#\\(.+\\)\\'" target) (list 'custom (match-string 1 target)))
          ((string-match-p "\\`\\(?:[a-zA-Z][a-zA-Z0-9+.-]*:\\|(\\)" target) nil)
          (t (list 'fuzzy target)))))

(defun +org-graph--plain (text)
  "TEXT as one reads it: of a link its words, no counts of done children."
  (let ((text (replace-regexp-in-string "\\[\\[\\(?:[^]]*\\]\\[\\)?\\([^]]*\\)\\]\\]" "\\1" text)))
    (string-trim (replace-regexp-in-string "[ \t]*\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]" "" text))))

(defun +org-graph--same (text)
  "TEXT as headings are compared: small letters, single spaces."
  (downcase (string-trim (replace-regexp-in-string "[ \t\n]+" " " (+org-graph--plain text)))))

(defvar +org-graph--heading-scans (make-hash-table :test #'equal)
  "File to (TIME SIZE STATES . ROWS), what `+org-graph--scan-headings' read.")

(defun +org-graph--scan-section (file from to head line path states)
  "The row of FILE's text between FROM and TO, in the current buffer.
HEAD is nil before the first heading, else (STARS . TEXT); LINE is its line,
PATH the titles above it, STATES as `+org-graph--states' gives them."
  (let ((case-fold-search nil) (level (if head (length (car head)) 0)) (title (and head (cdr head)))
        state tags id custom links text born)
    (when head
      (when (string-match "[ \t]+\\(:[[:alnum:]_@#%:]+:\\)[ \t]*\\'" title)
        ;; In this order: splitting loses what was matched.
        (let ((found (match-string 1 title)))
          (setq title (substring title 0 (match-beginning 0)) tags (split-string found ":" t))))
      (when (and (string-match "\\`\\(\\S-+\\)\\(?:[ \t]+\\|\\'\\)" title) (member (match-string 1 title) (car states)))
        (setq state (match-string 1 title) title (substring title (match-end 0))))
      (when (string-match "\\`\\[#[A-Z0-9]\\][ \t]*" title) (setq title (substring title (match-end 0))))
      (setq title (+org-graph--plain title)))
    (goto-char from)
    (when head (forward-line 1))
    (setq case-fold-search t)
    (while (and (< (point) to) (looking-at-p "[ \t]*\\(?:CLOSED\\|SCHEDULED\\|DEADLINE\\):")) (forward-line 1))
    (when (and (< (point) to) (looking-at-p "[ \t]*:PROPERTIES:[ \t]*$"))
      (let ((end (save-excursion (and (re-search-forward "^[ \t]*:END:[ \t]*$" to t) (point)))))
        (when end
          (save-excursion (when (re-search-forward "^[ \t]*:ID:[ \t]+\\(\\S-+\\)" end t) (setq id (match-string 1))))
          (save-excursion (when (re-search-forward "^[ \t]*:CUSTOM_ID:[ \t]+\\(\\S-+\\)" end t) (setq custom (match-string 1))))
          (goto-char end) (forward-line 1))))
    (let ((body (min (point) to)))
      (goto-char body)
      (while (and (not text) (re-search-forward "^[^#:*\n \t|].\\{3,\\}" to t))
        (unless (string-match-p "\\`\\(?:CLOSED\\|SCHEDULED\\|DEADLINE\\):" (match-string 0)) (setq text (match-string 0))))
      (goto-char from)
      (while (re-search-forward "\\[\\[\\([^]\n]+\\)\\]\\(?:\\[[^]\n]*\\]\\)?\\]" to t)
        (when-let* ((link (+org-graph--link-of (match-string 1)))) (push link links)))
      (goto-char from)
      (when (re-search-forward "[[<]\\([0-9]\\{4\\}\\)-\\([0-9][0-9]\\)-\\([0-9][0-9]\\)" to t)
        (setq born (ignore-errors
                     (float-time (encode-time (list 0 0 12 (string-to-number (match-string 3)) (string-to-number (match-string 2))
                                                    (string-to-number (match-string 1)) nil -1 nil))))))
      (list :level level :title title :line line :pos from :end to :state state
            :done (and state (member state (cdr states)) t) :tags tags :id id :custom custom
            :path (and head (append path (list title)))
            :words (count-words body to) :text (and text (truncate-string-to-width text 160 nil nil "…"))
            :born born :links (nreverse links)
            :key (if head (concat file "::" (or id (concat "*" (string-join (append path (list title)) " / ")))) file)))))

(defun +org-graph--scan-headings (file)
  "The note FILE as rows, one for what is before its first heading and one
for each heading with the text that is its own; read again only when changed.
A row is a plist: :key (the node it would be), :level, :title, :line, :pos
and :end (of its own text), :state, :done, :tags, :id, :custom, :path,
:words, :text, :born, and :links, a list of (TYPE WHAT SEARCH)."
  (let* ((attributes (file-attributes file)) (known (gethash file +org-graph--heading-scans))
         (time (file-attribute-modification-time attributes)) (size (file-attribute-size attributes))
         (states (+org-graph--states)))
    (if (and known (equal time (car known)) (eql size (cadr known)) (equal states (caddr known))) (cdddr known)
      (with-temp-buffer
        (insert-file-contents file)
        (let ((case-fold-search nil) (seen (make-hash-table :test #'equal)) starts rows above)
          (goto-char (point-min))
          (while (re-search-forward "^\\(\\*+\\) +\\(.*\\)$" nil t)
            (push (list (match-beginning 0) (match-string 1) (match-string 2)) starts))
          (setq starts (nreverse starts))
          (push (+org-graph--scan-section file (point-min) (if starts (caar starts) (point-max)) nil 1 nil states) rows)
          (let ((line 1) (at (point-min)))
            (cl-loop for (from stars text) in starts for next on (cdr (append starts (list nil)))
                     do (cl-incf line (count-lines at from)) (setq at from)
                     ;; ABOVE: the headings this one is in, innermost first.
                     (while (and above (>= (caar above) (length stars))) (pop above))
                     (let ((row (+org-graph--scan-section file from (or (car (car next)) (point-max)) (cons stars text) line
                                                          (reverse (mapcar #'cdr above)) states)))
                       ;; Two headings of one name in one place are told apart.
                       (let ((count (cl-incf (gethash (plist-get row :key) seen 0))))
                         (when (> count 1) (setq row (plist-put row :key (format "%s (%d)" (plist-get row :key) count)))))
                       (push (cons (length stars) (plist-get row :title)) above)
                       (push row rows))))
          (setq rows (nreverse rows))
          (puthash file (cons time (cons size (cons states rows))) +org-graph--heading-scans)
          rows)))))

(defun +org-graph-read-headings (&optional root via)
  "The vault under ROOT with its headings, as (NODES . EDGES).
As `+org-graph-read', and a heading that links or is linked is a node too:
its key is FILE::ID or FILE::*OUTLINE PATH, its :kind `heading', and it says
where it is (:file :line :pos :end :level :state :path :note) and under which
node (:parent: the nearest heading above that is a node, else its note).  A
link leaves the heading it is written under and arrives at the heading meant,
where one is.  VIA: `id' counts only links by id: and #custom-id to headings,
`text' only those by a heading's words; links to whole notes always count."
  (let* ((root (or root (+org-graph--root))) (base (car (+org-graph-read root))) (roam (+org-graph--ids))
         (nodes (make-hash-table :test #'equal)) (seen (make-hash-table :test #'equal))
         (ids (make-hash-table :test #'equal)) (customs (make-hash-table :test #'equal))
         (titles (make-hash-table :test #'equal)) (anywhere (make-hash-table :test #'equal))
         (rows (make-hash-table :test #'equal)) (wanted (make-hash-table :test #'equal))
         (node-of (make-hash-table :test #'equal)) files edges)
    (maphash (lambda (f node) (when (eq (plist-get node :kind) 'note) (push f files) (puthash f node nodes))) base)
    (setq files (sort files #'string<))
    (dolist (f files) (puthash (+org-graph--same (plist-get (gethash f nodes) :title)) f anywhere))
    (dolist (f files)
      (puthash f (+org-graph--scan-headings f) rows)
      (dolist (row (gethash f rows))
        (let ((key (plist-get row :key)))
          (when (plist-get row :id) (puthash (plist-get row :id) key ids))
          (when (plist-get row :custom) (puthash (cons f (plist-get row :custom)) key customs))
          (when (> (plist-get row :level) 0)
            (let ((name (+org-graph--same (plist-get row :title))))
              (unless (gethash (cons f name) titles) (puthash (cons f name) key titles))
              (unless (gethash name anywhere) (puthash name key anywhere)))))))
    (cl-flet ((within (file search)
                ;; The heading of FILE that SEARCH, the words behind ::, means.
                (cond ((or (null search) (string-empty-p search)) nil)
                      ((string-prefix-p "#" search) (and (not (eq via 'text)) (gethash (cons file (substring search 1)) customs)))
                      ((eq via 'id) nil)
                      (t (gethash (cons file (+org-graph--same (string-trim-left search "\\*+[ \t]*"))) titles)))))
      (dolist (f files)
        (dolist (row (gethash f rows))
          (pcase-dolist (`(,type ,what ,search) (plist-get row :links))
            (let* ((from (plist-get row :key))
                   (to (pcase type
                         ('id (let ((there (or (gethash what ids) (gethash what roam))))
                                (if (eq via 'text) (and there (+org-graph-key-file there)) there)))
                         ('file (let ((file (expand-file-name what (file-name-directory f))))
                                  (or (and (gethash file rows) (within file search)) file)))
                         ('custom (within f (concat "#" what)))
                         ((or 'heading 'fuzzy) (within f what))
                         ('text (and (not (eq via 'id)) (gethash (+org-graph--same what) anywhere))))))
              (when (and to (not (equal to from)))
                (unless (or (gethash to nodes) (string-search "::" to))
                  (puthash to (list :title (abbreviate-file-name to) :group "" :kind 'file) nodes))
                ;; A picture or a PDF makes no node of the heading it is in.
                (when (or (gethash to rows) (string-search "::" to)) (puthash from t wanted) (puthash to t wanted))
                (push (cons from to) edges)))))))
    ;; The headings that link or are linked, each under the nearest above it.
    (dolist (f files)
      (let ((note (gethash f nodes)) above)
        (dolist (row (cdr (gethash f rows)))
          (let ((level (plist-get row :level)) (key (plist-get row :key)))
            (while (and above (>= (caar above) level)) (pop above))
            (puthash key (cond ((gethash key wanted) key) (above (cdar above)) (t f)) node-of)
            (when (gethash key wanted)
              (puthash key (list :kind 'heading :file f :note (plist-get note :title) :parent (if above (cdar above) f)
                                 :group (or (car (plist-get row :tags)) (plist-get note :group)) :folder (plist-get note :folder)
                                 :title (plist-get row :title) :tags (plist-get row :tags) :words (plist-get row :words)
                                 :open (if (and (plist-get row :state) (not (plist-get row :done))) 1 0)
                                 :done (if (plist-get row :done) 1 0) :text (plist-get row :text)
                                 :born (or (plist-get row :born) (plist-get note :born)) :time (plist-get note :time)
                                 :line (plist-get row :line) :pos (plist-get row :pos) :end (plist-get row :end)
                                 :level level :state (plist-get row :state) :id (plist-get row :id) :path (plist-get row :path))
                       nodes)
              (push (cons level key) above))))))
    ;; What a heading that is no node links to, the node above it does.
    (cons nodes (cl-loop for (from . to) in (nreverse edges)
                         for a = (gethash from node-of from) for b = (gethash to node-of to)
                         unless (or (equal a b) (gethash (cons a b) seen))
                         collect (progn (puthash (cons a b) t seen) (cons a b))))))

(defun +org-graph-heading-at (graph file line)
  "The node of GRAPH that LINE of the note FILE is in: a heading, or FILE."
  (let (above)
    (dolist (row (cdr (+org-graph--scan-headings file)))
      (when (<= (plist-get row :line) line)
        (while (and above (>= (caar above) (plist-get row :level))) (pop above))
        (push (cons (plist-get row :level) (plist-get row :key)) above)))
    (or (cl-loop for (_ . key) in above thereis (and (gethash key (car graph)) key)) file)))

(defun +org-graph--under-p (nodes key above)
  "Whether the node KEY of NODES is under the node ABOVE, however deep."
  (let ((up (plist-get (gethash key nodes) :parent)) (found nil))
    (while (and up (not found))
      (if (equal up above) (setq found t) (setq up (plist-get (gethash up nodes) :parent))))
    found))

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
    ;; A link between two headings links their notes.
    (dolist (e (cdr graph)) (puthash (cons (+org-graph-key-file (car e)) (+org-graph-key-file (cdr e))) t linked))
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
keep linked files that aren't notes.  Where headings are nodes, the headings
under CENTER belong to it, and what is kept brings the nodes it is under."
  (pcase-let ((`(,nodes . ,edges) graph))
    (let ((keep (make-hash-table :test #'equal)) (frontier (make-hash-table :test #'equal)))
      (puthash center t keep) (puthash center t frontier)
      (maphash (lambda (key node)
                 (when (and (plist-get node :parent) (+org-graph--under-p nodes key center))
                   (puthash key t keep) (puthash key t frontier)))
               nodes)
      (dotimes (_ depth)
        (let ((next (make-hash-table :test #'equal)))
          (pcase-dolist (`(,a . ,b) edges)
            (when (and (gethash a frontier) (not (gethash b keep))) (puthash b t keep) (puthash b t next))
            (when (and (gethash b frontier) (not (gethash a keep))) (puthash a t keep) (puthash a t next)))
          (setq frontier next)))
      (dolist (key (hash-table-keys keep))
        (let ((up key))
          (while (setq up (plist-get (gethash up nodes) :parent)) (puthash up t keep))))
      (+org-graph--filter graph (lambda (f) (and (gethash f keep)
                                                 (or files (memq (plist-get (gethash f nodes) :kind) '(note heading)) (equal f center))))))))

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
(autoload '+vault/graph (expand-file-name "+org-graph-menu" +org-graph--directory)
  "The graph of the whole vault with headings as nodes of their own." t)
(autoload 'easel-demo (expand-file-name "easel/easel-stage" +org-graph--directory)
  "A picture to zoom, move and pull at: what easel's stage can do." t)

(map! :leader :desc "Graph of the vault" "n r g" #'+org/graph
      :leader :desc "Graph of the vault, by headings" "n r G" #'+vault/graph)

(provide '+org-graph)
;;; +org-graph.el ends here
