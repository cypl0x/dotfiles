;;; lisp/+org-vault.el --- Obsidian's panels and tools, for the vault -*- lexical-binding: t; -*-
;;
;; What Obsidian has beside its graph (lisp/+org-graph.el), here, reading
;; the vault the same way (file: and id: links, not org-roam's id-only
;; database):
;;
;;   eldoc      on a link to a note: its title and first lines in the echo
;;              area (Obsidian's page preview, without the mouse)
;;   SPC n r p  that note, read-only, in a window below (q closes it)
;;   SPC n r l  links of this note: backlinks (with the line), outgoing,
;;              unlinked mentions both ways; RET goes there
;;   SPC n r t  every tag in the vault, how often; RET lists what has it
;;   SPC n r P  every property, how often, its values; RET lists them
;;   SPC n r B  a base: the headings with these properties as a table; edit
;;              a cell, C-c C-c writes it back (Obsidian's Bases)
;;   SPC n r u  a new note named by the time (Obsidian's unique note)
;;   SPC n r o  record audio into the vault; again stops and links it here
;;   SPC n r W  publish the vault as a website (local HTML, an index, files)
;;   SPC n r Y  sync: commit the vault; pull and push if it has a remote
;;   SPC n r A  self-contained: copy the screenshots notes link into the
;;              vault and fix the links (also on save)
;;   SPC n r S  how self-contained the vault is, and what would help most
;;   SPC n r a  the link at point into the vault: a file, or a web page as
;;              one HTML file (+vault-contained.el)
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function +org-graph-read "+org-graph" (&optional root))
(declare-function +org-graph-mentions "+org-graph" (graph))
(declare-function +org-graph--root "+org-graph" ())
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-type "org-element-ast" (node &optional anonymous))
(declare-function org-element-property "org-element-ast" (property node &optional dflt force-undefer))
(declare-function org-roam-db-query "ext:org-roam-db" (sql &rest args))

;;;; The note a link points to

(defun +org-vault--link-target ()
  "The Org file the link at point points to, or nil."
  (let ((ctx (and (derived-mode-p 'org-mode) (save-match-data (org-element-context)))))
    (when (eq (org-element-type ctx) 'link)
      (let ((type (org-element-property :type ctx)) (path (org-element-property :path ctx)))
        (pcase type
          ("file" (let ((f (expand-file-name path (and buffer-file-name (file-name-directory buffer-file-name)))))
                    (and (string-suffix-p ".org" f) (file-readable-p f) f)))
          ("id" (ignore-errors (caar (org-roam-db-query [:select file :from nodes :where (= id $s1)] path)))))))))

(defun +org-vault--summary (file &optional lines)
  "FILE's title and its first LINES (3) lines of text."
  (with-temp-buffer
    (insert-file-contents file nil 0 6000)
    (goto-char (point-min))
    (let ((title (if (re-search-forward "^#\\+title:[ \t]*\\(.+\\)$" nil t) (match-string 1) (file-name-base file)))
          text)
      (goto-char (point-min))
      (while (and (< (length text) (or lines 3)) (not (eobp)))
        (let ((l (string-trim (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))
          (unless (or (string-empty-p l) (string-prefix-p "#+" l) (string-prefix-p ":" l))
            (push l text)))
        (forward-line 1))
      (cons title (nreverse text)))))

(defun +org-vault-eldoc (callback &rest _)
  "Eldoc for a link to a note: its title and opening (CALLBACK gets it)."
  (when-let* ((file (+org-vault--link-target)))
    (pcase-let ((`(,title . ,text) (+org-vault--summary file)))
      (funcall callback (concat (propertize title 'face 'bold) "  "
                                (propertize (string-join text " · ") 'face 'shadow))))))

(add-hook 'org-mode-hook
          (defun +org-vault-eldoc-h ()
            (add-hook 'eldoc-documentation-functions #'+org-vault-eldoc nil t)))

;;;###autoload
(defun +org-vault/peek ()
  "The note the link at point points to, read-only, in a window below."
  (interactive)
  (let ((file (or (+org-vault--link-target) (user-error "No link to a note here"))))
    (with-current-buffer (find-file-noselect file)
      (view-mode 1)
      (display-buffer (current-buffer) '((display-buffer-below-selected) (window-height . 0.35))))))

;;;; Links of this note

(defun +org-vault--line-with (file target)
  "The first line of FILE linking to TARGET (a file), trimmed, or nil."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((name (regexp-quote (file-name-nondirectory target))))
      (goto-char (point-min))
      (when (re-search-forward (concat "\\[\\[\\(?:file\\|id\\):[^]]*" name) nil t)
        (string-trim (buffer-substring-no-properties (line-beginning-position) (line-end-position)))))))

(defun +org-vault--button (file &optional label)
  (insert-text-button (or label (car (+org-vault--summary file 0)))
                      'action (lambda (_) (find-file-other-window file))
                      'follow-link t 'help-echo (abbreviate-file-name file)))

;;;###autoload
(defun +org-vault/links ()
  "This note's backlinks (with their lines), outgoing links and unlinked
mentions, file: links included, in a side window."
  (interactive)
  (let* ((me (or (and buffer-file-name (expand-file-name buffer-file-name)) (user-error "Not a file")))
         (graph (+org-graph-read))
         (edges (cdr graph))
         (mentions (+org-graph-mentions graph))
         (back (delete-dups (mapcar #'car (seq-filter (lambda (e) (equal (cdr e) me)) edges))))
         (out (delete-dups (mapcar #'cdr (seq-filter (lambda (e) (equal (car e) me)) edges))))
         (named-here (mapcar #'cdr (seq-filter (lambda (e) (equal (car e) me)) mentions)))
         (naming-me (mapcar #'car (seq-filter (lambda (e) (equal (cdr e) me)) mentions))))
    (with-current-buffer (get-buffer-create "*note links*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (car (+org-vault--summary me 0)) 'face '(:inherit bold :height 1.2)) "\n")
        (cl-flet ((section (title files &optional context)
                    (insert "\n" (propertize (format "%s (%d)" title (length files)) 'face 'bold) "\n")
                    (if (null files) (insert (propertize "  none\n" 'face 'shadow))
                      (dolist (f files)
                        (insert "  ")
                        (if (string-suffix-p ".org" f) (+org-vault--button f)
                          (+org-vault--button f (abbreviate-file-name f)))
                        (insert "\n")
                        (when-let* ((line (and context (funcall context f))))
                          (insert (propertize (format "    %s\n" (truncate-string-to-width line 90 nil nil "…"))
                                              'face 'shadow)))))))
          (section "Backlinks" back (lambda (f) (+org-vault--line-with f me)))
          (section "Outgoing" out)
          (section "Mentions you, unlinked" naming-me)
          (section "You mention, unlinked" named-here)))
      (special-mode)
      (goto-char (point-min))
      (display-buffer (current-buffer) '((display-buffer-in-side-window) (side . right) (window-width . 0.35))))))

;;;; Tags and properties of the vault

(defun +org-vault--files ()
  ;; Not .#note.org, the lock of a note being edited.
  (directory-files-recursively (+org-graph--root) "\\`[^.].*\\.org\\'" nil
                               (lambda (d) (not (string-match-p "/\\.git\\'" d)))))

(defun +org-vault-tags ()
  "Every tag in the vault: hash TAG → list of (FILE POS TITLE)."
  (let ((h (make-hash-table :test #'equal)))
    (dolist (f (+org-vault--files))
      (with-temp-buffer
        (insert-file-contents f)
        (goto-char (point-min))
        (when (re-search-forward "^#\\+filetags:[ \t]*\\(.+\\)$" nil t)
          (dolist (tag (split-string (match-string 1) "[: \t]+" t))
            (push (list f 1 (file-name-base f)) (gethash tag h))))
        (goto-char (point-min))
        (while (re-search-forward "^\\*+ \\(.*?\\)[ \t]+:\\([[:alnum:]_@#%:]+\\):[ \t]*$" nil t)
          (let ((title (match-string 1)) (pos (line-beginning-position)))
            (dolist (tag (split-string (match-string 2) ":" t))
              (push (list f pos title) (gethash tag h)))))))
    h))

(defun +org-vault-properties ()
  "Every property in the vault's drawers: hash KEY → list of (FILE POS VALUE)."
  (let ((h (make-hash-table :test #'equal)))
    (dolist (f (+org-vault--files))
      (with-temp-buffer
        (insert-file-contents f)
        (goto-char (point-min))
        (while (re-search-forward "^[ \t]*:PROPERTIES:[ \t]*$" nil t)
          (let ((end (save-excursion (re-search-forward "^[ \t]*:END:" nil t))))
            (while (and end (re-search-forward "^[ \t]*:\\([^: \t\n]+\\):[ \t]*\\(.*\\)$" end t))
              (unless (equal (match-string 1) "END")
                (push (list f (line-beginning-position) (string-trim (match-string 2))) (gethash (match-string 1) h))))))))
    h))

(defun +org-vault--list (title items fmt)
  "A buffer TITLE listing ITEMS (FILE POS LABEL) with FMT for the label."
  (with-current-buffer (get-buffer-create (format "*%s*" title))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize title 'face 'bold) "\n\n")
      (pcase-dolist (`(,file ,pos ,label) items)
        (insert "  ")
        (insert-text-button (funcall fmt label file)
                            'action (lambda (_) (find-file-other-window file) (goto-char pos))
                            'follow-link t 'help-echo (abbreviate-file-name file))
        (insert (propertize (format "  %s\n" (file-name-base file)) 'face 'shadow))))
    (special-mode)
    (goto-char (point-min))
    (pop-to-buffer (current-buffer))))

(defun +org-vault--counts (title table describe on-ret)
  (with-current-buffer (get-buffer-create (format "*%s*" title))
    (let ((inhibit-read-only t) rows)
      (erase-buffer)
      (maphash (lambda (k v) (push (cons k v) rows)) table)
      (insert (propertize title 'face 'bold) (propertize (format "   %d, RET lists them\n\n" (length rows)) 'face 'shadow))
      (dolist (row (sort rows (lambda (a b) (> (length (cdr a)) (length (cdr b))))))
        (insert (format "%4d  " (length (cdr row))))
        (insert-text-button (car row) 'action (let ((r row)) (lambda (_) (funcall on-ret r))) 'follow-link t)
        (insert (propertize (funcall describe row) 'face 'shadow) "\n")))
    (special-mode)
    (goto-char (point-min))
    (pop-to-buffer (current-buffer))))

;;;###autoload
(defun +org-vault/tags ()
  "Every tag of the vault, how often; RET lists the notes and headings."
  (interactive)
  (+org-vault--counts "Tags of the vault" (+org-vault-tags) (lambda (_) "")
                      (lambda (row) (+org-vault--list (format "Tagged %s" (car row)) (reverse (cdr row))
                                                      (lambda (label _) label)))))

;;;###autoload
(defun +org-vault/properties ()
  "Every property of the vault, how often and with which values; RET lists them."
  (interactive)
  (+org-vault--counts "Properties of the vault" (+org-vault-properties)
                      (lambda (row) (let ((vals (delete-dups (mapcar #'caddr (cdr row)))))
                                      (format "  %s%s" (string-join (seq-take vals 4) ", ") (if (cdr (nthcdr 3 vals)) " …" ""))))
                      (lambda (row) (+org-vault--list (format "Property %s" (car row)) (reverse (cdr row))
                                                      (lambda (value _) (if (string-empty-p value) "(empty)" value))))))

;;;; Bases: a table of notes by their properties, edited in place

(defvar-local +org-vault--base nil "(KEYS . ROWS) of this base: ROWS are (FILE POS TITLE VALUES...).")
(defvar-local +org-vault--base-filter nil "(KEY . VALUE) this base is filtered by.")

(defun +org-vault--base-rows (keys &optional filter)
  "Headings with any of KEYS: (FILE POS TITLE VALUE...), FILTER (KEY . VALUE)
keeping those whose KEY is VALUE."
  (let ((props (+org-vault-properties)) (seen (make-hash-table :test #'equal)) rows)
    (dolist (key keys)
      (pcase-dolist (`(,file ,pos ,_) (gethash key props))
        (puthash (cons file pos) t seen)))
    (maphash
     (lambda (loc _)
       (pcase-let ((`(,file . ,pos) loc))
         (with-temp-buffer
           (insert-file-contents file)
           (goto-char pos)
           (let* ((heading (save-excursion (re-search-backward "^\\*+ \\(.*\\)$" nil t)))
                  (title (if heading (string-trim (replace-regexp-in-string ":[[:alnum:]_@#%:]+:[ \t]*\\'" "" (match-string 1)))
                           (file-name-base file)))
                  (start (or heading (point-min)))
                  (values (mapcar (lambda (k)
                                    (save-excursion
                                      (goto-char start)
                                      (if (re-search-forward (concat "^[ \t]*:" (regexp-quote k) ":[ \t]*\\(.*\\)$")
                                                             (save-excursion (or (re-search-forward "^[ \t]*:END:" nil t) (point-max))) t)
                                          (string-trim (match-string 1)) "")))
                                  keys)))
             (when (or (null filter)
                       (equal (nth (cl-position (car filter) keys :test #'equal) values) (cdr filter)))
               (push (append (list file start title) values) rows))))))
     seen)
    (sort rows (lambda (a b) (string< (nth 2 a) (nth 2 b))))))

;;;###autoload
(defun +org-vault/base (keys &optional filter)
  "A table of the vault's headings by the properties KEYS (asked), filtered
by FILTER (KEY=VALUE, optional).  Edit a cell and C-c C-c writes it back."
  (interactive
   (let* ((all (hash-table-keys (+org-vault-properties)))
          (keys (completing-read-multiple "Properties (comma between): " all nil t))
          (f (read-string "Only where (KEY=VALUE, empty: all): ")))
     (list keys (and (string-match "\\`\\([^=]+\\)=\\(.*\\)\\'" f) (cons (match-string 1 f) (match-string 2 f))))))
  (let ((rows (+org-vault--base-rows keys filter)))
    (with-current-buffer (get-buffer-create "*base*")
      (org-mode)
      (erase-buffer)
      (insert (format "#+title: Base: %s%s\n# C-c C-c writes edited cells back; C-c ^ sorts by the column at point.\n\n"
                      (string-join keys ", ") (if filter (format " where %s = %s" (car filter) (cdr filter)) "")))
      (insert "| Note | " (string-join keys " | ") " |\n|-\n")
      (dolist (row rows)
        (insert "| " (replace-regexp-in-string "|" "¦" (nth 2 row)) " | "
                (string-join (mapcar (lambda (v) (replace-regexp-in-string "|" "¦" v)) (nthcdr 3 row)) " | ") " |\n"))
      (forward-line -1) (org-table-align)
      (setq-local +org-vault--base (cons keys rows) +org-vault--base-filter filter)
      ;; A keymap of its own: the mode's is shared by every buffer in it.
      (use-local-map (make-composed-keymap nil (current-local-map)))
      (local-set-key (kbd "C-c C-c") #'+org-vault-base-write)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

(declare-function org-table-align "org-table" ())
(declare-function org-entry-put "org" (epom property value))
(declare-function org-table-get "org-table" (line column))

(defun +org-vault-base-write ()
  "Write the cells changed in this base back to their headings.
Each file is changed from the bottom up (an edit shifts what follows) in
its Emacs buffer, saved unless it had edits of yours waiting."
  (interactive)
  (pcase-let ((`(,keys . ,rows) +org-vault--base) (changes nil))
    (save-excursion
      (goto-char (point-min))
      (re-search-forward "^|-")
      (forward-line 1)
      (dolist (row rows)
        (let ((cells (mapcar #'string-trim
                             (cdr (split-string (buffer-substring-no-properties
                                                 (line-beginning-position) (line-end-position))
                                                "|" t)))))
          (cl-loop for key in keys for old in (nthcdr 3 row) for new in cells
                   for value = (replace-regexp-in-string "¦" "|" new)
                   unless (equal old value)
                   do (push (list (nth 0 row) (nth 1 row) key value) changes)))
        (forward-line 1)))
    (dolist (file (delete-dups (mapcar #'car changes)))
      (with-current-buffer (find-file-noselect file)
        (let ((yours (buffer-modified-p)))
          (dolist (c (sort (seq-filter (lambda (c) (equal (car c) file)) changes)
                           (lambda (a b) (> (nth 1 a) (nth 1 b)))))
            (save-excursion (goto-char (nth 1 c)) (org-entry-put (point) (nth 2 c) (nth 3 c))))
          (unless yours (save-buffer)))))
    (message "%d cell%s written back" (length changes) (if (= 1 (length changes)) "" "s"))
    (when changes (+org-vault/base keys +org-vault--base-filter))))

;;;; Publish: the vault as a website, locally

(defvar org-publish-project-alist)
(defvar org-export-with-broken-links)
(declare-function org-publish "ox-publish" (project &optional force async))

;;;###autoload
(defun +org-vault/publish (dir)
  "The vault as a website in DIR (asked; ~/vault-site/ by default): every
note as HTML with its links working, an index of all of them, attachments
copied.  Local only; nothing is uploaded."
  (interactive (list (read-directory-name "Publish the vault into: " "~/vault-site/")))
  (require 'ox-publish)
  (let* ((root (+org-graph--root))
         (dir (file-name-as-directory (expand-file-name dir)))
         (org-publish-project-alist
          `(("vault-notes" :base-directory ,root :base-extension "org" :recursive t
             :publishing-directory ,dir :publishing-function org-html-publish-to-html
             :exclude "\\(?:\\`\\|/\\)\\.git/" :with-toc t :section-numbers nil
             :auto-sitemap t :sitemap-filename "index.org" :sitemap-title "The vault"
             :sitemap-sort-files alphabetically)
            ("vault-files" :base-directory ,root :recursive t :publishing-directory ,dir
             :base-extension "png\\|jpe?g\\|gif\\|svg\\|pdf\\|flac\\|css"
             :exclude "\\(?:\\`\\|/\\)\\.git/" :publishing-function org-publish-attachment)
            ("vault" :components ("vault-notes" "vault-files")))))
    ;; A vault has links to what isn't there (yet): marked, not fatal.
    (let ((org-export-with-broken-links 'mark)) (org-publish "vault" t))
    (message "Published to %s (open %sindex.html)" (abbreviate-file-name dir) (abbreviate-file-name dir))
    dir))

;;;; Sync: commit the vault, and push where it has somewhere to go

;;;###autoload
(defun +org-vault/sync ()
  "Commit the vault's changes; if it has a remote, pull (rebase) and push."
  (interactive)
  (let ((default-directory (+org-graph--root)))
    (unless (file-directory-p ".git") (user-error "The vault isn't a git repository"))
    (let ((changed (not (string-empty-p
                         (string-trim (shell-command-to-string "git status --porcelain"))))))
      (when changed
        (call-process "git" nil nil nil "add" "-A")
        (call-process "git" nil nil nil "commit" "-q" "-m" (format-time-string "vault: %F %H:%M")))
      (cond ((string-empty-p (string-trim (shell-command-to-string "git remote")))
             (message "%s; the vault has no remote to sync with (git remote add …)"
                      (if changed "Committed" "Nothing to commit")))
            ((and (zerop (call-process "git" nil nil nil "pull" "-q" "--rebase"))
                  (zerop (call-process "git" nil nil nil "push" "-q")))
             (message "Vault synced"))
            (t (message "Sync stopped: see git status in %s"
                        (abbreviate-file-name default-directory)))))))

;;;; A note named by the time

;;;###autoload
(defun +org-vault/unique-note ()
  "A new note in the vault named by the time (as Obsidian's unique note)."
  (interactive)
  (let* ((stamp (format-time-string "%Y%m%d%H%M%S"))
         (file (expand-file-name (concat stamp ".org") (+org-graph--root))))
    (find-file file)
    (insert (format "#+title: %s\n\n" (format-time-string "%Y-%m-%d %H:%M")))
    (when (fboundp 'evil-insert-state) (evil-insert-state))))

;;;; Audio into the vault

(defvar +org-vault--recording nil "(PROCESS FILE START BUFFER POINT) of the recording running.")

;;;###autoload
(defun +org-vault/record ()
  "Record audio (FLAC) into the vault's audio/; again to stop, which links
the recording at point (where you started)."
  (interactive)
  (if-let* ((rec +org-vault--recording))
      (pcase-let ((`(,proc ,file ,start ,buf ,pos) rec))
        (setq +org-vault--recording nil)
        (when (process-live-p proc) (interrupt-process proc))
        (let ((secs (round (float-time (time-subtract nil start)))))
          (run-at-time 0.5 nil
                       (lambda ()
                         (when (buffer-live-p buf)
                           (with-current-buffer buf
                             (save-excursion
                               (goto-char pos)
                               (insert (format "[[file:%s][Recording %s (%d:%02d)]]"
                                               (file-relative-name file (file-name-directory (or buffer-file-name file)))
                                               (format-time-string "%H:%M" start) (/ secs 60) (% secs 60))))))
                         (message "Recorded %d s: %s" secs (abbreviate-file-name file))))))
    (unless (executable-find "pw-record") (user-error "pw-record (PipeWire) isn't installed"))
    (let* ((dir (expand-file-name "audio/" (+org-graph--root)))
           (file (expand-file-name (format-time-string "%Y-%m-%d_%H%M%S.flac") dir)))
      (make-directory dir t)
      (setq +org-vault--recording
            (list (start-process "vault-recording" nil "pw-record" file) file (current-time)
                  (current-buffer) (point-marker)))
      (message "● Recording into %s; SPC n r o again stops and links it here" (abbreviate-file-name file)))))

(map! :leader
      :desc "Peek the linked note"  "n r p" #'+org-vault/peek
      :desc "Links of this note"    "n r l" #'+org-vault/links
      :desc "Tags of the vault"     "n r t" #'+org-vault/tags
      :desc "Properties of the vault" "n r P" #'+org-vault/properties
      :desc "Base: notes by properties" "n r B" #'+org-vault/base
      :desc "Unique note (by time)" "n r u" #'+org-vault/unique-note
      :desc "Publish the vault (HTML)" "n r W" #'+org-vault/publish
      :desc "Sync the vault (git)"  "n r Y" #'+org-vault/sync
      ;; o, not a: SPC n r a is Doom's random note.
      :desc "Record audio here"     "n r o" #'+org-vault/record)

;;;; Self-contained: what a note shows travels with the vault
;;
;; A note linked its screenshots where grimblast saves them
;; (~/Pictures/Screenshots): copy the vault to another machine, or clean
;; that folder, and the pictures are gone.  Single files only, and only
;; from the folders in `+org-vault-collect-from' (a link to a project or
;; to ~/dotfiles stays a link: that is a reference, not a part of the
;; note).  Such a file is copied to `+org-vault-collect-dir' in the vault
;; and the link rewritten, relative to the note, so the vault can move:
;;
;;   [[file:~/Pictures/Screenshots/x.png]]  →  [[file:.attach/screenshots/x.png]]
;;
;;   SPC n r A   the whole vault now (C-u: only say what it would do).  A for
;;               attachments; SPC n r C is the canvas (+org-canvas.el).
;;   on save     a vault note's own links (`+org-vault-collect-on-save')
;;
;; The original stays where it was.  A link whose file is gone is left
;; alone and counted.

(defvar +org-vault-collect-from (list "~/Pictures/Screenshots/")
  "Directories whose files, linked from a vault note, go into the vault.")

(defvar +org-vault-collect-dir ".attach/screenshots/"
  "Where the copies go, relative to the vault's root.")

(defvar +org-vault-collect-on-save t
  "Non-nil: saving a vault note collects the files it links.")

(defun +org-vault--collectable (path)
  "The file a link's PATH names, when it is one to copy into the vault."
  (let ((file (expand-file-name path)))
    (and (not (file-remote-p file))
         (not (file-directory-p file))  ; a link to the folder itself stays
         (seq-some (lambda (dir) (file-in-directory-p file (expand-file-name dir)))
                   +org-vault-collect-from)
         file)))

(defun +org-vault--same-bytes-p (a b)
  (and (eql (file-attribute-size (file-attributes a)) (file-attribute-size (file-attributes b)))
       (equal (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally a)
                                (secure-hash 'sha1 (current-buffer)))
              (with-temp-buffer (set-buffer-multibyte nil) (insert-file-contents-literally b)
                                (secure-hash 'sha1 (current-buffer))))))

(defun +org-vault--collect-target (file)
  "Where FILE's copy lives in the vault: (PATH . COPY-P).
The same name, unless another file has it already: then the name gets a
piece of FILE's hash."
  (let* ((dir (expand-file-name +org-vault-collect-dir (+org-graph--root)))
         (plain (expand-file-name (file-name-nondirectory file) dir)))
    (cond ((not (file-exists-p plain)) (cons plain t))
          ((+org-vault--same-bytes-p file plain) (cons plain nil))
          (t (let ((other (expand-file-name
                           (format "%s-%s.%s" (file-name-base file)
                                   (substring (with-temp-buffer
                                                (set-buffer-multibyte nil)
                                                (insert-file-contents-literally file)
                                                (secure-hash 'sha1 (current-buffer)))
                                              0 8)
                                   (or (file-name-extension file) "bin"))
                           dir)))
               (cons other (not (file-exists-p other))))))))

(defvar +org-vault--collect-planned nil "Targets counted as to copy in this run.")
(defvar org-inhibit-startup)

(defun +org-vault-collect-buffer (&optional dry)
  "Copy the files this vault note links from outside and fix the links.
With DRY, change nothing.  Return (:links N :copied N :bytes N :missing N).
A link without \"file:\" ([[~/Pictures/…]]) counts too and gets one."
  (let ((links 0) (copied 0) (bytes 0) (missing 0)
        (note-dir (and buffer-file-name (file-name-directory buffer-file-name))))
    (when (and note-dir (file-in-directory-p note-dir (+org-graph--root)))
      (save-excursion
        (save-restriction
          (widen)
          (goto-char (point-min))
          (while (re-search-forward
                  "\\[\\[\\(?:file:\\)?\\(\\(?:[~/]\\|\\.\\.?/\\)[^]\n]*?\\)\\(::[^]\n]*\\)?\\]" nil t)
            (when-let* ((beg (+ 2 (match-beginning 0))) (end (match-end 1))
                        (file (+org-vault--collectable (match-string-no-properties 1))))
              (if (not (file-regular-p file))
                  (setq missing (1+ missing))
                (pcase-let ((`(,target . ,copy) (+org-vault--collect-target file)))
                  (setq links (1+ links))
                  ;; Dry, nothing is copied: the second link to a file
                  ;; would count it again.
                  (when (and copy (not (member target +org-vault--collect-planned)))
                    (push target +org-vault--collect-planned)
                    (setq copied (1+ copied)
                          bytes (+ bytes (file-attribute-size (file-attributes file))))
                    (unless dry
                      (make-directory (file-name-directory target) t)
                      (copy-file file target nil t)))
                  (unless dry
                    (goto-char beg)
                    (delete-region beg end)
                    (insert "file:" (file-relative-name target note-dir))))))))))
    (list :links links :copied copied :bytes bytes :missing missing)))

(defun +org-vault-collect-on-save-h ()
  "Before a vault note is saved: its outside files into the vault."
  (when (and +org-vault-collect-on-save (derived-mode-p 'org-mode) buffer-file-name)
    (let* ((+org-vault--collect-planned nil)
           (result (ignore-errors (+org-vault-collect-buffer))))
      (when (and result (> (plist-get result :links) 0))
        (message "Vault: %d linked file(s) now in %s" (plist-get result :links)
                 +org-vault-collect-dir)))))

(add-hook 'before-save-hook #'+org-vault-collect-on-save-h)

;;;###autoload
(defun +org-vault/collect (&optional dry)
  "Make the vault self-contained: copy the files its notes link, fix the links.
With a prefix arg (DRY), only say what there is to do.  A note with
unsaved changes of yours gets its links fixed too and stays unsaved."
  (interactive "P")
  (let ((total (list :links 0 :copied 0 :bytes 0 :missing 0)) (notes 0) (unsaved 0)
        (+org-vault--collect-planned nil))
    (dolist (file (+org-vault--files))
      (let* ((open (find-buffer-visiting file))
             (buffer (or open (let ((org-inhibit-startup t) (enable-local-variables nil))
                                (find-file-noselect file t)))))
        (with-current-buffer buffer
          (let ((modified (buffer-modified-p))
                (result (+org-vault-collect-buffer dry)))
            (when (> (plist-get result :links) 0)
              (setq notes (1+ notes))
              (unless dry
                (if modified
                    (setq unsaved (1+ unsaved))
                  (let ((+org-vault-collect-on-save nil)) (save-buffer)))))
            (dolist (key '(:links :copied :bytes :missing))
              (plist-put total key (+ (plist-get total key) (plist-get result key))))))
        (unless open (kill-buffer buffer))))
    (message "Vault: %d link(s) in %d note(s) %s %s; %d file(s) %s (%.1f MB)%s%s"
             (plist-get total :links) notes
             (if dry "would point into" "now point into") +org-vault-collect-dir
             (plist-get total :copied) (if dry "to copy" "copied")
             (/ (plist-get total :bytes) 1e6)
             (if (> (plist-get total :missing) 0)
                 (format "; %d link(s) to files that are gone, left alone" (plist-get total :missing))
               "")
             (if (> unsaved 0) (format "; %d note(s) had unsaved changes and stay unsaved" unsaved) ""))
    total))

(map! :leader :desc "Attachments: collect linked files into the vault" "n r A" #'+org-vault/collect)

;; Everything else a note links, web pages too, and the page about it.
(let ((file (expand-file-name "+vault-contained" (file-name-directory (or load-file-name buffer-file-name default-directory)))))
  (dolist (command '(+vault/analytics +vault/import))
    (autoload command file nil t)))
(map! :leader
      :desc "Self-contained? (page)" "n r S" #'+vault/analytics
      :desc "Link at point into the vault" "n r a" #'+vault/import)

;;;; SPC n A — all tasks

;; Every open task of the vault, whatever its tags, in one view, what is
;; begun first, steps of a larger task under its name, and what waits or is
;; only an idea last; below them those done in the last two weeks, with the note of who did them (RET goes
;; there, TAB shows it).
(declare-function org-ql-search "ext:org-ql-search" (buffers-files query &rest args))

(defun +org-vault--agent-files ()
  "The vault's top-level Org files (inbox.org, questions.org, …)."
  (directory-files org-directory t "\\`[^.#].*\\.org\\'"))

;;;###autoload
(defun +org-vault/tasks ()
  "All tasks of the vault: open first, then done in the last 14 days."
  (interactive)
  (require 'org-ql)
  (org-ql-search (+org-vault--agent-files)
    '(or (todo) (and (done) (closed :from -14)))
    :title "All tasks (open, then done in 14 days)"
    :sort '(todo priority date)
    :super-groups '((:name "Begun" :todo ("STRT" "[-]") :order 1)
                    (:name "Waiting" :todo ("WAIT" "HOLD" "[?]") :order 4)
                    (:name "Ideas" :todo ("IDEA" "PROJ" "LOOP") :order 5)
                    (:name "Done, last 14 days" :todo ("DONE" "KILL" "[X]" "OKAY" "YES" "NO") :order 6)
                    (:auto-parent t :order 3)
                    (:name "To do" :anything t :order 2))))

(map! :leader :desc "All tasks (open, done)" "n A" #'+org-vault/tasks)

;; A view offers a link to its search, and asks which files it should name.
;; Right when you store a link; but `org-capture' takes a link of where you
;; are as well, and SPC X in a view began with that question.  Then the link
;; goes to the task at point.
(defun +org-vault--view-link-a (store &rest args)
  "Let a view offer a link to itself (STORE, ARGS) only when you store one."
  (when (eq this-command 'org-store-link) (apply store args)))
(advice-add 'org-ql-view--link-store :around #'+org-vault--view-link-a)

;;;; SPC n K — what waits for your check

;; An agent that finished a task it could not try with your eyes leaves it
;; open, with a note "Done, check pending [date] (who):".  Those, from every
;; file of the vault, oldest note first.  In the list: RET goes there, TAB
;; shows the note, t sets the state (DONE when it holds, or leave it and
;; write what is wrong).
(declare-function outline-next-heading "outline" ())

(defconst +org-vault-check-regexp "Done, check pending \\[\\([^]]+\\)\\]"
  "The note of a task waiting for the user's check; group 1 is its date.")

(defun +org-vault--check-date (element)
  "The date of the check note under ELEMENT (an org-ql result), as a string."
  (let ((marker (or (org-element-property :org-hd-marker element)
                    (org-element-property :org-marker element))))
    (or (and marker (marker-buffer marker)
             (with-current-buffer (marker-buffer marker)
               (save-excursion
                 (save-restriction
                   (widen)
                   (goto-char marker)
                   (let ((end (save-excursion (outline-next-heading) (point))))
                     (and (re-search-forward +org-vault-check-regexp end t)
                          (match-string-no-properties 1)))))))
        "")))

(defun +org-vault--check-older-p (a b)
  "Non-nil if A's check note is older than B's."
  (string< (+org-vault--check-date a) (+org-vault--check-date b)))

;;;###autoload
(defun +org-vault/to-check ()
  "Open tasks an agent reports done and that wait for your check."
  (interactive)
  (require 'org-ql)
  (org-ql-search (+org-vault--agent-files)
    `(and (todo) (not (done)) (regexp ,(regexp-quote "Done, check pending")))
    :title "Done, waiting for your check (t: set DONE)"
    :sort #'+org-vault--check-older-p))

(map! :leader :desc "Waiting for your check" "n K" #'+org-vault/to-check)

;;;; SPC n . / h / H — one heading alone

;; One task, note or topic by itself: the heading with its children in a
;; buffer of its own, as `org-edit-special' gives a source block.  It is an
;; indirect buffer (Org's `org-tree-to-indirect-buffer'), so there is nothing
;; to write back: every change is in the file's buffer at once, and saving
;; here (SPC f s, :w) saves the file.  Several can be open at a time.
;;
;;   SPC n .   the heading at point
;;   SPC n h   pick a heading of the vault (its outline path matches too)
;;   SPC n H   search the vault's text, then the heading the match is under
;;   C-c '     in such a buffer: save and close     C-c C-k   close
(declare-function org-tree-to-indirect-buffer "org" (&optional arg))
(declare-function org-before-first-heading-p "org" ())
(declare-function consult-org-heading "ext:consult-org" (&optional match scope))
(declare-function consult-ripgrep "ext:consult" (&optional dir initial))
(defvar org-last-indirect-buffer)
(defvar org-indirect-buffer-display)
(defvar consult-ripgrep-args)

(defun +org-focus/done ()
  "Save the file this heading belongs to and close this view of it."
  (interactive)
  (save-buffer)
  (kill-buffer))

(defun +org-focus/close ()
  "Close this view; what was changed stays in the file's buffer, unsaved."
  (interactive)
  (kill-buffer))

(defvar-keymap +org-focus-mode-map
  "C-c '" #'+org-focus/done
  "C-c C-k" #'+org-focus/close)

(define-minor-mode +org-focus-mode
  "One heading with its children, alone in a buffer of its own.
Changes are the file's at once; saving saves the file.
\\{+org-focus-mode-map}"
  :lighter " Focus"
  (when +org-focus-mode
    (setq header-line-format
          (substitute-command-keys
           (format " One heading of %s · \\[+org-focus/done] save and close · \\[+org-focus/close] close"
                   (buffer-name (or (buffer-base-buffer) (current-buffer))))))))

;;;###autoload
(defun +org/focus-subtree ()
  "Show the heading at point, with its children, alone in a buffer of its own."
  (interactive)
  (unless (derived-mode-p 'org-mode) (user-error "Not in an Org buffer"))
  (when (org-before-first-heading-p) (user-error "No heading here"))
  (let ((org-indirect-buffer-display 'current-window))
    ;; The argument: a new buffer, the one made before stays.
    (org-tree-to-indirect-buffer '(4)))
  (when (buffer-live-p org-last-indirect-buffer)
    (pop-to-buffer-same-window org-last-indirect-buffer)
    (+org-focus-mode 1)))

;;;###autoload
(defun +org/focus-heading (&optional text)
  "Pick a heading of the vault and show it alone.
With TEXT (\\[universal-argument], or `+org/focus-text') search what the
notes say instead, and show the heading the chosen line is under."
  (interactive "P")
  (require 'consult)
  (if text
      (let ((consult-ripgrep-args (if (stringp consult-ripgrep-args)
                                      (concat consult-ripgrep-args " --glob=*.org")
                                    (append consult-ripgrep-args '("--glob=*.org")))))
        (consult-ripgrep org-directory))
    (require 'consult-org)
    (consult-org-heading nil (+org-vault--agent-files)))
  (+org/focus-subtree))

;;;###autoload
(defun +org/focus-text ()
  "Search the vault's text; show the heading the chosen line is under, alone."
  (interactive)
  (+org/focus-heading t))

(map! :leader
      :desc "This heading alone"        "n ." #'+org/focus-subtree
      :desc "A heading alone (pick)"    "n h" #'+org/focus-heading
      :desc "A heading alone (by text)" "n H" #'+org/focus-text)

(provide '+org-vault)
;;; +org-vault.el ends here
