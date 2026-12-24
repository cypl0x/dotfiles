;;; lisp/+firefox.el --- Firefox's tabs, bookmarks and history in the minibuffer -*- lexical-binding: t; -*-
;;
;; What Firefox knows, picked the way everything else is picked here:
;;
;;   SPC o w    everything: open tabs first, then bookmarks, then history
;;              (narrow with "t SPC", "b SPC", "h SPC")
;;   SPC s w    the same (it is a search)
;;   SPC i w    pick one and insert it at point, as a link with the page's
;;              title in Org and Markdown
;;
;; RET opens the page in Firefox.  The candidates are URLs to Embark, so
;; its menu on one copies the URL, inserts it, opens it in eww, and so on.
;;
;; Where it comes from, all read-only and all local:
;;
;; - bookmarks and history: places.sqlite of the profile used last.  Firefox
;;   keeps it locked, so a copy is read (Emacs' own SQLite); the copy is
;;   made again only when the database has changed.
;; - open tabs: sessionstore-backups/recovery.jsonlz4, which Firefox rewrites
;;   every few seconds while it runs.  It is "mozlz4": a header, then one
;;   LZ4 block.  Nothing here ships an lz4 program, and the format is forty
;;   lines, so it is decoded in Lisp, in a second Emacs (a big session takes
;;   seconds) and kept until the file changes.  The first call after a
;;   change shows the tabs it had and brings the new ones for the next.
;;
;; Switching to a tab that is already open: Firefox takes no such request
;; from outside, an extension with native messaging does.  BroTab is one
;; (its `bt' is installed here, home/launchers.nix); while its add-on is
;; connected, RET on an open tab switches to that tab.  Without it RET opens
;; the page again; Firefox itself offers "Switch to Tab" in its address
;; bar.
;;
;;; Code:

(require 'subr-x)
(require 'cl-lib)

(declare-function consult--multi "ext:consult" (sources &rest options))
(declare-function browse-url-firefox "browse-url" (url &optional new-window))
(declare-function sqlite-open "sqlite.c" (&optional file))
(declare-function sqlite-select "sqlite.c" (db query &optional values return-type))
(declare-function sqlite-close "sqlite.c" (db))
(declare-function org-link-make-string "ol" (link &optional description))
(declare-function embark--refine-multi-category "ext:embark" (type target))
(defvar embark-transformer-alist)

(defconst +firefox--library (or load-file-name buffer-file-name)
  "This file: the second Emacs that decodes the session loads it.")

(defgroup +firefox nil "Firefox's tabs, bookmarks and history." :group 'external)

(defcustom +firefox-directory (expand-file-name "~/.mozilla/firefox/")
  "Where Firefox keeps its profiles."
  :type 'directory)

(defcustom +firefox-profile nil
  "The profile directory to read; nil: the one whose history changed last."
  :type '(choice (const :tag "Used last" nil) directory))

(defcustom +firefox-history-max 3000
  "How many history entries are offered, most recent first."
  :type 'integer)

(defun +firefox--profile ()
  "The profile directory in use."
  (or +firefox-profile
      (when-let* ((dbs (file-expand-wildcards
                        (expand-file-name "*/places.sqlite" +firefox-directory))))
        (file-name-directory
         (car (sort dbs (lambda (a b)
                          (time-less-p (file-attribute-modification-time (file-attributes b))
                                       (file-attribute-modification-time (file-attributes a))))))))))

(defun +firefox--cache-dir ()
  (let ((dir (expand-file-name "emacs-firefox/"
                               (or (getenv "XDG_RUNTIME_DIR") temporary-file-directory))))
    (unless (file-directory-p dir)
      (with-file-modes #o700 (make-directory dir t)))
    dir))

(defun +firefox--newer-p (file than)
  "Non-nil when FILE exists and THAN does not or is older."
  (and (file-exists-p file)
       (or (not (file-exists-p than))
           (time-less-p (file-attribute-modification-time (file-attributes than))
                        (file-attribute-modification-time (file-attributes file))))))

;;;; Bookmarks and history

(defun +firefox--places ()
  "A readable copy of the profile's places.sqlite, or nil.
Copied again only when the database or its write-ahead log is newer."
  (when-let* ((profile (+firefox--profile))
              (db (expand-file-name "places.sqlite" profile))
              ((file-exists-p db)))
    (let* ((copy (expand-file-name "places.sqlite" (+firefox--cache-dir)))
           (wal (concat db "-wal")))
      (when (or (+firefox--newer-p db copy) (+firefox--newer-p wal copy))
        (dolist (suffix '("-wal" "-shm"))
          (when (file-exists-p (concat copy suffix)) (delete-file (concat copy suffix))))
        (copy-file db copy t)
        (when (file-exists-p wal) (copy-file wal (concat copy "-wal") t))
        (set-file-times copy))
      copy)))

(defun +firefox--select (query &optional values)
  "Rows of QUERY with VALUES from the profile's places, or nil."
  (when-let* (((fboundp 'sqlite-available-p))
              ((sqlite-available-p))
              (copy (+firefox--places)))
    (let ((db (sqlite-open copy)))
      (unwind-protect
          (ignore-errors (sqlite-select db query values))
        (sqlite-close db)))))

(defun +firefox-bookmarks ()
  "Bookmarks, most recently changed first: ((TITLE URL FOLDER) …)."
  (+firefox--select
   "SELECT COALESCE(NULLIF(b.title, ''), p.title, p.url), p.url, f.title
      FROM moz_bookmarks b
      JOIN moz_places p ON p.id = b.fk
      LEFT JOIN moz_bookmarks f ON f.id = b.parent
     WHERE b.type = 1 AND p.url NOT LIKE 'place:%'
     ORDER BY b.lastModified DESC"))

(defun +firefox-history ()
  "Visited pages, most recent first: ((TITLE URL MICROSECONDS VISITS) …)."
  (+firefox--select
   "SELECT COALESCE(NULLIF(title, ''), url), url, last_visit_date, visit_count
      FROM moz_places
     WHERE last_visit_date IS NOT NULL AND hidden = 0
     ORDER BY last_visit_date DESC LIMIT ?"
   (list +firefox-history-max)))

;;;; Open tabs

(defun +firefox-lz4-block (src start)
  "Decode the LZ4 block in the unibyte string SRC from index START.
Return the bytes as a unibyte string.  The block format: sequences of a
token (literal length, match length), the literals, a two-byte offset
back into what is already decoded, and the match copied from there."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((i start) (n (length src)))
      (while (< i n)
        (let* ((token (aref src i))
               (literals (ash token -4))
               (match (logand token 15)))
          (setq i (1+ i))
          (when (= literals 15)
            (let ((b 255))
              (while (= b 255)
                (setq b (aref src i) i (1+ i) literals (+ literals b)))))
          (when (> literals 0)
            (insert (substring src i (+ i literals)))
            (setq i (+ i literals)))
          (when (< i n)                 ; the last sequence is literals only
            (let ((offset (logior (aref src i) (ash (aref src (1+ i)) 8))))
              (setq i (+ i 2))
              (when (= match 15)
                (let ((b 255))
                  (while (= b 255)
                    (setq b (aref src i) i (1+ i) match (+ match b)))))
              (setq match (+ match 4))
              (when (or (= offset 0) (> offset (1- (point))))
                (error "Not an LZ4 block (offset %d at byte %d)" offset i))
              (let ((from (- (point) offset)))
                (if (>= offset match)
                    (insert-buffer-substring (current-buffer) from (+ from match))
                  ;; The match runs into itself: OFFSET bytes, repeated.
                  (let ((chunk (buffer-substring from (point))))
                    (while (> match 0)
                      (let ((take (min match offset)))
                        (insert (if (= take offset) chunk (substring chunk 0 take)))
                        (setq match (- match take)))))))))))
      (buffer-string))))

(defun +firefox-mozlz4-decode (file)
  "The text of FILE, one of Firefox's .jsonlz4 / .mozlz4 files."
  (let ((bytes (with-temp-buffer
                 (set-buffer-multibyte nil)
                 (insert-file-contents-literally file)
                 (buffer-string))))
    (unless (string-prefix-p "mozLz40\0" bytes)
      (error "%s is not a mozlz4 file" file))
    (decode-coding-string (+firefox-lz4-block bytes 12) 'utf-8)))

(defun +firefox-session-tabs (json)
  "The tabs of session JSON (a string): ((TITLE URL MILLISECONDS) …).
Most recently used first; each tab's current page only."
  (let ((session (json-parse-string json :object-type 'alist :array-type 'list
                                    :null-object nil :false-object nil))
        tabs)
    (dolist (window (alist-get 'windows session))
      (dolist (tab (alist-get 'tabs window))
        (let* ((entries (alist-get 'entries tab))
               (index (alist-get 'index tab))
               (entry (and entries
                           (nth (max 0 (min (1- (length entries)) (1- (or index 1)))) entries)))
               (url (alist-get 'url entry)))
          (when (and (stringp url) (not (string-prefix-p "about:" url)))
            (push (list (let ((title (alist-get 'title entry)))
                          (if (and (stringp title) (not (string-empty-p title))) title url))
                        url
                        (or (alist-get 'lastAccessed tab) 0))
                  tabs)))))
    (sort tabs (lambda (a b) (> (nth 2 a) (nth 2 b))))))

(defun +firefox--session-file ()
  (when-let* ((profile (+firefox--profile)))
    (seq-find #'file-exists-p
              (mapcar (lambda (name) (expand-file-name name profile))
                      '("sessionstore-backups/recovery.jsonlz4"
                        "sessionstore.jsonlz4"
                        "sessionstore-backups/previous.jsonlz4")))))

(defun +firefox--tabs-file () (expand-file-name "tabs.eld" (+firefox--cache-dir)))

(defvar +firefox--tabs-process nil "The Emacs decoding the session, while it runs.")

(defun +firefox-write-tabs (session out)
  "Decode SESSION (a .jsonlz4) and write its tabs to OUT.  For the batch Emacs."
  (let ((tabs (+firefox-session-tabs (+firefox-mozlz4-decode session)))
        (tmp (concat out ".tmp")))
    (with-temp-file tmp
      (let ((print-length nil) (print-level nil) (coding-system-for-write 'utf-8))
        (prin1 tabs (current-buffer))))
    (rename-file tmp out t)))

(defun +firefox-refresh-tabs (&optional then)
  "Bring the tab list up to date in the background; call THEN when done.
Does nothing when it is current or already being read."
  (when-let* ((session (+firefox--session-file))
              ((+firefox--newer-p session (+firefox--tabs-file)))
              ((not (process-live-p +firefox--tabs-process)))
              (library +firefox--library)
              ((file-readable-p library)))
    (let ((default-directory temporary-file-directory))
      (setq +firefox--tabs-process
            (make-process
             :name "firefox-tabs" :buffer nil :noquery t
             :command (list (expand-file-name invocation-name invocation-directory)
                            "--batch" "-Q"
                            ;; A bare Emacs: Doom's two macros used below are
                            ;; not there and not needed.
                            "--eval" "(progn (defmacro after! (&rest _)) (defmacro map! (&rest _)))"
                            "-l" library
                            "--eval" (format "(progn (byte-compile '+firefox-lz4-block) (+firefox-write-tabs %S %S))"
                                             session (+firefox--tabs-file)))
             :sentinel (lambda (process _event)
                         (when (and then (not (process-live-p process))
                                    (eql (process-exit-status process) 0))
                           (funcall then))))))))

(defun +firefox-tabs ()
  "Open tabs as last read: ((TITLE URL MILLISECONDS) …).
Starts a fresh read when the session has changed since."
  (+firefox-refresh-tabs)
  (+firefox--read-tabs))

(defun +firefox--read-tabs ()
  (let ((file (+firefox--tabs-file)))
    (when (file-exists-p file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (read (current-buffer)))))))

;;;; Picking

(defun +firefox--age (seconds)
  (let ((ago (- (float-time) seconds)))
    (cond ((< ago 3600) (format "%d min" (max 0 (/ ago 60))))
          ((< ago 86400) (format "%d h" (/ ago 3600)))
          ((< ago (* 60 86400)) (format "%d d" (/ ago 86400)))
          (t (format-time-string "%Y-%m-%d" seconds)))))

(defun +firefox--candidate (title url note)
  "A candidate that reads TITLE, matches URL too and stands for URL."
  (let ((host (and (string-match "\\`[a-z][a-z0-9+.-]*://\\(?:[^/?#@]*@\\)?\\([^/?#:]+\\)" url)
                   (match-string 1 url))))
    (propertize (concat (truncate-string-to-width
                         (replace-regexp-in-string "[\n\t ]+" " " title) 90 nil nil "…")
                        (propertize (concat "  " url) 'invisible t))
                '+firefox-url url
                '+firefox-title title
                '+firefox-note (string-join (delq nil (list host note)) " · "))))

(defun +firefox--url (candidate)
  (or (get-text-property 0 '+firefox-url candidate) candidate))

(defun +firefox--annotate (candidate)
  (when-let* ((note (get-text-property 0 '+firefox-note candidate)))
    (concat (propertize " " 'display '(space :align-to (- right 44)))
            (propertize (truncate-string-to-width note 43 nil nil "…") 'face 'completions-annotations))))

(defvar +firefox--candidates nil
  "What was built last, per kind: ((KIND STAMP . CANDIDATES) …).
STAMP is the modification time of the file the candidates came from.")

(defun +firefox--cached (kind file build)
  "Candidates of KIND, from BUILD unless FILE is as it was last time."
  (let ((stamp (and file (file-attribute-modification-time (file-attributes file))))
        (cell (assq kind +firefox--candidates)))
    (if (and cell stamp (equal (cadr cell) stamp))
        (cddr cell)
      (let ((candidates (funcall build)))
        (setf (alist-get kind +firefox--candidates) (cons stamp candidates))
        candidates))))

(defun +firefox--tab-candidates ()
  (+firefox-refresh-tabs)
  (+firefox--cached
   'tabs (+firefox--tabs-file)
   (lambda ()
     (progn
       (mapcar (lambda (tab)
                 (propertize (+firefox--candidate (nth 0 tab) (nth 1 tab)
                                                  (+firefox--age (/ (nth 2 tab) 1000.0)))
                             '+firefox-tab t))
               (+firefox--read-tabs))))))

(defun +firefox--bookmark-candidates ()
  (+firefox--cached
   'bookmarks (+firefox--places)
   (lambda ()
     (mapcar (lambda (row) (+firefox--candidate (nth 0 row) (nth 1 row) (nth 2 row)))
             (+firefox-bookmarks)))))

(defun +firefox--history-candidates ()
  (+firefox--cached
   'history (+firefox--places)
   (lambda ()
     (mapcar (lambda (row)
               (+firefox--candidate (nth 0 row) (nth 1 row)
                                    (format "%s, %d×" (+firefox--age (/ (nth 2 row) 1e6))
                                            (or (nth 3 row) 1))))
             (+firefox-history)))))

(defcustom +firefox-brotab-program "bt"
  "BroTab's command line client, which can switch Firefox to an open tab."
  :type 'string)

(defun +firefox--brotab-tab (url)
  "The id BroTab has for an open tab showing URL, or nil.
Nil too without BroTab, or while its add-on is not connected."
  (when-let* ((bt (executable-find +firefox-brotab-program)))
    (with-temp-buffer
      ;; `timeout': with a browser that does not answer, bt waits.
      (when (eql 0 (ignore-errors
                     (if (executable-find "timeout")
                         (call-process "timeout" nil '(t nil) nil "2" bt "list")
                       (call-process bt nil '(t nil) nil "list"))))
        (goto-char (point-min))
        ;; Lines of ID TAB TITLE TAB URL.
        (cl-loop while (re-search-forward "^\\([^\t\n]+\\)\t[^\t\n]*\t\\(.*\\)$" nil t)
                 when (equal (match-string 2) url) return (match-string 1))))))

(defun +firefox-open (candidate)
  "Show CANDIDATE's page in Firefox.
An open tab is switched to when BroTab can (see the commentary); anything
else, and a tab otherwise, is opened."
  (let ((url (+firefox--url candidate)))
    (if-let* ((id (and (get-text-property 0 '+firefox-tab candidate)
                       (+firefox--brotab-tab url))))
        (call-process +firefox-brotab-program nil 0 nil "activate" "--focused" id)
      (if (executable-find "firefox")
          (progn (require 'browse-url) (browse-url-firefox url))
        (browse-url url)))))

(defun +firefox--source (name narrow items)
  (list :name name :narrow narrow :category 'url :items items
        :annotate #'+firefox--annotate))

(defun +firefox--read (prompt)
  "Pick a page with PROMPT; return the candidate (it carries its URL)."
  (unless (+firefox--profile)
    (user-error "No Firefox profile in %s" +firefox-directory))
  (require 'consult)
  (car (consult--multi
        (list (+firefox--source "Open tabs" ?t #'+firefox--tab-candidates)
              (+firefox--source "Bookmarks" ?b #'+firefox--bookmark-candidates)
              (+firefox--source "History" ?h #'+firefox--history-candidates))
        :prompt prompt :sort nil :require-match t)))

;;;###autoload
(defun +firefox/jump ()
  "Pick an open tab, a bookmark or a visited page; open it in Firefox."
  (interactive)
  (+firefox-open (+firefox--read "Firefox: ")))

;;;###autoload
(defun +firefox/insert-link ()
  "Pick a page of Firefox's; insert it at point as a link with its title."
  (interactive "*")
  (let* ((candidate (+firefox--read "Link to page: "))
         (url (+firefox--url candidate))
         (title (or (get-text-property 0 '+firefox-title candidate) url)))
    (insert (cond ((derived-mode-p 'org-mode) (org-link-make-string url title))
                  ((derived-mode-p 'markdown-mode)
                   (format "[%s](%s)" (replace-regexp-in-string "[][]" "" title) url))
                  (t url)))))

;; Embark on a candidate acts on its URL, not on the title that shows.
(defun +firefox-embark-refine (type target)
  "For Embark: what a candidate of several sources is; ours is its URL.
TYPE and TARGET as for `embark--refine-multi-category', which decides
for everything else."
  (let ((refined (embark--refine-multi-category type target)))
    (if-let* ((url (and (stringp (cdr refined))
                        (get-text-property 0 '+firefox-url (cdr refined)))))
        (cons 'url url)
      refined)))

(after! embark
  (setf (alist-get 'multi-category embark-transformer-alist) #'+firefox-embark-refine))

(map! :leader
      :desc "Firefox: tabs, bookmarks, history" "o w" #'+firefox/jump
      :desc "Firefox: tabs, bookmarks, history" "s w" #'+firefox/jump
      :desc "Link to a page of Firefox's"       "i w" #'+firefox/insert-link)

(provide '+firefox)
;;; +firefox.el ends here
