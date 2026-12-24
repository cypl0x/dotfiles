;;; lisp/+firefox.el --- Firefox's tabs, bookmarks and history in the minibuffer -*- lexical-binding: t; -*-
;;
;; What Firefox knows, picked the way everything else is picked here:
;;
;;   SPC o w    everything: open tabs first, then bookmarks, history and
;;              the search engines (narrow with "t SPC", "b SPC", "h SPC",
;;              "s SPC").  Text that matches nothing: "gh consult" searches
;;              the engine with alias gh (or @gh), an address is opened,
;;              anything else goes to the default engine.  (RET takes the
;;              candidate under the cursor while there is one; M-RET
;;              sends what you typed as it is.)
;;   SPC s W    pick an engine, type the query (the region is offered)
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
;; from outside, an extension with native messaging does.  Two can, chosen
;; by `+firefox-tab-backend' (auto: the first that answers):
;;
;; - tridactyl: +firefox-bridge.js, run by Tridactyl inside Firefox.  Here
;;   home/tridactyl.nix deploys it and the tridactylrc that loads it;
;;   elsewhere M-x +firefox/install-tridactyl-bridge, then :source in Firefox;
;; - brotab: BroTab's `bt' (home/launchers.nix) with its add-on.
;;
;; M-x +firefox/bridge-status says which answer.  With neither, RET on a
;; tab opens the page again.
;;
;;; Code:

(require 'subr-x)
(require 'cl-lib)

(declare-function consult--multi "ext:consult" (sources &rest options))
(declare-function consult--read "ext:consult" (table &rest options))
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
        (cl-loop while (re-search-forward "^\\([^\t\n]+\\)\t\\([^\t\n]*\\)\t\\(.*\\)$" nil t)
                 when (equal (match-string 3) url)
                 return (propertize (match-string 1) '+firefox-title (match-string 2)))))))

;; Chosen further down; named here for the status command.
(defvar +firefox-tab-backend)

(defun +firefox--brotab-switch (url)
  "Have BroTab show the open tab with URL; its title if it has one, else nil."
  (when-let* ((id (+firefox--brotab-tab url)))
    (call-process +firefox-brotab-program nil 0 nil "activate" "--focused" (substring-no-properties id))
    (or (get-text-property 0 '+firefox-title id) "")))

;;;; The Tridactyl bridge

;; +firefox-bridge.js, run inside Firefox by Tridactyl, waits on a named
;; pipe; a request is a line of JSON written into it, the answer a file
;; beside it.  See that file for the protocol and for what can be asked.

(defconst +firefox--bridge-script
  (expand-file-name "+firefox-bridge.js" (file-name-directory +firefox--library))
  "The bridge Tridactyl runs inside Firefox.")

(defcustom +firefox-tridactyl-directory (expand-file-name "tridactyl/" (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Where Tridactyl's tridactylrc is."
  :type 'directory)

(defun +firefox--bridge-dir ()
  "The directory of the bridge's pipe and answers (the bridge makes it)."
  (or (getenv "EMACS_FIREFOX_BRIDGE_DIR")
      (expand-file-name "emacs-firefox-bridge"
                        (or (getenv "XDG_RUNTIME_DIR") temporary-file-directory))))

(defun +firefox-bridge-alive-p ()
  "Non-nil while a Firefox with the bridge loaded is waiting for requests.
The bridge touches a file before each wait of at most 50 seconds."
  (let ((alive (expand-file-name "alive" (+firefox--bridge-dir))))
    (and (file-exists-p alive)
         (< (float-time (time-since (file-attribute-modification-time (file-attributes alive))))
            60))))

(defun +firefox-bridge-request (op &optional args seconds)
  "Ask the bridge for OP with ARGS (an alist); its answer as an alist, or nil.
Nil when no bridge waits, or none answers within SECONDS (default 2)."
  (when (+firefox-bridge-alive-p)
    (let* ((dir (+firefox--bridge-dir))
           (id (format "%x-%x" (floor (* 1000 (float-time))) (random #xffffff)))
           (reply (expand-file-name (concat "reply-" id) dir))
           (line (json-serialize `((id . ,id) (op . ,op) ,@args)))
           (deadline (+ (float-time) (or seconds 2)))
           answer)
      ;; `timeout': with nobody reading, opening a pipe to write waits for ever.
      ;; Two seconds: after a long answer (thousands of tabs) the bridge was
      ;; seen to take one to wait again.
      (when (eql 0 (call-process "timeout" nil nil nil "2" "sh" "-c"
                                 "printf '%s\\n' \"$1\" > \"$2\"" "sh"
                                 line (expand-file-name "cmd" dir)))
        (while (and (not answer) (< (float-time) deadline))
          (if (file-exists-p reply)
              ;; Read while it is being written: not JSON yet, so once more.
              (setq answer (ignore-errors
                             (with-temp-buffer
                               (insert-file-contents reply)
                               (json-parse-buffer :object-type 'alist :array-type 'list
                                                  :null-object nil :false-object nil))))
            (sleep-for 0.02)))
        (when (file-exists-p reply) (delete-file reply))
        answer))))

(defun +firefox--tridactyl-switch (url)
  "Have the bridge show the open tab with URL; its title if it has one, else nil."
  (let ((answer (+firefox-bridge-request "switch" `((url . ,url)) 4)))
    (and (alist-get 'found answer) (or (alist-get 'title answer) ""))))

;;;###autoload
(defun +firefox/install-tridactyl-bridge ()
  "Put the bridge where Tridactyl finds it and have its tridactylrc load it.
Firefox loads it when it starts, or at once with :source in Tridactyl.
Where the dotfiles deploy both files (home/tridactyl.nix: links into the
Nix store) there is nothing to do, and nothing is written."
  (interactive)
  (let ((rc (expand-file-name "tridactylrc" +firefox-tridactyl-directory))
        (script (expand-file-name "emacs-bridge.js" +firefox-tridactyl-directory))
        (line "jsb -r emacs-bridge.js"))
    (make-directory +firefox-tridactyl-directory t)
    (unless (file-symlink-p script)
      (copy-file +firefox--bridge-script script t))
    (unless (and (file-exists-p rc)
                 (with-temp-buffer
                   (insert-file-contents rc)
                   (re-search-forward (concat "^" (regexp-quote line) "$") nil t)))
      (when (file-symlink-p rc)
        (user-error "%s is deployed from the dotfiles: add `%s' to it there" rc line))
      (with-temp-buffer
        (when (file-exists-p rc) (insert-file-contents rc))
        (goto-char (point-max))
        (unless (bolp) (insert "\n"))
        (insert "\" Emacs asks Firefox for things (dotfiles: home/doom/lisp/+firefox.el)\n" line "\n")
        (write-region nil nil rc nil 'silent)))
    (message "Bridge installed; in Firefox type :source (or restart it).  %s"
             (if (+firefox-bridge-alive-p) "A bridge is answering already." ""))))

;;;###autoload
(defun +firefox/bridge-status ()
  "Say which ways of switching to an open tab answer right now."
  (interactive)
  (let* ((ping (+firefox-bridge-request "ping"))
         (bt (executable-find +firefox-brotab-program))
         (clients (and bt (with-temp-buffer
                            (ignore-errors (call-process "timeout" nil '(t nil) nil "2" bt "clients"))
                            (string-trim (buffer-string))))))
    (message "Tridactyl bridge: %s.  BroTab: %s.  Backend: %s."
             (cond (ping (format "answers (Tridactyl %s)" (alist-get 'tridactyl ping)))
                   ((+firefox-bridge-alive-p) "loaded, but gave no answer")
                   (t "not loaded (M-x +firefox/install-tridactyl-bridge, then :source in Firefox)"))
             (cond ((not bt) "bt is not installed")
                   ((string-empty-p clients) "bt finds no browser (its add-on is not connected)")
                   (t "answers"))
             +firefox-tab-backend)))

;;;; Showing a page

(defcustom +firefox-tab-backend 'auto
  "How RET on an open tab switches Firefox to that tab.
`tridactyl': the bridge Tridactyl runs (\\[+firefox/install-tridactyl-bridge]).
`brotab': BroTab's `bt', with its add-on.  `auto': the bridge when one is
waiting, else BroTab.  nil: neither; the page is opened again."
  :type '(choice (const :tag "Whichever answers" auto) (const tridactyl) (const brotab)
                 (const :tag "None" nil)))

(defcustom +firefox-focus-function #'+firefox-focus-hyprland
  "Function bringing Firefox's window to the front after a tab was switched to.
A Wayland compositor does not let Firefox raise itself: it only marks the
window as wanting attention.  Called with the tab's title; nil for none."
  :type '(choice (const nil) function))

(declare-function +hyprland--json "+hyprland" (&rest args))
(declare-function +hyprland--dispatch "+hyprland" (&rest args))

(defun +firefox--window-for (title clients)
  "The Firefox window among CLIENTS (hyprctl's) that shows the tab TITLE.
Its title starts with the tab's.  Without such a one: the only Firefox
window, or of several the one used last."
  (let ((firefox (seq-filter (lambda (c) (string-match-p "firefox" (downcase (or (plist-get c :class) ""))))
                             clients)))
    (or (and title (not (string-empty-p title))
             (seq-find (lambda (c) (string-prefix-p title (or (plist-get c :title) ""))) firefox))
        (car (sort firefox (lambda (a b) (< (or (plist-get a :focusHistoryID) 0)
                                            (or (plist-get b :focusHistoryID) 0))))))))

(defun +firefox-focus-hyprland (title)
  "Focus the Firefox window showing the tab TITLE, on whatever workspace it is.
Hyprland only; elsewhere nothing happens."
  (when (and (fboundp '+hyprland--json) (executable-find "hyprctl"))
    ;; The window takes the tab's title a moment after the switch.
    (let ((deadline (+ (float-time) 0.4)) clients window)
      (while (progn (setq clients (+hyprland--json "clients")
                          window (+firefox--window-for title clients))
                    (and window title
                         (not (string-prefix-p title (or (plist-get window :title) "")))
                         (< (float-time) deadline)))
        (sleep-for 0.05))
      (when window
        (+hyprland--dispatch "focuswindow" (concat "address:" (plist-get window :address)))))))

(defvar +firefox-last-switch nil
  "How the last tab was shown: `tridactyl', `brotab', or nil (opened again).")

(defun +firefox--switch (url)
  "Switch Firefox to the open tab with URL; the backend that did it, or nil."
  (let (title)
    (setq +firefox-last-switch
          (pcase +firefox-tab-backend
            ('tridactyl (and (setq title (+firefox--tridactyl-switch url)) 'tridactyl))
            ('brotab (and (setq title (+firefox--brotab-switch url)) 'brotab))
            ('auto (cond ((setq title (+firefox--tridactyl-switch url)) 'tridactyl)
                         ((setq title (+firefox--brotab-switch url)) 'brotab)))))
    (when (and +firefox-last-switch +firefox-focus-function)
      (ignore-errors (funcall +firefox-focus-function title))))
  +firefox-last-switch)

(defun +firefox--browse (url)
  "Open URL in Firefox."
  (if (executable-find "firefox")
      (progn (require 'browse-url) (browse-url-firefox url))
    (browse-url url)))

(defun +firefox-open (candidate)
  "Show CANDIDATE's page in Firefox.
An open tab is switched to when a backend can (`+firefox-tab-backend');
anything else, and a tab otherwise, is opened."
  (let ((url (+firefox--url candidate)))
    (unless (and (get-text-property 0 '+firefox-tab candidate)
                 (+firefox--switch url))
      (+firefox--browse url))))

;;;; Search engines

;; The engines of the profile, from its search.json.mozlz4: the ones you
;; added carry their address; Firefox's own carry only a name, their
;; addresses come from `+firefox-known-engines'.  Bookmarks with a keyword
;; and a %s in their address are engines too (Firefox treats them so).

(defcustom +firefox-known-engines
  '(("Google" "@google" "https://www.google.com/search?q={searchTerms}")
    ("Bing" "@bing" "https://www.bing.com/search?q={searchTerms}")
    ("DuckDuckGo" "@ddg" "https://duckduckgo.com/?q={searchTerms}")
    ("Ecosia" "@ecosia" "https://www.ecosia.org/search?q={searchTerms}")
    ("Perplexity" "@perplexity" "https://www.perplexity.ai/search?q={searchTerms}")
    ("Startpage" "@startpage" "https://www.startpage.com/sp/search?query={searchTerms}")
    ("Wikipedia (en)" "@wikipedia" "https://en.wikipedia.org/wiki/Special:Search?search={searchTerms}")
    ("Wikipedia (de)" "@wikipedia-de" "https://de.wikipedia.org/wiki/Spezial:Suche?search={searchTerms}")
    ("Qwant" "@qwant" "https://www.qwant.com/?q={searchTerms}")
    ("eBay" "@ebay" "https://www.ebay.de/sch/i.html?_nkw={searchTerms}")
    ("LEO Eng-Deu" "@leo" "https://dict.leo.org/englisch-deutsch/{searchTerms}")
    ("Amazon.de" "@amazon" "https://www.amazon.de/s?k={searchTerms}")
    ("Amazon.com" "@amazon-com" "https://www.amazon.com/s?k={searchTerms}"))
  "Addresses of the engines Firefox ships: (NAME ALIAS TEMPLATE).
Its file names them without one.  {searchTerms} stands for the query."
  :type '(repeat (list string string string)))

(defun +firefox--engines-from (json)
  "The engines in JSON, the text of a search.json: ((NAME ALIAS TEMPLATE) …).
In Firefox's order, the default engine first.  ALIAS may be nil; TEMPLATE is
nil for an engine of Firefox's own that `+firefox-known-engines' lacks."
  (let* ((data (json-parse-string json :object-type 'alist :array-type 'list
                                  :null-object nil :false-object nil))
         (default (alist-get 'defaultEngineId (alist-get 'metaData data)))
         (engines
          (mapcar
           (lambda (e)
             (let* ((meta (alist-get '_metaData e))
                    ;; A file written by home-manager names Firefox's own
                    ;; engines by id alone ("ddg"), until Firefox rewrites it.
                    (known (or (assoc (alist-get '_name e) +firefox-known-engines)
                               (and (not (alist-get '_name e)) (stringp (alist-get 'id e))
                                    (seq-find (lambda (k) (equal (nth 1 k) (concat "@" (alist-get 'id e))))
                                              +firefox-known-engines))))
                    (name (or (alist-get '_name e) (car known)))
                    ;; The first address without a type is the results page.
                    (url (seq-find (lambda (u) (member (alist-get 'type u) '(nil "text/html")))
                                   (alist-get '_urls e)))
                    (template (and url (alist-get 'template url)))
                    (params (and url (mapconcat (lambda (p) (concat (alist-get 'name p) "="
                                                                    (alist-get 'value p)))
                                                (alist-get 'params url) "&"))))
               (list name
                     (or (alist-get 'alias meta) (car (alist-get '_definedAliases e)) (nth 1 known))
                     (cond ((and template (not (string-empty-p params)))
                            (concat template (if (string-search "?" template) "&" "?") params))
                           (template)
                           (t (nth 2 known)))
                     (or (alist-get 'order meta) 1000)
                     (and default (equal (alist-get 'id e) default))
                     (alist-get 'hidden meta))))
           (alist-get 'engines data))))
    (mapcar (lambda (e) (seq-take e 3))
            (sort (seq-remove (lambda (e) (or (nth 5 e) (null (car e)))) engines)
                  (lambda (a b) (cond ((nth 4 a) t) ((nth 4 b) nil) (t (< (nth 3 a) (nth 3 b)))))))))

(defun +firefox--engines-file ()
  (when-let* ((profile (+firefox--profile)))
    (let ((file (expand-file-name "search.json.mozlz4" profile)))
      (and (file-exists-p file) file))))

(defun +firefox-keywords ()
  "Bookmarks with a keyword and a %s in their address, as engines."
  (delq nil
        (mapcar (lambda (row)
                  (pcase-let ((`(,keyword ,url ,title) row))
                    (and (string-search "%s" url)
                         (list (or title keyword) keyword
                               (string-replace "%s" "{searchTerms}" url)))))
                (+firefox--select
                 "SELECT k.keyword, p.url, (SELECT b.title FROM moz_bookmarks b WHERE b.fk = p.id LIMIT 1)
                    FROM moz_keywords k JOIN moz_places p ON p.id = k.place_id"))))

(defun +firefox-engines ()
  "The profile's search engines and keywords: ((NAME ALIAS TEMPLATE) …)."
  (append
   (when-let* ((file (+firefox--engines-file)))
     (+firefox--cached 'engines file
                       (lambda () (ignore-errors (+firefox--engines-from (+firefox-mozlz4-decode file))))))
   (+firefox--cached 'keywords (+firefox--places) #'+firefox-keywords)))

(defun +firefox--engine-url (engine query)
  "The address of ENGINE's results for QUERY, or nil without a template."
  (when-let* ((template (nth 2 engine)))
    (string-replace "{searchTerms}" (url-hexify-string query) template)))

(defun +firefox--bare-alias (alias)
  (and alias (string-remove-prefix "@" (downcase alias))))

(defun +firefox--engine-for (input engines)
  "The engine of ENGINES that INPUT's first word names, with the rest.
\"gh consult\" and \"@gh consult\" both name the engine with alias @gh.
The result is (ENGINE . QUERY), or nil."
  (when (string-match "\\`\\s-*\\(\\S-+\\)\\s-+\\(.*\\S-\\)\\s-*\\'" input)
    (let ((word (+firefox--bare-alias (match-string 1 input)))
          (query (match-string 2 input)))
      (when-let* ((engine (seq-find (lambda (e) (equal (+firefox--bare-alias (nth 1 e)) word)) engines)))
        (cons engine query)))))

(defvar +firefox-search-history nil "What was searched for through an engine.")

(defun +firefox-search (engine query)
  "Show ENGINE's results for QUERY in Firefox.
An engine without a known address is asked through the Tridactyl bridge."
  (if-let* ((url (+firefox--engine-url engine query)))
      (+firefox--browse url)
    (unless (alist-get 'ok (+firefox-bridge-request "search" `((engine . ,(car engine)) (query . ,query))))
      (user-error "No address known for %s: add it to `+firefox-known-engines'" (car engine)))))

(defun +firefox--engine-candidates ()
  (mapcar (lambda (engine)
            (propertize (car engine)
                        '+firefox-engine engine
                        '+firefox-note (string-join (delq nil (list (nth 1 engine) "search")) " · ")))
          (+firefox-engines)))

(defun +firefox--default-query ()
  "The region, if there is one on a single line."
  (when (use-region-p)
    (let ((text (string-trim (buffer-substring-no-properties (region-beginning) (region-end)))))
      (and (not (string-search "\n" text)) (not (string-empty-p text)) text))))

(defun +firefox-go (input)
  "Show what INPUT, typed and matching nothing, asks for.
An engine's alias and a query (\"gh consult\") is that search, an address is
opened, anything else is searched with the default engine."
  (let ((engines (+firefox-engines)))
    (pcase (+firefox--engine-for input engines)
      (`(,engine . ,query) (+firefox-search engine query))
      (_ (cond ((string-match-p "\\`\\(?:[a-z][a-z0-9+.-]*://\\|about:\\)\\S-+\\'" input) (+firefox--browse input))
               ((string-match-p "\\`[^ /]+\\.[a-z]\\{2,\\}\\(?:/\\S-*\\)?\\'" input)
                (+firefox--browse (concat "https://" input)))
               ((car engines) (+firefox-search (car engines) input))
               (t (user-error "No search engine found in the profile")))))))

(defun +firefox--source (name narrow items)
  (list :name name :narrow narrow :category 'url :items items
        :annotate #'+firefox--annotate))

(defun +firefox--read (prompt &optional engines)
  "Pick a page with PROMPT; return the candidate (it carries its URL).
With ENGINES the search engines are offered too, and what is typed need
not match: then the result is that text, a plain string."
  (unless (+firefox--profile)
    (user-error "No Firefox profile in %s" +firefox-directory))
  (require 'consult)
  (car (consult--multi
        (append
         (list (+firefox--source "Open tabs" ?t #'+firefox--tab-candidates)
               (+firefox--source "Bookmarks" ?b #'+firefox--bookmark-candidates)
               (+firefox--source "History" ?h #'+firefox--history-candidates))
         (and engines
              (list (list :name "Search engines" :narrow ?s :category '+firefox-engine
                          :items #'+firefox--engine-candidates :annotate #'+firefox--annotate))))
        :prompt prompt :sort nil :require-match (not engines))))

(defun +firefox--read-query (engine)
  "Ask what to search for with ENGINE."
  (let ((query (string-trim (read-string (format "%s: " (car engine)) (+firefox--default-query)
                                         '+firefox-search-history))))
    (when (string-empty-p query) (user-error "Nothing to search for"))
    query))

;;;###autoload
(defun +firefox/jump ()
  "Pick an open tab, a bookmark, a visited page or a search engine.
A tab is switched to (see `+firefox-tab-backend'), a page opened, an engine
asks for the query.  Text that matches nothing is taken as `+firefox-go'
takes it: \"gh consult\" searches the engine with alias gh, an address is
opened, the rest goes to the default engine."
  (interactive)
  (let ((choice (+firefox--read "Firefox: " t)))
    (cond ((get-text-property 0 '+firefox-engine choice)
           (let ((engine (get-text-property 0 '+firefox-engine choice)))
             (+firefox-search engine (+firefox--read-query engine))))
          ((get-text-property 0 '+firefox-url choice) (+firefox-open choice))
          ((string-empty-p (string-trim choice)) (user-error "Nothing chosen"))
          (t (+firefox-go (string-trim choice))))))

;;;###autoload
(defun +firefox/search (&optional engine query)
  "Search with one of Firefox's engines: pick the ENGINE, type the QUERY.
The region, when there is one, is the query offered."
  (interactive)
  (require 'consult)
  (let* ((engines (or (+firefox-engines) (user-error "No search engine found in the profile")))
         (engine (or engine
                     (let ((name (consult--read (+firefox--engine-candidates)
                                                :prompt "Search with: " :require-match t :sort nil
                                                :category '+firefox-engine
                                                :annotate #'+firefox--annotate)))
                       (assoc (substring-no-properties name) engines)))))
    (+firefox-search engine (or query (+firefox--read-query engine)))))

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
      :desc "Link to a page of Firefox's"       "i w" #'+firefox/insert-link
      :desc "Firefox: search with an engine"    "s W" #'+firefox/search)

(provide '+firefox)
;;; +firefox.el ends here
