;;; strata-store.el --- Where strata keeps its steps -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; A step is a plist: what happened to one document at one moment.
;;
;;   :doc   the document's number        :seq   its place in the document, from 1
;;   :time  milliseconds since 1970      :kind  one of `strata-kinds'
;;   :pos   where (1 is the start)       :del   the text taken away there
;;   :ins   the text put there           :who   number of the author's record
;;   :hash  the document's `buffer-hash' after it (base, mark, close)
;;   :ref   the step gone back to (goto)
;;
;; Beside steps a store keeps documents (number, name, file, mode), authors
;; (number and a plist) and numbers about the recorder itself.
;;
;; Two stores are written side by side with the same steps, to be compared in
;; use: `sqlite', one database, and `files', lines appended to a file a day.
;; What can't be written stays in memory, in order, and is written once it
;; can be: a full disk loses nothing while Emacs lives.
;;
;; Everything is readable by its owner only.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defgroup strata nil
  "Every edit of every document, with its author."
  :group 'vc
  :prefix "strata-")

(defcustom strata-directory
  (expand-file-name "strata/" (or (getenv "XDG_STATE_HOME") "~/.local/state/"))
  "Where the record is kept.  It holds the text of what is edited: private."
  :type 'directory)

(defcustom strata-stores '(sqlite files)
  "The stores the steps are written to, all of them."
  :type '(set (const sqlite) (const files)))

(defconst strata-kinds
  '((base . "the whole text, where the record begins or begins anew")
    (edit . "an edit") (undo . "an undo or a redo")
    (disk . "the file read again") (gap . "a change found afterwards")
    (mark . "saved") (close . "the buffer closed") (goto . "back at an earlier step"))
  "The kinds of steps and what they mean.")

(cl-defstruct (strata-store (:constructor strata-store--make) (:copier nil))
  "An open store."
  type directory
  handle                                ; the database, or the files' coding
  queue                                 ; what could not be written, newest first
  (retry 0.0)                           ; not before this time
  error                                 ; the last failure
  said                                  ; non-nil once that was told
  since                                 ; when writing began to fail
  tidying                               ; the process that tidies
  (spent 0.0) (writes 0))               ; seconds and number of writes

(defvar strata-store-error-function #'strata-store--say
  "Called with a store and an error when writing begins to fail.")

(defun strata-store--say (store err)
  "Say that STORE can't be written, because of ERR."
  (display-warning 'strata
                   (format "%s store: %s\nThe steps are kept in memory and written once this works again."
                           (strata-store-type store) (error-message-string err))))

(defmacro strata-store--private (&rest body)
  "Run BODY; files it makes are their owner's only, and nothing is asked."
  (declare (indent 0) (debug t))
  `(let ((inhibit-message t) (message-log-max nil)
         (file-name-handler-alist nil)
         (create-lockfiles nil))
     (with-file-modes #o600 ,@body)))

;;;; Opening

(defconst strata-store--schema
  '("PRAGMA journal_mode=WAL"
    ;; The log survives a killed Emacs at once and a power cut up to the last
    ;; seconds, as any file does.  Nothing here waits for the disk (that took
    ;; up to a second); moving the log into the database does, so another
    ;; process does it (`strata-store-tidy'), and empties the log after: old
    ;; lines behind new ones could be taken for valid after a power cut.
    "PRAGMA synchronous=OFF"
    "PRAGMA wal_autocheckpoint=0"
    "CREATE TABLE IF NOT EXISTS doc (id INTEGER PRIMARY KEY, name TEXT, file TEXT, mode TEXT, time INTEGER)"
    "CREATE INDEX IF NOT EXISTS doc_file ON doc (file)"
    "CREATE TABLE IF NOT EXISTS who (id INTEGER PRIMARY KEY, data TEXT)"
    "CREATE TABLE IF NOT EXISTS step (doc INTEGER, seq INTEGER, time INTEGER, kind TEXT, pos INTEGER, del, ins, who INTEGER, hash TEXT, ref INTEGER, PRIMARY KEY (doc, seq)) WITHOUT ROWID"
    "CREATE INDEX IF NOT EXISTS step_hash ON step (doc, hash) WHERE hash IS NOT NULL"
    "CREATE INDEX IF NOT EXISTS step_time ON step (time)"
    "CREATE TABLE IF NOT EXISTS text (hash TEXT PRIMARY KEY, body) WITHOUT ROWID"
    "CREATE TABLE IF NOT EXISTS stat (time INTEGER, data TEXT)")
  "What makes a new database, and what each connection sets.")

(defun strata-store-open (type &optional directory)
  "Open the store TYPE (`sqlite' or `files') in DIRECTORY."
  (let* ((directory (file-name-as-directory
                     (expand-file-name (or directory strata-directory))))
         (store (strata-store--make :type type :directory directory)))
    (with-file-modes #o700
      (make-directory (expand-file-name "texts" directory) t))
    (when (eq type 'sqlite)
      (strata-store--private
        (let ((db (sqlite-open (expand-file-name "strata.sqlite" directory))))
          (sqlite-execute db "PRAGMA busy_timeout=20")
          (dolist (line strata-store--schema)
            (if (string-prefix-p "PRAGMA" line) (sqlite-select db line)
              (sqlite-execute db line)))
          (setf (strata-store-handle store) db))))
    store))

(defun strata-store-close (store)
  "Write what STORE still holds and close it."
  (strata-store-flush store t)
  (when (and (eq (strata-store-type store) 'sqlite) (strata-store-handle store))
    (sqlite-close (strata-store-handle store))
    (setf (strata-store-handle store) nil)))

(defcustom strata-store-log-size 4000000
  "The database's log is moved into it when it is longer than this, in bytes."
  :type 'natnum)

(defun strata-store-tidy (store)
  "Have another process move STORE's log into the database when it is long."
  (let* ((file (expand-file-name "strata.sqlite" (strata-store-directory store)))
         (log (file-attribute-size (file-attributes (concat file "-wal")))))
    (when (and (eq (strata-store-type store) 'sqlite) log
               (> log strata-store-log-size)
               (not (process-live-p (strata-store-tidying store))))
      (setf (strata-store-tidying store)
            (make-process
             :name "strata-tidy" :noquery t :buffer nil :connection-type 'pipe
             :command
             (list (expand-file-name invocation-name invocation-directory)
                   "-Q" "--batch" "--eval"
                   (format "%S"
                           `(let ((db (sqlite-open ,file)))
                              (sqlite-execute db "PRAGMA busy_timeout=2000")
                              ;; The long part first, which stops no writer.
                              (sqlite-select db "PRAGMA wal_checkpoint(PASSIVE)")
                              (sqlite-select db "PRAGMA wal_checkpoint(TRUNCATE)")
                              (sqlite-close db)))))))))

;;;; Writing

(defconst strata-store--odd (string ?\[ #x110000 ?- #x3fffff ?\])
  "Matches characters UTF-8 has no form for: raw bytes and Emacs's own.")

(defun strata-store--value (text)
  "TEXT as the database takes it: what UTF-8 can't hold as bytes."
  (if (and text (let ((case-fold-search nil)) (string-match-p strata-store--odd text)))
      (propertize (encode-coding-string text 'utf-8-emacs-unix) 'coding-system 'binary)
    text))

(defun strata-store--text (value)
  "The text of a database VALUE."
  (if (and (stringp value) (not (multibyte-string-p value)))
      (decode-coding-string value 'utf-8-emacs-unix)
    value))

(defun strata-store--print (object)
  "OBJECT on one line, to be read again as it is."
  (let ((print-escape-newlines t) (print-escape-control-characters t)
        (print-length nil) (print-level nil) (print-circle nil)
        (print-escape-nonascii nil) (print-escape-multibyte nil)
        (print-quoted t) (print-symbols-bare t) (print-integers-as-characters nil)
        (float-output-format nil))
    (prin1-to-string object)))

(defun strata-store--day (time)
  "The name of the file for TIME, in milliseconds."
  (format-time-string "%Y-%m-%d.eld" (/ time 1000)))

(defun strata-store--append (store name text)
  "Append TEXT to STORE's file NAME."
  (let ((coding-system-for-write 'utf-8-emacs-unix)
        (write-region-inhibit-fsync t)
        (write-region-annotate-functions nil)
        (write-region-post-annotation-function nil))
    (strata-store--private
      (write-region text nil (expand-file-name name (strata-store-directory store))
                    'append 'silent))))

(defun strata-store--write (store entry)
  "Write ENTRY to STORE, or signal an error.
ENTRY is (step . PLIST), (doc ID NAME FILE MODE TIME), (who ID PLIST),
\(text HASH BODY) or (stat TIME PLIST)."
  (pcase (strata-store-type store)
    ('sqlite
     (let ((db (strata-store-handle store)))
       (pcase entry
         (`(step . ,step)
          (sqlite-execute
           db "INSERT OR REPLACE INTO step VALUES (?,?,?,?,?,?,?,?,?,?)"
           (list (plist-get step :doc) (plist-get step :seq) (plist-get step :time)
                 (symbol-name (plist-get step :kind)) (plist-get step :pos)
                 (strata-store--value (plist-get step :del))
                 (strata-store--value (plist-get step :ins))
                 (plist-get step :who) (plist-get step :hash) (plist-get step :ref))))
         (`(doc . ,values)
          (sqlite-execute db "INSERT OR REPLACE INTO doc VALUES (?,?,?,?,?)" values))
         (`(who ,id ,data)
          (sqlite-execute db "INSERT OR IGNORE INTO who VALUES (?,?)"
                          (list id (strata-store--print data))))
         (`(text ,hash ,body)
          (sqlite-execute db "INSERT OR IGNORE INTO text VALUES (?,?)"
                          (list hash (strata-store--value body))))
         (`(stat ,time ,data)
          (sqlite-execute db "INSERT INTO stat VALUES (?,?)"
                          (list time (strata-store--print data)))))))
    ('files
     (pcase entry
       (`(text ,hash ,body)
        (let ((name (concat "texts/" hash)))
          (unless (file-exists-p (expand-file-name name (strata-store-directory store)))
            (strata-store--append store name body))))
       (_
        (strata-store--append
         store (strata-store--day (pcase entry
                                    (`(step . ,step) (plist-get step :time))
                                    (`(stat ,time ,_) time)
                                    (_ (truncate (* 1000 (float-time))))))
         ;; The line break comes first: a line cut off by a full disk or a
         ;; power cut then spoils itself only, not the next one.
         (concat "\n" (strata-store--print entry))))))))

(defun strata-store-flush (store &optional now)
  "Write what STORE holds in memory, unless it was tried just before.
With NOW non-nil try in any case.  Non-nil when nothing is left."
  (when (and (strata-store-queue store)
             (or now (> (float-time) (strata-store-retry store))))
    (let ((entries (nreverse (strata-store-queue store))))
      (setf (strata-store-queue store) nil)
      (condition-case err
          (while entries
            (strata-store--write store (car entries))
            (pop entries))
        (error (setf (strata-store-queue store) (nreverse entries))
               (strata-store--fail store err)))
      (unless (strata-store-queue store)
        (setf (strata-store-error store) nil (strata-store-said store) nil))))
  (null (strata-store-queue store)))

(defun strata-store--fail (store err)
  "Note that writing to STORE failed with ERR; tell when it goes on failing.
Once is nothing: the database is locked for a moment while it is tidied,
on a busy computer for some seconds."
  (unless (strata-store-error store) (setf (strata-store-since store) (float-time)))
  (when (and (strata-store-error store) (not (strata-store-said store))
             (not (and (process-live-p (strata-store-tidying store))
                       (< (- (float-time) (strata-store-since store)) 60))))
    (setf (strata-store-said store) t)
    (funcall strata-store-error-function store err))
  (setf (strata-store-error store) err
        (strata-store-retry store) (+ (float-time) (if (strata-store-said store) 5 0.5))))

(defun strata-store-put (store entry)
  "Write ENTRY to STORE; what can't be written is kept and tried again."
  (let ((began (float-time)))
    (if (or (not (strata-store-flush store))
            (> (strata-store-retry store) began)) ; it failed or is held up
        (push entry (strata-store-queue store))
      (condition-case err
          (strata-store--write store entry)
        (error
         (push entry (strata-store-queue store))
         (strata-store--fail store err))))
    (cl-incf (strata-store-writes store))
    (cl-incf (strata-store-spent store) (- (float-time) began))))

;;;; Reading

(defun strata-store--lines (store fn)
  "Call FN with each entry in STORE's files, oldest first.
A line that can't be read is given as (broken FILE LINE)."
  (dolist (file (directory-files (strata-store-directory store) t "\\`[-0-9]+\\.eld\\'"))
    (with-temp-buffer
      (let ((coding-system-for-read 'utf-8-emacs-unix))
        (insert-file-contents file))
      (while (not (eobp))
        (unless (eolp)
          (funcall fn (condition-case nil (read (buffer-substring (point) (line-end-position)))
                        (error (list 'broken file (line-number-at-pos))))))
        (forward-line 1)))))

(defun strata-store-load (store)
  "All of STORE: a plist of :docs, :who, :steps (tables), :stats and :broken.
:steps has a vector of steps for each document, in order."
  (let ((docs (make-hash-table)) (who (make-hash-table))
        (steps (make-hash-table)) stats (broken 0))
    (pcase (strata-store-type store)
      ('sqlite
       (let ((db (strata-store-handle store)))
         (dolist (row (sqlite-select db "SELECT id, name, file, mode, time FROM doc"))
           (puthash (car row) (cdr row) docs))
         (dolist (row (sqlite-select db "SELECT id, data FROM who"))
           (puthash (car row) (car (read-from-string (cadr row))) who))
         (dolist (row (sqlite-select db "SELECT time, data FROM stat ORDER BY time"))
           (push (cons (car row) (car (read-from-string (cadr row)))) stats))
         (dolist (row (sqlite-select db "SELECT * FROM step ORDER BY doc, seq DESC"))
           (push (strata-store--step row) (gethash (car row) steps)))))
      ('files
       (strata-store--lines
        store (lambda (entry)
                (pcase entry
                  (`(step . ,step) (push step (gethash (plist-get step :doc) steps)))
                  (`(doc ,id . ,rest) (puthash id rest docs))
                  (`(who ,id ,data) (puthash id data who))
                  (`(stat ,time ,data) (push (cons time data) stats))
                  (_ (cl-incf broken)))))
       (maphash (lambda (doc list)
                  (puthash doc (sort (nreverse list)
                                     (lambda (a b) (< (plist-get a :seq) (plist-get b :seq))))
                           steps))
                steps)))
    (maphash (lambda (doc list) (puthash doc (vconcat list) steps)) steps)
    (list :docs docs :who who :steps steps :stats (nreverse stats) :broken broken)))

(defun strata-store--step (row)
  "The step in ROW, all columns of the table in order."
  (cl-destructuring-bind (doc seq time kind pos del ins who hash ref) row
    (list :doc doc :seq seq :time time :kind (intern kind) :pos pos
          :del (strata-store--text del) :ins (strata-store--text ins)
          :who who :hash hash :ref ref)))

(defun strata-store-steps (store doc from &optional to)
  "The steps of DOC in STORE from number FROM to TO, in order."
  (mapcar #'strata-store--step
          (sqlite-select (strata-store-handle store)
                         "SELECT * FROM step WHERE doc = ? AND seq BETWEEN ? AND ? ORDER BY seq"
                         (list doc from (or to most-positive-fixnum)))))

(defun strata-store-outline (store doc most &optional before)
  "The newest MOST steps in STORE, of DOC or if nil of all, oldest first.
BEFORE is where to begin: a step's number, or if DOC is nil a time.
Each is (DOC SEQ TIME KIND WHO DELETED INSERTED TEXT): two lengths and the
beginning of the text."
  (nreverse
   (mapcar (lambda (row)
             (setf (nth 3 row) (intern (nth 3 row)))
             (setf (nth 7 row) (strata-store--text (nth 7 row)))
             row)
           (apply #'sqlite-select (strata-store-handle store)
                  (concat "SELECT doc, seq, time, kind, who, coalesce(length(del), 0), coalesce(length(ins), 0), "
                          "substr(CASE WHEN length(ins) > 0 THEN ins ELSE del END, 1, 160) FROM step "
                          (if doc "WHERE doc = ? AND seq < ? ORDER BY seq DESC LIMIT ?"
                            "WHERE time < ? ORDER BY time DESC, seq DESC LIMIT ?"))
                  (list (append (and doc (list doc)) (list (or before most-positive-fixnum) most)))))))

(defun strata-store-by (store doc numbers)
  "The edits of DOC in STORE by the authors NUMBERS: a list of (SEQ NUMBER)."
  (sqlite-select (strata-store-handle store)
                 (format "SELECT seq, who FROM step WHERE doc = ? AND ins IS NOT NULL AND who IN (%s)"
                         (mapconcat #'number-to-string numbers ","))
                 (list doc)))

(defun strata-store-authors (store doc from to)
  "Who made the edits of DOC in STORE after step FROM up to TO: (NUMBER COUNT)."
  (sqlite-select (strata-store-handle store)
                 "SELECT who, count(*) FROM step WHERE doc = ? AND seq > ? AND seq <= ? AND ins IS NOT NULL GROUP BY who"
                 (list doc from to)))

(defun strata-store-moves (store doc most &optional before)
  "The newest MOST edits of DOC in STORE, oldest first, without their text.
With BEFORE only those before the step of that number.
Each is (SEQ POS DELETED INSERTED), the last two lengths."
  (nreverse (sqlite-select (strata-store-handle store)
                           "SELECT seq, pos, length(del), length(ins) FROM step WHERE doc = ? AND seq < ? AND ins IS NOT NULL ORDER BY seq DESC LIMIT ?"
                           (list doc (or before most-positive-fixnum) most))))

(defun strata-store-step-before (store doc time)
  "The number of the last step of DOC in STORE before TIME, or 0."
  (or (caar (sqlite-select (strata-store-handle store)
                           "SELECT max(seq) FROM step WHERE doc = ? AND time < ?" (list doc time)))
      0))

(defun strata-store-who (store)
  "The authors in STORE: a table of number to plist."
  (let ((table (make-hash-table)))
    (dolist (row (sqlite-select (strata-store-handle store) "SELECT id, data FROM who") table)
      (puthash (car row) (car (read-from-string (cadr row))) table))))

(defun strata-store-doc (store doc)
  "What STORE knows of DOC: (NAME FILE MODE TIME)."
  (car (sqlite-select (strata-store-handle store)
                      "SELECT name, file, mode, time FROM doc WHERE id = ?" (list doc))))

(defun strata-store-barrier (store doc seq)
  "The last step of DOC in STORE up to SEQ that gives the whole text."
  (when-let* ((row (car (sqlite-select
                         (strata-store-handle store)
                         "SELECT * FROM step WHERE doc = ? AND seq <= ? AND kind IN ('base', 'goto') ORDER BY seq DESC LIMIT 1"
                         (list doc seq)))))
    (strata-store--step row)))

(defun strata-store-body (store hash)
  "The text STORE keeps under HASH, or nil."
  (pcase (strata-store-type store)
    ('sqlite (strata-store--text
              (caar (sqlite-select (strata-store-handle store)
                                   "SELECT body FROM text WHERE hash = ?" (list hash)))))
    ('files (let ((file (expand-file-name (concat "texts/" hash)
                                          (strata-store-directory store))))
              (when (file-exists-p file)
                (with-temp-buffer
                  (let ((coding-system-for-read 'utf-8-emacs-unix))
                    (insert-file-contents file))
                  (buffer-string)))))))

(defun strata-store-find (store file hash)
  "What STORE knows of FILE: (DOC LAST-SEQ . SEQ), or nil.
SEQ is the newest step after which the text had HASH, or nil."
  (when-let* ((db (and (eq (strata-store-type store) 'sqlite) (strata-store-handle store)))
              (doc (caar (sqlite-select
                          db "SELECT id FROM doc WHERE file = ? ORDER BY time DESC LIMIT 1"
                          (list file)))))
    (cons doc
          (cons (or (caar (sqlite-select db "SELECT max(seq) FROM step WHERE doc = ?" (list doc))) 0)
                (caar (sqlite-select
                       db "SELECT seq FROM step WHERE doc = ? AND hash = ? ORDER BY seq DESC LIMIT 1"
                       (list doc hash)))))))

(defun strata-store-texts (store file)
  "The whole texts STORE has of FILE, newest first: (SECONDS . HASH)…"
  (when-let* ((db (and (eq (strata-store-type store) 'sqlite) (strata-store-handle store))))
    (let (seen list)
      (dolist (row (sqlite-select
                    db "SELECT step.time, step.hash FROM step JOIN doc ON doc.id = step.doc WHERE doc.file = ? AND step.hash IS NOT NULL ORDER BY step.time DESC, step.seq DESC"
                    (list file)))
        (unless (member (cadr row) seen)
          (push (cadr row) seen)
          (push (cons (/ (car row) 1000.0) (cadr row)) list)))
      (nreverse list))))

(defun strata-store-files (store directory)
  "The files right in DIRECTORY that STORE has documents of."
  (when-let* ((db (and (eq (strata-store-type store) 'sqlite) (strata-store-handle store))))
    (seq-filter (lambda (file) (equal (file-name-directory file) directory))
                (mapcar #'car (sqlite-select
                               db "SELECT DISTINCT file FROM doc WHERE substr(file, 1, ?) = ?"
                               (list (length directory) directory))))))

(provide 'strata-store)
;;; strata-store.el ends here
