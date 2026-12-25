;;; strata-record.el --- Record every edit with its author -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; `strata-record-mode' writes down every change of every document as it
;; happens: where, what went, what came, when, and who did it.
;;
;; How it knows that nothing is missing: each edited document has a mirror, a
;; hidden buffer to which only the recorded steps are applied.  It gives the
;; text a change took away.  A change that ran no hooks shows in the buffer's
;; modification count; comparing with the mirror then tells what it was, and
;; it is entered as a `gap'.  At each save the two are compared whole.
;;
;; Who did it, the first of these that applies:
;;   - what `strata-author-functions' say (the agents, see +strata.el);
;;   - the file was read again: `disk';
;;   - a command the user gave is running: `user';
;;   - else `unknown', with the name of the timer or process that ran.
;;   - of these, what `strata-program-authors' know by the function's name.
;; Nothing is guessed: `unknown' is written as that.
;;
;; It never stands in the way: an error in here is counted and noted
;; (`strata-record-errors'), the edit goes on.  Turning the mode off ends it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata-store)

(defcustom strata-author-functions nil
  "Functions that say who is changing the buffer, asked in order.
Each is called without arguments and returns nil or a plist: :author (a
symbol such as `agent'), and what else is known, as strings or numbers,
such as :id, :name, :model, :version, :session, :call and :command.
Beside `agent', `program' is known: a package that writes by itself."
  :type 'hook
  :group 'strata)

(defcustom strata-program-authors nil
  "Whose work it is when a program changes a buffer by itself.
A list of (REGEXP . AUTHOR).  When no command of the user explains a
change, the functions running are looked at from the innermost on; the
first whose name matches REGEXP gives AUTHOR, a plist as in
`strata-author-functions', or a function that returns one."
  :type '(alist :key-type regexp :value-type (choice plist function))
  :group 'strata)

(defcustom strata-file-authors nil
  "Who writes in a file when nothing else tells: a list of (REGEXP . AUTHOR).
REGEXP is matched with the file's name; AUTHOR is as in
`strata-program-authors'."
  :type '(alist :key-type regexp :value-type (choice plist function))
  :group 'strata)

(defcustom strata-exclude-modes
  '(special-mode comint-mode compilation-mode term-mode eshell-mode vterm-mode
    eat-mode ghostel-mode image-mode archive-mode tar-mode)
  "Buffers in these modes, or modes derived from them, are not recorded."
  :type '(repeat symbol)
  :group 'strata)

(defcustom strata-exclude-files
  (rx (or (seq "/" (or ".authinfo" ".netrc" ".env" ".envrc" ".pgpass" "id_rsa"
                       "id_ed25519" ".credentials.json" "credentials" "secrets")
               (? "." (* (not "/"))) eos)
          (seq "." (or "gpg" "age" "pem" "key" "kdbx" "asc") eos)
          "/.ssh/" "/.gnupg/" "/.password-store/" "/.local/state/strata/" "/.git/"))
  "Files whose name matches this are not recorded: they hold secrets."
  :type 'regexp
  :group 'strata)

(defvar strata-record-errors nil "The last errors of the recorder, newest first.")

(cl-defstruct (strata-doc (:constructor strata-doc--make) (:copier nil))
  "A document being recorded."
  id (seq 0) buffer mirror
  tick                                  ; the buffer's count after the last step
  file name mode)

(defvar strata--docs (make-hash-table :test 'eq :weakness 'key)
  "Buffer to its `strata-doc', or to (no MODE . FILE) when left out.")

(defvar strata-note nil
  "What to add to the author of what is done now, a plist.
Taking back notes with :takes which steps it took back.")

(defvar strata-record-mode)
(defvar strata--open nil "The open stores.")
(defvar strata--who-known (make-hash-table :test 'equal) "Author plist to its number.")
(defvar strata--stat nil "Numbers since they were last written, see `strata--count'.")
(defvar strata--times (make-vector 24 0)
  "How many steps took up to 1, 2, 4 … microseconds.")
(defvar strata--timer nil)
(defvar strata--busy nil "Non-nil while the recorder works.")

(defun strata--count (what &optional n)
  "Add N, or one, to the number WHAT."
  (setq strata--stat (plist-put strata--stat what
                                (+ (or (plist-get strata--stat what) 0) (or n 1)))))

(defun strata--now () "Milliseconds since 1970." (truncate (* 1000 (float-time))))

(defun strata--failed (where err)
  "Note that ERR happened in WHERE.
An error in here would reach the edit, so none leaves."
  (ignore-errors
    (push (list (format-time-string "%F %T") where (error-message-string err))
          strata-record-errors)
    (when (nthcdr 20 strata-record-errors)
      (setcdr (nthcdr 19 strata-record-errors) nil))
    (strata--count :errors)))

(defmacro strata--safely (where &rest body)
  "Run BODY so that nothing of it is noticed in the buffer; errors are noted.
WHERE says which part it is."
  (declare (indent 1) (debug t))
  `(unless strata--busy
     (let ((strata--busy t) (inhibit-quit t) (deactivate-mark nil)
           (case-fold-search nil) (inhibit-read-only t)
           (inhibit-modification-hooks t))
       (condition-case err
           (save-match-data ,@body)
         (error (strata--failed ,where err) nil)))))

;;;; Hooks that were dropped

;; When one function of `before-change-functions' or `after-change-functions'
;; ends by an error, a quit or a throw, Emacs empties the whole variable, the
;; buffer's own list if it has one, else everybody's (`reset_var_on_error' in
;; insdel.c; no variable watcher is told).  From then on nobody hears of
;; changes: here they were found later, as gaps without an author, for an
;; hour and a half (2026-12-25).  A function need not be faulty for that:
;; `while-no-input' throws as soon as a key arrives, also out of a hook that
;; runs because a temporary buffer is written to.  Code of that kind should
;; bind `inhibit-modification-hooks'.  So the lists are remembered at every edit
;; and looked at where it costs nothing.

(defvar strata-hooks-dropped-functions nil
  "Called when Emacs dropped the functions told of changes.
With the variable, the buffer whose own list it was or nil, and the list as
it was.  The recorder's own are back already.")

(defvar strata-hooks-dropped nil
  "What `strata--mend-hooks' found, newest first.
Each is (TIME VARIABLE BUFFER-NAME COMMAND FUNCTIONS).")

(defconst strata--hooks '((before-change-functions . strata--before)
                          (after-change-functions . strata--after))
  "The variables Emacs may empty, and what is to be in them.")

(defvar strata--hooks-seen (list nil nil) "The lists of all buffers, as last seen whole.")
(defvar-local strata--hooks-seen-here nil "This buffer's own lists, as last seen whole.")

(defun strata--see-hooks ()
  "Remember the lists as they are: called by one of their functions."
  (let ((before (default-toplevel-value 'before-change-functions))
        (after (default-toplevel-value 'after-change-functions)))
    (when (memq #'strata--before before) (setcar strata--hooks-seen before))
    (when (memq #'strata--after after) (setcar (cdr strata--hooks-seen) after)))
  (unless (and (eq (car strata--hooks-seen-here) before-change-functions)
               (eq (cadr strata--hooks-seen-here) after-change-functions))
    (setq strata--hooks-seen-here (list before-change-functions after-change-functions))))

(defun strata--dropped (variable buffer functions)
  "Note that VARIABLE was emptied, BUFFER's own or everybody's.
FUNCTIONS were in it."
  (strata--count :dropped)
  (push (list (format-time-string "%F %T") variable (and buffer (buffer-name buffer))
              (or this-command last-command) functions)
        strata-hooks-dropped)
  (when (nthcdr 20 strata-hooks-dropped)
    (setcdr (nthcdr 19 strata-hooks-dropped) nil))
  (run-hook-with-args 'strata-hooks-dropped-functions variable buffer functions))

(defun strata--mend-hooks (&optional here)
  "Put the recorder back where Emacs dropped it.
With HERE look at this buffer's own lists as well.  They may be bound to
nil for a while on purpose, which can't be told from dropped: so only
between commands."
  (condition-case err
      (cl-loop
       for (variable . function) in strata--hooks for i from 0 do
       (let ((value (default-toplevel-value variable)))
         (unless (memq function value)
           ;; Before the others, as in `strata-record-mode'.
           (set-default-toplevel-value variable (cons function value))
           (strata--dropped variable nil (nth i strata--hooks-seen))))
       (when (and here (local-variable-p variable) (null (symbol-value variable))
                  (nth i strata--hooks-seen-here))
         (kill-local-variable variable)
         (strata--dropped variable (current-buffer) (nth i strata--hooks-seen-here))))
    (error (strata--failed 'hooks err))))

(defun strata--mend-hooks-here ()
  "`strata--mend-hooks' between two commands."
  (strata--mend-hooks t))

;;;; Which buffers

(defun strata--left-out-p (buffer)
  "Non-nil if BUFFER, the current one, is not a document."
  (or (minibufferp buffer)
      (eq ?\s (aref (buffer-name buffer) 0))
      (derived-mode-p strata-exclude-modes)
      (get-buffer-process buffer)
      (if buffer-file-name
          (string-match-p strata-exclude-files buffer-file-name)
        buffer-read-only)))

(defun strata--doc (buffer)
  "The document of BUFFER, the current one; nil if there is none yet.
`no' if it is to have none."
  (let ((known (gethash buffer strata--docs)))
    (cond ((strata-doc-p known) known)
          ((and known (eq (cadr known) major-mode) (equal (cddr known) buffer-file-name)) 'no)
          ((strata--left-out-p buffer)
           ;; Remembered, for the buffers text streams into.
           (puthash buffer (cons 'no (cons major-mode buffer-file-name)) strata--docs)
           'no))))

;;;; Who

(defun strata--frames ()
  "Who runs the code that changes the buffer, told from the calls under way.
From the innermost call outwards, the first that settles it."
  (let ((last "a function without a name") found)
    (catch 'found
      (mapbacktrace
       (lambda (_evald fn _args _flags)
         (cond
          ((not (symbolp fn)))
          ((memq fn '(command-execute call-interactively funcall-interactively))
           (setq found '(:author user))
           (throw 'found nil))
          ((memq fn '(insert-file-contents revert-buffer))
           (setq found '(:author disk))
           (throw 'found nil))
          ((eq fn 'timer-event-handler)
           (setq found (list :author 'unknown :from (format "timer %s" last)))
           (throw 'found nil))
          ((memq fn '(sit-for sleep-for accept-process-output read-event read-char
                              read-key read-key-sequence recursive-edit))
           (setq found (list :author 'unknown :from (format "%s in %s" last fn)))
           (throw 'found nil))
          ((not (memq fn '(apply funcall))) (setq last fn))))
       #'strata--frames))
    (or found
        ;; No command, no timer: a hook around a command, or a process.
        (if this-command (list :author 'user :from (format "%s" last))
          (list :author 'unknown :from (format "%s" last))))))

(defun strata--program ()
  "The author `strata-program-authors' give for the functions running, or nil."
  (when strata-program-authors
    (catch 'found
      (mapbacktrace
       (lambda (_evald fn _args _flags)
         (when (and fn (symbolp fn))
           (when-let* ((entry (cl-assoc-if (lambda (regexp)
                                             (string-match-p regexp (symbol-name fn)))
                                           strata-program-authors)))
             (throw 'found (strata--author-of entry))))))
      nil)))

(defun strata--author-of (entry)
  "The author ENTRY, a (REGEXP . AUTHOR), stands for."
  (if (functionp (cdr entry)) (funcall (cdr entry)) (cdr entry)))

(defun strata--file-author ()
  "The author `strata-file-authors' give for this buffer's file, or nil."
  (when-let* ((file (and strata-file-authors buffer-file-name))
              (entry (cl-assoc-if (lambda (regexp) (string-match-p regexp file)) strata-file-authors)))
    (strata--author-of entry)))

(defun strata--author ()
  "Who is changing the buffer: a plist."
  (or (run-hook-with-args-until-success 'strata-author-functions)
      (let ((who (strata--frames)))
        (when (eq (plist-get who :author) 'unknown)
          (setq who (or (strata--program) (strata--file-author) who)))
        (cond ((and this-command (symbolp this-command) (eq (plist-get who :author) 'user))
               (append who (list :command (symbol-name this-command))))
              ((eq (plist-get who :author) 'disk) (append who (ignore-errors (strata--git-did))))
              (t who)))))

(defun strata--git-directory (file)
  "The directory git keeps for the working tree FILE is in, or nil."
  (when-let* ((root (locate-dominating-file file ".git")) (git (expand-file-name ".git" root)))
    (if (file-directory-p git) git
      ;; A worktree or a submodule: a file that names the directory.
      (with-temp-buffer
        (insert-file-contents git)
        (and (looking-at "gitdir: \\(.+\\)") (expand-file-name (match-string 1) root))))))

(defun strata--git-did ()
  "What git did to this buffer's file, if it was git that wrote it: a plist.
Git's log of where it moved names the moment and the command.  A commit is
none of them: that writes no file."
  (when-let* ((file (and buffer-file-name (not (file-remote-p buffer-file-name)) (buffer-file-name)))
              (written (file-attribute-modification-time (file-attributes file)))
              (log (when-let* ((git (strata--git-directory file))) (expand-file-name "logs/HEAD" git)))
              (size (file-attribute-size (file-attributes log))))
    (with-temp-buffer
      (insert-file-contents log nil (max 0 (- size 2000)) size)
      (goto-char (point-max))
      (forward-line -1)
      (when (looking-at "[0-9a-f]+ \\([0-9a-f]+\\) .*> \\([0-9]+\\) [-+0-9]+\t\\([a-z-]+\\)")
        (let ((commit (match-string 1)) (time (string-to-number (match-string 2))) (command (match-string 3)))
          (and (member command '("checkout" "pull" "merge" "rebase" "reset" "cherry-pick" "revert" "am" "clone"))
               (<= (abs (- (float-time written) time)) 3)
               (list :name (concat "git " command) :commit commit)))))))

(defun strata--signed ()
  "Who is changing the buffer, with `strata-note'."
  (append (strata--author) strata-note))

(defun strata--who (author)
  "The number of AUTHOR's record; it is written when it is new."
  (or (gethash author strata--who-known)
      (let ((id (string-to-number (substring (sha1 (strata-store--print author)) 0 13) 16)))
        (strata--put (list 'who id author))
        (puthash author id strata--who-known))))

;;;; Writing steps

(defsubst strata--same-end (most same-p)
  "How many characters at the end are the same, of MOST at most.
SAME-P says of (FROM TO), counted from the end, whether they are.  Each
piece is compared once, then the first that differs is halved."
  (let ((low 0) (piece 256) high)
    (while (and (< low most)
                (not high))
      (let ((next (min most (+ low piece))))
        (if (funcall same-p low next) (setq low next piece (* 2 piece))
          (setq high (1- next)))))
    (while (and high (< low high))
      (let ((middle (/ (+ low high 1) 2)))
        (if (funcall same-p low middle) (setq low middle)
          (setq high (1- middle)))))
    low))

(defun strata--put (entry)
  "Give ENTRY to every open store."
  (dolist (store strata--open) (strata-store-put store entry)))

(defun strata--step (doc kind author &rest rest)
  "Write a step of KIND by AUTHOR for DOC; REST is what else it holds."
  (strata--put (cons 'step (append (list :doc (strata-doc-id doc)
                                         :seq (cl-incf (strata-doc-seq doc))
                                         :time (strata--now) :kind kind
                                         :who (strata--who author))
                                   rest)))
  (strata--count kind)
  (when (eq (plist-get author :author) 'unknown) (strata--count :unknown)))

(defun strata--describe (doc)
  "Write down DOC's name, file and mode when they are new."
  (let ((name (buffer-name)) (file (or buffer-file-truename buffer-file-name))
        (mode (symbol-name major-mode)))
    (setq file (and file (expand-file-name file)))
    (unless (and (equal name (strata-doc-name doc)) (equal file (strata-doc-file doc))
                 (equal mode (strata-doc-mode doc)))
      (setf (strata-doc-name doc) name (strata-doc-file doc) file (strata-doc-mode doc) mode)
      (strata--put (list 'doc (strata-doc-id doc) name file mode (strata--now))))))

(defvar strata--last-id 0)

(defun strata--base (doc author)
  "Begin DOC's record with the text there is now, by AUTHOR.
A text the record knows for this file is gone back to instead."
  (let* ((hash (buffer-hash))
         (file (and buffer-file-name (expand-file-name (or buffer-file-truename buffer-file-name))))
         (known (and file (not (strata-doc-id doc))
                     (cl-some (lambda (store) (strata-store-find store file hash)) strata--open))))
    (unless (strata-doc-id doc)
      (setf (strata-doc-id doc)
            (or (car known) (setq strata--last-id (max (1+ strata--last-id) (strata--now)))))
      (when known (setf (strata-doc-seq doc) (cadr known))))
    (strata--describe doc)
    (cond ((and known (eql (cddr known) (cadr known)))) ; where it was left
          ((cddr known) (strata--step doc 'goto author :hash hash :ref (cddr known)))
          (t (strata--put (list 'text hash (save-restriction
                                             (widen)
                                             (buffer-substring-no-properties 1 (point-max)))))
             (strata--step doc 'base author :hash hash
                           :pos (if enable-multibyte-characters 1 0))))
    (strata--mirror doc)))

(defun strata--mirror (doc)
  "Make DOC's mirror anew from the buffer."
  (let ((buffer (current-buffer)) (multibyte enable-multibyte-characters)
        (mirror (strata-doc-mirror doc)))
    (unless (buffer-live-p mirror)
      (setq mirror (generate-new-buffer " *strata*" t))
      (setf (strata-doc-mirror doc) mirror))
    (save-restriction
      (widen)
      (with-current-buffer mirror
        (buffer-disable-undo)
        (erase-buffer)
        (set-buffer-multibyte multibyte)
        (insert-buffer-substring-no-properties buffer)))
    (setf (strata-doc-tick doc) (buffer-chars-modified-tick))))

(defun strata--replace (doc kind author pos del ins)
  "Enter that DOC had DEL at POS and now has INS, and do so in the mirror."
  (with-current-buffer (strata-doc-mirror doc)
    (goto-char pos)
    (unless (string-empty-p del) (delete-region pos (+ pos (length del))))
    (unless (string-empty-p ins) (insert ins)))
  ;; What both have in common at the ends is no change: a line sorted, a
  ;; paragraph filled or a file read again names much more than it changes.
  (let ((same (compare-strings del nil nil ins nil nil)))
    (unless (eq same t)
      (let* ((start (1- (abs same)))
             (old (length del)) (new (length ins))
             (low (strata--same-end
                   (- (min old new) start)
                   (lambda (from to)
                     (eq t (compare-strings del (- old to) (- old from)
                                            ins (- new to) (- new from)))))))
        (strata--step doc kind author :pos (+ pos start)
                      :del (substring del start (- (length del) low))
                      :ins (substring ins start (- (length ins) low)))))))

(defun strata--compare (doc kind author)
  "Enter what DOC's buffer and mirror differ in as KIND by AUTHOR.
Non-nil if they differed."
  (save-restriction
    (widen)
    (let* ((buffer (current-buffer)) (mirror (strata-doc-mirror doc))
           (size (buffer-size)) (old (buffer-size mirror))
           (case-fold-search nil))      ; it would call a and A the same
      (cond
       ((not (eq enable-multibyte-characters
                 (buffer-local-value 'enable-multibyte-characters mirror)))
        (strata--base doc author) t)
       (t
        (let ((same (compare-buffer-substrings buffer 1 (1+ size) mirror 1 (1+ old))))
          (unless (zerop same)
            (let* ((start (1- (abs same)))
                   (low (strata--same-end
                         (- (min size old) start)
                         (lambda (from to)
                           (zerop (compare-buffer-substrings
                                   buffer (- (1+ size) to) (- (1+ size) from)
                                   mirror (- (1+ old) to) (- (1+ old) from)))))))
              (strata--replace
               doc kind author (1+ start)
               (with-current-buffer mirror
                 (buffer-substring-no-properties (1+ start) (- (1+ old) low)))
               (buffer-substring-no-properties (1+ start) (- (1+ size) low)))
              t))))))))

(defun strata--catch-up (doc)
  "Enter what happened to DOC without the hooks."
  (let ((tick (buffer-chars-modified-tick)))
    (cond ((not (buffer-live-p (strata-doc-mirror doc)))
           (strata--base doc '(:author unknown :from "the mirror was gone")))
          ((/= tick (strata-doc-tick doc))
           (strata--compare doc 'gap (list :author 'unknown
                                           :from (format "before %s" this-command)))
           (setf (strata-doc-tick doc) tick)))))

;;;; The hooks

(defvar strata--began nil
  "How long `strata--before' took for the change under way, in seconds.
What an edit cost is this and what `strata--after' takes: strata's own
time.  From before to after there is also the change itself and every
other function on the two hooks; counted so, one slow command of another
package stood here as 2.5 s for an edit.")

(defun strata--before (_beg _end)
  "Know the text before a change."
  (let ((from (float-time)))
    (strata--before-1)
    (setq strata--began (- (float-time) from))))

(defun strata--before-1 ()
  "What `strata--before' does."
  (strata--safely 'before
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (let ((doc (strata--doc (current-buffer))))
        (cond
         ((eq doc 'no))
         (doc (strata--catch-up doc))
         (t
          (let* ((author (strata--author)) (who (plist-get author :author)))
            ;; A file being visited, and text that programs put in a buffer
            ;; of their own, begin no document.
            (unless (or (and (eq who 'disk) (zerop (buffer-size)))
                        (and (not buffer-file-name) (memq who '(unknown disk))))
              (let ((doc (strata-doc--make :buffer (current-buffer))))
                (strata--base doc (if buffer-file-name '(:author disk) author))
                (puthash (current-buffer) doc strata--docs))))))))))

(defun strata--after (beg end length)
  "Enter the change that left BEG to END where LENGTH characters were."
  (strata--safely 'after
    (strata--after-1 beg end length (float-time))))

(defun strata--after-1 (beg end length from)
  "What `strata--after' does with BEG, END and LENGTH; it began at FROM."
  (progn
    (strata--see-hooks)
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (let ((doc (gethash (current-buffer) strata--docs))
            (tick (buffer-chars-modified-tick)))
        (when (and (strata-doc-p doc) (/= tick (strata-doc-tick doc)))
          (let* ((author (strata--signed))
                 (kind (cond (undo-in-progress 'undo)
                             ((eq (plist-get author :author) 'disk) 'disk)
                             (t 'edit)))
                 (mirror (strata-doc-mirror doc)))
            (if (not (and (buffer-live-p mirror)
                          (<= (+ beg length) (1+ (buffer-size mirror)))
                          (= (buffer-size)
                             (+ (buffer-size mirror) (- (- end beg) length)))))
                ;; They were told something else than what happened.
                (progn (strata--count :mended)
                       (if (buffer-live-p mirror) (strata--compare doc kind author)
                         (strata--base doc author)))
              (strata--replace
               doc kind author beg
               (with-current-buffer mirror
                 (buffer-substring-no-properties beg (+ beg length)))
               (save-restriction (widen) (buffer-substring-no-properties beg end))))
            (setf (strata-doc-tick doc) tick)
            (when strata--began
              (let ((took (+ strata--began (- (float-time) from))))
                (strata--count :spent took)
                (when (> took (or (plist-get strata--stat :worst) 0))
                  (setq strata--stat (plist-put strata--stat :worst took)))
                (cl-incf (aref strata--times
                               (min 23 (max 0 (ceiling (log (max 1.0 (* 1e6 took)) 2))))))
                (setq strata--began nil)))))))))

(defun strata-document ()
  "The document of the current buffer, begun now if it has none; nil if left out.
It is up to date with the buffer."
  (strata--safely 'document
    (with-current-buffer (or (buffer-base-buffer) (current-buffer))
      (let ((doc (strata--doc (current-buffer))))
        (cond ((or (eq doc 'no) (not strata-record-mode)) nil)
              (doc (strata--catch-up doc) doc)
              (t (let ((doc (strata-doc--make :buffer (current-buffer))))
                   (strata--base doc '(:author disk))
                   (puthash (current-buffer) doc strata--docs)
                   doc)))))))

(defun strata-record-file (file &optional author)
  "Enter the text FILE holds now into the record; non-nil if it is there.
For a file a program writes without a buffer and is about to change or to
remove: what it held can be had back from the record afterwards, see
`strata-file-texts'.  AUTHOR, a plist such as (:author user), is whose
doing the text is called; without it, who is acting now.  A file a buffer
visits is that buffer's document and is brought up to date instead."
  (when (and strata-record-mode (file-regular-p file) (file-readable-p file))
    (let* ((file (expand-file-name (file-truename file)))
           (buffer (find-buffer-visiting file)))
      (cond
       ((string-match-p strata-exclude-files file) nil)
       (buffer (with-current-buffer buffer (and (strata-document) t)))
       (t
        (strata--safely 'file
          (let ((author (or author (strata--signed)))
                (holder (generate-new-buffer (concat " " (file-name-nondirectory file)) t)))
            (unwind-protect
                (with-current-buffer holder
                  (insert-file-contents file)
                  ;; Only while the text is entered is this the file's buffer.
                  (let* ((buffer-file-name file) (buffer-file-truename file)
                         (doc (strata-doc--make :buffer holder)))
                    (unwind-protect
                        (progn (strata--base doc author)
                               (strata--step doc 'mark author :hash (buffer-hash))
                               t)
                      (when (buffer-live-p (strata-doc-mirror doc))
                        (kill-buffer (strata-doc-mirror doc))))))
              (kill-buffer holder)))))))))

(defun strata-file-texts (file)
  "The whole texts the record has of FILE, newest first: (TIME . HASH)…
TIME in seconds.  `strata-file-text' gives the text of a HASH."
  (when-let* ((store (cl-find 'sqlite strata--open :key #'strata-store-type)))
    (strata-store-flush store t)
    (strata-store-texts store (expand-file-name file))))

(defun strata-file-text (hash)
  "The text the record keeps under HASH, or nil."
  (when-let* ((store (cl-find 'sqlite strata--open :key #'strata-store-type)))
    (strata-store-body store hash)))

(defun strata-files-under (directory)
  "The files in DIRECTORY the record has texts of, also those that are gone."
  (when-let* ((store (cl-find 'sqlite strata--open :key #'strata-store-type)))
    (strata-store-flush store t)
    (strata-store-files store (file-name-as-directory (expand-file-name directory)))))

(defun strata-record-compare ()
  "Compare the current buffer with the record, after steps were entered by hand."
  (strata--safely 'compare
    (let ((doc (gethash (current-buffer) strata--docs)))
      (when (strata--compare doc 'gap '(:author unknown :from "found when compared"))
        (strata--count :wrong))
      (setf (strata-doc-tick doc) (buffer-chars-modified-tick)))))

(defun strata--mark (kind)
  "Compare the whole text with the record and write a step of KIND."
  (strata--safely kind
    (let ((doc (gethash (current-buffer) strata--docs)))
      (when (strata-doc-p doc)
        (strata--catch-up doc)
        (when (strata--compare doc 'gap '(:author unknown :from "found when compared"))
          (strata--count :wrong))
        (strata--describe doc)
        (strata--step doc kind (strata--author) :hash (buffer-hash))))))

(defun strata--saved () "The buffer was saved." (strata--mark 'mark))

(defun strata--closed ()
  "The buffer is being killed."
  (when (strata-doc-p (gethash (current-buffer) strata--docs))
    (strata--mark 'close)
    (strata--forget (current-buffer))))

(defun strata--forget (buffer)
  "Drop BUFFER's document from memory, with its mirror."
  (let ((doc (gethash buffer strata--docs)))
    (when (and (strata-doc-p doc) (buffer-live-p (strata-doc-mirror doc)))
      (kill-buffer (strata-doc-mirror doc))))
  (remhash buffer strata--docs))

(defun strata--idle ()
  "Write the numbers down and tidy the stores."
  (strata--safely 'idle
    (dolist (store strata--open) (strata-store-flush store))
    (maphash (lambda (buffer doc)
               (when (and (strata-doc-p doc) (buffer-live-p buffer))
                 (with-current-buffer buffer (strata--mend-hooks t))))
             strata--docs)
    (when strata--stat
      (strata--put
       (list 'stat (strata--now)
             ;; :own says that the times are strata's alone (see `strata--began').
             (append (list :own t :times (append strata--times nil)
                           :stores (mapcar (lambda (store)
                                             (prog1 (list (strata-store-type store)
                                                          (strata-store-writes store)
                                                          (strata-store-spent store))
                                               (setf (strata-store-writes store) 0
                                                     (strata-store-spent store) 0.0)))
                                           strata--open))
                     strata--stat)))
      (setq strata--stat nil)
      (fillarray strata--times 0)
      (dolist (store strata--open) (strata-store-tidy store)))))

(defun strata--stop ()
  "Mark where every document is and close the stores."
  (let (buffers)
    (maphash (lambda (buffer doc) (when (strata-doc-p doc) (push buffer buffers))) strata--docs)
    (dolist (buffer buffers)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (strata--mark 'close)))
      (strata--forget buffer)))
  (strata--idle)
  (mapc #'strata-store-close strata--open)
  (setq strata--open nil)
  (clrhash strata--docs)
  (clrhash strata--who-known))

(defun strata--claim ()
  "Take `strata-directory' for this Emacs, or signal an error.
Two that record at once would give their steps the same numbers."
  (let ((file (expand-file-name "owner" strata-directory)) owner)
    (with-file-modes #o700 (make-directory strata-directory t))
    (when (file-exists-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (setq owner (ignore-errors (read (current-buffer))))))
    (when-let* ((pid (car-safe owner))
                (there (and (/= pid (emacs-pid)) (process-attributes pid)))
                ((equal (cdr owner) (format-time-string "%s" (alist-get 'start there)))))
      (user-error "Another Emacs (%d) records already" pid))
    (let ((started (alist-get 'start (process-attributes (emacs-pid)))))
      (strata-store--private
        (write-region (format "%S" (cons (emacs-pid) (format-time-string "%s" started)))
                      nil file nil 'silent)))))

(defun strata-record-status ()
  "Say what is being recorded and what it cost since it was last noted."
  (interactive)
  (let ((documents 0) (edits (cl-reduce #'+ strata--times)))
    (maphash (lambda (_ doc) (when (strata-doc-p doc) (cl-incf documents))) strata--docs)
    (message "%s"
             (if (not strata-record-mode) "strata is not recording"
               (format "strata records: %d documents, %d edits in the last minutes%s%s%s"
                       documents edits
                       (if (zerop edits) ""
                         (format " (%.2f ms each)"
                                 (/ (* 1000 (or (plist-get strata--stat :spent) 0)) edits)))
                       (if-let* ((waiting (cl-reduce #'+ (mapcar (lambda (store) (length (strata-store-queue store)))
                                                                 strata--open)))
                                 ((> waiting 0)))
                           (format ", %d steps wait to be written" waiting) "")
                       (if strata-record-errors
                           (format ", %d errors (C-h v strata-record-errors)"
                                   (length strata-record-errors))
                         ""))))))

;;;###autoload
(define-minor-mode strata-record-mode
  "Record every edit of every document, with its author and time.
The record is in `strata-directory'.  Turning this off stops it."
  :global t
  :group 'strata
  (when (timerp strata--timer) (cancel-timer strata--timer))
  (remove-hook 'before-change-functions #'strata--before)
  (remove-hook 'after-change-functions #'strata--after)
  (remove-hook 'post-command-hook #'strata--mend-hooks-here)
  (remove-hook 'first-change-hook #'strata--mend-hooks)
  (remove-hook 'after-save-hook #'strata--saved)
  (remove-hook 'after-revert-hook #'strata--saved)
  (remove-hook 'kill-buffer-hook #'strata--closed)
  (remove-hook 'kill-emacs-hook #'strata--stop)
  (when strata--open (strata--stop))
  (when strata-record-mode
    (condition-case err
        (progn (strata--claim)
               (setq strata--open (mapcar #'strata-store-open strata-stores)))
      (error (setq strata-record-mode nil)
             (signal (car err) (cdr err))))
    ;; Before the others, so that what they change without the hooks shows.
    (add-hook 'before-change-functions #'strata--before -90)
    (add-hook 'after-change-functions #'strata--after -90)
    (setq strata--hooks-seen (list (default-value 'before-change-functions)
                                   (default-value 'after-change-functions)))
    (add-hook 'post-command-hook #'strata--mend-hooks-here -90)
    ;; For what no command changes: Emacs runs it before the first change
    ;; after a save, just before it looks into `before-change-functions'.
    (add-hook 'first-change-hook #'strata--mend-hooks)
    (add-hook 'after-save-hook #'strata--saved 90)
    (add-hook 'after-revert-hook #'strata--saved 90)
    (add-hook 'kill-buffer-hook #'strata--closed 90)
    (add-hook 'kill-emacs-hook #'strata--stop)
    (setq strata--timer (run-with-idle-timer 60 t #'strata--idle))))

(provide 'strata-record)
;;; strata-record.el ends here
