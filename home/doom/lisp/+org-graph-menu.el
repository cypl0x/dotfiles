;;; lisp/+org-graph-menu.el --- The graph: settings, actions, assistant -*- lexical-binding: t; -*-
;;
;; What one can do in the graph of `+org/graph', beside looking:
;;
;;   ?   every key, as a menu            ,   settings: forces, look, layouts
;;   i   insights: bridges, the forgotten, notes named but not linked …
;;   P   the shortest path between two notes      T   how the vault grew
;;   L   link two notes    U   make a mention a link    t   tag    n   new note
;;   e   ask the assistant (familiar), which sees the graph through tools and
;;       can point things out in it; what changes a note asks first
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'seq)
(require 'transient)
(eval-and-compile
  (let ((here (file-name-directory (macroexp-file-name))))
    (require '+org-graph (expand-file-name "+org-graph" here))
    (require 'easel (expand-file-name "easel/easel" here))
    (require '+org-graph-view (expand-file-name "+org-graph-view" here))))

(declare-function familiar-ask "familiar-ask" (prompt &optional fresh origin model))
(declare-function gptel-make-tool "ext:gptel-request" (&rest args))
(declare-function +redact "+redact" (text))
(declare-function org-id-new "org-id" (&optional prefix))
(declare-function org-set-tags "org" (tags))
(declare-function org-get-tags "org" (&optional pos local))
(defvar familiar-ask-keyword-functions)
(defvar familiar-ask-turn-tools-functions)
(defvar familiar-ask-context-functions)

;;;; Settings

(defun +org-graph--value-text (key)
  "The value of the setting KEY as the menu shows it."
  (let ((value (+org-graph-get key)))
    (propertize (cond ((eq value t) "yes") ((null value) "no") (t (format "%s" value)))
                'face (if (equal value (nth 2 (assq key +org-graph-settings))) 'transient-inactive-value 'transient-value))))

(defun +org-graph-change (key &optional back)
  "Change the setting KEY to its next value, a larger one; BACK: a smaller."
  (pcase-let* ((`(,_ ,name ,_ ,kind ,doc) (assq key +org-graph-settings)) (value (+org-graph-get key)))
    (+org-graph-set key (pcase kind
                          ('bool (not value))
                          (`(,(and low (pred numberp)) ,high ,step) (max low (min high (+ value (if back (- step) step)))))
                          (_ (or (cadr (memq value kind)) (car kind)))))
    ;; These two say how the vault is read.
    (when (memq key '(level via))
      (let ((v (+org-graph--current))) (if (+gv-picture v) (+org-graph--read v) (setf (+gv-all v) (+org-graph--read-all)))))
    (+org-graph--again (if (memq key '(color text line labels fade arrows badges)) 0.0 0.6) (memq key '(layout files level via)))
    (let ((message-log-max nil)) (message "%s: %s" name doc))))

(defun +org-graph--preset (settings)
  "Set SETTINGS, an alist; every other setting gets its default."
  (setq +org-graph-options nil)
  (pcase-dolist (`(,key . ,value) settings) (+org-graph-set key value))
  (unless settings (+org-graph-set 'layout 'free))
  (+org-graph--again 0.8 t))

(defun +org-graph/preset-plain () "Every setting as it comes." (interactive) (+org-graph--preset nil))
(defun +org-graph/preset-galaxy () "The whole vault with its files, small and many." (interactive)
       (setf (+gv-whole (+org-graph--current)) t)
       (+org-graph--preset '((files . t) (color . cluster) (node . 80) (length . 40) (labels . 50))))
(defun +org-graph/preset-tasks () "What is to do, and where." (interactive)
       (+org-graph--preset '((color . tasks) (size . tasks) (lonely . t))))
(defun +org-graph/preset-time () "Notes in the order they were begun." (interactive)
       (setf (+gv-whole (+org-graph--current)) t)
       (+org-graph--preset '((layout . time) (color . age) (arrows . t))))
(defun +org-graph/preset-groups () "Each group in a place of its own." (interactive)
       (setf (+gv-whole (+org-graph--current)) t)
       (+org-graph--preset '((layout . groups))))

(defmacro +org-graph--define-settings (name doc columns &rest more)
  "Define the menu NAME, documented by DOC, for the settings in COLUMNS.
Each column is (TITLE (KEY SETTING)…); where the title is `less' the key makes
the value smaller.  MORE are further columns, as transient takes them."
  (declare (indent 1) (doc-string 2))
  `(transient-define-prefix ,name ()
     ,doc
     [,@(mapcar
         (lambda (column)
           (vconcat
            (list (if (equal (car column) "less") "less" (car column)))
            (mapcan
             (pcase-lambda (`(,key ,setting))
               (list
                (if (equal (car column) "less")
                    `(,key "" (lambda () "Less of it." (interactive) (+org-graph-change ',setting t)) :transient t)
                  `(,key (lambda () (concat ,(nth 1 (assq setting +org-graph-settings)) " " (+org-graph--value-text ',setting)))
                         (lambda () "Change it." (interactive) (+org-graph-change ',setting)) :transient t))))
             (cdr column))))
         columns)
      ,@more]))

(+org-graph--define-settings +org-graph/settings
  "How the graph looks and behaves.  What is set here stays."
  (("Graph" ("l" layout) ("h" level) ("y" via) ("c" color) ("s" size) ("v" animate))
   ("Shown" ("f" files) ("u" mentions) ("w" lonely) ("a" arrows) ("b" badges))
   ("Forces" ("p" push) ("e" length) ("i" pull) ("m" middle))
   ("less" ("P" push) ("E" length) ("I" pull) ("M" middle))
   ("Look" ("n" node) ("t" line) ("x" text) ("k" labels) ("d" fade))
   ("less" ("N" node) ("T" line) ("X" text) ("K" labels) ("D" fade)))
  ["Ready made"
   ("1" "Plain" +org-graph/preset-plain :transient t)
   ("2" "Galaxy" +org-graph/preset-galaxy :transient t)
   ("3" "Tasks" +org-graph/preset-tasks :transient t)
   ("4" "Time" +org-graph/preset-time :transient t)
   ("5" "Groups" +org-graph/preset-groups :transient t)])

;;;; Marks, pins, hiding

(defun +org-graph--targets ()
  "The marked notes' files, else the chosen one's."
  (or (+gv-marked (+org-graph--current)) (list (+org-graph--chosen))))

(defun +org-graph--light (files why)
  "Let the notes FILES stand out; WHY is said in the line above."
  (let ((v (+org-graph--current)))
    (setf (+gv-lit v) files (+gv-lit-why v) why (+gv-route v) nil (+gv-hover v) nil)
    ;; What isn't shown here can't stand out.
    (when (and (not (+gv-whole v)) (seq-some (lambda (f) (not (gethash f (+gv-index v)))) files))
      (setf (+gv-whole v) t (+gv-fit v) t)
      (+org-graph--build v))
    (+org-graph--choose v nil)))

(defun +org-graph/mark ()
  "Mark the chosen note, or take the mark off."
  (interactive)
  (let ((v (+org-graph--current)) (file (+org-graph--chosen)))
    (setf (+gv-marked v) (if (member file (+gv-marked v)) (remove file (+gv-marked v)) (cons file (+gv-marked v))))
    (message "%s marked" (+org-graph--count (length (+gv-marked v)) "note"))
    (+org-graph--wake v)))

(defun +org-graph/pin ()
  "Pin the notes meant to where they are, or let them go."
  (interactive)
  (let ((v (+org-graph--current)))
    (dolist (file (+org-graph--targets))
      (when-let* ((i (gethash file (+gv-index v))))
        (if (not (member file (+gv-pinned v))) (+org-graph--pin v i)
          (setf (+gv-pinned v) (remove file (+gv-pinned v)))
          (aset (+gv-held v) i 0))))
    (+org-graph--wake v 0.2)))

(defun +org-graph/hide ()
  "Leave the notes meant out of the picture."
  (interactive)
  (let ((v (+org-graph--current)))
    (setf (+gv-hidden v) (append (+org-graph--targets) (+gv-hidden v)) (+gv-marked v) nil (+gv-selected v) nil)
    (+org-graph--again 0.4)
    (message "Hidden; H shows them again")))

(defun +org-graph/show-hidden ()
  "Show again what was hidden, groups too."
  (interactive)
  (let ((v (+org-graph--current))) (setf (+gv-hidden v) nil (+gv-off v) nil) (+org-graph--again 0.4)))

(defun +org-graph/copy-link ()
  "Copy links to the notes meant, as Org writes them."
  (interactive)
  (let ((v (+org-graph--current)))
    (kill-new (mapconcat (lambda (f)
                           (let ((node (gethash f (car (+gv-all v)))) (title (+org-graph--title-of v f)))
                             (cond ((plist-get node :id) (format "[[id:%s][%s]]" (plist-get node :id) title))
                                   ((+org-graph--heading-p node)
                                    (format "[[file:%s::*%s][%s]]" (abbreviate-file-name (+org-graph-key-file f)) title title))
                                   (t (format "[[file:%s][%s]]" (abbreviate-file-name f) title)))))
                         (+org-graph--targets) "\n"))
    (message "Copied: %s" (current-kill 0 t))))

(defun +org-graph/pause ()
  "Let the notes stand still, or move again."
  (interactive)
  (let ((v (+org-graph--current)))
    (setf (+gv-paused v) (not (+gv-paused v)))
    (message (if (+gv-paused v) "Still; . lets it move" "Moving"))
    (+org-graph--wake v 0.3)))

;;;; Finding

(defun +org-graph--title-of (v file)
  "The title of FILE in V's vault."
  (or (plist-get (gethash file (car (+gv-all v))) :title) (file-name-nondirectory file)))

(defun +org-graph--pick (v prompt &optional files)
  "Ask with PROMPT for a note of V's vault, or one of FILES; return its file."
  (let (rows)
    (dolist (f (or files (hash-table-keys (car (+gv-all v)))))
      (let ((node (gethash f (car (+gv-all v)))))
        (when (or files (+org-graph--note-p node) (+org-graph-get 'files))
          (let ((title (+org-graph--title-of v f)))
            ;; Two of one title are told apart by their files.
            (push (cons (if (assoc title rows) (format "%s (%s)" title (abbreviate-file-name f)) title) f) rows)))))
    (let* ((table (lambda (string predicate action)
                    (if (eq action 'metadata)
                        `(metadata (annotation-function
                                    . ,(lambda (name)
                                         (let ((node (gethash (cdr (assoc name rows)) (car (+gv-all v)))))
                                           (concat "   " (propertize (concat (plist-get node :group) "  " (or (plist-get node :text) "")) 'face 'completions-annotations))))))
                      (complete-with-action action rows string predicate)))))
      (cdr (assoc (completing-read prompt table nil t) rows)))))

(defun +org-graph/find ()
  "Go to a note by its title."
  (interactive)
  (let ((v (+org-graph--current))) (+org-graph--choose-file (+org-graph--pick v "Note: "))))

(defun +org-graph--text-of (v key)
  "The text of the node KEY of V: a note's, or a heading's with all under it."
  (let ((node (gethash key (car (+gv-all v)))))
    (with-temp-buffer
      (insert-file-contents (+org-graph-key-file key))
      (if (not (+org-graph--heading-p node)) (buffer-string)
        (goto-char (min (point-max) (plist-get node :pos)))
        (let ((from (point)) (case-fold-search nil))
          (forward-line 1)
          (buffer-substring from (if (re-search-forward (format "^\\*\\{1,%d\\} " (plist-get node :level)) nil t) (match-beginning 0)
                                   (point-max))))))))

(defun +org-graph--search (v words)
  "The notes of V's vault with all WORDS in them, title and tags included."
  (let ((words (split-string (downcase words) "[ \t]+" t)) found)
    (maphash (lambda (f node)
               (when (and (+org-graph--note-p node) (file-readable-p (+org-graph-key-file f)))
                 (with-temp-buffer
                   (insert (+org-graph--text-of v f))
                   (insert (plist-get node :title) " ")
                   (let ((case-fold-search t))
                     (when (seq-every-p (lambda (w) (goto-char (point-min)) (search-forward w nil t)) words) (push f found))))))
             (car (+gv-all v)))
    (nreverse found)))

(defun +org-graph/search (words)
  "Let the notes stand out that have all WORDS in their text."
  (interactive "sNotes with the words: ")
  (let* ((v (+org-graph--current)) (found (+org-graph--search v words)))
    (if (null found) (message "No note has \"%s\"" words)
      (+org-graph--light found (format "With \"%s\"" words)))))

(defun +org-graph--way (v from to)
  "The files on a shortest way in V from the file FROM to TO, or nil.
Over links if they lead there, else over names without a link too."
  (or (let ((near (+gv-near v)) (links (make-vector (+gv-n v) nil)))
        (dotimes (k (length (+gv-from v)))
          (unless (aref (+gv-dashed v) k)
            (push (aref (+gv-to v) k) (aref links (aref (+gv-from v) k)))
            (push (aref (+gv-from v) k) (aref links (aref (+gv-to v) k)))))
        (unwind-protect (progn (setf (+gv-near v) links) (+org-graph--way-over v from to))
          (setf (+gv-near v) near)))
      (+org-graph--way-over v from to)))

(defun +org-graph--way-over (v from to)
  "The files on a shortest way from FROM to TO over V's neighbours, or nil."
  (when-let* ((a (gethash from (+gv-index v))) (b (gethash to (+gv-index v))) (hops (+org-graph--hops v b)) ((aref hops a)))
    (let ((way (list from)) (i a))
      (while (/= i b)
        (setq i (seq-find (lambda (j) (eql (aref hops j) (1- (aref hops i)))) (aref (+gv-near v) i)))
        (push (+org-graph--file v i) way))
      (nreverse way))))

(defun +org-graph--walk (v from to)
  "Show the way from the file FROM to TO in V; return it."
  (unless (and (gethash from (+gv-index v)) (gethash to (+gv-index v)))
    (setf (+gv-whole v) t (+gv-fit v) t)
    (+org-graph--build v))
  (when-let* ((way (+org-graph--way v from to)))
    (setf (+gv-route v) way (+gv-lit v) nil)
    (+org-graph--choose v nil)
    way))

(defun +org-graph/path ()
  "The shortest way between the two notes marked, or the chosen and another."
  (interactive)
  (let* ((v (+org-graph--current)) (two (= 2 (length (+gv-marked v))))
         (from (if two (cadr (+gv-marked v)) (+org-graph--chosen)))
         (to (if two (car (+gv-marked v)) (+org-graph--pick v (format "From %s to: " (+org-graph--title-of v from))))))
    (if-let* ((way (+org-graph--walk v from to)))
        (message "%s" (mapconcat (lambda (f) (+org-graph--title-of v f)) way " → "))
      (user-error "No way leads there"))))

;;;; Insights

(defun +org-graph--between (v)
  "For each note of V how many shortest ways lead through it (Brandes)."
  (let* ((n (+gv-n v)) (total (make-vector n 0.0)))
    (dotimes (s n)
      (let ((ways (make-vector n 0.0)) (far (make-vector n -1)) (before (make-vector n nil)) (part (make-vector n 0.0)) (queue (list s)) order)
        (aset ways s 1.0) (aset far s 0)
        (while queue
          (let (next)
            (dolist (a queue)
              (push a order)
              (dolist (b (aref (+gv-near v) a))
                (when (< (aref far b) 0) (aset far b (1+ (aref far a))) (push b next))
                (when (= (aref far b) (1+ (aref far a))) (cl-incf (aref ways b) (aref ways a)) (push a (aref before b)))))
            (setq queue (nreverse next))))
        (dolist (w order)
          (dolist (a (aref before w)) (cl-incf (aref part a) (* (/ (aref ways a) (aref ways w)) (1+ (aref part w)))))
          (unless (= w s) (cl-incf (aref total w) (aref part w))))))
    total))

(defun +org-graph--notes-by (v score)
  "The files of V's notes with a SCORE above 0, the highest first."
  (let (rows)
    (dotimes (i (+gv-n v))
      (when (+org-graph--note-p (+org-graph--node v i))
        (let ((s (funcall score i))) (when (and s (> s 0)) (push (cons s (+org-graph--file v i)) rows)))))
    (mapcar #'cdr (sort rows (lambda (a b) (> (car a) (car b)))))))

(defconst +org-graph-insights
  `(("Most linked: where much comes together"
     . ,(lambda (v) (seq-take (+org-graph--notes-by v (lambda (i) (aref (+gv-degree v) i))) 5)))
    ("Bridges: without them parts would fall apart"
     . ,(lambda (v) (let ((between (+org-graph--between v))) (seq-take (+org-graph--notes-by v (lambda (i) (aref between i))) 5))))
    ("Alone: no link in or out"
     . ,(lambda (v) (+org-graph--notes-by v (lambda (i) (if (= 0 (aref (+gv-degree v) i)) 1 0)))))
    ("Dead ends: linked to, but leading nowhere"
     . ,(lambda (v) (+org-graph--notes-by
                     v (lambda (i) (let ((f (+org-graph--file v i))) (if (and (> (aref (+gv-degree v) i) 0) (not (assoc f (cdr (+gv-all v))))) 1 0))))))
    ("Named but not linked: links to make"
     . ,(lambda (v) (and (listp (+gv-mentions-known v)) (delete-dups (cl-loop for (a . b) in (+gv-mentions-known v) collect a collect b)))))
    ("Changed in the last seven days"
     . ,(lambda (v) (+org-graph--notes-by v (lambda (i) (- (* 7 86400) (- (float-time) (plist-get (+org-graph--node v i) :time)))))))
    ("Forgotten: linked, but not touched for three months"
     . ,(lambda (v) (+org-graph--notes-by v (lambda (i) (if (= 0 (aref (+gv-degree v) i)) 0
                                                          (- (float-time) (plist-get (+org-graph--node v i) :time) (* 92 86400)))))))
    ("Open tasks, most first"
     . ,(lambda (v) (+org-graph--notes-by v (lambda (i) (plist-get (+org-graph--node v i) :open)))))
    ("Broken: links to files that are gone"
     . ,(lambda (v) (delete-dups (cl-loop for (a . b) in (cdr (+gv-all v)) unless (or (file-remote-p b) (file-exists-p b)) collect a)))))
  "What the graph can point out: (NAME . FUNCTION of the view, giving files).")

(defun +org-graph/insights ()
  "Let the graph point something out: bridges, lonely notes, missing links …"
  (interactive)
  (let* ((v (+org-graph--current)) (name (completing-read "Point out: " +org-graph-insights nil t))
         (files (funcall (cdr (assoc name +org-graph-insights)) v)) (short (car (split-string name ":"))))
    (if (null files) (message "%s: none" short)
      (+org-graph--light files short)
      (message "%s: %s" short (mapconcat (lambda (f) (+org-graph--title-of v f)) (seq-take files 12) ", ")))))

;;;; How it grew

(defun +org-graph/grow (&optional v times)
  "Show how the vault grew, note by note; again: stop.
V and TIMES (when the notes still to come were begun) are for the steps."
  (interactive)
  (if (not v)
      (let ((v (+org-graph--current)))
        (if (+gv-until v) (progn (setf (+gv-until v) nil) (+org-graph--again 0.4 t))
          (setf (+gv-whole v) t (+gv-lit v) nil (+gv-route v) nil (+gv-selected v) nil)
          (+org-graph/grow v (sort (cl-loop for node being the hash-values of (car (+gv-all v))
                                            when (+org-graph--note-p node) collect (plist-get node :born))
                                   #'<))))
    (when (and (+org-graph--live-p v) (+org-graph--window v))
      (with-current-buffer (easel-picture-buffer (+gv-picture v))
        ;; Stopped by hand in between?
        (cond ((and (consp times) (or (+gv-until v) (eq this-command '+org-graph/grow)))
               (setf (+gv-until v) (car times))
               (+org-graph--again 0.6 t)
               (run-at-time (max 0.15 (min 1.2 (/ 14.0 (1+ (hash-table-count (car (+gv-all v))))))) nil
                            #'+org-graph/grow v (or (cl-member (car times) (cdr times) :test #'<) 'end)))
              ((and (eq times 'end) (+gv-until v)) (setf (+gv-until v) nil) (+org-graph--again 0.4 t)))))))

;;;; Changing notes

(defun +org-graph--edit (file change)
  "Call CHANGE in the buffer of the note FILE and save it.
A buffer with unsaved edits of the user's is changed, but left for them to save."
  (with-current-buffer (find-file-noselect (+org-graph-key-file file))
    (let ((clean (not (buffer-modified-p))))
      (save-excursion (save-restriction (widen) (goto-char (point-min)) (funcall change)))
      (if clean (save-buffer) (message "%s had unsaved edits: changed, not saved" (buffer-name))))))

(defun +org-graph--link-text (from to title)
  "A link from the note FROM to the file or heading TO, called TITLE.
To a heading by its ID where it has one, else by its words."
  (let ((node (+org-graph--node-of to)))
    (if (plist-get node :id) (format "[[id:%s][%s]]" (plist-get node :id) title)
      (format "[[file:%s%s][%s]]" (file-relative-name (+org-graph-key-file to) (file-name-directory (+org-graph-key-file from)))
              (if (+org-graph--heading-p node) (concat "::*" (plist-get node :title)) "") title))))

(defun +org-graph-link (from to title)
  "Write a link to the file or heading TO, called TITLE, into the note FROM.
It goes into the line \"Related: …\" at the note's end, made when missing;
from a heading, at the end of the text that is its own."
  (let ((link (+org-graph--link-text from to title)) (node (+org-graph--node-of from)))
   (+org-graph--edit
   from (lambda ()
          (let ((case-fold-search nil))
            (when (+org-graph--heading-p node)
              (goto-char (+org-graph--heading-pos node))
              (let ((begin (point)))
                (forward-line 1)
                (narrow-to-region begin (if (re-search-forward "^\\*+ " nil t) (match-beginning 0) (point-max)))))
            (goto-char (point-max))
            (if (re-search-backward "^Related: .*$" nil t)
                (progn (goto-char (line-end-position)) (insert ", " link))
              (skip-chars-backward " \t\n")
              (delete-region (point) (point-max))
              (insert "\n\nRelated: " link "\n")))))))

(defun +org-graph/link ()
  "Link the chosen note to another: the one marked, or one asked for."
  (interactive)
  (let* ((v (+org-graph--current)) (from (+org-graph--chosen)) (marked (remove from (+gv-marked v)))
         (to (if (= 1 (length marked)) (car marked) (+org-graph--pick v (format "Link %s to: " (+org-graph--title-of v from))))))
    (when (equal from to) (user-error "That is the note itself"))
    (when (member (cons from to) (cdr (+gv-all v))) (user-error "It is linked already"))
    (when (y-or-n-p (format "Write a link to \"%s\" at the end of \"%s\"? " (+org-graph--title-of v to) (+org-graph--title-of v from)))
      (+org-graph-link from to (+org-graph--title-of v to))
      (+org-graph/refresh))))

(defun +org-graph--mention-place (title)
  "Go to the first mention of TITLE in this Org buffer that can be a link.
Not in a link, a keyword line, a heading's own title or a block.  Return its
bounds."
  (let ((case-fold-search t) found)
    (goto-char (point-min))
    (while (and (not found) (re-search-forward (concat "\\b" (regexp-quote title) "\\b") nil t))
      (let ((from (match-beginning 0)) (to (match-end 0)))
        (unless (save-match-data
                  (save-excursion
                    (goto-char from)
                    (or (progn (beginning-of-line) (looking-at-p "[ \t]*\\(#\\+\\|:\\|# \\)"))
                        (progn (goto-char from) (let ((open (save-excursion (search-backward "[[" (line-beginning-position) t)))
                                                      (close (save-excursion (search-backward "]]" (line-beginning-position) t))))
                                                  (and open (or (not close) (< close open)))))
                        (let ((begin (save-excursion (re-search-backward "^[ \t]*#\\+begin_" nil t)))
                              (end (save-excursion (re-search-backward "^[ \t]*#\\+end_" nil t))))
                          (and begin (or (not end) (< end begin)))))))
          (setq found (cons from to)))))
    found))

(defun +org-graph/link-mention ()
  "Make a link of a note's name that stands in another's text."
  (interactive)
  (let* ((v (+org-graph--current)) (known (+gv-mentions-known v)) (file (and (+gv-selected v) (+org-graph--file v (+gv-selected v))))
         (rows (cl-loop for (a . b) in (if (listp known) known) when (or (null file) (equal a file) (equal b file))
                        collect (cons (format "%s → %s" (+org-graph--title-of v a) (+org-graph--title-of v b)) (cons a b)))))
    (unless rows (user-error "No name without a link here"))
    (pcase-let* ((`(,from . ,to) (cdr (assoc (if (cdr rows) (completing-read "Make a link: " rows nil t) (caar rows)) rows)))
                 (title (+org-graph--title-of v to)) (done nil))
      (when (y-or-n-p (format "In \"%s\": make the name \"%s\" a link? " (+org-graph--title-of v from) title))
        (+org-graph--edit from (lambda () (when-let* ((at (+org-graph--mention-place title)))
                                            (let ((text (buffer-substring-no-properties (car at) (cdr at))))
                                              (delete-region (car at) (cdr at))
                                              (goto-char (car at))
                                              (insert (+org-graph--link-text from to text))
                                              (setq done t)))))
        (if done (+org-graph/refresh) (user-error "It is only named in code or keywords there"))))))

(defun +org-graph-tag (file tag)
  "Give the note FILE the TAG, in its #+filetags; a heading, at its line."
  (if-let* ((node (+org-graph--node-of file)) ((+org-graph--heading-p node)))
      (+org-graph--edit file (lambda ()
                               (goto-char (+org-graph--heading-pos node))
                               (org-set-tags (cl-adjoin tag (org-get-tags nil t) :test #'equal))))
   (+org-graph--edit
   file (lambda ()
          (let ((case-fold-search t))
            (if (re-search-forward "^#\\+filetags:[ \t]*\\(.*\\)$" 4000 t)
                (let ((tags (save-match-data (split-string (match-string 1) "[: \t]+" t))))
                  (unless (member tag tags)
                    (replace-match (concat ":" (string-join (append tags (list tag)) ":") ":") t t nil 1)))
              (if (re-search-forward "^#\\+title:.*\n?" 4000 t) (unless (bolp) (insert "\n"))
                (when (looking-at "\\(?:.*\n\\)*?:END:\n") (goto-char (match-end 0))))
              (insert "#+filetags: :" tag ":\n")))))))

(defun +org-graph/tag ()
  "Give the notes meant a tag."
  (interactive)
  (let* ((v (+org-graph--current)) (files (seq-filter (lambda (f) (+org-graph--note-p (gethash f (car (+gv-all v))))) (+org-graph--targets)))
         (tags (delete-dups (cl-loop for node being the hash-values of (car (+gv-all v)) append (copy-sequence (plist-get node :tags)))))
         (tag (replace-regexp-in-string "[^[:alnum:]_@#%]" "_" (string-trim (completing-read (format "Tag for %s: " (+org-graph--count (length files) "note")) tags)))))
    (when (string-empty-p tag) (user-error "No tag"))
    (dolist (f files) (+org-graph-tag f tag))
    (+org-graph/refresh)))

(defun +org-graph/new-note (title)
  "Make a note called TITLE beside the chosen one, linked from there."
  (interactive "sTitle of the new note: ")
  (require 'org-id)
  (let* ((v (+org-graph--current)) (from (+org-graph--chosen))
         (slug (string-trim (replace-regexp-in-string "[^[:alnum:]]+" "-" (downcase title)) "-" "-"))
         (file (expand-file-name (concat slug ".org") (file-name-directory (+org-graph-key-file from)))))
    (when (string-empty-p slug) (user-error "A note needs a title"))
    (when (file-exists-p file) (user-error "%s is there already" (abbreviate-file-name file)))
    (write-region (format ":PROPERTIES:\n:ID: %s\n:END:\n#+title: %s\n\n" (org-id-new) title) nil file nil 'quiet)
    (+org-graph-link from file title)
    (+org-graph/refresh)
    (when (gethash file (+gv-index v)) (+org-graph--choose-file file))))

;;;; The assistant

(defvar +org-graph--asked nil "The graph the running question is about.")

(defun +org-graph--ask-view ()
  "The graph the assistant works with: the one shown, or the vault read anew."
  (or (and +org-graph--asked (+org-graph--live-p +org-graph--asked) +org-graph--asked)
      (when-let* ((b (get-buffer "*note graph*"))) (buffer-local-value '+org-graph--view b))
      (let ((v (+org-graph--make-view :whole t :all (+org-graph--read-all))))
        (setf (+gv-mentions-known v) (+org-graph-mentions (+gv-all v)))
        (+org-graph--build v)
        v)))

(defun +org-graph--shown (v)
  "V's buffer, or an error the assistant can read."
  (if (+org-graph--live-p v) (easel-picture-buffer (+gv-picture v))
    (error "No graph is open (the user opens it with SPC n r g)")))

(defun +org-graph--resolve (v title)
  "The file of the note called TITLE in V; an error names some that are near."
  (let ((wanted (downcase (string-trim title))) exact near)
    (maphash (lambda (f node)
               (let ((name (downcase (plist-get node :title))))
                 (cond ((or (equal name wanted) (equal (downcase (file-name-base f)) wanted) (equal f (expand-file-name title))) (setq exact f))
                       ((string-search wanted name) (push (plist-get node :title) near)))))
             (car (+gv-all v)))
    (or exact (error "No note is called \"%s\"%s" title (if near (concat "; near: " (string-join (seq-take near 8) ", ")) "")))))

(defun +org-graph--clean (text)
  "TEXT without what looks like a password or key: it goes to a model."
  (if (fboundp '+redact) (+redact text) text))

(defun +org-graph--overview (v)
  "What V's vault consists of, for a model."
  (let ((names (lambda (files) (mapconcat (lambda (f) (+org-graph--title-of v f)) files "; ")))
        (notes (cl-loop for node being the hash-values of (car (+gv-all v)) when (+org-graph--note-p node) collect node)))
    (+org-graph--clean
     (concat (format "%d notes, %d links. Shown: %s.\n" (length notes) (length (cdr (+gv-all v)))
                     (if (+gv-whole v) "the whole vault" (format "around \"%s\", %d steps" (+org-graph--title-of v (+gv-center v)) (+gv-depth v))))
             (if (+gv-selected v) (format "Chosen: %s\n" (+org-graph--title-of v (+org-graph--file v (+gv-selected v)))) "")
             (if (+gv-marked v) (format "Marked: %s\n" (funcall names (+gv-marked v))) "")
             "Notes (title | tags | links | words | open tasks | changed):\n"
             (mapconcat (lambda (node) (format "- %s | %s | %d | %d | %d | %s" (plist-get node :title) (string-join (plist-get node :tags) " ")
                                               (length (plist-get node :links)) (plist-get node :words) (plist-get node :open)
                                               (format-time-string "%F" (plist-get node :time))))
                        (seq-take notes 300) "\n")
             (mapconcat (lambda (insight)
                          (if-let* ((files (funcall (cdr insight) v))) (format "\n%s: %s" (car insight) (funcall names (seq-take files 15))) ""))
                        +org-graph-insights "")))))

(defun +org-graph--describe (v title)
  "What V knows of the note called TITLE, for a model."
  (let* ((file (+org-graph--resolve v title)) (node (gethash file (car (+gv-all v)))) (all (cdr (+gv-all v)))
         (names (lambda (files) (mapconcat (lambda (f) (+org-graph--title-of v f)) files "; "))))
    (+org-graph--clean
     (format "%s (%s)\ntags: %s; words: %s; open tasks: %s; changed %s\nlinks to: %s\nlinked from: %s\nnamed without a link in: %s\nbegins: %s"
             (plist-get node :title) (abbreviate-file-name file) (string-join (plist-get node :tags) " ") (plist-get node :words) (plist-get node :open)
             (if (plist-get node :time) (format-time-string "%F" (plist-get node :time)) "?")
             (funcall names (cl-loop for (a . b) in all when (equal a file) collect b))
             (funcall names (cl-loop for (a . b) in all when (equal b file) collect a))
             (funcall names (and (listp (+gv-mentions-known v)) (cl-loop for (a . b) in (+gv-mentions-known v) when (equal b file) collect a)))
             (or (plist-get node :text) "")))))

(defun +org-graph--tools ()
  "The tools the assistant gets for the graph."
  (let* ((title '(:name "title" :type string :description "A note's title, as graph_overview gives it"))
         (tool (lambda (name description args function &optional confirm)
                 (apply #'gptel-make-tool :name name :category "graph" :description description :args args :function function :include t
                        (and confirm '(:confirm t))))))
    (list
     (funcall tool "graph_overview" "The user's notes as a graph: every note with tags, links, words, tasks; the most linked, the bridges, lonely ones, names without a link; what the user chose or marked. Begin with this."
              nil (lambda () (+org-graph--overview (+org-graph--ask-view))))
     (funcall tool "graph_note" "One note: its links in both directions, tags, how it begins." (list title)
              (lambda (title) (+org-graph--describe (+org-graph--ask-view) title)))
     (funcall tool "graph_read" "The text of a note." (list title)
              (lambda (title) (let* ((v (+org-graph--ask-view)) (text (+org-graph--clean (+org-graph--text-of v (+org-graph--resolve v title)))))
                                (if (length> text 24000) (concat (substring text 0 24000) "\n[cut: the note is longer]") text))))
     (funcall tool "graph_search" "Titles of the notes that have all the words in their text."
              '((:name "words" :type string :description "Words, with spaces between"))
              (lambda (words) (let ((v (+org-graph--ask-view))) (or (mapconcat (lambda (f) (+org-graph--title-of v f)) (+org-graph--search v words) "\n") ""))))
     (funcall tool "graph_path" "The shortest way of links between two notes; it is shown in the graph too."
              '((:name "from" :type string :description "A note's title") (:name "to" :type string :description "A note's title"))
              (lambda (from to)
                (let* ((v (+org-graph--ask-view)) (a (+org-graph--resolve v from)) (b (+org-graph--resolve v to))
                       (way (if (+org-graph--live-p v) (with-current-buffer (+org-graph--shown v) (+org-graph--walk v a b)) (+org-graph--way v a b))))
                  (if way (mapconcat (lambda (f) (+org-graph--title-of v f)) way " → ") "No way leads there"))))
     (funcall tool "graph_highlight" "Make notes stand out in the graph the user looks at. Do this whenever your answer is about certain notes."
              '((:name "titles" :type array :items (:type string) :description "The notes' titles")
                (:name "why" :type string :description "Two or three words, shown above the graph"))
              (lambda (titles why)
                (let* ((v (+org-graph--ask-view)) (files (mapcar (lambda (title) (+org-graph--resolve v title)) (append titles nil))))
                  (with-current-buffer (+org-graph--shown v) (+org-graph--light files why))
                  (format "%d notes stand out" (length files)))))
     (funcall tool "graph_go" "Choose a note in the graph and bring it into view." (list title)
              (lambda (title) (let ((v (+org-graph--ask-view))) (with-current-buffer (+org-graph--shown v) (+org-graph--choose-file (+org-graph--resolve v title))) "Done")))
     (funcall tool "graph_set" (concat "Change how the graph looks. Settings and their values: "
                                       (mapconcat (pcase-lambda (`(,key ,_ ,_ ,kind ,doc)) (format "%s %s (%s)" key (if (eq kind 'bool) "true/false" kind) doc)) +org-graph-settings "; "))
              '((:name "setting" :type string :description "Its name") (:name "value" :type string :description "The new value"))
              (lambda (setting value)
                (let* ((v (+org-graph--ask-view)) (row (assq (intern-soft setting) +org-graph-settings)) (kind (nth 3 row))
                       (new (cond ((null row) (error "No setting %s" setting))
                                  ((eq kind 'bool) (and (member (downcase value) '("true" "yes" "t" "1")) t))
                                  ((numberp (car kind)) (max (car kind) (min (cadr kind) (round (string-to-number value)))))
                                  (t (or (car (memq (intern-soft value) kind)) (error "One of %s" kind))))))
                  (+org-graph-set (car row) new)
                  (with-current-buffer (+org-graph--shown v) (+org-graph--again 0.5 t))
                  (format "%s is %s" setting new))))
     (funcall tool "graph_link" "Write a link to one note at the end of another. The user is asked first."
              '((:name "from" :type string :description "Title of the note to write into") (:name "to" :type string :description "Title of the note to link to"))
              (lambda (from to)
                (let* ((v (+org-graph--ask-view)) (a (+org-graph--resolve v from)) (b (+org-graph--resolve v to)))
                  (+org-graph-link a b (+org-graph--title-of v b))
                  (when (+gv-picture v) (with-current-buffer (+org-graph--shown v) (+org-graph/refresh)))
                  "Linked"))
              t)
     (funcall tool "graph_tag" "Give a note a tag (letters, digits, _). The user is asked first."
              (list title '(:name "tag" :type string :description "The tag"))
              (lambda (title tag)
                (let ((v (+org-graph--ask-view)))
                  (unless (string-match-p "\\`[[:alnum:]_@#%]+\\'" tag) (error "A tag has only letters, digits and _"))
                  (+org-graph-tag (+org-graph--resolve v title) tag)
                  (when (+gv-picture v) (with-current-buffer (+org-graph--shown v) (+org-graph/refresh)))
                  "Tagged"))
              t))))

(defun +org-graph--from-graph (origin)
  "The view ORIGIN, where a question was asked from, shows; or nil."
  (when-let* ((buffer (plist-get origin :buffer)) ((buffer-live-p buffer))) (buffer-local-value '+org-graph--view buffer)))

(defun +org-graph-ask-tools (keywords origin)
  "The graph's tools for a question with @graph in KEYWORDS or ORIGIN in a graph."
  (let ((v (+org-graph--from-graph origin)))
    (when (or v (memq 'graph keywords))
      (setq +org-graph--asked v)
      (+org-graph--tools))))

(defun +org-graph-ask-context ()
  "What is said of the graph when a question is asked from it."
  (when-let* ((v +org-graph--view))
    (list :title "The graph of the user's notes (they look at it now; the graph_ tools read it and point things out in it)"
          :text (concat (+org-graph--overview v)
                        (if (+gv-selected v) (concat "\n\nThe chosen note:\n" (+org-graph--describe v (+org-graph--title-of v (+org-graph--file v (+gv-selected v))))) ""))
          :primary t)))

(defun +org-graph-ask-keywords ()
  "The keyword @graph."
  '(("graph" . "your notes as a graph: read, search, find ways, point out, link")))

(with-eval-after-load 'familiar-ask
  (add-hook 'familiar-ask-keyword-functions #'+org-graph-ask-keywords)
  (add-hook 'familiar-ask-turn-tools-functions #'+org-graph-ask-tools)
  (add-hook 'familiar-ask-context-functions #'+org-graph-ask-context))

(defconst +org-graph-questions
  '("Which notes should be linked that aren't? Say why, make them stand out, and offer to link them."
    "Sum up the chosen note and how it hangs together with its neighbours."
    "What are the themes of my notes? Let the notes of the clearest one stand out."
    "What is missing: which questions do these notes raise that none answers?"
    "Find notes that say the same or contradict each other."
    "Which notes with open tasks belong together, and what should I do first?"
    "Suggest tags for the notes without one."
    "How are the marked notes connected? Show the way.")
  "Questions offered by `+org-graph/ask'.")

(defun +org-graph/ask (question)
  "Ask the assistant QUESTION about the graph; some are ready to choose."
  (interactive (list (completing-read "Ask about the graph (yours, or one of these): " +org-graph-questions)))
  (+org-graph--current)
  (unless (fboundp 'familiar-ask) (user-error "The assistant (familiar) isn't there"))
  (when (string-empty-p (string-trim question)) (user-error "No question"))
  (familiar-ask question t))

;;;; The menu, and the right button

(transient-define-prefix +org-graph/menu ()
  "Everything one can do in the graph."
  [["The chosen note"
    ("RET" "Open" +org-graph/open)
    ("o" "Show, stay here" +org-graph/show)
    ("c" "The graph around it" +org-graph/center)
    ("m" "Mark, or not" +org-graph/mark :transient t)
    ("p" "Pin, or let go" +org-graph/pin :transient t)
    ("x" "Hide" +org-graph/hide :transient t)
    ("w" "Copy a link to it" +org-graph/copy-link)
    ""
    "Who wrote it"
    ("v" "Timeline of its note" +org-graph/timeline)
    ("b" "Story of its line" +org-graph/story)
    ("B" "Authors beside the lines" +org-graph/authors)]
   ["Change notes"
    ("L" "Link it to another" +org-graph/link)
    ("U" "Make a mention a link" +org-graph/link-mention)
    ("t" "Tag" +org-graph/tag)
    ("n" "New note, linked" +org-graph/new-note)
    ""
    "Assistant"
    ("e" "Ask about the graph" +org-graph/ask)]
   ["Find"
    ("/" "A note by title" +org-graph/find)
    ("s" "Words in the text" +org-graph/search)
    ("P" "The way between two" +org-graph/path)
    ("i" "Insights" +org-graph/insights)
    ("TAB" "Next linked note" +org-graph/next-neighbour :transient t)
    ("<escape>" "Nothing stands out" +org-graph/clear)]
   ["What is shown"
    ("+" "One step further" +org-graph/deeper :transient t)
    ("-" "One step nearer" +org-graph/nearer :transient t)
    ("a" "Whole vault, or around" +org-graph/whole :transient t)
    ("d" "Notes, or headings too" +org-graph/level :transient t)
    ("H" "Show the hidden" +org-graph/show-hidden :transient t)
    ("f" "Files" +org-graph/toggle-files :transient t)
    ("u" "Unlinked mentions" +org-graph/toggle-mentions :transient t)
    ("g" "Read again" +org-graph/refresh :transient t)]
   ["Picture"
    ("z" "Nearer" +org-graph/zoom-in :transient t)
    ("Z" "Further" +org-graph/zoom-out :transient t)
    ("0" "All in view" +org-graph/fit :transient t)
    ("." "Still, or moving" +org-graph/pause :transient t)
    ("T" "How it grew" +org-graph/grow)
    ("," "Settings" +org-graph/settings)
    ("q" "Close the graph" quit-window)]])

(defun +org-graph/context-menu (event)
  "A menu for the note, or the ground, clicked on with the right button in EVENT."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (let* ((v (+org-graph--current)) (spot (+org-graph--spot event)) (i (and spot (+org-graph--at v (car spot) (cdr spot)))))
    (when i (+org-graph--choose v i))
    (let ((choice (x-popup-menu
                   event
                   (if i `(,(+org-graph--name v i)
                           ("" ("Open" . +org-graph/open) ("Show, stay here" . +org-graph/show) ("The graph around it" . +org-graph/center) ("--")
                            ("Mark, or not" . +org-graph/mark) ("Pin, or let go" . +org-graph/pin) ("Hide" . +org-graph/hide) ("--")
                            ("Link it to another…" . +org-graph/link) ("Make a mention a link…" . +org-graph/link-mention) ("Tag…" . +org-graph/tag)
                            ("New note, linked…" . +org-graph/new-note) ("Copy a link to it" . +org-graph/copy-link) ("--")
                            ("Timeline: who changed its note" . +org-graph/timeline) ("Story of its line" . +org-graph/story)
                            ("Authors beside the lines, or not" . +org-graph/authors) ("--")
                            ("The way to another…" . +org-graph/path) ("Ask about it…" . +org-graph/ask)))
                     '("Graph"
                       ("" ("All in view" . +org-graph/fit) ("Whole vault, or around" . +org-graph/whole)
                        ("Notes, or headings too" . +org-graph/level) ("Show the hidden" . +org-graph/show-hidden) ("--")
                        ("Find a note…" . +org-graph/find) ("Insights…" . +org-graph/insights) ("How it grew" . +org-graph/grow) ("--")
                        ("Settings…" . +org-graph/settings) ("All keys…" . +org-graph/menu)))))))
      (when choice (call-interactively choice)))))

(defun +org-graph/toggle-files () "Linked files that aren't notes too, or not." (interactive) (+org-graph-change 'files))
(defun +org-graph/toggle-mentions () "Names without a link as dashed lines, or not." (interactive) (+org-graph-change 'mentions))

(pcase-dolist (`(,key . ,command)
               '(("m" . +org-graph/mark) ("p" . +org-graph/pin) ("x" . +org-graph/hide) ("H" . +org-graph/show-hidden) ("w" . +org-graph/copy-link)
                 ("L" . +org-graph/link) ("U" . +org-graph/link-mention) ("t" . +org-graph/tag) ("n" . +org-graph/new-note)
                 ("e" . +org-graph/ask) ("/" . +org-graph/find) ("s" . +org-graph/search) ("P" . +org-graph/path) ("i" . +org-graph/insights)
                 ("f" . +org-graph/toggle-files) ("u" . +org-graph/toggle-mentions) ("." . +org-graph/pause) ("T" . +org-graph/grow)
                 ("," . +org-graph/settings) ("?" . +org-graph/menu) ("<down-mouse-3>" . +org-graph/context-menu) ("<mouse-3>" . ignore)))
  (keymap-set +org-graph-mode-map key command))

(provide '+org-graph-menu)
;;; +org-graph-menu.el ends here
