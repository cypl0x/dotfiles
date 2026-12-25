;;; lisp/+org-graph-view.el --- The graph of the vault: picture, mouse, keys -*- lexical-binding: t; -*-
;;
;; The picture of `+org/graph'.  Notes push each other away, links pull, and
;; the whole settles; drag a note and the rest gives way.  Each frame the
;; notes move a step and are painted anew (lisp/easel: into a canvas image,
;; or as SVG where that is missing).  At rest nothing runs.
;;
;; Everything that moves is a whole number: places are 1/256 pixels at zoom
;; 1, the screen's are quarters of a pixel.  Floats would have to be
;; collected as garbage, a pause in the middle of a movement.
;;
;; Mouse: move over a note for what it is, click opens it, drag it, drag the
;; ground, wheel zooms where the pointer is; two fingers move, a pinch zooms;
;; the right button has a menu.  Keyboard: h j k l or arrows from note to
;; note, RET opens, ? lists the rest.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'color)
(eval-and-compile
  (let ((here (file-name-directory (macroexp-file-name))))
    (require '+org-graph (expand-file-name "+org-graph" here))
    (require 'easel (expand-file-name "easel/easel" here))))

(defvar doom-data-dir)
(defvar last-event-device)
(defvar evil-normal-state-cursor)
(defvar evil-snipe-disabled-modes)
(defvar evil-emacs-state-cursor)
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function evil-make-overriding-map "ext:evil-core" (keymap &optional state copy))
(declare-function mwheel-event-window "mwheel" (event))
(declare-function org-find-property "org" (property &optional value))
(declare-function org-find-olp "org" (path &optional this-buffer))
(declare-function org-reveal "org" (&optional siblings))
(declare-function strata-blame-all-mode "ext:strata-blame" (&optional arg))

;;;; Settings

(defconst +org-graph-settings
  '((layout "Arranged" free (free rings time groups)
            "free: by the links; rings: by distance from the note in the middle; time: by when a note was begun; groups: each group a place")
    (level "Nodes" notes (notes headings)
           "notes: each note one node; headings: a heading that links or is linked is a node of its own, under its note")
    (via "Heading links" all (all id text)
         "Which links lead to a heading: all; id: by id: or #custom-id; text: by the heading's words (*Heading, roam:Title)")
    (color "Colour by" group (group note state cluster age tasks)
           "group: first tag or folder; note: each note and its headings a hue; state: TODO, DONE …; cluster: notes that link among themselves; age: last change; tasks: open tasks")
    (size "Size by" links (links words tasks same) "What makes a note large.")
    (files "Files" nil bool "Linked files that aren't notes (images, PDFs) too.")
    (mentions "Unlinked mentions" t bool "Dashed: a note that names another without a link to it.")
    (lonely "Notes without links" t bool "Also what nothing leads to.")
    (arrows "Arrows" nil bool "Which way a link goes.")
    (badges "Task marks" t bool "A small mark at notes with open tasks.")
    (push "Push" 100 (10 400 25) "How hard notes push each other away, in percent.")
    (length "Link length" 70 (20 300 10) "How long a link is at rest, in pixels.")
    (pull "Link pull" 100 (10 300 25) "How hard a link pulls, in percent.")
    (middle "To the middle" 100 (0 400 25) "How hard everything is drawn to the middle, in percent.")
    (node "Note size" 100 (40 300 20) "In percent.")
    (line "Line width" 100 (40 400 20) "In percent.")
    (text "Text size" 13 (8 28 1) "In pixels.")
    (labels "Names" 100 (0 400 25) "How many names are shown, in percent of what fits.")
    (fade "Fade" 80 (0 95 10) "How far the rest fades behind the note under the pointer, in percent.")
    (animate "Movement" t bool "Off: the settled picture at once."))
  "Each setting: (KEY NAME DEFAULT KIND DOC).
KIND is a list of choices, `bool', or (LOWEST HIGHEST STEP).")

(defvar +org-graph-options-file
  (expand-file-name "org-graph.eld" (or (bound-and-true-p doom-data-dir) user-emacs-directory))
  "Where the settings are kept.")
(defvar +org-graph-options 'unread
  "The settings that differ from `+org-graph-settings': an alist.")

(defun +org-graph--options ()
  "The settings that differ, read from their file the first time."
  (when (eq +org-graph-options 'unread)
    (setq +org-graph-options
          (ignore-errors (with-temp-buffer (insert-file-contents +org-graph-options-file) (read (current-buffer))))))
  +org-graph-options)

(defvar-local +org-graph--own nil
  "Settings that hold in this buffer only: an alist of (KEY . VALUE).
A graph opened with a setting of its own (`+vault/graph': headings) keeps
it, and changing it there changes it there, not for every graph.")

(defun +org-graph-get (key)
  "The value of the setting KEY."
  (cond ((assq key +org-graph--own) (cdr (assq key +org-graph--own)))
        ((assq key (+org-graph--options)) (cdr (assq key (+org-graph--options))))
        (t (nth 2 (assq key +org-graph-settings)))))

(defun +org-graph-set (key value)
  "Set KEY to VALUE and remember it.
A setting this buffer has of its own is changed for this buffer only."
  (if (assq key +org-graph--own) (setf (alist-get key +org-graph--own) value)
    (+org-graph--set key value)))

(defun +org-graph--set (key value)
  "Set KEY to VALUE for every graph and remember it."
  (+org-graph--options)
  (setq +org-graph-options (assq-delete-all key +org-graph-options))
  (unless (equal value (nth 2 (assq key +org-graph-settings))) (push (cons key value) +org-graph-options))
  (with-temp-file +org-graph-options-file (prin1 +org-graph-options (current-buffer))))

;;;; What a view holds

(cl-defstruct (+org-graph-view (:conc-name +gv-) (:constructor +org-graph--make-view) (:copier nil))
  picture (shapes (easel-shapes))
  all graph mentions-known              ; the vault; the part shown
  center (depth 1) whole                ; around which note, how far, or everything
  (n 0) files nodes index               ; the notes shown, numbered
  x y vx vy mass held                   ; places and speeds
  tx ty hops                            ; where a layout wants them
  from to dashed tree both near degree  ; links, by number; TREE: a heading under its note
  radius color                          ; 0xRRGGBB
  legend off                            ; (KEY NAME COLOR COUNT), and the KEYs clicked away
  sx sy sr                              ; on the screen
  (zoom 1.0) (ox 0) (oy 0)              ; the camera
  zoom-to ox-to oy-to (fit t)           ; where it goes; FIT: keep all in view
  (px 0) (py 0)                         ; it glides on
  (alpha 0.0) (fade 0.0) shown          ; heat; how far SHOWN, a bool-vector, stands out
  labels                                ; (NUMBER DX DY)
  hover selected dragged                ; numbers
  marked pinned hidden                  ; files
  lit lit-why route                     ; files made to stand out, why, a path
  timer (frame-ms 0.0) (skipped 0) (frames 0) paused
  until dates)                          ; time-lapse; marks of the time layout

(defvar-local +org-graph--view nil "The view this buffer shows.")
(defvar +org-graph--places (make-hash-table :test #'equal)
  "File to (X . Y): where a note was, for the next time.")

(defun +org-graph--current ()
  "The view of this buffer, or an error."
  (or +org-graph--view (user-error "This is no graph; SPC n r g opens one")))

(defsubst +org-graph--node (v i) "The plist of note I of V." (aref (+gv-nodes v) i))
(defsubst +org-graph--file (v i) "The file of note I of V." (aref (+gv-files v) i))
(defsubst +org-graph--note-p (node)
  "Whether NODE is a note or a heading of one, not a file."
  (memq (plist-get node :kind) '(note heading)))
(defsubst +org-graph--heading-p (node) "Whether NODE is a heading." (eq (plist-get node :kind) 'heading))

(defun +org-graph--read-all ()
  "The vault as the settings want it read: by notes, or by headings."
  (if (eq (+org-graph-get 'level) 'headings) (+org-graph-read-headings nil (+org-graph-get 'via)) (+org-graph-read)))

;;;; Colours

(defconst +org-graph-hues
  '((dark "#338ced" "#e76624" "#00a888" "#d28e05" "#e24d8b" "#0aac23" "#9887ef" "#eb6263")
    (light "#257de0" "#f47230" "#00b894" "#f2a600" "#ee7fac" "#008a17" "#6a4ce2" "#ec4647"))
  "Hues for groups, in this order; neighbours told apart by the colour-blind.")

(defun +org-graph--rgb (color)
  "COLOR as 0xRRGGBB."
  (logand (easel-color color) #xffffff))

(defun +org-graph--face (face attribute fallback)
  "FACE's ATTRIBUTE as 0xRRGGBB, else FALLBACK."
  (let ((c (face-attribute face attribute nil t)))
    (+org-graph--rgb (if (and (stringp c) (color-defined-p c)) c fallback))))

(defun +org-graph--dark-p ()
  "Whether the theme is dark."
  (let ((bg (+org-graph--face 'default :background "#ffffff")))
    (< (+ (* 3 (logand (ash bg -16) 255)) (* 6 (logand (ash bg -8) 255)) (logand bg 255)) 1280)))

(defun +org-graph--mix (a b share)
  "The colour SHARE (0 to 1) of the way from A to B, all 0xRRGGBB."
  (let ((mixed 0))
    (dolist (shift '(-16 -8 0) mixed)
      (let ((x (logand (ash a shift) 255)) (y (logand (ash b shift) 255)))
        (setq mixed (logior mixed (ash (round (+ x (* share (- y x)))) (- shift))))))))

(defun +org-graph--clusters (v)
  "For each note of V the most linked note of the cluster it is in.
A cluster has more links inside than chance would give (modularity): each
note goes where it gains most, until none moves; then whole clusters do."
  (let* ((n (+gv-n v)) (own (make-vector n 0)) (weight (make-vector n 0.0)) (near (make-vector n nil)) (links 0.0) (merged t))
    (dotimes (i n)
      (aset own i i)
      (aset near i (mapcar (lambda (j) (cons j 1.0)) (aref (+gv-near v) i)))
      (aset weight i (float (length (aref near i))))
      (cl-incf links (aref weight i)))
    (while (and merged (> links 0))
      (setq merged nil)
      ;; HOME: the cluster of each member; a member is a note, later a cluster.
      (let* ((home (make-vector n 0)) (total (copy-sequence weight)) (moved t) (rounds 0))
        (dotimes (i n) (aset home i i))
        (while (and moved (< rounds 20))
          (setq moved nil rounds (1+ rounds))
          (dotimes (i n)
            (when (aref near i)
              (let ((to (make-hash-table)) (from (aref home i)) (k (aref weight i)) best (most 1e-9))
                (pcase-dolist (`(,j . ,w) (aref near i)) (unless (= i j) (cl-incf (gethash (aref home j) to 0.0) w)))
                (cl-decf (aref total from) k)
                (let ((stay (- (gethash from to 0.0) (/ (* k (aref total from)) links))))
                  (maphash (lambda (c w) (let ((gain (- w (/ (* k (aref total c)) links) stay)))
                                           (when (and (/= c from) (> gain most)) (setq most gain best c))))
                           to))
                (cl-incf (aref total (or best from)) k)
                (when best (aset home i best) (setq moved t merged t))))))
        (when merged
          ;; Each cluster is one member of the next round.
          (dotimes (i n) (aset own i (aref home (aref own i))))
          (let ((sums (make-vector n nil)) (next (make-vector n nil)))
            (dotimes (i n)
              (pcase-dolist (`(,j . ,w) (aref near i))
                (let ((h (or (aref sums (aref home i)) (aset sums (aref home i) (make-hash-table)))))
                  (cl-incf (gethash (aref home j) h 0.0) w))))
            (dotimes (i n)
              (when (aref sums i) (maphash (lambda (j w) (push (cons j w) (aref next i))) (aref sums i)))
              (aset weight i (cl-loop for (_ . w) in (aref next i) sum w)))
            (setq near next)))))
    ;; Named by its most linked note.
    (let ((chief (make-vector n nil)))
      (dotimes (i n)
        (let ((c (aref own i)))
          (when (and (+org-graph--note-p (+org-graph--node v i))
                     (or (null (aref chief c)) (> (aref (+gv-degree v) i) (aref (+gv-degree v) (aref chief c)))))
            (aset chief c i))))
      (dotimes (i n) (aset own i (or (aref chief (aref own i)) i))))
    own))

(defconst +org-graph--no-hue '("no tag" "no state" "a note")
  "What notes are coloured by that says nothing: these share the gray.")

(defun +org-graph--key-of (node)
  "What NODE is coloured by, as the settings say: a string, or nil for a file."
  (and (+org-graph--note-p node)
       (pcase (+org-graph-get 'color)
         ('note (or (plist-get node :note) (plist-get node :title)))
         ('state (cond ((not (+org-graph--heading-p node)) "a note") ((plist-get node :state)) (t "no state")))
         (_ (if (equal (plist-get node :group) "") "no tag" (plist-get node :group))))))

(defun +org-graph--key (v i clusters)
  "What note I of V is coloured by: a string, or nil for a file; see CLUSTERS."
  (if clusters (plist-get (+org-graph--node v (aref clusters i)) :title)
    (+org-graph--key-of (+org-graph--node v i))))

(defun +org-graph--steps (v)
  "Colours by a quantity: one hue, five steps.  Fill V's colours and legend."
  (let* ((age (eq (+org-graph-get 'color) 'age)) (now (float-time))
         (bg (+org-graph--face 'default :background "#ffffff"))
         (hue (+org-graph--rgb (nth 1 (assq (if (+org-graph--dark-p) 'dark 'light) +org-graph-hues))))
         (steps (cl-loop for s in '(0.32 0.49 0.66 0.83 1.0) collect (+org-graph--mix bg hue s)))
         (names (if age '("older" "a year" "a quarter" "a month" "a week") '("none open" "1" "2–4" "5–9" "10 and more")))
         (counts (make-vector 5 0)))
    (dotimes (i (+gv-n v))
      (let* ((node (+org-graph--node v i))
             (step (if (not (+org-graph--note-p node)) nil
                     (if age (let ((days (/ (- now (plist-get node :time)) 86400)))
                               (cond ((< days 7) 4) ((< days 31) 3) ((< days 92) 2) ((< days 366) 1) (t 0)))
                       (let ((open (plist-get node :open))) (cond ((> open 9) 4) ((> open 4) 3) ((> open 1) 2) ((> open 0) 1) (t 0)))))))
        (when step (cl-incf (aref counts step)))
        (aset (+gv-color v) i (if step (nth step steps) (+org-graph--face 'shadow :foreground "#888888")))))
    (setf (+gv-legend v)
          (cl-loop for s from 4 downto 0 unless (zerop (aref counts s))
                   collect (list nil (nth s names) (nth s steps) (aref counts s))))))

(defun +org-graph--paint-groups (v)
  "Colours by group or cluster.  Fill V's colours and legend.
A group keeps its hue whatever is shown: the hues go by the whole vault.  The
ninth group and on share a gray."
  (let* ((clusters (and (eq (+org-graph-get 'color) 'cluster) (+org-graph--clusters v)))
         (gray (+org-graph--face 'shadow :foreground "#888888"))
         (counts (make-hash-table :test #'equal)) (shown (make-hash-table :test #'equal)) names hues legend)
    (if clusters (dotimes (i (+gv-n v)) (when (aref (+gv-near v) i) (cl-incf (gethash (+org-graph--key v i clusters) counts 0))))
      (maphash (lambda (_ node) (when-let* ((key (+org-graph--key-of node))) (cl-incf (gethash key counts 0))))
               (car (+gv-all v))))
    (maphash (lambda (k c) (unless (or (member k +org-graph--no-hue) (and clusters (< c 2))) (push (cons k c) names))) counts)
    (setq names (sort (mapcar #'car (seq-take (sort names (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string< (car a) (car b))))))
                                              8))
                      #'string<)
          hues (cl-mapcar (lambda (name hue) (cons name (+org-graph--rgb hue)))
                          names (cdr (assq (if (+org-graph--dark-p) 'dark 'light) +org-graph-hues))))
    (dotimes (i (+gv-n v))
      (let ((key (+org-graph--key v i clusters)))
        (when (or key clusters) (cl-incf (gethash key shown 0)))
        (aset (+gv-color v) i (or (cdr (assoc key hues)) gray))))
    ;; What was clicked away stays in the legend, to be clicked back.
    (dolist (name names)
      (when (or (gethash name shown) (member name (+gv-off v)))
        (push (list (and (not clusters) (eq (+org-graph-get 'color) 'group) name) name (cdr (assoc name hues)) (gethash name shown 0)) legend)))
    (let ((rest 0))
      (maphash (lambda (k c) (unless (assoc k hues) (cl-incf rest c))) shown)
      (when (> rest 0) (push (list nil (if clusters "alone" "other") gray rest) legend)))
    (setf (+gv-legend v) (nreverse legend))))

(defun +org-graph--colors (v)
  "Colour V's notes as the settings say."
  (if (memq (+org-graph-get 'color) '(age tasks)) (+org-graph--steps v) (+org-graph--paint-groups v)))

;;;; From the vault to numbered notes

(defun +org-graph--part (v)
  "The part of the vault V shows, as (NODES . EDGES)."
  (let* ((all (+gv-all v)) (files (+org-graph-get 'files)) (nodes (car all))
         (graph (if (or (+gv-whole v) (null (gethash (+gv-center v) nodes)))
                    (if files all (+org-graph--filter all (lambda (f) (+org-graph--note-p (gethash f nodes)))))
                  (+org-graph-local all (+gv-center v) (+gv-depth v) files))))
    (when (or (+gv-hidden v) (+gv-off v) (+gv-until v))
      (setq graph (+org-graph--filter
                   graph (lambda (f)
                           (let ((node (gethash f nodes)))
                             (not (or (member f (+gv-hidden v))
                                      (and (+org-graph--note-p node) (member (plist-get node :group) (+gv-off v)))
                                      (and (+gv-until v) (+org-graph--note-p node) (> (plist-get node :born) (+gv-until v))))))))))
    (unless (and (+org-graph-get 'lonely) (not (+gv-until v)))
      (let ((linked (make-hash-table :test #'equal)))
        (dolist (e (cdr graph)) (puthash (car e) t linked) (puthash (cdr e) t linked))
        ;; A note with a linked heading is no lonely one.
        (maphash (lambda (_ node) (when (plist-get node :parent) (puthash (plist-get node :parent) t linked))) (car graph))
        (setq graph (+org-graph--filter
                     graph (lambda (f) (or (gethash f linked) (equal f (+gv-center v))
                                           (and (+gv-until v) (+org-graph--note-p (gethash f nodes)))))))))
    graph))

(defun +org-graph--size (node degree)
  "The radius of NODE with DEGREE links, in quarters of a pixel."
  (let ((by (+org-graph-get 'size)) (percent (+org-graph-get 'node)))
    (round (* percent 0.04
              (if (not (+org-graph--note-p node)) 3.5
                (+ 5 (min 26 (pcase by
                               ('links (* 2.4 (sqrt degree)))
                               ('words (* 0.28 (sqrt (plist-get node :words))))
                               ('tasks (* 3.0 (sqrt (plist-get node :open))))
                               (_ 4)))))))))

(defun +org-graph--build (v)
  "Number the notes V shows, and give new ones a place near their neighbours."
  (+org-graph--keep-places v)
  (let* ((selected (and (+gv-selected v) (+org-graph--file v (+gv-selected v))))
         (graph (+org-graph--part v))
         (files (vconcat (sort (hash-table-keys (car graph)) #'string<)))
         (n (length files)) (index (make-hash-table :test #'equal))
         (mentions (and (+org-graph-get 'mentions) (listp (+gv-mentions-known v)) (+gv-mentions-known v)))
         ;; A heading hangs on the node it is under.
         (trees (let (out)
                  (maphash (lambda (key node)
                             (when-let* ((up (plist-get node :parent)) ((gethash up (car graph)))) (push (cons key up) out)))
                           (car graph))
                  (sort out (lambda (a b) (string< (car a) (car b))))))
         (links (append (cdr graph) trees
                        (seq-filter (lambda (e) (and (gethash (car e) (car graph)) (gethash (cdr e) (car graph)))) mentions)))
         ;; Two notes that link each other are joined by one line.
         (there (let ((h (make-hash-table :test #'equal))) (dolist (e (cdr graph) h) (puthash e t h))))
         (back (seq-filter (lambda (e) (and (gethash (cons (cdr e) (car e)) there) (string< (cdr e) (car e)))) (cdr graph)))
         (links (seq-difference links back))
         (count (length links)) (solid (- (length (cdr graph)) (length back))) (hung (+ solid (length trees))))
    (dotimes (i n) (puthash (aref files i) i index))
    (setf (+gv-graph v) graph (+gv-files v) files (+gv-n v) n (+gv-index v) index
          (+gv-nodes v) (vconcat (mapcar (lambda (f) (gethash f (car graph))) files)))
    (dolist (slot '(x y vx vy mass held tx ty degree radius color sx sy sr))
      (setf (cl-struct-slot-value '+org-graph-view slot v) (make-vector n 0)))
    (setf (+gv-near v) (make-vector n nil) (+gv-shown v) nil (+gv-hover v) nil (+gv-dragged v) nil (+gv-labels v) nil
          (+gv-from v) (make-vector count 0) (+gv-to v) (make-vector count 0) (+gv-dashed v) (make-bool-vector count nil) (+gv-tree v) (make-bool-vector count nil) (+gv-both v) (make-bool-vector count nil))
    (cl-loop for (a . b) in links for k from 0
             for i = (gethash a index) for j = (gethash b index)
             do (aset (+gv-from v) k i) (aset (+gv-to v) k j) (aset (+gv-dashed v) k (>= k hung))
             (aset (+gv-tree v) k (and (>= k solid) (< k hung)))
             (aset (+gv-both v) k (and (gethash (cons b a) there) (< k solid)))
             (cl-pushnew j (aref (+gv-near v) i)) (cl-pushnew i (aref (+gv-near v) j))
             (when (< k solid) (cl-incf (aref (+gv-degree v) i)) (cl-incf (aref (+gv-degree v) j))))
    (dotimes (i n)
      (let ((node (aref (+gv-nodes v) i)))
        (aset (+gv-radius v) i (+org-graph--size node (aref (+gv-degree v) i)))
        (aset (+gv-mass v) i (if (+org-graph--note-p node) 3 1))
        (when (member (aref files i) (+gv-pinned v)) (aset (+gv-held v) i 1))))
    (+org-graph--settle-in v)
    (+org-graph--colors v)
    (+org-graph--aim v)
    (setf (+gv-selected v) (and selected (gethash selected index)))))

(defun +org-graph--keep-places (v)
  "Remember where V's notes are."
  (dotimes (i (+gv-n v))
    (puthash (+org-graph--file v i) (cons (aref (+gv-x v) i) (aref (+gv-y v) i)) +org-graph--places)))

(defun +org-graph--settle-in (v)
  "Places for V's notes: the old ones, else beside a neighbour, else in a spiral.
The same notes always begin at the same places."
  (let (new)
    (dotimes (i (+gv-n v))
      (if-let* ((p (gethash (+org-graph--file v i) +org-graph--places)))
          (progn (aset (+gv-x v) i (car p)) (aset (+gv-y v) i (cdr p)))
        (push i new)))
    (setf (+gv-alpha v) (if new 1.0 0.12))
    (dolist (i (nreverse new))
      (let* ((turn (* 2.399963 i)) (beside (seq-find (lambda (j) (not (memq j new))) (aref (+gv-near v) i)))
             (beside (and beside (or (/= 0 (aref (+gv-x v) beside)) (/= 0 (aref (+gv-y v) beside))) beside))
             (far (if beside 40 (* 26 (sqrt (+ i 0.5))))))
        (aset (+gv-x v) i (+ (if beside (aref (+gv-x v) beside) 0) (round (* 256 far (cos turn)))))
        (aset (+gv-y v) i (+ (if beside (aref (+gv-y v) beside) 0) (round (* 256 far (sin turn)))))))))

;;;; Forces

(defun +org-graph--hops (v i)
  "For each note of V how many links it is from note I; nil where none lead."
  (let ((hops (make-vector (+gv-n v) nil)) (edge (list i)) (d 0))
    (aset hops i 0)
    (while edge
      (cl-incf d)
      (let (next)
        (dolist (a edge)
          (dolist (b (aref (+gv-near v) a)) (unless (aref hops b) (aset hops b d) (push b next))))
        (setq edge next)))
    hops))

(defun +org-graph--aim (v)
  "Work out where the layout wants V's notes: TX and TY, or HOPS for rings."
  (let ((n (+gv-n v)) (layout (+org-graph-get 'layout)))
    (setf (+gv-hops v) nil (+gv-dates v) nil)
    (when (> n 0)
      (pcase layout
        ('rings (let ((middle (or (gethash (+gv-center v) (+gv-index v))
                                  (seq-reduce (lambda (a i) (if (> (aref (+gv-degree v) i) (aref (+gv-degree v) a)) i a))
                                              (number-sequence 0 (1- n)) 0))))
                  (setf (+gv-hops v) (+org-graph--hops v middle))))
        ('time (let* ((born (lambda (i) (or (plist-get (+org-graph--node v i) :born)
                                            (cl-loop for j in (aref (+gv-near v) i) for b = (plist-get (+org-graph--node v j) :born)
                                                     when b minimize b)
                                            (float-time))))
                      (times (cl-loop for i below n collect (funcall born i)))
                      (first (apply #'min times)) (span (max 86400.0 (- (apply #'max times) first)))
                      (width (* 256 (max 1200 (* 140 (sqrt n))))))
                 (cl-loop for i below n for time in times
                          do (aset (+gv-tx v) i (round (* width (- (/ (- time first) span) 0.5)))))
                 (setf (+gv-dates v)
                       (cl-loop for k to 4 for share = (/ k 4.0)
                                collect (cons (round (* width (- share 0.5)))
                                              (let ((system-time-locale "C"))
                                                (format-time-string (if (< span (* 86400 90)) "%e %b" "%b %Y") (+ first (* share span)))))))))
        ('groups (let* ((keys (delete-dups (mapcar (lambda (i) (+org-graph--key v i nil)) (number-sequence 0 (1- n)))))
                        (keys (sort (delq nil keys) #'string<)) (count (max 1 (length keys)))
                        (far (* 256 (if (= count 1) 0 (+ 90 (* 32 count))))))
                   (dotimes (i n)
                     (let* ((key (or (+org-graph--key v i nil)
                                     (cl-loop for j in (aref (+gv-near v) i) thereis (+org-graph--key v j nil))))
                            (turn (/ (* 2 float-pi (or (cl-position key keys :test #'equal) 0)) count)))
                       (aset (+gv-tx v) i (round (* 1.5 far (cos turn))))
                       (aset (+gv-ty v) i (round (* far (sin turn))))))))))))

(defun +org-graph--repel (n x y vx vy mass strength)
  "Let all N notes at X, Y push each other away: change VX and VY.
The push falls with the distance; MASS says how much of it a note gives,
STRENGTH how much in all."
  (let ((i 0))
    (while (< i n)
      (let ((xi (aref x i)) (yi (aref y i)) (mi (aref mass i)) (ax 0) (ay 0) (j (1+ i)))
        (while (< j n)
          (let* ((dx (- xi (aref x j))) (dy (- yi (aref y j)))
                 ;; Two at one place part too, always in the same direction.
                 (dx (if (and (= dx 0) (= dy 0)) (1+ i) dx))
                 (push (/ strength (+ (* dx dx) (* dy dy) 4194304)))
                 (fx (ash (* dx push) -20)) (fy (ash (* dy push) -20)) (mj (aref mass j)))
            (setq ax (+ ax (* fx mj)) ay (+ ay (* fy mj)))
            (aset vx j (- (aref vx j) (* fx mi)))
            (aset vy j (- (aref vy j) (* fy mi))))
          (setq j (1+ j)))
        (aset vx i (+ (aref vx i) ax))
        (aset vy i (+ (aref vy i) ay)))
      (setq i (1+ i)))))

(defun +org-graph--spring (from to dashed degree x y vx vy length pull)
  "Let the links FROM - TO pull their notes towards LENGTH apart.
A note with a small DEGREE gives way, one with many links hardly does; DASHED
links pull weakly.  X, Y, VX, VY as in `+org-graph--repel'; PULL: 0 to 1."
  (dotimes (k (length from))
    (let* ((a (aref from k)) (b (aref to k))
           (dx (- (aref x b) (aref x a))) (dy (- (aref y b) (aref y a)))
           (d (max 256.0 (sqrt (+ (* dx dx) (* dy dy)))))
           (da (max 1 (aref degree a))) (db (max 1 (aref degree b)))
           (f (* (/ (- d length) d) (/ pull (min da db)) (if (aref dashed k) 0.3 1.0)))
           (share (/ (float da) (+ da db))))
      (aset vx b (- (aref vx b) (round (* dx f share)))) (aset vy b (- (aref vy b) (round (* dy f share))))
      (aset vx a (+ (aref vx a) (round (* dx f (- 1 share))))) (aset vy a (+ (aref vy a) (round (* dy f (- 1 share))))))))

(defun +org-graph--draw-in (v)
  "Draw V's notes to where the layout wants them, or to the middle."
  (let* ((layout (+org-graph-get 'layout)) (hops (+gv-hops v)) (alpha (+gv-alpha v))
         (x (+gv-x v)) (y (+gv-y v)) (vx (+gv-vx v)) (vy (+gv-vy v)) (tx (+gv-tx v)) (ty (+gv-ty v))
         (g (* alpha 0.01 (+org-graph-get 'middle)))
         ;; Windows are wider than high: so is the graph.
         (gx (round (* 1024 (pcase layout ('free (* 0.045 g)) ('time (* 0.6 alpha)) ('groups (* 0.25 alpha)) (_ 0)))))
         (gy (round (* 1024 (pcase layout ('free (* 0.08 g)) ('time (* 0.12 g)) ('groups (* 0.25 alpha)) (_ 0))))))
    (if hops
        (dotimes (i (+gv-n v))
          (let* ((xi (aref x i)) (yi (aref y i)) (d (max 1.0 (sqrt (+ (* xi xi) (* yi yi)))))
                 (want (* 256 1.7 (+org-graph-get 'length) (or (aref hops i) 5)))
                 (f (* 0.5 alpha (/ (- want d) d))))
            (aset vx i (+ (aref vx i) (round (* xi f)))) (aset vy i (+ (aref vy i) (round (* yi f))))))
      (dotimes (i (+gv-n v))
        (aset vx i (+ (aref vx i) (ash (* gx (- (aref tx i) (aref x i))) -10)))
        (aset vy i (+ (aref vy i) (ash (* gy (- (aref ty i) (aref y i))) -10)))))))

(defun +org-graph--step (v)
  "Move V's notes one step, and cool."
  (let* ((n (+gv-n v)) (x (+gv-x v)) (y (+gv-y v)) (vx (+gv-vx v)) (vy (+gv-vy v)) (held (+gv-held v)) (alpha (+gv-alpha v))
         (rings (+gv-hops v)))
    (+org-graph--repel n x y vx vy (+gv-mass v)
                       (ash (round (* alpha (if rings 5 50) (if rings 1 0.1) (+org-graph-get 'push) (/ (+org-graph-get 'length) 70.0) 0.6)) 36))
    (+org-graph--spring (+gv-from v) (+gv-to v) (+gv-dashed v) (+gv-degree v) x y vx vy
                        (* 256 (+org-graph-get 'length))
                        (* alpha 0.01 (+org-graph-get 'pull) (if (eq (+org-graph-get 'layout) 'free) 1.0 0.15)))
    (+org-graph--draw-in v)
    (dotimes (i n)
      (if (/= 0 (aref held i)) (progn (aset vx i 0) (aset vy i 0))
        (let ((sx (max -15360 (min 15360 (/ (* 6 (aref vx i)) 10)))) (sy (max -15360 (min 15360 (/ (* 6 (aref vy i)) 10)))))
          (aset vx i sx) (aset vy i sy)
          (aset x i (+ (aref x i) sx)) (aset y i (+ (aref y i) sy)))))
    ;; While one is dragged the rest stays warm and gives way.
    (setf (+gv-alpha v) (+ alpha (* 0.035 (- (if (+gv-dragged v) 0.35 0.0) alpha))))))

(defconst +org-graph--cold 0.006 "The heat at which the notes rest.")

;;;; The camera

(defsubst +org-graph--width (v) "V's width in quarters of a pixel." (* 4 (easel-picture-width (+gv-picture v))))
(defsubst +org-graph--height (v) "V's height in quarters of a pixel." (* 4 (easel-picture-height (+gv-picture v))))

(defun +org-graph--fit-camera (v)
  "Aim V's camera so that all is in view."
  (when (> (+gv-n v) 0)
    (let* ((xs (append (+gv-x v) nil)) (ys (append (+gv-y v) nil))
           (x0 (apply #'min xs)) (x1 (apply #'max xs)) (y0 (apply #'min ys)) (y1 (apply #'max ys))
           (w (+org-graph--width v)) (h (+org-graph--height v))
           ;; Room for discs and names at the edge.
           (zoom (max 0.05 (min 1.7 (/ (* 64.0 (- w (min 640 (/ w 3)))) (max 1 (- x1 x0))) (/ (* 64.0 (- h (min 400 (/ h 3)))) (max 1 (- y1 y0)))))))
      (setf (+gv-zoom-to v) zoom
            (+gv-ox-to v) (- (/ w 2) (round (* zoom (/ (+ x0 x1) 128))))
            (+gv-oy-to v) (- (/ h 2) (round (* zoom (/ (+ y0 y1) 128))))))))

(defun +org-graph--look-at-all (v)
  "Put V's camera where all is in view, at once."
  (when (> (+gv-n v) 0)
    (+org-graph--fit-camera v)
    (setf (+gv-zoom v) (float (+gv-zoom-to v)) (+gv-ox v) (+gv-ox-to v) (+gv-oy v) (+gv-oy-to v) (+gv-zoom-to v) nil)))

(defun +org-graph--glide (v)
  "Move V's camera a step towards where it goes; nil when it is there."
  (when (+gv-fit v) (+org-graph--fit-camera v))
  (cond
   ((+gv-zoom-to v)
    (let* ((still (not (+org-graph-get 'animate))) (share (if still 1.0 0.3))
           (dz (- (+gv-zoom-to v) (+gv-zoom v))) (dx (- (+gv-ox-to v) (+gv-ox v))) (dy (- (+gv-oy-to v) (+gv-oy v))))
      (if (or still (and (< (abs dz) (* 0.003 (+gv-zoom v))) (< (abs dx) 4) (< (abs dy) 4)))
          (progn (setf (+gv-zoom v) (float (+gv-zoom-to v)) (+gv-ox v) (+gv-ox-to v) (+gv-oy v) (+gv-oy-to v) (+gv-zoom-to v) nil)
                 nil)
        (cl-incf (+gv-zoom v) (* share dz))
        (cl-incf (+gv-ox v) (round (* share dx))) (cl-incf (+gv-oy v) (round (* share dy)))
        t)))
   ((or (> (abs (+gv-px v)) 2) (> (abs (+gv-py v)) 2))
    (cl-incf (+gv-ox v) (round (+gv-px v))) (cl-incf (+gv-oy v) (round (+gv-py v)))
    (setf (+gv-px v) (* 0.88 (+gv-px v)) (+gv-py v) (* 0.88 (+gv-py v)))
    t)))

(defun +org-graph--zoom-at (v factor x y)
  "Zoom V by FACTOR and keep the point X, Y of the screen where it is."
  (let* ((from (or (+gv-zoom-to v) (+gv-zoom v))) (zoom (max 0.05 (min 8.0 (* from factor)))) (share (/ zoom from))
         (ox (if (+gv-zoom-to v) (+gv-ox-to v) (+gv-ox v))) (oy (if (+gv-zoom-to v) (+gv-oy-to v) (+gv-oy v))))
    (setf (+gv-fit v) nil (+gv-zoom-to v) zoom
          (+gv-ox-to v) (round (- x (* share (- x ox)))) (+gv-oy-to v) (round (- y (* share (- y oy)))))
    (+org-graph--wake v)))

(defun +org-graph--pan (v dx dy)
  "Move what V shows by DX, DY quarters of a pixel."
  (setf (+gv-fit v) nil (+gv-zoom-to v) nil)
  (cl-incf (+gv-ox v) (round dx)) (cl-incf (+gv-oy v) (round dy)))

(defun +org-graph--project (v)
  "Work out where V's notes are on the screen."
  (let ((x (+gv-x v)) (y (+gv-y v)) (sx (+gv-sx v)) (sy (+gv-sy v)) (sr (+gv-sr v)) (radius (+gv-radius v))
        (k (round (* 1024 (+gv-zoom v)))) (r (round (* 1024 (max 0.45 (min 2.2 (sqrt (+gv-zoom v))))))) (ox (+gv-ox v)) (oy (+gv-oy v)))
    (dotimes (i (+gv-n v))
      (aset sx i (+ ox (ash (* k (aref x i)) -16)))
      (aset sy i (+ oy (ash (* k (aref y i)) -16)))
      (aset sr i (ash (* r (aref radius i)) -10)))))

(defun +org-graph--at (v x y)
  "The number of the note of V at X, Y on the screen (quarters), or nil.
It need not be hit exactly: six pixels around it count too."
  (let (best (least 24))
    (dotimes (i (+gv-n v))
      (let* ((dx (- x (aref (+gv-sx v) i))) (dy (- y (aref (+gv-sy v) i)))
             (d (- (sqrt (+ (* dx dx) (* dy dy))) (aref (+gv-sr v) i))))
        (when (<= d least) (setq least d best i))))
    best))

;;;; Names

(defun +org-graph--name (v i)
  "What is written at note I of V."
  (let ((node (+org-graph--node v i)))
    (truncate-string-to-width (if (+org-graph--note-p node) (plist-get node :title) (file-name-nondirectory (+org-graph--file v i)))
                              34 nil nil "…")))

(defun +org-graph--label-order (v)
  "V's notes, those first whose names matter most."
  (let* ((n (+gv-n v)) (first (delq nil (list (+gv-hover v) (+gv-selected v)))) (shown (+gv-shown v))
         (most (round (* 0.01 (+org-graph-get 'labels) (max 16 (/ (* (+org-graph--width v) (+org-graph--height v)) 260000)))))
         (weight (lambda (i) (+ (if (memq i first) 100000 0) (if (and shown (aref shown i)) 10000 0)
                                (if (+org-graph--note-p (+org-graph--node v i)) 1000 0) (aref (+gv-degree v) i))))
         (order (sort (number-sequence 0 (1- n)) (lambda (a b) (> (funcall weight a) (funcall weight b))))))
    (seq-take (seq-filter (lambda (i) (or (memq i first) (and shown (aref shown i)) (+org-graph--note-p (+org-graph--node v i))
                                          (> (+gv-zoom v) 1.4)))
                          order)
              (max (length first) most))))

(defun +org-graph--choose-labels (v)
  "Choose the names V shows, and where, so that none covers another."
  (let* ((size (* 4 (+org-graph-get 'text))) (high (round (* 1.25 size))) (w (+org-graph--width v)) (h (+org-graph--height v))
         (sx (+gv-sx v)) (sy (+gv-sy v)) (sr (+gv-sr v)) (n (+gv-n v)) taken labels)
    (dolist (i (and (> n 0) (+org-graph--label-order v)))
      (let* ((x (aref sx i)) (y (aref sy i)) (r (aref sr i)) (wide (round (* 0.56 size (string-width (+org-graph--name v i)))))
             (must (or (eq i (+gv-hover v)) (eq i (+gv-selected v)))) done)
        (when (and (< 0 x w) (< 0 y h))
          (cl-loop
           for (dx dy) in (list (list 0 (+ r (/ high 2) 6)) (list 0 (- (+ r (/ high 2) 6)))
                                (list (+ r (/ wide 2) 16) 0) (list (- (+ r (/ wide 2) 16)) 0))
           until done
           do (let ((x0 (- (+ x dx) (/ wide 2))) (x1 (+ x dx (/ wide 2))) (y0 (- (+ y dy) (/ high 2))) (y1 (+ y dy (/ high 2))))
                (when (or must
                          (and (> x0 0) (< x1 w) (> y0 0) (< y1 h)
                               (cl-loop for (a0 b0 a1 b1) in taken never (and (< x0 a1) (> x1 a0) (< y0 b1) (> y1 b0)))
                               (let ((j 0) (free t))
                                 (while (and free (< j n))
                                   (let ((jx (aref sx j)) (jy (aref sy j)) (jr (aref sr j)))
                                     (when (and (/= j i) (< x0 (+ jx jr)) (> x1 (- jx jr)) (< y0 (+ jy jr)) (> y1 (- jy jr)))
                                       (setq free nil)))
                                   (setq j (1+ j)))
                                 free)))
                  (setq done t)
                  (push (list x0 y0 x1 y1) taken)
                  (push (list i dx dy) labels)))))))
    (setf (+gv-labels v) labels)))

;;;; Drawing

(defsubst +org-graph--with (rgb alpha)
  "RGB with ALPHA from 0 to 255."
  (logior (ash alpha 24) rgb))

(defun +org-graph--stand-out (v)
  "Work out which notes of V stand out: those around the one pointed at, a
path, what a search or the assistant marked, or those around the chosen one."
  (let ((middle (or (+gv-dragged v) (+gv-hover v))) (files (or (+gv-route v) (+gv-lit v))) (n (+gv-n v)))
    (unless (or middle files) (setq middle (+gv-selected v)))
    (when (or middle files)
      (let ((shown (make-bool-vector n nil)))
        (if middle (progn (aset shown middle t) (dolist (j (aref (+gv-near v) middle)) (aset shown j t)))
          (dolist (f files) (when-let* ((i (gethash f (+gv-index v)))) (aset shown i t))))
        shown))))

(defun +org-graph--arrow (shapes x1 y1 x2 y2 r color)
  "Add to SHAPES the head of an arrow from X1 Y1 to X2 Y2 in COLOR.
It ends at the disc with radius R there."
  (let* ((dx (- x2 x1)) (dy (- y2 y1)) (d (sqrt (+ (* dx dx) (* dy dy)))))
    (when (> d (+ r 60))
      (let* ((ux (/ dx d)) (uy (/ dy d)) (tx (- x2 (* ux (+ r 8)))) (ty (- y2 (* uy (+ r 8)))) (bx (- tx (* ux 30))) (by (- ty (* uy 30))))
        (easel-triangle shapes (round tx) (round ty) (round (- bx (* uy 13))) (round (+ by (* ux 13)))
                        (round (+ bx (* uy 13))) (round (- by (* ux 13))) color)))))

(defun +org-graph--on-route (v a b)
  "Whether the files of notes A and B of V follow each other on its path."
  (let* ((route (+gv-route v)) (fa (+org-graph--file v a)) (fb (+org-graph--file v b)))
    (cl-loop for (p q) on route thereis (and q (or (and (equal p fa) (equal q fb)) (and (equal p fb) (equal q fa)))))))

(defun +org-graph--draw-links (v w h fg dim accent)
  "Add V's links to its shapes; W, H: the picture.
FG, DIM and ACCENT are colours."
  (let* ((s (+gv-shapes v)) (sx (+gv-sx v)) (sy (+gv-sy v)) (from (+gv-from v)) (to (+gv-to v)) (dashed (+gv-dashed v))
         (shown (+gv-shown v)) (fade (+gv-fade v)) (arrows (+org-graph-get 'arrows)) (both (+gv-both v)) (route (+gv-route v))
         (tree (or (+gv-tree v) (make-bool-vector (length from) nil)))
         (middle (or (+gv-dragged v) (+gv-hover v) (and (not route) (not (+gv-lit v)) (+gv-selected v))))
         (width (max 2 (round (* 0.05 (+org-graph-get 'line)))))
         (rest (+org-graph--with dim (round (* 130 (- 1 (* fade 0.01 (+org-graph-get 'fade)))))))
         ;; Under which note a heading is: thin and pale, it is no link.
         (hangs (+org-graph--with dim (round (* 75 (- 1 (* fade 0.01 (+org-graph-get 'fade)))))))
         (bright (+org-graph--with (+org-graph--mix dim fg 0.75) (round (+ 130 (* 110 fade)))))
         (way (+org-graph--with accent 255)) late)
    (dotimes (k (length from))
      (let* ((a (aref from k)) (b (aref to k)) (x1 (aref sx a)) (y1 (aref sy a)) (x2 (aref sx b)) (y2 (aref sy b)))
        (unless (or (and (< x1 0) (< x2 0)) (and (> x1 w) (> x2 w)) (and (< y1 0) (< y2 0)) (and (> y1 h) (> y2 h)))
          (if (and shown (aref shown a) (aref shown b) (or (not middle) (= a middle) (= b middle)))
              (push k late)
            (cond ((aref dashed k) (easel-dash s x1 y1 x2 y2 (max 2 (- width 1)) rest))
                  ((aref tree k) (easel-line s x1 y1 x2 y2 (max 2 (/ width 2)) hangs))
                  (t (easel-line s x1 y1 x2 y2 width rest)))
            (when (and arrows (not (aref dashed k)) (not (aref tree k))) (+org-graph--arrow s x1 y1 x2 y2 (aref (+gv-sr v) b) rest)
                  (when (aref both k) (+org-graph--arrow s x2 y2 x1 y1 (aref (+gv-sr v) a) rest)))))))
    ;; Those that stand out, over the others.
    (dolist (k late)
      (let* ((a (aref from k)) (b (aref to k)) (x1 (aref sx a)) (y1 (aref sy a)) (x2 (aref sx b)) (y2 (aref sy b))
             (on (and route (+org-graph--on-route v a b))) (color (if on way bright)))
        (cond ((aref dashed k) (easel-dash s x1 y1 x2 y2 width color))
              ((and (aref tree k) (not on)) (easel-line s x1 y1 x2 y2 (max 2 (/ width 2)) color))
              (t (easel-line s x1 y1 x2 y2 (if on (* 3 width) (+ width 2)) color)))
        (when (and arrows (not (aref dashed k)) (not (aref tree k))) (+org-graph--arrow s x1 y1 x2 y2 (aref (+gv-sr v) b) color)
              (when (aref both k) (+org-graph--arrow s x2 y2 x1 y1 (aref (+gv-sr v) a) color)))))))

(defun +org-graph--draw-notes (v w h fg bg accent warn)
  "Add V's notes to its shapes; W, H: the picture.
FG, BG, ACCENT and WARN are colours."
  (let* ((s (+gv-shapes v)) (sx (+gv-sx v)) (sy (+gv-sy v)) (sr (+gv-sr v)) (shown (+gv-shown v)) (badges (+org-graph-get 'badges))
         (pale (- 1 (* (+gv-fade v) 0.01 (+org-graph-get 'fade)))) (headings (eq (+org-graph-get 'level) 'headings)))
    (dotimes (i (+gv-n v))
      (let ((x (aref sx i)) (y (aref sy i)) (r (aref sr i)))
        (when (and (< (- r) x (+ w r)) (< (- r) y (+ h r)))
          (let* ((node (+org-graph--node v i)) (clear (or (null shown) (aref shown i))) (file (+org-graph--file v i))
                 (r (if (eq i (+gv-hover v)) (+ r 8) r))
                 (color (if clear (aref (+gv-color v) i) (+org-graph--mix bg (aref (+gv-color v) i) pale))))
            ;; A ring of the ground keeps discs and lines apart.
            (easel-circle s x y (+ r 6) (+org-graph--with bg 255))
            (easel-circle s x y r (+org-graph--with color 255))
            ;; Among headings a note has a ring around it.
            (when (and headings (eq (plist-get node :kind) 'note)) (easel-ring s x y (+ r 13) 5 (+org-graph--with color 255)))
            (when (and badges clear (> (or (plist-get node :open) 0) 0) (> r 20))
              (let ((d (round (* 0.72 r))))
                (easel-circle s (+ x d) (- y d) 18 (+org-graph--with bg 255))
                (easel-circle s (+ x d) (- y d) 12 (+org-graph--with warn 255))))
            (when (member file (+gv-pinned v)) (easel-circle s x y (max 6 (/ r 3)) (+org-graph--with bg 255)))
            (when (member file (+gv-marked v)) (easel-ring s x y (+ r 14) 10 (+org-graph--with accent 255)))
            (cond ((eq i (+gv-selected v)) (easel-ring s x y (+ r 14) 9 (+org-graph--with fg 255)))
                  ((eq i (+gv-hover v)) (easel-ring s x y (+ r 12) 6 (+org-graph--with fg 170)))
                  ((equal file (+gv-center v)) (easel-ring s x y (+ r 12) 5 (+org-graph--with fg 120))))))))))

(defun +org-graph--draw-names (v fg bg)
  "Add V's names to its shapes, in FG on BG."
  (let ((s (+gv-shapes v)) (size (* 4 (+org-graph-get 'text))) (shown (+gv-shown v)) (halo (+org-graph--with bg 255))
        (pale (- 1 (* (+gv-fade v) 0.01 (+org-graph-get 'fade)))))
    (pcase-dolist (`(,i ,dx ,dy) (+gv-labels v))
      (let ((clear (or (null shown) (aref shown i))) (chosen (or (eq i (+gv-hover v)) (eq i (+gv-selected v)))))
        (easel-text s (+ (aref (+gv-sx v) i) dx) (+ (aref (+gv-sy v) i) dy) size
                    (+org-graph--with (if clear fg (+org-graph--mix bg fg pale)) 255)
                    (if chosen 7 5) halo (+org-graph--name v i))))))

(defun +org-graph--draw (v)
  "Paint V as it is now."
  (let* ((s (+gv-shapes v)) (w (+org-graph--width v)) (h (+org-graph--height v))
         (bg (+org-graph--face 'default :background "#ffffff")) (fg (+org-graph--face 'default :foreground "#000000"))
         (dim (+org-graph--face 'shadow :foreground "#888888")) (accent (+org-graph--face 'warning :foreground "#d28e05"))
         (warn (+org-graph--face 'warning :foreground "#d28e05")))
    (+org-graph--project v)
    (easel-clear s)
    (easel-rect s 0 0 w h 0 (+org-graph--with bg 255))
    (let ((last -1000))
      (pcase-dolist (`(,x . ,name) (+gv-dates v))
        (let ((at (+ (+gv-ox v) (ash (* (round (* 1024 (+gv-zoom v))) x) -16))))
          (easel-line s at 0 at (- h 100) 2 (+org-graph--with dim 60))
          (when (> (- at last) 340)
            (easel-text s at (- h 50) 48 (+org-graph--with dim 255) 1 0 name)
            (setq last at)))))
    (+org-graph--draw-links v w h fg dim accent)
    (+org-graph--draw-notes v w h fg bg accent warn)
    (+org-graph--draw-names v fg bg)
    (when (+gv-until v)
      (easel-text s (/ w 2) 90 88 (+org-graph--with fg 255) 3 0 (let ((system-time-locale "C")) (string-trim (format-time-string "%e %B %Y" (+gv-until v))))))
    (when (= 0 (+gv-n v))
      (easel-text s (/ w 2) (/ h 2) 60 (+org-graph--with dim 255) 1 0 "No notes here (a: the whole vault, H: show the hidden again)"))
    (easel-show (+gv-picture v) s)))

;;;; Frames

(defun +org-graph--live-p (v)
  "Whether V is what its buffer shows, not one from before it was opened again."
  (when-let* ((picture (+gv-picture v)) (buffer (easel-picture-buffer picture)))
    (and (buffer-live-p buffer) (eq v (buffer-local-value '+org-graph--view buffer)))))

(defun +org-graph--window (v)
  "A window that shows V, or nil."
  (get-buffer-window (easel-picture-buffer (+gv-picture v)) 'visible))

(defun +org-graph--advance (v)
  "Move V on by one frame and paint it; nil when all is at rest."
  (let* ((hot (and (not (+gv-paused v)) (> (+gv-alpha v) +org-graph--cold)))
         (want (if (+org-graph--stand-out v) 1.0 0.0)) moving)
    (when hot
      ;; Two steps to a frame while there is time for them: it settles sooner.
      (+org-graph--step v)
      (when (and (< (+gv-frame-ms v) 24) (< (+gv-n v) 260)) (+org-graph--step v)))
    (setq moving (or (+org-graph--glide v) hot))
    (when (/= want (+gv-fade v))
      (setf (+gv-fade v) (if (> want 0) (min 1.0 (+ (+gv-fade v) 0.34)) (max 0.0 (- (+gv-fade v) 0.34))) moving t))
    (when (or (> want 0) (= 0 (+gv-fade v))) (setf (+gv-shown v) (+org-graph--stand-out v)))
    ;; Names anew at rest, and now and then on the way there.
    (cl-incf (+gv-frames v))
    (when (or (not moving) (null (+gv-labels v)) (= 0 (% (+gv-frames v) 10)))
      (+org-graph--project v)
      (+org-graph--choose-labels v))
    (unless moving (+org-graph--keep-places v))
    (+org-graph--draw v)
    moving))

(defun +org-graph--frame (v)
  "Show V's next frame, and see to the one after it."
  (when (timerp (+gv-timer v)) (cancel-timer (+gv-timer v)))
  (setf (+gv-timer v) nil)
  (when (and (+org-graph--live-p v) (+org-graph--window v))
    (with-current-buffer (easel-picture-buffer (+gv-picture v))
      ;; Keys and mouse first, but not so that nothing moves while one types.
      (if (and (input-pending-p) (< (+gv-skipped v) 3))
          (progn (cl-incf (+gv-skipped v)) (+org-graph--later v 0.01))
        (setf (+gv-skipped v) 0)
        (let* ((start (float-time)) (moving (+org-graph--advance v)))
          (redisplay)
          (let ((took (- (float-time) start)))
            (setf (+gv-frame-ms v) (+ (* 0.8 (+gv-frame-ms v)) (* 200 took)))
            (when moving (+org-graph--later v (max 0.002 (- 0.016 took))))))))))

(defun +org-graph--later (v seconds)
  "Show V's next frame in SECONDS."
  (unless (+gv-timer v)
    (setf (+gv-timer v) (run-at-time seconds nil #'+org-graph--frame v))))

(defun +org-graph--wake (v &optional heat)
  "Let V move again, with at least HEAT."
  (when heat (setf (+gv-alpha v) (max heat (+gv-alpha v))))
  (if (+org-graph-get 'animate) (+org-graph--later v 0.001)
    (+org-graph--at-once v)))

(defun +org-graph--at-once (v)
  "Settle V without showing how."
  (let ((end (+ (float-time) 1.0)))
    (while (and (> (+gv-alpha v) +org-graph--cold) (< (float-time) end)) (+org-graph--step v)))
  (setf (+gv-alpha v) 0.0)
  (while (+org-graph--advance v)))

;;;; Around the picture: the line above, the card below

(defun +org-graph--ago (time)
  "How long ago TIME was, in words."
  (let ((days (floor (- (float-time) time) 86400)))
    (cond ((< days 1) "today") ((= days 1) "yesterday") ((< days 14) (format "%d days ago" days))
          ((< days 60) (format "%d weeks ago" (/ days 7))) ((< days 730) (format "%d months ago" (/ days 30)))
          (t (format "%d years ago" (/ days 365))))))

(defun +org-graph--count (n one)
  "N and ONE, in the plural where it must be."
  (format "%d %s%s" n one (if (= n 1) "" "s")))

(defun +org-graph--facts (v i)
  "What there is to say about note I of V, in one line without its title."
  (let* ((node (+org-graph--node v i)) (file (+org-graph--file v i))
         (in (cl-count file (cdr (+gv-all v)) :key #'cdr :test #'equal)) (out (cl-count file (cdr (+gv-all v)) :key #'car :test #'equal)))
    (string-join
     (delq nil
           (if (+org-graph--note-p node)
               (list (plist-get node :state)
                     (and (+org-graph--heading-p node)
                          (concat "in " (string-join (cons (plist-get node :note) (butlast (plist-get node :path))) " › ")))
                     (and (plist-get node :tags) (mapconcat (lambda (tag) (concat "#" tag)) (plist-get node :tags) " "))
                     (format "%s out, %d in" (+org-graph--count out "link") in)
                     (+org-graph--count (plist-get node :words) "word")
                     (and (> (plist-get node :open) 0) (+org-graph--count (plist-get node :open) "open task"))
                     (concat "changed " (+org-graph--ago (plist-get node :time))))
             (list "a file" (+org-graph--count in "link") (if (file-exists-p file) (file-size-human-readable (file-attribute-size (file-attributes file)))
                                                            "missing"))))
     " · ")))

(defvar-keymap +org-graph-legend-map
  :doc "On a group in the line above the graph."
  "<header-line> <mouse-1>" #'+org-graph/toggle-group
  "<header-line> <mouse-2>" #'+org-graph/toggle-group)

(defun +org-graph--header (v)
  "The line above V: what it shows, and what the colours mean."
  (concat
   (propertize (cond ((+gv-lit v) (format " %s (%d)" (or (+gv-lit-why v) "Marked") (length (+gv-lit v))))
                     ((+gv-route v) (format " A path of %s" (+org-graph--count (1- (length (+gv-route v))) "step")))
                     ((or (+gv-whole v) (not (gethash (+gv-center v) (car (+gv-all v))))) " The vault")
                     (t (format " Around %s, %s out" (plist-get (gethash (+gv-center v) (car (+gv-all v))) :title)
                                (+org-graph--count (+gv-depth v) "step"))))
               'face 'bold)
   (propertize (format "  %s, %s%s   " (+org-graph--count (cl-count 'note (+gv-nodes v) :key (lambda (node) (plist-get node :kind))) "note")
                       (if (eq (+org-graph-get 'level) 'headings)
                           (concat (+org-graph--count (cl-count-if #'+org-graph--heading-p (+gv-nodes v)) "heading") ", ")
                         "")
                       (+org-graph--count (length (cdr (+gv-graph v))) "link"))
               'face 'shadow)
   (mapconcat (lambda (entry)
                (pcase-let ((`(,key ,name ,color ,count) entry))
                  (let ((off (and key (member key (+gv-off v)))))
                    (propertize (concat (propertize "●" 'face `(:foreground ,(format "#%06x" color))) " "
                                        (propertize (replace-regexp-in-string "%" "%%" name) 'face (and off '(:strike-through t :inherit shadow)))
                                        (propertize (format " %d" count) 'face 'shadow))
                                '+org-graph-group key
                                'keymap (and key +org-graph-legend-map) 'mouse-face (and key 'highlight)
                                'help-echo (and key "Click: hide or show this group")))))
              (+gv-legend v) "   ")))

(defun +org-graph--link-buttons (v files)
  "Insert the notes FILES of V as buttons, as many as fit."
  (let ((room (- (max 60 (if-let* ((w (+org-graph--window v))) (window-width w) 100)) (current-column) 12)) (left (length files)))
    (dolist (f files)
      (let ((title (truncate-string-to-width (or (plist-get (gethash f (car (+gv-all v))) :title) f) 40 nil nil "…")))
        (when (> room (string-width title))
          (cl-decf left) (cl-decf room (+ 3 (string-width title)))
          (insert-text-button (if (+org-graph--note-p (gethash f (car (+gv-all v)))) title (file-name-nondirectory title))
                              'action (lambda (_) (+org-graph--choose-file f)) 'follow-link t
                              'help-echo "Go to this note in the graph")
          (insert "   "))))
    (when (> left 0) (insert (propertize (format "and %d more" left) 'face 'shadow)))))

(defun +org-graph--card (v)
  "Write below V's picture what is known of the chosen note."
  (with-current-buffer (easel-picture-buffer (+gv-picture v))
    (let* ((inhibit-read-only t) (i (or (+gv-hover v) (+gv-selected v))) (at (point)) (all (+gv-all v)))
      (with-silent-modifications
        (goto-char (easel-picture-to (+gv-picture v)))
        (delete-region (point) (point-max))
        (insert "\n")
        (if (not i)
            (insert (propertize "Point at a note, or press an arrow key.\n" 'face 'shadow))
          (let* ((node (+org-graph--node v i)) (file (+org-graph--file v i))
                 (linked (delete-dups (append (cl-loop for (a . b) in (cdr all) when (equal a file) collect b)
                                              (cl-loop for (a . b) in (cdr all) when (equal b file) collect a))))
                 (named (and (listp (+gv-mentions-known v))
                             (cl-loop for (a . b) in (+gv-mentions-known v)
                                      when (equal a file) collect b when (equal b file) collect a))))
            (insert-text-button (plist-get node :title) 'action (lambda (_) (+org-graph-open-file file)) 'follow-link t
                                'face '(:weight bold :inherit link) 'help-echo (abbreviate-file-name (+org-graph-key-file file)))
            (insert "   " (propertize (+org-graph--facts v i) 'face 'shadow) "\n")
            (when (plist-get node :text) (insert (string-replace "\n" " " (plist-get node :text)) "\n"))
            (when linked (insert (propertize "Linked: " 'face 'shadow)) (+org-graph--link-buttons v linked) (insert "\n"))
            (when named (insert (propertize "Named, not linked: " 'face 'shadow)) (+org-graph--link-buttons v (delete-dups named)) (insert "\n"))))
        (insert (propertize "RET open   o show   c around it   d headings   v timeline   b who wrote it   m mark   / find   e ask   , settings   ? all keys" 'face 'shadow))
        (goto-char (min at (point-max)))))
    (setq header-line-format (+org-graph--header v))))

(defun +org-graph--size-to (v window)
  "Give V's picture the size WINDOW has room for."
  (let* ((w (max 200 (window-body-width window t)))
         (line (with-selected-window window (default-line-height))) (high (window-body-height window t))
         ;; The card below has six lines, fewer in a low window (a menu is open).
         (h (max 160 (- high (* line (max 1 (min 6 (- (/ high line 3) 2))))))))
    (unless (and (= w (easel-picture-width (+gv-picture v))) (= h (easel-picture-height (+gv-picture v))))
      ;; What was in the middle stays there.
      (cl-incf (+gv-ox v) (* 2 (- w (easel-picture-width (+gv-picture v)))))
      (cl-incf (+gv-oy v) (* 2 (- h (easel-picture-height (+gv-picture v)))))
      (setf (+gv-zoom-to v) nil)
      (easel-resize (+gv-picture v) w h)
      t)))

(defun +org-graph--resized (window)
  "Fit the graph into WINDOW, which has another size or shows it anew."
  (when-let* ((v (buffer-local-value '+org-graph--view (window-buffer window))) ((+gv-picture v)))
    (with-current-buffer (window-buffer window)
      (when (+org-graph--size-to v window)
        (+org-graph--project v)
        (when (and (+gv-selected v) (not (+gv-fit v))) (+org-graph--bring v (+gv-selected v))))
      (+org-graph--wake v))))

;;;; Showing the vault

(defun +org-graph--mentions-step (v)
  "Search a few notes of V for names of others, and go on later.
The first time that takes a tenth of a second for all, too long at once."
  (when (and (+org-graph--live-p v) (+org-graph-get 'mentions))
    (let ((titles (+org-graph--titles (+gv-all v))) (end (+ (float-time) 0.015)) more)
      (maphash (lambda (f n) (when (and (eq (plist-get n :kind) 'note) (not more))
                               (if (> (float-time) end) (setq more t) (+org-graph--mentions-in f titles))))
               (car (+gv-all v)))
      (if more (run-at-time 0.05 nil #'+org-graph--mentions-step v)
        (setf (+gv-mentions-known v) (+org-graph-mentions (+gv-all v) t))
        (with-current-buffer (easel-picture-buffer (+gv-picture v))
          (+org-graph--build v) (+org-graph--card v) (+org-graph--wake v 0.3))))))

(defun +org-graph--read (v)
  "Read the vault for V."
  (setf (+gv-all v) (+org-graph--read-all)
        (+gv-mentions-known v) (+org-graph-mentions (+gv-all v) t))
  ;; Read another way, a heading may be no node any more: its note is.
  (when (and (+gv-center v) (not (gethash (+gv-center v) (car (+gv-all v)))))
    (setf (+gv-center v) (+org-graph-key-file (+gv-center v))))
  (+org-graph--build v)
  (when (eq (+gv-mentions-known v) 'unknown) (run-at-time 0.3 nil #'+org-graph--mentions-step v)))

(defun +org-graph--again (&optional heat fit)
  "Build this graph again after a change, with HEAT; FIT: all in view."
  (let ((v (+org-graph--current)))
    (if (not (+gv-picture v)) (+org-graph--list v)
      (when fit (setf (+gv-fit v) t))
      (+org-graph--build v)
      (+org-graph--card v)
      (+org-graph--wake v (or heat 0.3)))))

(defun +org-graph--list (v)
  "Write V's notes as a list, for a terminal: most linked first."
  (+org-graph--build v)
  (let ((inhibit-read-only t) (order (sort (number-sequence 0 (1- (+gv-n v))) (lambda (a b) (> (aref (+gv-degree v) a) (aref (+gv-degree v) b))))))
    (erase-buffer)
    (dolist (i order)
      (let ((file (+org-graph--file v i)))
        (insert (format "%3d  " (aref (+gv-degree v) i)))
        (insert-text-button (plist-get (+org-graph--node v i) :title) 'action (lambda (_) (+org-graph-open-file file)) 'follow-link t
                            '+org-graph-file file 'help-echo (abbreviate-file-name (+org-graph-key-file file)))
        (insert (propertize (concat "   " (+org-graph--facts v i) "\n") 'face 'shadow))))
    (goto-char (point-min))
    ;; Here a cursor says where one is.
    (kill-local-variable 'cursor-type)
    (kill-local-variable 'evil-normal-state-cursor)
    (setq header-line-format (+org-graph--header v))))

(defun +org-graph--hot-functions ()
  "Compile what runs in every frame, in memory.
Doom loads these files as source, which is twenty times as slow here."
  (when (interpreted-function-p (symbol-function '+org-graph--repel))
    (require 'bytecomp)
    (let ((byte-compile-warnings nil) (inhibit-message t))
      (mapatoms (lambda (s) (when (and (fboundp s) (interpreted-function-p (symbol-function s))
                                       (or (string-prefix-p "easel-" (symbol-name s))
                                           (memq s '(+org-graph--repel +org-graph--spring +org-graph--draw-in +org-graph--step +org-graph--project
                                                     +org-graph--at +org-graph--choose-labels +org-graph--draw-links +org-graph--draw-notes +org-graph--draw +org-graph--draw-names
                                                     +org-graph--fit-camera +org-graph--mix +org-graph--with +org-graph--node +org-graph--file))))
                              (byte-compile s)))))))

(defun +org/graph (&optional all)
  "The graph around this note; with ALL (C-u), the whole vault.
Where headings are nodes (d in the graph), around the heading point is in."
  (interactive "P")
  (+org-graph--open all nil))

(defun +vault/graph (&optional around)
  "The graph of the whole vault with headings as nodes of their own.
A heading that links or is linked stands under its note, so one sees
which part of a note the links belong to.  With AROUND (C-u), only what
is around the heading point is in.  In the graph, d goes back to notes
alone and a to the other extent; both hold for this graph only, and
`+org/graph' keeps the level it was left at."
  (interactive "P")
  (+org-graph--open (not around) '((level . headings))))

(defun +org-graph--open (all own)
  "Show the graph: the whole vault with ALL, else around where point is.
OWN is an alist of settings that hold for this graph only."
  (let ((center (and buffer-file-name (expand-file-name buffer-file-name))) (buffer (get-buffer-create "*note graph*"))
        (line (line-number-at-pos nil t)))
    (+org-graph--hot-functions)
    (pop-to-buffer-same-window buffer)
    (+org-graph-mode)
    (setq +org-graph--own (copy-alist own))
    (let ((v (+org-graph--make-view :center center :whole (or all (null center)) :mentions-known 'unknown)) (inhibit-read-only t))
      (setq +org-graph--view v)
      (erase-buffer)
      (setf (+gv-all v) (+org-graph--read-all))
      (unless (gethash center (car (+gv-all v))) (setf (+gv-whole v) t))
      (when (and center (not (+gv-whole v)) (eq (+org-graph-get 'level) 'headings))
        (setq center (+org-graph-heading-at (+gv-all v) center line))
        (setf (+gv-center v) center))
      (if (not (display-images-p)) (+org-graph--list v)
        (setf (+gv-picture v) (easel-insert 200 160))
        (with-silent-modifications
          (add-text-properties (easel-picture-from (+gv-picture v)) (easel-picture-to (+gv-picture v)) '(help-echo +org-graph--moved-over)))
        (+org-graph--size-to v (selected-window))
        (+org-graph--read v)
        (unless (+gv-whole v) (setf (+gv-selected v) (gethash center (+gv-index v))))
        ;; Begin with the coarse of it done: the rest is good to watch.
        (let ((end (+ (float-time) 0.05)))
          (while (and (< (float-time) end) (> (+gv-alpha v) 0.35)) (+org-graph--step v)))
        (+org-graph--look-at-all v)
        (+org-graph--card v)
        (goto-char (point-min))
        (+org-graph--frame v)))))

;;;; Going about in it

(defun +org-graph--node-of (key)
  "What this buffer's graph knows of the node KEY."
  (and +org-graph--view (gethash key (car (+gv-all +org-graph--view)))))

(defun +org-graph--heading-pos (node)
  "Where the heading NODE is in this buffer, its note's.
By its ID, else its place in the outline, else the line it was read at."
  (require 'org)
  (save-excursion
    (save-restriction
      (widen)
      (or (and (plist-get node :id) (org-find-property "ID" (plist-get node :id)))
          (when-let* ((at (ignore-errors (org-find-olp (plist-get node :path) t)))) (prog1 (marker-position at) (set-marker at nil)))
          (progn (goto-char (point-min)) (forward-line (1- (plist-get node :line))) (point))))))

(defun +org-graph-open-file (key &optional stay)
  "Open the node KEY in the other window: a file, or a note at its heading.
STAY in this window if asked to."
  (let ((file (+org-graph-key-file key)) (node (+org-graph--node-of key)) (here (selected-window)))
    (unless (file-exists-p file) (user-error "Not there: %s" (abbreviate-file-name file)))
    (find-file-other-window file)
    (when (and (+org-graph--heading-p node) (derived-mode-p 'org-mode))
      (let ((at (+org-graph--heading-pos node)))
        (unless (<= (point-min) at (point-max)) (widen))
        (goto-char at)
        (org-reveal)
        (recenter 2)))
    (when stay (select-window here))))

;;;; Who wrote it: strata's views of a node

(defun +org-graph--in-note (command)
  "Go to the chosen node in the other window and call COMMAND, strata's, there."
  (unless (fboundp command) (user-error "strata, which records who wrote what, is not loaded"))
  (+org-graph-open-file (+org-graph--chosen))
  (call-interactively command))

(defun +org-graph/timeline ()
  "Show along the time who changed the chosen node's note."
  (interactive)
  (+org-graph--in-note 'strata-timeline))

(defun +org-graph/story ()
  "Show the story of the chosen heading's line: who wrote it, and when."
  (interactive)
  (+org-graph--in-note 'strata-blame))

(defun +org-graph/authors ()
  "Show beside every line of the chosen node's note who wrote it, or no more."
  (interactive)
  (unless (fboundp 'strata-blame-all-mode) (user-error "strata, which records who wrote what, is not loaded"))
  (+org-graph-open-file (+org-graph--chosen))
  (strata-blame-all-mode 'toggle))

(defun +org-graph/level ()
  "Notes as nodes, or their headings too."
  (interactive)
  (+org-graph-set 'level (if (eq (+org-graph-get 'level) 'headings) 'notes 'headings))
  (let ((v (+org-graph--current)))
    (if (not (+gv-picture v)) (progn (setf (+gv-all v) (+org-graph--read-all)) (+org-graph--list v))
      (setf (+gv-fit v) t)
      (+org-graph--read v) (+org-graph--card v) (+org-graph--wake v 0.6))
    (message "%s" (if (eq (+org-graph-get 'level) 'headings) "Headings that link or are linked are nodes, under their notes"
                    "Each note is one node"))))

(defun +org-graph--listed ()
  "The file of the button at point, where the graph is a list."
  (when-let* ((b (button-at (point)))) (button-get b '+org-graph-file)))

(defun +org-graph--chosen ()
  "The chosen note's file, or an error."
  (let ((v (+org-graph--current)))
    (or (+org-graph--listed)
        (and (+gv-selected v) (+org-graph--file v (+gv-selected v)))
        (user-error "Choose a note first (arrow keys, / or a click)"))))

(defun +org-graph--choose (v i)
  "Make note I (or nothing) the chosen one of V and bring it into view."
  (setf (+gv-selected v) i (+gv-hover v) nil)
  (if (not (+gv-picture v)) (when i (+org-graph--to-line (+org-graph--file v i)))
    (when i (+org-graph--bring v i))
    (+org-graph--card v)
    (+org-graph--wake v)))

(defun +org-graph--to-line (file)
  "Go to the note FILE where the graph is a list."
  (goto-char (point-min))
  (while (and (forward-button 1 nil nil t) (not (equal file (+org-graph--listed))))))

(defun +org-graph--bring (v i)
  "Move V's camera so that note I isn't at the edge or beyond it."
  (let* ((w (+org-graph--width v)) (h (+org-graph--height v)) (x (aref (+gv-sx v) i)) (y (aref (+gv-sy v) i))
         (mx (min 400 (/ w 4))) (my (min 300 (/ h 4)))
         (dx (cond ((< x mx) (- mx x)) ((> x (- w mx)) (- w mx x)) (t 0)))
         (dy (cond ((< y my) (- my y)) ((> y (- h my)) (- h my y)) (t 0))))
    (unless (or (+gv-fit v) (and (= dx 0) (= dy 0)))
      (setf (+gv-zoom-to v) (+gv-zoom v) (+gv-ox-to v) (+ (+gv-ox v) dx) (+gv-oy-to v) (+ (+gv-oy v) dy)))))

(defun +org-graph--choose-file (file)
  "Choose the note FILE; look around it when it isn't shown."
  (let* ((v (+org-graph--current)) (i (gethash file (+gv-index v))))
    (unless i
      (setf (+gv-hidden v) (remove file (+gv-hidden v)))
      (unless (+gv-whole v) (setf (+gv-center v) file))
      (+org-graph--again 0.5 t)
      (setq i (gethash file (+gv-index v))))
    (+org-graph--choose v i)))

(defun +org-graph--neighbour (v i dx dy)
  "The note of V one gets to from note I in the direction DX, DY.
Near and straight ahead is best; what lies aside counts as further."
  (let (best least)
    (dotimes (j (+gv-n v))
      (let* ((ex (- (aref (+gv-sx v) j) (aref (+gv-sx v) i))) (ey (- (aref (+gv-sy v) j) (aref (+gv-sy v) i)))
             (along (+ (* ex dx) (* ey dy))) (across (abs (+ (* ex dy) (* ey dx)))) (cost (+ along (* 2 across))))
        (when (and (/= i j) (> along 0) (<= across (* 2 along)) (or (null least) (< cost least)))
          (setq best j least cost))))
    best))

(defun +org-graph--go (dx dy)
  "Go to the next note in the direction DX, DY."
  (let* ((v (+org-graph--current)) (i (+gv-selected v)))
    (cond
     ((not (+gv-picture v)) (forward-button (if (> (+ dx dy) 0) 1 -1)))
     ((= 0 (+gv-n v)) (user-error "No notes"))
     (i (if-let* ((j (+org-graph--neighbour v i dx dy))) (+org-graph--choose v j) (message "Nothing further that way")))
     ;; None chosen yet: the one nearest to the middle.
     (t (let ((x (/ (+org-graph--width v) 2)) (y (/ (+org-graph--height v) 2)))
          (+org-graph--choose v (car (sort (number-sequence 0 (1- (+gv-n v)))
                                           (lambda (a b) (< (+ (abs (- x (aref (+gv-sx v) a))) (abs (- y (aref (+gv-sy v) a))))
                                                            (+ (abs (- x (aref (+gv-sx v) b))) (abs (- y (aref (+gv-sy v) b))))))))))))))

(defun +org-graph/left () "Go to the note on the left." (interactive) (+org-graph--go -1 0))
(defun +org-graph/right () "Go to the note on the right." (interactive) (+org-graph--go 1 0))
(defun +org-graph/up () "Go to the note above." (interactive) (+org-graph--go 0 -1))
(defun +org-graph/down () "Go to the note below." (interactive) (+org-graph--go 0 1))

(defvar-local +org-graph--round nil "(NOTE . NEIGHBOURS), for TAB to go round.")

(defun +org-graph/next-neighbour (&optional back)
  "Go round the notes linked to the one chosen before; BACK: the other way."
  (interactive)
  (let* ((v (+org-graph--current)) (i (or (+gv-selected v) 0)))
    (unless (and +org-graph--round (memq last-command '(+org-graph/next-neighbour +org-graph/previous-neighbour)))
      (setq +org-graph--round (cons i (sort (copy-sequence (aref (+gv-near v) i))
                                            (lambda (a b) (< (atan (- (aref (+gv-sy v) a) (aref (+gv-sy v) i)) (- (aref (+gv-sx v) a) (aref (+gv-sx v) i)))
                                                             (atan (- (aref (+gv-sy v) b) (aref (+gv-sy v) i)) (- (aref (+gv-sx v) b) (aref (+gv-sx v) i)))))))))
    (let* ((ring (cdr +org-graph--round)) (at (cl-position i ring)) (n (length ring)))
      (if (= n 0) (message "Nothing is linked here")
        (+org-graph--choose v (nth (cond ((null at) (if back (1- n) 0)) (t (mod (+ at (if back -1 1)) n))) ring))))))

(defun +org-graph/previous-neighbour ()
  "Like `+org-graph/next-neighbour', the other way."
  (interactive)
  (+org-graph/next-neighbour t))

(defun +org-graph/open () "Open the chosen note." (interactive) (+org-graph-open-file (+org-graph--chosen)))
(defun +org-graph/show () "Show the chosen note and stay in the graph." (interactive) (+org-graph-open-file (+org-graph--chosen) t))

(defun +org-graph/center ()
  "The graph around the chosen note."
  (interactive)
  (let ((v (+org-graph--current)) (file (+org-graph--chosen)))
    (setf (+gv-center v) file (+gv-whole v) nil (+gv-route v) nil (+gv-lit v) nil)
    (+org-graph--again 0.5 t)))

(defun +org-graph/deeper () "One link further out." (interactive)
       (let ((v (+org-graph--current))) (cl-incf (+gv-depth v)) (setf (+gv-whole v) nil) (+org-graph--again 0.5 t)))
(defun +org-graph/nearer () "One link less far." (interactive)
       (let ((v (+org-graph--current))) (setf (+gv-depth v) (max 1 (1- (+gv-depth v)))) (+org-graph--again 0.5 t)))
(defun +org-graph/whole () "The whole vault, or around the note." (interactive)
       (let ((v (+org-graph--current)))
         (when (and (+gv-whole v) (not (gethash (+gv-center v) (car (+gv-all v))))) (setf (+gv-center v) (+org-graph--chosen)))
         (setf (+gv-whole v) (not (+gv-whole v))) (+org-graph--again 0.5 t)))

(defun +org-graph/refresh ()
  "Read the vault again."
  (interactive)
  (let ((v (+org-graph--current)))
    (setf (+gv-all v) (+org-graph--read-all))
    (if (not (+gv-picture v)) (+org-graph--list v)
      (+org-graph--read v) (+org-graph--card v) (+org-graph--wake v 0.3))))

(defun +org-graph/fit () "All in view." (interactive)
       (let ((v (+org-graph--current))) (setf (+gv-fit v) t) (+org-graph--wake v)))

(defun +org-graph--zoom-keys (factor)
  "Zoom by FACTOR around the chosen note, or the middle."
  (let* ((v (+org-graph--current)) (i (+gv-selected v)))
    (unless (+gv-picture v) (user-error "There is no picture here, only the list"))
    (+org-graph--zoom-at v factor (if i (aref (+gv-sx v) i) (/ (+org-graph--width v) 2)) (if i (aref (+gv-sy v) i) (/ (+org-graph--height v) 2)))))
(defun +org-graph/zoom-in () "Nearer to the picture." (interactive) (+org-graph--zoom-keys 1.35))
(defun +org-graph/zoom-out () "Further from the picture." (interactive) (+org-graph--zoom-keys 0.74))

(defun +org-graph/clear ()
  "Let nothing stand out: no chosen note, path, search or marks."
  (interactive)
  (let ((v (+org-graph--current)))
    (setf (+gv-route v) nil (+gv-lit v) nil (+gv-marked v) nil)
    (when (+gv-until v) (setf (+gv-until v) nil) (+org-graph--build v))
    (+org-graph--choose v nil)))

(defun +org-graph/toggle-group (event)
  "Hide or show the group clicked on in the line above; EVENT is the click."
  (interactive "e")
  (let* ((at (posn-string (event-start event))) (key (and at (get-text-property (cdr at) '+org-graph-group (car at)))))
    (with-selected-window (posn-window (event-start event)) (when key (+org-graph-toggle-group key)))))

(defun +org-graph-toggle-group (key)
  "Hide the group KEY, or show it again."
  (let ((v (+org-graph--current)) (key (if (equal key "no tag") "" key)))
    (setf (+gv-off v) (if (member key (+gv-off v)) (remove key (+gv-off v)) (cons key (+gv-off v))))
    (+org-graph--again 0.4)))

;;;; Mouse

(defun +org-graph--spot (event)
  "Where on the picture EVENT is, as (X . Y) in quarters of a pixel, or nil."
  (let ((posn (event-start event)))
    (when (and (posn-window posn) (windowp (posn-window posn)) (eq (car-safe (posn-image posn)) 'image))
      (let ((at (posn-object-x-y posn))) (cons (* 4 (car at)) (* 4 (cdr at)))))))

(defvar +org-graph--hover-timer nil
  "Looks whether the mouse left the graph; runs only over a note.")

(defun +org-graph--hover (v i)
  "The mouse is over note I of V, or over none."
  (unless (eq i (+gv-hover v))
    (setf (+gv-hover v) i)
    (easel-pointer (+gv-picture v) (if i 'hand 'arrow))
    (+org-graph--card v)
    (let ((message-log-max nil))
      (if (not i) (message nil)
        (let ((node (+org-graph--node v i)))
          (message "%s" (truncate-string-to-width
                         (concat (propertize (plist-get node :title) 'face 'bold) "  " (+org-graph--facts v i)
                                 (if (plist-get node :text) (concat "  " (propertize (string-replace "\n" " " (plist-get node :text)) 'face 'italic)) ""))
                         (1- (frame-width)) nil nil "…")))))
    (when (and i (not +org-graph--hover-timer))
      (setq +org-graph--hover-timer (run-at-time 0.3 0.3 #'+org-graph--hover-check v)))
    (+org-graph--wake v)))

(defun +org-graph--hover-check (v)
  "Forget the note of V pointed at once the mouse is elsewhere."
  (let ((spot (and (+org-graph--live-p v) (+gv-hover v) (+org-graph--mouse-spot v))))
    (unless (and spot (eq (+org-graph--at v (car spot) (cdr spot)) (+gv-hover v)))
      (when +org-graph--hover-timer (cancel-timer +org-graph--hover-timer))
      (setq +org-graph--hover-timer nil)
      (when (and (+org-graph--live-p v) (+gv-hover v))
        (with-current-buffer (easel-picture-buffer (+gv-picture v))
          (+org-graph--hover v (and spot (+org-graph--at v (car spot) (cdr spot)))))))))

(defun +org-graph--mouse-spot (v)
  "Where on V's picture the mouse is, in quarters of a pixel, or nil."
  (when-let* ((window (+org-graph--window v)) (at (mouse-pixel-position)) ((eq (car at) (window-frame window))) ((cadr at)) ((cddr at)))
    (let* ((edges (window-inside-pixel-edges window)) (x (- (cadr at) (nth 0 edges))) (y (- (cddr at) (nth 1 edges))))
      (when (and (<= 0 x (easel-picture-width (+gv-picture v))) (<= 0 y (easel-picture-height (+gv-picture v))))
        (cons (* 4 x) (* 4 y))))))

(defun +org-graph--moved-over (window _object _pos)
  "The mouse moved over the graph in WINDOW: point out the note there.
Emacs asks for a help text here at each movement.  With `track-mouse' instead,
a movement in the middle of a key sequence would break it."
  (when-let* ((v (buffer-local-value '+org-graph--view (window-buffer window))) ((not (+gv-dragged v)))
              (spot (+org-graph--mouse-spot v)))
    (with-current-buffer (window-buffer window)
      (+org-graph--hover v (+org-graph--at v (car spot) (cdr spot)))))
  nil)

(defun +org-graph/press (event)
  "Open, drag or move: what begins with the button pressed in EVENT."
  (interactive "e")
  (select-window (posn-window (event-start event)))
  (when-let* ((v (+org-graph--current)) (spot (+org-graph--spot event)))
    (let* ((i (+org-graph--at v (car spot) (cdr spot))) (from (mouse-pixel-position)) (ox (+gv-ox v)) (oy (+gv-oy v))
           (was-held (and i (aref (+gv-held v) i))) (painted 0.0) (last from) (began (float-time)) moved trail e)
      (setf (+gv-px v) 0 (+gv-py v) 0)
      (track-mouse
        ;; Not every movement wakes Emacs: it is asked, sixty times a second.
        (while (progn (setq e (read-event nil nil 0.016))
                      (or (null e) (mouse-movement-p e) (memq (car-safe e) '(switch-frame select-window help-echo focus-in focus-out))))
          (when-let* ((at (mouse-pixel-position)) ((cadr at)) ((cddr at)) ((not (equal at last))))
            (setq last at)
            (let ((dx (- (cadr at) (cadr from))) (dy (- (cddr at) (cddr from))))
              ;; A hand that clicks trembles, on a touchpad by several
              ;; pixels: what is short and small is a click, not a pull.
              (when (and (not moved)
                         (let ((far (+ (* dx dx) (* dy dy))))
                           (or (> far 144) (and (> far 25) (> (- (float-time) began) 0.25)))))
                (setq moved t)
                (when i (setf (+gv-dragged v) i (+gv-hover v) nil (+gv-fit v) nil (+gv-alpha v) (max 0.35 (+gv-alpha v)))
                      (aset (+gv-held v) i 1)))
              (when moved
                (if (not i)
                    (progn (setf (+gv-fit v) nil (+gv-zoom-to v) nil (+gv-ox v) (+ ox (* 4 dx)) (+gv-oy v) (+ oy (* 4 dy)))
                           (push (list (float-time) (cadr at) (cddr at)) trail))
                  (let ((k (/ 64 (+gv-zoom v))))
                    (aset (+gv-x v) i (round (* k (- (+ (car spot) (* 4 dx)) (+gv-ox v)))))
                    (aset (+gv-y v) i (round (* k (- (+ (cdr spot) (* 4 dy)) (+gv-oy v)))))))
                ;; Movements come without a pause: no timer would get its turn.
                (when (and (or (null i) (+org-graph-get 'animate)) (> (- (float-time) painted) 0.016))
                  (+org-graph--frame v)
                  (setq painted (float-time))))))))
      (when i
        (setf (+gv-dragged v) nil)
        (aset (+gv-held v) i was-held)
        (when (and moved (/= 0 was-held)) (+org-graph--pin v i)))
      (cond ((not moved) (if (not i) (+org-graph--choose v nil)
                           (+org-graph--choose v i)
                           ;; Emacs calls a click that trembled a drag, and
                           ;; the second of two quick ones a double click.
                           (when (eq (event-basic-type e) 'mouse-1) (+org-graph/open))))
            ;; What was pulled at is the one chosen: RET opens it.
            (i (+org-graph--choose v i) (+org-graph--wake v 0.12))
            (t (+org-graph--throw v trail) (+org-graph--wake v))))))

(defun +org-graph--throw (v trail)
  "Let V glide on as the mouse moved last; TRAIL: (TIME X Y), newest first."
  (when-let* ((new (car trail)) ((< (- (float-time) (car new)) 0.05))
              (old (seq-find (lambda (p) (> (- (car new) (car p)) 0.04)) trail)))
    (let ((frames (/ (- (car new) (car old)) 0.016)))
      (setf (+gv-px v) (/ (* 4.0 (- (nth 1 new) (nth 1 old))) frames) (+gv-py v) (/ (* 4.0 (- (nth 2 new) (nth 2 old))) frames)))))

(defun +org-graph--touchpad-p ()
  "Whether the last event came from a touchpad."
  (eq 'touchpad (ignore-errors (device-class last-event-frame last-event-device))))

(defun +org-graph/wheel (event)
  "Zoom where the mouse is; two fingers on a touchpad move instead.
EVENT is the turn of the wheel; with Ctrl both zoom."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (when-let* ((v (+org-graph--current)) (spot (+org-graph--spot event)))
      (let* ((kind (event-basic-type event)) (pixels (nth 4 event)) (control (memq 'control (event-modifiers event)))
             (dx (or (car-safe pixels) (pcase kind ('wheel-left 40) ('wheel-right -40) (_ 0))))
             (dy (or (cdr-safe pixels) (pcase kind ('wheel-up 40) ('wheel-down -40) (_ 0)))))
        (if (and (+org-graph--touchpad-p) (not control))
            (progn (setf (+gv-px v) 0 (+gv-py v) 0) (+org-graph--pan v (* 4 dx) (* 4 dy)) (+org-graph--wake v))
          ;; By how far the wheel turned: some send many small events to a notch.
          (when (memq kind '(wheel-up wheel-down))
            (+org-graph--zoom-at v (if pixels (exp (* 0.0018 (max -100 (min 100 dy)))) (if (eq kind 'wheel-up) 1.2 0.83))
                                 (car spot) (cdr spot))))))))

(defvar-local +org-graph--pinched 1.0
  "How far the fingers were apart at the last event of this pinch.")

(defun +org-graph/pinch (event)
  "Zoom as two fingers move apart; EVENT says how far."
  (interactive "e")
  (with-selected-window (posn-window (event-start event))
    (when-let* ((v (+org-graph--current)) (spot (+org-graph--spot event)) (scale (nth 4 event)))
      ;; A new pinch begins at 1.
      (when (and (zerop (nth 2 event)) (zerop (nth 3 event)) (< (abs (- scale 1)) 0.02)) (setq +org-graph--pinched 1.0))
      (+org-graph--zoom-at v (/ scale +org-graph--pinched) (car spot) (cdr spot))
      (setq +org-graph--pinched scale))))

(defun +org-graph--pin (v i)
  "Pin note I of V where it is."
  (cl-pushnew (+org-graph--file v i) (+gv-pinned v) :test #'equal)
  (aset (+gv-held v) i 1))

;;;; The mode

(defvar-keymap +org-graph-mode-map
  :doc "Keys of the graph; `+org-graph/menu' lists them."
  "h" #'+org-graph/left "l" #'+org-graph/right "k" #'+org-graph/up "j" #'+org-graph/down
  "<left>" #'+org-graph/left "<right>" #'+org-graph/right "<up>" #'+org-graph/up "<down>" #'+org-graph/down
  "RET" #'+org-graph/open "<return>" #'+org-graph/open "o" #'+org-graph/show "c" #'+org-graph/center
  "d" #'+org-graph/level "v" #'+org-graph/timeline "b" #'+org-graph/story "B" #'+org-graph/authors
  "TAB" #'+org-graph/next-neighbour "<tab>" #'+org-graph/next-neighbour "<backtab>" #'+org-graph/previous-neighbour
  "+" #'+org-graph/deeper "-" #'+org-graph/nearer "a" #'+org-graph/whole "g" #'+org-graph/refresh
  "z" #'+org-graph/zoom-in "Z" #'+org-graph/zoom-out "0" #'+org-graph/fit
  "<escape>" #'+org-graph/clear "q" #'quit-window
  "<down-mouse-1>" #'+org-graph/press "<mouse-1>" #'ignore "<drag-mouse-1>" #'ignore
  "<double-mouse-1>" #'ignore "<double-down-mouse-1>" #'+org-graph/press "<triple-down-mouse-1>" #'+org-graph/press
  "<wheel-up>" #'+org-graph/wheel "<wheel-down>" #'+org-graph/wheel "<wheel-left>" #'+org-graph/wheel "<wheel-right>" #'+org-graph/wheel
  "C-<wheel-up>" #'+org-graph/wheel "C-<wheel-down>" #'+org-graph/wheel
  "<pinch>" #'+org-graph/pinch
  ;; There is nothing to select in a picture.
  "<remap> <evil-visual-char>" #'ignore "<remap> <evil-visual-line>" #'ignore "<remap> <evil-visual-block>" #'ignore)

(define-derived-mode +org-graph-mode nil "Graph"
  "The vault as a graph (see `+org/graph').
\\{+org-graph-mode-map}"
  (setq buffer-read-only t truncate-lines t cursor-type nil)
  (setq-local display-line-numbers nil line-spacing 0 mouse-fine-grained-tracking t)
  (when (bound-and-true-p hl-line-mode) (hl-line-mode -1))
  (add-hook 'window-size-change-functions #'+org-graph--resized nil t)
  (add-hook 'window-buffer-change-functions #'+org-graph--resized nil t)
  (add-hook 'kill-buffer-hook #'+org-graph--end nil t)
  (add-hook 'change-major-mode-hook #'+org-graph--end nil t)
  ;; A cursor would be a box around the whole picture.
  (setq-local evil-normal-state-cursor (list nil) evil-emacs-state-cursor (list nil)))

(defun +org-graph--end ()
  "Stop this buffer's graph and drop what it keeps outside of Emacs."
  (when-let* ((v +org-graph--view))
    (when (timerp (+gv-timer v)) (cancel-timer (+gv-timer v)))
    (when (+gv-picture v) (easel-remove (+gv-picture v)))
    (setq +org-graph--view nil)))
(put '+org-graph-mode 'mode-class 'special)

(with-eval-after-load 'evil-snipe
  ;; It would take s.
  (add-to-list 'evil-snipe-disabled-modes '+org-graph-mode))

(with-eval-after-load 'evil
  (evil-set-initial-state '+org-graph-mode 'normal)
  ;; Its letters are its own; SPC and g- stay as they are elsewhere.
  (evil-make-overriding-map +org-graph-mode-map 'normal))

(provide '+org-graph-view)
;;; +org-graph-view.el ends here
