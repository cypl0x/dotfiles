;;; horizon-ui-web.el --- A graph as a web to zoom, move and pull at -*- lexical-binding: t; -*-

;;; Commentary:

;; The `graph' part in its layout `web': every node a disc with its name
;; beneath, held together by its connections and apart by everything else.
;; Boxes in columns (the layout `layers') run into each other as soon as a
;; graph has more than a handful of nodes; a web has room for all of them,
;; because one comes nearer to see names and steps back to see the whole.
;;
;; What the course file holds is the graph alone, nodes and edges as written.
;; Where a node goes is worked out from them, the same way every time
;; (`horizon-ui-web-layout'); the picture is painted from that with the shapes
;; of lisp/easel, the painter +org/graph uses, and shown as an SVG with a map
;; of places, so that a node lights up, says what it is and can be clicked
;; like every other place of a view.
;;
;; The view holds, beside the chosen node, how near one is and where
;; (ID/camera) and where nodes were pulled to (ID/places).
;;
;; - The wheel comes nearer where the mouse is, two fingers on a touchpad
;;   move, a pinch comes nearer; all once the graph was clicked, so that a
;;   page with a graph in it still scrolls.
;; - Dragging the ground moves the picture, dragging a node moves the node.
;; - A node under the mouse or the keyboard shows a card with what it says
;;   about itself; the others that it is not connected to step back.
;; - + - = and Shift with the arrows do the same from the keyboard, the arrows
;;   go from node to node, and the buttons in the corner do it by a click.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-draw)
(require 'horizon-ui-figure)
(require 'horizon-ui-view)
(eval-and-compile
  (unless (featurep 'easel)
    (require 'easel (expand-file-name "../easel/easel" (file-name-directory (macroexp-file-name))))))

(defvar mwheel-scroll-up-function)

;;;; Where the nodes go

(defvar horizon-ui-web--layouts (make-hash-table :test #'equal)
  "The layouts worked out so far, by names and pairs.")

(defun horizon-ui-web--groups (names pairs)
  "NAMES in groups of what PAIRS, each (FROM . TO), connect, in their order."
  (let ((seen (make-hash-table :test #'equal)) groups)
    (dolist (name names)
      (unless (gethash name seen)
        (let ((members (make-hash-table :test #'equal)) (todo (list name)))
          (puthash name t seen)
          (while todo
            (let ((here (pop todo)))
              (puthash here t members)
              (pcase-dolist (`(,from . ,to) pairs)
                (let ((other (cond ((equal from here) to) ((equal to here) from))))
                  (when (and other (member other names) (not (gethash other seen)))
                    (puthash other t seen)
                    (push other todo))))))
          (push (cl-remove-if-not (lambda (one) (gethash one members)) names) groups))))
    (nreverse groups)))

(defun horizon-ui-web--settle (names pairs)
  "Where NAMES settle when PAIRS, each (FROM . TO), hold them together.
A table from name to (X . Y); a connection at rest is about 1 long.  What
is connected settles as a group of its own, and the groups lie side by
side in rows, the biggest first: nothing holds two courses together, so
nothing should pile them up either."
  (let* ((side 1.5) (line 1.15)
         (boxes (mapcar
                 (lambda (group)
                   (let* ((table (horizon-ui-web--settle-group
                                  group (cl-remove-if-not (lambda (pair) (and (member (car pair) group)
                                                                              (member (cdr pair) group)))
                                                          pairs)))
                          (xs (mapcar (lambda (name) (car (gethash name table))) group))
                          (ys (mapcar (lambda (name) (cdr (gethash name table))) group)))
                     (list group table (apply #'min xs) (apply #'min ys)
                           (+ side (- (apply #'max xs) (apply #'min xs)))
                           (+ line (- (apply #'max ys) (apply #'min ys))))))
                 (horizon-ui-web--groups names pairs)))
         (sorted (sort (copy-sequence boxes) (lambda (a b) (> (* (nth 4 a) (nth 5 a)) (* (nth 4 b) (nth 5 b))))))
         (places (make-hash-table :test #'equal))
         (top 0.0)
         (pack (lambda (wide)
                 ;; The rows when one may be WIDE, and how wide and high all is.
                 (let (rows row (used 0.0))
                   (dolist (box sorted)
                     (when (and row (> (+ used (nth 4 box)) (+ wide 1e-6)))
                       (push (nreverse row) rows)
                       (setq row nil used 0.0))
                     (push box row)
                     (setq used (+ used (nth 4 box))))
                   (when row (push (nreverse row) rows))
                   (list (reverse rows)
                         (apply #'max (mapcar (lambda (row) (apply #'+ (mapcar (lambda (box) (nth 4 box)) row)))
                                              rows))
                         (apply #'+ (mapcar (lambda (row) (apply #'max (mapcar (lambda (box) (nth 5 box)) row)))
                                            rows))))))
         ;; Of all the ways to break the rows, the one that is biggest in a
         ;; picture a good two times as wide as high.
         (rows (let ((sum 0.0) best most)
                 (dolist (box sorted)
                   (setq sum (+ sum (nth 4 box)))
                   (pcase-let* ((`(,rows ,w ,h) (funcall pack sum))
                                (big (min (/ 2.2 w) (/ 1.0 h))))
                     (when (or (null most) (> big (+ most 1e-9))) (setq most big best rows))))
                 best)))
    (dolist (row rows)
      (let ((high (apply #'max (mapcar (lambda (box) (nth 5 box)) row))) (left 0.0))
        (pcase-dolist (`(,group ,table ,low-x ,low-y ,w ,h) row)
          (dolist (name group)
            (let ((at (gethash name table)))
              (puthash name (cons (+ left (/ side 2) (- (car at) low-x))
                                  ;; A low group stands in the middle of its row.
                                  (+ top (/ (- high h) 2) (/ line 2) (- (cdr at) low-y)))
                       places)))
          (setq left (+ left w)))
        (setq top (+ top high))))
    places))

(defun horizon-ui-web--settle-group (names pairs)
  "Where NAMES, all connected by PAIRS, settle: a table from name to (X . Y).
What something follows from stands left of it, as far as the rest allows."
  (let* ((n (length names))
         (index (make-hash-table :test #'equal))
         (x (make-vector n 0.0)) (y (make-vector n 0.0)) (home (make-vector n nil))
         (dx (make-vector n 0.0)) (dy (make-vector n 0.0))
         links)
    (cl-loop for name in names for i from 0 do (puthash name i index))
    (pcase-dolist (`(,from . ,to) pairs)
      (let ((a (gethash from index)) (b (gethash to index)))
        (when (and a b (/= a b) (not (member (cons a b) links)) (not (member (cons b a) links)))
          (push (cons a b) links))))
    ;; The beginning: connected nodes in the columns their order gives them,
    ;; the others on a spiral around.  Nothing is thrown, so the same graph
    ;; settles the same way every time.
    (let* ((linked (cl-remove-if-not
                    (lambda (name) (let ((i (gethash name index)))
                                     (cl-find-if (lambda (link) (or (= (car link) i) (= (cdr link) i))) links)))
                    names))
           (layers (and linked (horizon-ui--layers linked (cl-remove-if-not
                                                           (lambda (pair) (and (member (car pair) linked)
                                                                               (member (cdr pair) linked)))
                                                           pairs))))
           (loose 0))
      (cl-loop for layer in layers for column from 0
               do (cl-loop for name in layer for row from 0
                           do (let ((i (gethash name index))
                                    (at (* 1.25 (- column (/ (1- (length layers)) 2.0)))))
                                (aset home i at)
                                (aset x i at)
                                (aset y i (+ (* 0.9 (- row (/ (1- (length layer)) 2.0)))
                                             (* 0.17 (sin (+ (* 1.7 i) column))))))))
      (dolist (name names)
        (unless (member name linked)
          (let ((i (gethash name index)) (radius (+ 1.2 (* 0.55 (sqrt loose)))) (angle (* 2.39996 loose)))
            (aset x i (* 1.5 radius (cos angle)))
            (aset y i (* radius (sin angle)))
            (cl-incf loose)))))
    (let ((rounds (cond ((> n 80) 80) ((> n 40) 150) (t 260))))
      (dotimes (step rounds)
        (let ((heat (* 0.6 (- 1.0 (/ step (float rounds))))))
          (fillarray dx 0.0)
          (fillarray dy 0.0)
          ;; Everything pushes away what is near it, most what is nearest.
          ;; What is far is left alone: else a node without connections
          ;; would be driven out of sight by all the others together.
          (dotimes (i n)
            (cl-loop for j from (1+ i) below n
                     do (let* ((ex (- (aref x i) (aref x j))) (ey (- (aref y i) (aref y j)))
                               (apart (+ (* ex ex) (* ey ey))))
                          (when (< apart 9.0)
                            (let ((force (/ 1.0 (max 1e-4 apart))))
                              (aset dx i (+ (aref dx i) (* ex force)))
                              (aset dy i (+ (aref dy i) (* ey force)))
                              (aset dx j (- (aref dx j) (* ex force)))
                              (aset dy j (- (aref dy j) (* ey force))))))))
          ;; A connection pulls its ends together, the more the longer it is.
          (pcase-dolist (`(,a . ,b) links)
            (let* ((ex (- (aref x a) (aref x b))) (ey (- (aref y a) (aref y b)))
                   (length (sqrt (+ (* ex ex) (* ey ey)))))
              (aset dx a (- (aref dx a) (* ex length)))
              (aset dy a (- (aref dy a) (* ey length)))
              (aset dx b (+ (aref dx b) (* ex length)))
              (aset dy b (+ (aref dy b) (* ey length)))))
          (dotimes (i n)
            ;; All of it is drawn to the middle, more from above and below:
            ;; a picture is wider than high.  A node of a column leans to it.
            (let* ((fx (+ (aref dx i) (* -0.1 (aref x i))
                          (if (aref home i) (* 0.3 (- (aref home i) (aref x i))) 0.0)))
                   (fy (+ (aref dy i) (* -0.24 (aref y i))))
                   (length (sqrt (+ (* fx fx) (* fy fy)))))
              (when (> length 1e-9)
                (let ((far (/ (min length heat) length)))
                  (aset x i (+ (aref x i) (* fx far)))
                  (aset y i (+ (aref y i) (* fy far))))))))))
    (let ((places (make-hash-table :test #'equal)))
      (cl-loop for name in names for i from 0
               do (puthash name (cons (aref x i) (aref y i)) places))
      places)))

(defun horizon-ui-web-layout (names pairs)
  "Where NAMES go in a web held together by PAIRS, each (FROM . TO).
A table from name to (X . Y), the same for the same graph every time."
  (let ((key (list names pairs)))
    (or (gethash key horizon-ui-web--layouts)
        (progn
          (when (> (hash-table-count horizon-ui-web--layouts) 60) (clrhash horizon-ui-web--layouts))
          (puthash key (horizon-ui-web--settle names pairs) horizon-ui-web--layouts)))))

;;;; What is seen of it

(defun horizon-ui-web-p (node)
  "Non-nil when the graph NODE is drawn as a web.
It is when it says so, and when it has more nodes than boxes in columns
have room for side by side without running into each other."
  (and (eq (horizon-ui-type node) 'graph)
       (or (eq (horizon-ui-prop node :layout 'layers) 'web)
           (and (eq (horizon-ui-prop node :layout 'layers) 'layers)
                (> (length (horizon-ui-prop node :nodes)) 12)))))

(defun horizon-ui-web--name (id what)
  "The name under which the graph ID holds WHAT."
  (format "%s/%s" id what))

(defun horizon-ui-web--label (item)
  "The words of the node ITEM."
  (format "%s" (or (plist-get item :label) (plist-get item :id) "")))

(defun horizon-ui-web--scene (node state width height)
  "Where the nodes of the graph NODE are in a picture of WIDTH by HEIGHT pixels.
STATE is a function that says what a name holds.  A plist: :points, each
\(NAME X Y RADIUS) in pixels, the :scale in pixels, the :zoom, the middle
:cx and :cy and the place :world of each name, the last three as the
layout counts."
  (let* ((id (horizon-ui-id node))
         (nodes (horizon-ui-prop node :nodes))
         (names (mapcar (lambda (item) (plist-get item :id)) nodes))
         (pairs (mapcar (lambda (edge) (cons (plist-get edge :from) (plist-get edge :to)))
                        (horizon-ui-prop node :edges)))
         (table (horizon-ui-web-layout names pairs))
         (pulled (funcall state (horizon-ui-web--name id "places")))
         (camera (funcall state (horizon-ui-web--name id "camera")))
         (xs (or (mapcar (lambda (name) (car (gethash name table))) names) '(0.0)))
         (ys (or (mapcar (lambda (name) (cdr (gethash name table))) names) '(0.0)))
         (low-x (apply #'min xs)) (high-x (apply #'max xs))
         (low-y (apply #'min ys)) (high-y (apply #'max ys))
         ;; Room at the sides for the names, below for the lowest one.
         (fit (max 14.0 (min 150.0
                             (/ (- width 170.0) (max 0.6 (- high-x low-x)))
                             (/ (- height 120.0) (max 0.6 (- high-y low-y))))))
         (zoom (float (or (nth 0 camera) 1.0)))
         (scale (* fit zoom))
         (cx (or (nth 1 camera) (/ (+ low-x high-x) 2.0)))
         (cy (or (nth 2 camera) (+ (/ (+ low-y high-y) 2.0) (/ 12.0 fit))))
         (world (mapcar (lambda (name) (cons name (or (cdr (assoc name pulled)) (gethash name table))))
                        names))
         (near (min 1.9 (max 0.8 (expt zoom 0.4)))))
    (list :scale scale :zoom zoom :fit fit :cx cx :cy cy :world world
          :points (mapcar (lambda (entry)
                            (let ((ends (cl-count-if (lambda (pair) (or (equal (car pair) (car entry))
                                                                        (equal (cdr pair) (car entry))))
                                                     pairs)))
                              (list (car entry)
                                    (+ (/ width 2.0) (* scale (- (cadr entry) cx)))
                                    (+ (/ height 2.0) (* scale (- (cddr entry) cy)))
                                    (* near (+ 6.5 (* 2.4 (sqrt ends)))))))
                          world))))

(defun horizon-ui-web--towards (points name dx dy)
  "The name of the node of POINTS that lies from NAME in the direction DX DY.
The nearest one in a quarter of the compass around it, or nil."
  (pcase-let ((`(,x ,y) (cdr (assoc name points))) (best nil) (least nil))
    (pcase-dolist (`(,other ,ox ,oy) points)
      (let* ((along (+ (* dx (- ox x)) (* dy (- oy y))))
             (aside (abs (- (* dx (- oy y)) (* dy (- ox x))))))
        (when (and (not (equal other name)) (> along 1) (<= aside (* 1.2 along)))
          (let ((far (+ along (* 2 aside))))
            (when (or (null least) (< far least)) (setq least far best other))))))
    best))

(defun horizon-ui-web--hit (scene x y)
  "The name of the node of SCENE at the pixel X Y, or nil."
  (car (cl-find-if (pcase-lambda (`(,_ ,px ,py ,r))
                     (<= (+ (expt (- x px) 2) (expt (- y py) 2)) (expt (+ r 5) 2)))
                   (reverse (plist-get scene :points)))))

(defun horizon-ui-web-size (node context)
  "How many pixels wide and high the web of NODE is by CONTEXT, as a cons."
  (let* ((width (horizon-ui--pixels context 1500))
         (count (length (horizon-ui-prop node :nodes))))
    (cons width (round (min (* 0.62 width) (max 230 (+ 150 (* 70 (sqrt count)))))))))

;;;; Painting it

(defsubst horizon-ui-web--q (pixels)
  "PIXELS as the quarters of a pixel that easel counts in."
  (round (* 4 pixels)))

(defun horizon-ui-web--lines (words width most)
  "WORDS in lines of about WIDTH columns, no word broken, at most MOST lines."
  (let* ((longest (apply #'max 1 (mapcar #'string-width (split-string words "[ \t\n]+" t))))
         (lines (or (horizon-ui-wrap words (max width longest)) (list ""))))
    (if (<= (length lines) most) lines
      (let ((kept (cl-subseq lines 0 most)))
        (setcar (last kept) (concat (car (last kept)) "…"))
        kept))))

(defun horizon-ui-web--paint (node context width height)
  "The web of the graph NODE, WIDTH by HEIGHT pixels, by CONTEXT.
A cons of easel's shapes and the picture's map of places."
  (let* ((id (horizon-ui-id node))
         (state (lambda (name) (horizon-ui-state context name)))
         (chosen (funcall state id))
         (nodes (horizon-ui-prop node :nodes)) (edges (horizon-ui-prop node :edges))
         (scene (horizon-ui-web--scene node state width height))
         (points (plist-get scene :points))
         (pulled (funcall state (horizon-ui-web--name id "places")))
         (names (mapcar #'car points))
         (cell (horizon-ui--cell)) (ch (cdr cell))
         (size (* 0.7 ch)) (wide (* 0.6 size))
         (front (horizon-ui--front)) (back (horizon-ui--back)) (muted (horizon-ui--muted))
         (ground (horizon-ui-mix back front 0.035))
         (taken (horizon-ui-focused-p node context))
         ;; The node the mouse is on, else the one the keyboard went to.
         ;; The chosen one is not said twice: a click leaves the keyboard
         ;; there, and what it says stands under the graph by then.
         (under (cl-find-if (lambda (name) (equal (plist-get context :hover) (cons id name))) names))
         (lit (or under
                  (cl-find-if (lambda (name) (and (horizon-ui-focused-p node context name)
                                                  (not (equal name chosen))
                                                  ;; Just let go of: unlit until the keyboard moves.
                                                  (not (equal name (funcall state (horizon-ui-web--name id "quiet"))))))
                              names)))
         ;; Nodes another part points at, while the mouse or the keyboard
         ;; is on that part.
         (shown (cl-loop for entry in (horizon-ui-prop node :spotlight)
                         when (or (equal (car (plist-get context :hover)) (plist-get entry :part))
                                  (equal (car (plist-get context :focus)) (plist-get entry :part)))
                         return (or (plist-get entry :nodes) '(nil))))
         (near (and lit (cons lit (cl-loop for edge in edges
                                           when (equal (plist-get edge :from) lit) collect (plist-get edge :to)
                                           when (equal (plist-get edge :to) lit) collect (plist-get edge :from)))))
         (shapes (easel-shapes)) areas)
    (cl-flet* ((q (pixels) (horizon-ui-web--q pixels))
               (colour (hex &optional alpha) (easel-color hex alpha))
               (point (name) (cdr (assoc name points)))
               (item (name) (cl-find name nodes :key (lambda (n) (plist-get n :id)) :test #'equal))
               (tone (entry) (if (eq (plist-get entry :tone) 'plain) muted
                               (horizon-ui--tone-colour (plist-get entry :tone))))
               (inside (x y margin) (and (> x (- margin)) (< x (+ width margin))
                                         (> y (- margin)) (< y (+ height margin)))))
      (easel-rect shapes 0 0 (q width) (q height) (q 10) (colour ground))
      ;; The connections, under everything.
      (dolist (edge edges)
        (pcase-let ((`(,x1 ,y1 ,r1) (point (plist-get edge :from)))
                    (`(,x2 ,y2 ,r2) (point (plist-get edge :to))))
          (when (and x1 x2)
            (let* ((strong (and lit (or (equal lit (plist-get edge :from)) (equal lit (plist-get edge :to)))))
                   (paint (colour (if strong front muted) (cond (strong 0.95) (lit 0.22) (t 0.6))))
                   (dx (- x2 x1)) (dy (- y2 y1)) (length (max 1e-6 (sqrt (+ (* dx dx) (* dy dy)))))
                   (ux (/ dx length)) (uy (/ dy length))
                   (directed (horizon-ui-prop node :directed t))
                   ;; From the rim of one disc to the rim of the other.
                   (ax (+ x1 (* ux r1))) (ay (+ y1 (* uy r1)))
                   (tip-x (- x2 (* ux (+ r2 2)))) (tip-y (- y2 (* uy (+ r2 2))))
                   (head (if directed 8.0 0.0))
                   (bx (- tip-x (* ux head))) (by (- tip-y (* uy head))))
              (when (> length (+ r1 r2 4))
                (easel-line shapes (q ax) (q ay) (q bx) (q by) (q (if strong 2.2 1.4)) paint)
                (when directed
                  (easel-triangle shapes (q tip-x) (q tip-y)
                                  (q (- bx (* uy 4.2))) (q (+ by (* ux 4.2)))
                                  (q (+ bx (* uy 4.2))) (q (- by (* ux 4.2))) paint))
                (when-let* ((words (plist-get edge :label))
                            ((or strong (>= (plist-get scene :zoom) 1.25) (<= (length edges) 8))))
                  (easel-text shapes (q (/ (+ ax bx) 2.0)) (q (/ (+ ay by) 2.0)) (q (* 0.86 size))
                              (colour (if strong front muted) (if (and lit (not strong)) 0.4 1.0))
                              5 (colour ground) (format "%s" words))))))))
      ;; The nodes.
      (dolist (entry nodes)
        (pcase-let* ((name (plist-get entry :id)) (`(,x ,y ,r) (point name)))
          (when (inside x y (+ r 6))
            (let* ((is-lit (equal lit name)) (is-chosen (equal chosen name))
                   (dim (if lit (not (member name near))
                          (and shown (not (member name shown)))))
                   (paint (tone entry)))
              (when (and shown (not lit) (member name shown))
                (easel-ring shapes (q x) (q y) (q (+ r 4.5)) (q 1.6) (colour paint 0.8)))
              (when (or is-chosen is-lit)
                (easel-ring shapes (q x) (q y) (q (+ r 4.5)) (q (if is-chosen 2.4 1.6))
                            (colour (if is-chosen front paint) (if is-chosen 0.95 0.8))))
              (easel-circle shapes (q x) (q y) (q (+ r 1.5)) (colour ground))
              (easel-circle shapes (q x) (q y) (q r) (colour paint (if dim 0.3 1.0)))
              ;; Pulled somewhere by hand: a hole in the middle says so.
              (when (assoc name pulled)
                (easel-circle shapes (q x) (q y) (q (max 2.0 (* 0.32 r))) (colour ground))))
            (when-let* (((plist-get context :spots))
                        (area (horizon-ui-spot
                               context node :sub name :act (list 'set id name)
                               :title (horizon-ui-web--label entry) :info (plist-get entry :info)
                               :text (format "%s: %s" (horizon-ui-web--label entry) (or (plist-get entry :info) ""))
                               :does "choose it"
                               ;; The arrows go to the node that lies there.
                               :keys (cl-loop for (direction dx dy) in '((left -1 0) (right 1 0) (up 0 -1) (down 0 1))
                                              for to = (horizon-ui-web--towards points name dx dy)
                                              when to collect (cons direction (list 'web-go id to)))
                               :arrows "the node that way"
                               :menu (append
                                      (list (cons "Bring it to the middle" (list 'web-centre id name)))
                                      (and (assoc name pulled)
                                           (list (cons "Let it go back to its place" (list 'web-free id name))))
                                      (list "--")
                                      (horizon-ui-web-menu node))
                               :bar `(("+/-" "nearer, back" horizon-ui-web-zoom-in
                                       "come nearer to the graph; - steps back")
                                      ("=" "all of it" horizon-ui-web-fit "show the whole graph")
                                      ,@(and (stringp chosen)
                                             '(("ESC" "choose none" horizon-ui-web-let-go
                                                "no node is chosen any more")))))))
              (push (list (cons 'circle (cons (cons (round x) (round y)) (round (max 11 (+ r 4)))))
                          area '(pointer hand))
                    areas)))))
      ;; The names: the chosen one, the one under the mouse and its
      ;; neighbours first, then those with most connections.  A name goes
      ;; beneath its node, or above it where that is taken; one that would
      ;; lie on a node or on a name already written waits until one comes
      ;; nearer.
      (let* ((order (sort (copy-sequence points)
                          (lambda (a b)
                            (cl-flet ((rank (point) (cond ((equal (car point) lit) 0)
                                                          ((equal (car point) chosen) 1)
                                                          ((member (car point) near) 2)
                                                          (t 3))))
                              (if (/= (rank a) (rank b)) (< (rank a) (rank b))
                                (> (nth 3 a) (nth 3 b)))))))
             (written (mapcar (pcase-lambda (`(,_ ,x ,y ,r)) (list (- x r 1) (- y r 1) (+ x r 1) (+ y r 1)))
                              points))
             (captions nil))
        ;; What nodes belong to stands over them, before any name is written.
        (dolist (group (delete-dups (delq nil (mapcar (lambda (entry) (plist-get entry :group)) nodes))))
          (let* ((members (cl-loop for entry in nodes
                                   when (equal (plist-get entry :group) group)
                                   collect (point (plist-get entry :id))))
                 (x (/ (apply #'+ (mapcar #'car members)) (float (length members))))
                 (y (- (apply #'min (mapcar (lambda (member) (- (nth 1 member) (nth 2 member))) members))
                       (* 1.5 size)))
                 ;; Beside the name of another group it is said in fewer
                 ;; letters, so that neither is written over the other.
                 (words (cl-loop for most in '(34 22 13 7)
                                 for cut = (truncate-string-to-width (format "%s" group) most nil nil "…")
                                 for half = (* 0.46 wide (+ 1 (string-width cut)))
                                 unless (cl-find-if (pcase-lambda (`(,x0 ,y0 ,x1 ,y1))
                                                      (and (< (- x half) x1) (> (+ x half) x0)
                                                           (< (- y (* 0.6 size)) y1) (> (+ y (* 0.6 size)) y0)))
                                                    captions)
                                 return cut))
                 (w (* 0.92 wide (string-width (or words "")))))
            (when (and words (inside x y 60))
              (push (list (- x (/ w 2.0)) (- y (* 0.6 size)) (+ x (/ w 2.0)) (+ y (* 0.6 size))) captions)
              (push (list (- x (/ w 2.0)) (- y (* 0.6 size)) (+ x (/ w 2.0)) (+ y (* 0.6 size))) written)
              (easel-text shapes (q x) (q y) (q (* 0.92 size)) (colour muted (if lit 0.5 0.95))
                          7 (colour ground) words))))
        (pcase-dolist (`(,name ,x ,y ,r) order)
          (when (inside x y 40)
            (let* ((entry (item name)) (is-lit (equal lit name)) (is-chosen (equal chosen name))
                   (dim (if lit (not (member name near))
                          (and shown (not (member name shown)))))
                   (lines (horizon-ui-web--lines (horizon-ui-web--label entry) 18 (if is-lit 4 2)))
                   (w (+ 8 (* wide (apply #'max 1 (mapcar #'string-width lines)))))
                   (h (* 1.2 size (length lines)))
                   (free (lambda (top)
                           (let ((box (list (- x (/ w 2.0)) top (+ x (/ w 2.0)) (+ top h))))
                             (and (not (cl-find-if (pcase-lambda (`(,x0 ,y0 ,x1 ,y1))
                                                     (and (< (nth 0 box) x1) (> (nth 2 box) x0)
                                                          (< (nth 1 box) y1) (> (nth 3 box) y0)))
                                                   written))
                                  box))))
                   (below (+ y r 4)) (above (- y r 4 h))
                   (box (or (funcall free below) (funcall free above)
                            (and (or is-lit is-chosen)
                                 (list (- x (/ w 2.0)) below (+ x (/ w 2.0)) (+ below h)))))
                   (top (nth 1 box)))
              (when box
                (push box written)
                (cl-loop for line in lines for n from 0
                         do (easel-text shapes (q x) (q (+ top (* 1.2 size (+ n 0.5)))) (q size)
                                        (colour front (if dim 0.4 1.0))
                                        (+ 5 (if is-chosen 2 0)) (colour ground) line)))))))
      ;; The buttons in the corner, for the mouse alone.
      (cl-loop for (sub sign about what) in `(("web-all" "all" "show the whole graph" (web-fit ,id))
                                              ("web-nearer" "+" "come nearer" (web-zoom ,id 1.35))
                                              ("web-back" "−" "step back" (web-zoom ,id 0.74)))
               for n from 0
               do (let* ((w (if (equal sign "all") 34 24)) (h 22)
                         (x1 (- width 8 (if (= n 0) 0 (+ 34 4 (* (1- n) 28))))) (x0 (- x1 w)) (y0 8)
                         (on (equal (plist-get context :hover) (cons id sub))))
                    (easel-rect shapes (q x0) (q y0) (q w) (q h) (q 5) (colour muted (if on 0.9 0.45)))
                    (easel-rect shapes (q (+ x0 1)) (q (+ y0 1)) (q (- w 2)) (q (- h 2)) (q 4)
                                (colour (if on (horizon-ui-mix back front 0.16) back)))
                    (easel-text shapes (q (+ x0 (/ w 2.0))) (q (+ y0 (/ h 2.0))) (q (* 0.86 size))
                                (colour front) 1 0 sign)
                    (when-let* ((area (horizon-ui-spot context node :sub sub :skip t :act what
                                                       :title "Graph" :does about)))
                      (push (list (cons 'rect (cons (cons x0 y0) (cons x1 (+ y0 h)))) area '(pointer hand))
                            areas))))
      ;; What the hands can do here, and how near one is.
      (easel-text shapes (q 12) (q (- height 12)) (q (* 0.8 size)) (colour muted) 4 (colour ground)
                  (if taken "wheel: nearer · drag: move · drag a node: pull it · + − =: keys"
                    "click it to come nearer with the wheel and to move it"))
      (unless (< (abs (- (plist-get scene :zoom) 1.0)) 0.01)
        (easel-text shapes (q (- width 12 (* 0.5 size 5))) (q (- height 12)) (q (* 0.8 size)) (colour muted) 0 0
                    (format "%d %%" (round (* 100 (plist-get scene :zoom))))))
      ;; The card of the node the mouse or the keyboard is on, over all.
      (when-let* ((entry (and lit (item lit)))
                  (info (plist-get entry :info))
                  ((not (string-empty-p (string-trim (format "%s" info))))))
        (pcase-let* ((`(,x ,y ,r) (point lit))
                     (title (horizon-ui-web--lines (horizon-ui-web--label entry) 34 2))
                     (body (horizon-ui-web--lines (substring-no-properties (horizon-ui-markup (format "%s" info)))
                                                  38 5))
                     (columns (apply #'max (mapcar #'string-width (append title body))))
                     (w (+ 20 (* wide (max 16 columns))))
                     (h (+ 16 (* 1.25 size (+ (length title) (length body)))))
                     ;; Beside, above or below the node, or in a corner of
                     ;; the picture: where it covers fewest of the nodes it
                     ;; is connected to, and rather near than far.
                     (`(,x0 . ,y0)
                      (let ((label (* wide 10)) best least)
                        (pcase-dolist (`(,cx . ,cy) (list (cons (+ x r label 6) (- y (/ h 2.0)))
                                                          (cons (- x r label 6 w) (- y (/ h 2.0)))
                                                          (cons (- x (/ w 2.0)) (+ y r (* 3.2 size)))
                                                          (cons (- x (/ w 2.0)) (- y r 10 h))
                                                          (cons 6 6) (cons 6 (- height h 26))
                                                          (cons (- width w 6) 36)
                                                          (cons (- width w 6) (- height h 26))))
                          (let* ((ax (max 6 (min (- width w 6) cx))) (ay (max 6 (min (- height h 26) cy)))
                                 (covered (+ (cl-count-if
                                              (lambda (name)
                                                (pcase-let ((`(,px ,py ,pr) (point name)))
                                                  (and (> (+ px pr) ax) (< (- px pr) (+ ax w))
                                                       (> (+ py pr (* 1.3 size)) ay) (< (- py pr) (+ ay h)))))
                                              near)
                                             ;; Pushed back into the picture it is not
                                             ;; where it wanted to be; far away the eye
                                             ;; has to look for it.
                                             (if (and (= ax cx) (= ay cy)) 0 0.3)
                                             (if (and (< (- x 30) (+ ax w)) (> (+ x 30) ax)
                                                      (< (- y 30) (+ ay h)) (> (+ y 30) ay))
                                                 5 0)
                                             (* 0.0006 (+ (abs (- (+ ax (/ w 2.0)) x))
                                                          (abs (- (+ ay (/ h 2.0)) y)))))))
                            (when (or (null least) (< covered least))
                              (setq least covered best (cons ax ay)))))
                        best)))
          (easel-rect shapes (q x0) (q y0) (q w) (q h) (q 7) (colour (tone entry) 0.9))
          (easel-rect shapes (q (+ x0 1.5)) (q (+ y0 1.5)) (q (- w 3)) (q (- h 3)) (q 6) (colour back))
          (cl-loop for line in (append title body) for n from 0
                   do (easel-text shapes (q (+ x0 10)) (q (+ y0 8 (* 1.25 size (+ n 0.5)))) (q size)
                                  (colour (if (< n (length title)) front (horizon-ui-mix back front 0.78)))
                                  (if (< n (length title)) 2 0) 0 line)))))
    (cons shapes (nreverse areas))))

(defvar-local horizon-ui-web--drawn nil
  "The webs this view shows: a table from a graph's id to (NODE WIDTH HEIGHT).")

(defun horizon-ui-web--picture (node context width height)
  "The line that shows the web of NODE, WIDTH by HEIGHT pixels, by CONTEXT."
  (pcase-let ((`(,shapes . ,areas) (horizon-ui-web--paint node context width height)))
    (propertize (horizon-ui-picture (concat "<g stroke-linecap=\"round\">" (easel-svg-body shapes) "</g>")
                                    width height areas context)
                'horizon-ui-web (list (horizon-ui-id node) width height))))

(defun horizon-ui-web--hot-functions ()
  "Compile what runs for every picture, in memory.
Doom loads these files as source, which is many times as slow here."
  (when (and (fboundp 'interpreted-function-p)
             (interpreted-function-p (symbol-function 'horizon-ui-web--paint)))
    (require 'bytecomp)
    (let ((byte-compile-warnings nil) (inhibit-message t))
      (mapatoms (lambda (symbol)
                  (when (and (fboundp symbol) (interpreted-function-p (symbol-function symbol))
                             (or (string-prefix-p "easel-" (symbol-name symbol))
                                 (memq symbol '(horizon-ui-web--settle horizon-ui-web--settle-group
                                                horizon-ui-web--groups horizon-ui-web--scene
                                                horizon-ui-web--paint horizon-ui-web--picture
                                                horizon-ui-web--lines horizon-ui-web--towards
                                                horizon-ui-web--hit horizon-ui-wrap horizon-ui-mix
                                                horizon-ui--layers horizon-ui-picture))))
                    (byte-compile symbol)))))))

(defun horizon-ui-web-draw (node context)
  "The lines of the graph NODE as a web, by CONTEXT."
  (horizon-ui-web--hot-functions)
  (pcase-let ((`(,width . ,height) (horizon-ui-web-size node context)))
    (unless horizon-ui-web--drawn (setq horizon-ui-web--drawn (make-hash-table :test #'equal)))
    (puthash (horizon-ui-id node) (list node width height) horizon-ui-web--drawn)
    (list (horizon-ui-web--picture node context width height))))

;;;; What can be done to it

(defun horizon-ui-web--scene-of (id)
  "The scene of the web ID of this view, with its (NODE WIDTH HEIGHT) before it."
  (when-let* ((drawn (and horizon-ui-web--drawn (gethash id horizon-ui-web--drawn))))
    (pcase-let ((`(,node ,width ,height) drawn))
      (cons drawn (horizon-ui-web--scene node #'horizon-ui-held width height)))))

(defun horizon-ui-web--look (id zoom cx cy)
  "Let the web ID be seen ZOOM times as near as the whole, around CX CY."
  (horizon-ui-hold (horizon-ui-web--name id "camera") (list (max 0.4 (min 12.0 zoom)) cx cy)))

(defun horizon-ui-web--zoom (id factor &optional x y)
  "Come FACTOR times nearer to the web ID, where the pixel X Y is.
Without them, where its middle is."
  (pcase-let* ((`((,_ ,width ,height) . ,scene) (horizon-ui-web--scene-of id))
               (zoom (max 0.4 (min 12.0 (* factor (plist-get scene :zoom)))))
               (old (plist-get scene :scale)) (new (* zoom (plist-get scene :fit)))
               (px (- (or x (/ width 2.0)) (/ width 2.0))) (py (- (or y (/ height 2.0)) (/ height 2.0))))
    ;; What is under the mouse stays under it.
    (horizon-ui-web--look id zoom
                          (- (+ (plist-get scene :cx) (/ px old)) (/ px new))
                          (- (+ (plist-get scene :cy) (/ py old)) (/ py new)))))

(defun horizon-ui-web--move (id dx dy)
  "Move what is seen of the web ID by DX and DY pixels."
  (pcase-let ((`(,_ . ,scene) (horizon-ui-web--scene-of id)))
    (horizon-ui-web--look id (plist-get scene :zoom)
                          (- (plist-get scene :cx) (/ dx (plist-get scene :scale)))
                          (- (plist-get scene :cy) (/ dy (plist-get scene :scale))))))

(horizon-ui-define-action web-zoom (id factor)
  "[\"web-zoom\", ID, FACTOR]: the graph ID in the layout web is seen FACTOR times as near; below 1 from further away."
  (when (horizon-ui-web--scene-of id) (horizon-ui-web--zoom id factor)))

(horizon-ui-define-action web-fit (id)
  "[\"web-fit\", ID]: the whole graph ID in the layout web is seen again."
  (horizon-ui-hold (horizon-ui-web--name id "camera") nil))

(horizon-ui-define-action web-centre (id name)
  "[\"web-centre\", ID, NAME]: the node NAME comes to the middle of the graph ID in the layout web."
  (pcase-let ((`(,_ . ,scene) (horizon-ui-web--scene-of id)))
    (when-let* ((at (cdr (assoc name (plist-get scene :world)))))
      (horizon-ui-web--look id (max 1.0 (plist-get scene :zoom)) (car at) (cdr at)))))

(horizon-ui-define-action web-free (id name)
  "[\"web-free\", ID, NAME]: the node NAME of the graph ID, pulled somewhere by hand, goes back to its place."
  (let ((key (horizon-ui-web--name id "places")))
    (horizon-ui-hold key (cl-remove name (horizon-ui-held key) :key #'car :test #'equal))))

(horizon-ui-define-action web-go (id name)
  "[\"web-go\", ID, NAME]: the keyboard goes to the node NAME of the graph ID in the layout web."
  (setq horizon-ui--focus (cons id name))
  (horizon-ui-hold (horizon-ui-web--name id "quiet") nil)
  (horizon-ui-web--into-sight (cons id name))
  (run-at-time 0 nil (lambda (buffer)
                       (when (buffer-live-p buffer)
                         (with-current-buffer buffer (horizon-ui--say (horizon-ui-focused) t))))
               (current-buffer)))

(defun horizon-ui-web--into-sight (key)
  "Move what is seen of a web so that the node the place KEY names is in it."
  (pcase-let* ((`(,id . ,name) key)
               (`((,_ ,width ,height) . ,scene) (and (stringp name) (horizon-ui-web--scene-of id)))
               (`(,x ,y) (cdr (assoc name (plist-get scene :points)))))
    (when (and x (not (and (< 40 x (- width 40)) (< 30 y (- height 50)))))
      (let ((at (cdr (assoc name (plist-get scene :world)))))
        (horizon-ui-web--look id (plist-get scene :zoom) (car at) (cdr at))))))

(add-hook 'horizon-ui-focus-functions #'horizon-ui-web--into-sight)

(horizon-ui-define-action web-let-go (id)
  "[\"web-let-go\", ID]: no node of the graph ID is chosen any more; the
keyboard stays where it was, unlit until it moves."
  (let ((chosen (horizon-ui-held id)))
    (when (stringp chosen)
      (horizon-ui-hold id nil)
      (horizon-ui-hold (horizon-ui-web--name id "quiet") chosen)
      (setq horizon-ui--focus (cons id chosen)))))

(horizon-ui-define-action web-settle (id)
  "[\"web-settle\", ID]: every node of the graph ID pulled somewhere by hand goes back to its place."
  (horizon-ui-hold (horizon-ui-web--name id "places") nil))

(defun horizon-ui-web-menu (node)
  "What the menu offers anywhere on the graph NODE when it is a web."
  (when (horizon-ui-web-p node)
    (let ((id (horizon-ui-id node)))
      (append (and horizon-ui--values (stringp (horizon-ui-held id))
                   (list (cons "Choose none  (ESC)" (list 'web-let-go id)) "--"))
              (list (cons "Come nearer  (+)" (list 'web-zoom id 1.35))
                    (cons "Step back  (-)" (list 'web-zoom id 0.74))
                    (cons "Show all of it  (=)" (list 'web-fit id)))
              (and horizon-ui--values (horizon-ui-held (horizon-ui-web--name id "places"))
                   (list (cons "Let every node go back to its place" (list 'web-settle id))))))))

(defun horizon-ui-web--focused ()
  "The id of the web the keyboard is in, or nil."
  (let ((id (car horizon-ui--focus)))
    (and id horizon-ui-web--drawn (gethash id horizon-ui-web--drawn)
         ;; Still a web of this view, not one of a view shown before.
         (when-let* ((node (and horizon-ui--index (gethash id horizon-ui--index))))
           (horizon-ui-web-p node))
         id)))

(defun horizon-ui-web--do (action)
  "Do ACTION to the web the keyboard is in.
ACTION is the name of an action and what it takes after the graph's id."
  (if-let* ((id (horizon-ui-web--focused)))
      (horizon-ui-run (cons (car action) (cons id (cdr action))))
    (user-error "The keyboard is not on a graph")))

(defun horizon-ui-web-zoom-in () "Come nearer to the graph." (interactive) (horizon-ui-web--do '(web-zoom 1.35)))
(defun horizon-ui-web-zoom-out () "Step back from the graph." (interactive) (horizon-ui-web--do '(web-zoom 0.74)))
(defun horizon-ui-web-fit () "Show the whole graph." (interactive) (horizon-ui-web--do '(web-fit)))

(defun horizon-ui-web-let-go ()
  "Choose no node of the graph any more."
  (interactive)
  (horizon-ui-web--do '(web-let-go))
  (message "No node is chosen now"))

(defun horizon-ui-web--when-chosen (command)
  "COMMAND as a binding that is there only while a node of the web is chosen.
Otherwise the key does what it does anywhere."
  `(menu-item "" ,command
              :filter ,(lambda (bound)
                         (let ((id (horizon-ui-web--focused)))
                           (and id (stringp (horizon-ui-held id)) bound)))))

(defun horizon-ui-web--pan (dx dy)
  (if-let* ((id (horizon-ui-web--focused)))
      (progn (horizon-ui-web--move id dx dy) (horizon-ui-render))
    (user-error "The keyboard is not on a graph")))

(defun horizon-ui-web-pan-left () "See what is left of here in the graph." (interactive) (horizon-ui-web--pan 80 0))
(defun horizon-ui-web-pan-right () "See what is right of here in the graph." (interactive) (horizon-ui-web--pan -80 0))
(defun horizon-ui-web-pan-up () "See what is above here in the graph." (interactive) (horizon-ui-web--pan 0 60))
(defun horizon-ui-web-pan-down () "See what is below here in the graph." (interactive) (horizon-ui-web--pan 0 -60))

;;;; The mouse

(defun horizon-ui-web--at (posn)
  "The web at POSN of the current buffer: (POSITION ID WIDTH HEIGHT), or nil."
  (let ((position (posn-point posn)))
    ;; In the picture's own line the display string is the text there.
    (when-let* (((integerp position))
                ((<= (point-min) position)) ((< position (point-max)))
                (web (get-text-property position 'horizon-ui-web)))
      (cons position web))))

(defun horizon-ui-web--event-web (event)
  "The web EVENT happened on: (WINDOW POSITION ID WIDTH HEIGHT), or nil."
  (let* ((posn (event-start event)) (window (posn-window posn)))
    (when (and (windowp window) (buffer-local-value 'horizon-ui--tree (window-buffer window)))
      (when-let* ((web (with-current-buffer (window-buffer window) (horizon-ui-web--at posn))))
        (cons window web)))))

(defun horizon-ui-web--repaint (position id)
  "Paint the web ID at POSITION anew, and nothing else of the view."
  (pcase-let* ((`(,node ,width ,height) (gethash id horizon-ui-web--drawn))
               (context (list :width 80 :frontend 'graphical :state (horizon-ui--state-function)
                              :focus horizon-ui--focus))
               (line (horizon-ui-web--picture node context width height)))
    (with-silent-modifications
      (put-text-property position (1+ position) 'display (get-text-property 0 'display line)))))

(defvar horizon-ui-web--timer nil "The timer that draws the view again after the wheel.")

(defun horizon-ui-web--soon (buffer)
  "Draw the view in BUFFER again once the hands rest.
Until then only the picture was painted; its map of places is the old one."
  (when (timerp horizon-ui-web--timer) (cancel-timer horizon-ui-web--timer))
  (setq horizon-ui-web--timer
        (run-with-idle-timer 0.12 nil
                             (lambda ()
                               (when (buffer-live-p buffer)
                                 (with-current-buffer buffer (horizon-ui-render)))))))

(defun horizon-ui-web-press (event)
  "Move the graph or pull at a node while the button is down; EVENT is the press.
A press that goes nowhere is a click.  Anywhere else it does what a press
does in the view."
  (interactive "e")
  (pcase-let ((`(,window ,position ,id ,_ ,_) (horizon-ui-web--event-web event)))
    (cond
     ((null window)
      ;; On a place nothing begins; on text the mouse selects.
      (unless (posn-area (event-start event)) (horizon-ui-press event)))
     (t
      (with-selected-window window
        (pcase-let* ((posn (event-start event))
                     (`(,_ . ,scene) (horizon-ui-web--scene-of id))
                     (inside (posn-object-x-y posn))
                     (start (posn-x-y posn))
                     (name (and inside (horizon-ui-web--hit scene (car inside) (cdr inside))))
                     (was (and name (cdr (assoc name (plist-get scene :world)))))
                     (scale (plist-get scene :scale))
                     (places (horizon-ui-web--name id "places"))
                     (moved nil) (last nil)
                     ;; The events read here are no keys to be shown.
                     (echo-keystrokes 0))
          (track-mouse
            (while (progn (setq last (read-event)) (mouse-movement-p last))
              (let ((now (posn-x-y (event-start last))))
                (when (and now start (eq (posn-window (event-start last)) window))
                  (let ((dx (- (car now) (car start))) (dy (- (cdr now) (cdr start))))
                    (when (or moved (> (+ (abs dx) (abs dy)) 4))
                      (setq moved t)
                      (if name
                          (horizon-ui-hold places
                                           (cons (cons name (cons (+ (car was) (/ dx scale))
                                                                  (+ (cdr was) (/ dy scale))))
                                                 (cl-remove name (horizon-ui-held places)
                                                            :key #'car :test #'equal)))
                        (horizon-ui-web--look id (plist-get scene :zoom)
                                              (- (plist-get scene :cx) (/ dx scale))
                                              (- (plist-get scene :cy) (/ dy scale))))
                      (horizon-ui-web--repaint position id)))))))
          (cond ((and (not moved) (consp last) (horizon-ui--place-at last)) (horizon-ui-click last))
                ;; Moved, or pressed on the ground: the graph is taken up,
                ;; for the wheel and the keys.
                ;; A click on the ground of a graph one is in: none is chosen.
                ((and (not moved) (not name) (equal (car horizon-ui--focus) id)
                      (stringp (horizon-ui-held id)))
                 (horizon-ui-run (list 'web-let-go id))
                 (horizon-ui--say (horizon-ui-focused)))
                (t (unless (equal (car horizon-ui--focus) id)
                     (setq horizon-ui--focus
                           (let ((chosen (horizon-ui-held id)))
                             (if (stringp chosen) (cons id chosen) (list id)))))
                   (horizon-ui-render)
                   (unless moved (horizon-ui--say (horizon-ui-focused)))))))))))

(defun horizon-ui-web--pass (event)
  "Let the turn of the wheel EVENT do what it does where no graph takes it."
  (let* ((key (vector (event-basic-type event)))
         ;; Not this command again: Evil keeps the view's keys in a map of
         ;; its own among those of the minor modes.
         (other (lambda (map) (let ((bound (lookup-key map key)))
                                (and (commandp bound) (not (eq bound 'horizon-ui-web-wheel)) bound))))
         (command (or (cl-some other (current-minor-mode-maps))
                      (funcall other (current-global-map)))))
    (when command
      (setq this-command command)
      (funcall command event))))

(defun horizon-ui-web--touchpad-p ()
  "Whether the last event came from a touchpad."
  (eq 'touchpad (ignore-errors (device-class last-event-frame last-event-device))))

(defun horizon-ui-web-wheel (event)
  "Come nearer to the graph where the mouse is; EVENT is the turn of the wheel.
Two fingers on a touchpad move it instead, with Ctrl they come nearer too.
All that once the graph was clicked; before, and anywhere else, the wheel
scrolls the page."
  (interactive "e")
  (pcase-let ((`(,window ,position ,id ,_ ,_) (horizon-ui-web--event-web event)))
    (if (not (and window (with-current-buffer (window-buffer window) (equal (car horizon-ui--focus) id))))
        (horizon-ui-web--pass event)
      (with-selected-window window
        (let* ((kind (event-basic-type event)) (pixels (nth 4 event))
               (control (memq 'control (event-modifiers event)))
               (inside (posn-object-x-y (event-start event)))
               (dx (or (car-safe pixels) (pcase kind ('wheel-left 40) ('wheel-right -40) (_ 0))))
               (dy (or (cdr-safe pixels) (pcase kind ('wheel-up 40) ('wheel-down -40) (_ 0)))))
          (cond ((and (horizon-ui-web--touchpad-p) (not control)) (horizon-ui-web--move id dx dy))
                ((memq kind '(wheel-up wheel-down))
                 ;; By how far the wheel turned: some send many small events to a notch.
                 (horizon-ui-web--zoom id (if (consp pixels) (exp (* 0.0018 (max -100 (min 100 dy))))
                                            (if (eq kind 'wheel-up) 1.2 0.83))
                                       (car-safe inside) (cdr-safe inside))))
          (horizon-ui-web--repaint position id)
          (horizon-ui-web--soon (current-buffer)))))))

(defvar-local horizon-ui-web--pinched 1.0
  "How far the fingers were apart at the last event of this pinch.")

(defun horizon-ui-web-pinch (event)
  "Come nearer as two fingers move apart; EVENT says how far."
  (interactive "e")
  (pcase-let ((`(,window ,position ,id ,_ ,_) (horizon-ui-web--event-web event)))
    (when window
      (with-selected-window window
        (when-let* ((scale (nth 4 event)) (inside (posn-object-x-y (event-start event))))
          ;; A new pinch begins at 1.
          (when (and (zerop (nth 2 event)) (zerop (nth 3 event)) (< (abs (- scale 1)) 0.02))
            (setq horizon-ui-web--pinched 1.0))
          (horizon-ui-web--zoom id (/ scale horizon-ui-web--pinched) (car inside) (cdr inside))
          (setq horizon-ui-web--pinched scale)
          (horizon-ui-web--repaint position id)
          (horizon-ui-web--soon (current-buffer)))))))

;;;; Keys

(defun horizon-ui-web--when-focused (command)
  "COMMAND as a binding that is there only while the keyboard is on a web."
  `(menu-item "" ,command :filter ,(lambda (bound) (and (horizon-ui-web--focused) bound))))

(defun horizon-ui-web-install (map)
  "Give MAP, the keys of a view, what a web needs."
  (pcase-dolist (`(,key . ,command) '(("+" . horizon-ui-web-zoom-in) ("-" . horizon-ui-web-zoom-out)
                                      ("=" . horizon-ui-web-fit)
                                      ("S-<left>" . horizon-ui-web-pan-left)
                                      ("S-<right>" . horizon-ui-web-pan-right)
                                      ("S-<up>" . horizon-ui-web-pan-up)
                                      ("S-<down>" . horizon-ui-web-pan-down)))
    (define-key map (kbd key) (horizon-ui-web--when-focused command)))
  ;; What one expects to take a choice back.
  (dolist (key '("<escape>" "C-g"))
    (define-key map (kbd key) (horizon-ui-web--when-chosen #'horizon-ui-web-let-go)))
  (let ((wheel '(wheel-up wheel-down wheel-left wheel-right C-wheel-up C-wheel-down)))
    (dolist (turn wheel) (define-key map (vector turn) #'horizon-ui-web-wheel))
    (define-key map [pinch] #'horizon-ui-web-pinch)
    (define-key map [down-mouse-1] #'horizon-ui-web-press)
    ;; Over a place of a picture an event comes with the place's name first.
    (dotimes (n horizon-ui-spot-count)
      (let ((area (intern (format "horizon-ui-spot-%d" n))))
        (dolist (turn wheel) (define-key map (vector area turn) #'horizon-ui-web-wheel))
        (define-key map (vector area 'pinch) #'horizon-ui-web-pinch)
        (define-key map (vector area 'down-mouse-1) #'horizon-ui-web-press)))))

(horizon-ui-web-install horizon-ui-view-mode-map)

(provide 'horizon-ui-web)
;;; horizon-ui-web.el ends here
