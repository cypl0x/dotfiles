;;; horizon-ui-scene.el --- Illustrations built from solids, each one to touch  -*- lexical-binding: t; -*-

;;; Commentary:

;; A scene is an illustration, not a diagram: a few solids that stand on a
;; ground, seen from above at an angle, in the shades of one colour, with
;; light from the upper left and a shadow under each.  It is what opens a
;; course, an introduction or a lesson: the subject as a thing one would
;; like to pick up.
;;
;; Whoever composes one does not draw.  They say which solids stand where
;; (`box', `prism', `pyramid', `cylinder', `cone', `sphere', `gear', `arrow'),
;; how large, in which tone, and what each is; the faces, their shades, the
;; order from far to near and the shadows are worked out here, so every
;; scene has the same finish whoever made it, in every theme.
;;
;; Every solid with a name is a place: the mouse on it lifts it, says its
;; name in a tag and its sentence in the echo area; a click chooses it, and
;; the scene then says under the picture what it is.  The scene holds the
;; name of the chosen solid under its id, so a text beside it can follow.
;; The keyboard reaches the solids one after the other, and the right click
;; asks the tutor about the one it is on.  Solids that `move' (a gear spins,
;; anything bobs) do so while the mouse is in the scene, or always.
;;
;; Where it lies: x runs to the lower right, y to the lower left, z up; one
;; unit is about the edge of a small cube.  Keep everything within some
;; eight units.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-ui-draw)
(require 'horizon-ui-figure)

(defconst horizon-ui-scene-shapes '(box prism pyramid cylinder cone sphere gear arrow)
  "The solids a scene is built from.")

(defconst horizon-ui-scene-tones '(accent light dark plain second third)
  "The tones a solid can have: shades of the scene's colour, grey, or
one of two other colours of the theme.")

(defconst horizon-ui-scene--frames 8 "How many frames a scene that moves goes through.")

;;;; Where things are

(defun horizon-ui-scene--numbers (value count default)
  "VALUE as a list of COUNT numbers; what is missing or no number is DEFAULT."
  (let ((value (cond ((numberp value) (list value)) ((listp value) value) ((vectorp value) (append value nil)))))
    (cl-loop for n below count
             collect (let ((one (nth n value))) (if (numberp one) (float one) (float default))))))

(defun horizon-ui-scene--flat (point)
  "POINT (X Y Z) of the scene on the plane of the picture, as (X . Y)."
  (pcase-let ((`(,x ,y ,z) point))
    (cons (* 0.8660254 (- x y)) (- (* 0.5 (+ x y)) z))))

(defun horizon-ui-scene--hull (points)
  "The convex outline of POINTS, each (X . Y), in order around it."
  (let* ((sorted (sort (cl-remove-duplicates (copy-sequence points) :test #'equal)
                       (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cdr a) (cdr b)))))))
         (turn (lambda (o a b) (- (* (- (car a) (car o)) (- (cdr b) (cdr o)))
                                  (* (- (cdr a) (cdr o)) (- (car b) (car o))))))
         (half (lambda (list)
                 (let (hull)
                   (dolist (point list)
                     (while (and (cdr hull) (<= (funcall turn (cadr hull) (car hull) point) 0)) (pop hull))
                     (push point hull))
                   (cdr hull)))))
    (if (< (length sorted) 3) sorted
      (append (nreverse (funcall half sorted)) (nreverse (funcall half (reverse sorted)))))))

;;;; The faces of a solid

(defun horizon-ui-scene--ring (cx cy z radius &optional count)
  "COUNT points of a circle that lies flat at height Z around CX, CY."
  (let ((count (or count 28)))
    (cl-loop for n below count
             collect (let ((angle (* 2 float-pi (/ n (float count)))))
                       (list (+ cx (* radius (cos angle))) (+ cy (* radius (sin angle))) z)))))

(defun horizon-ui-scene--gear (cx y cz radius teeth phase)
  "The outline of a gear that stands in the plane Y, around CX and height CZ.
RADIUS is that of its tips; it has TEETH teeth and is turned by PHASE."
  (let ((inner (* 0.78 radius)) points)
    (dotimes (n teeth)
      (let ((step (/ (* 2 float-pi) teeth)))
        (dolist (corner '((-0.30 . inner) (-0.18 . outer) (0.18 . outer) (0.30 . inner)))
          (let ((angle (+ phase (* step (+ n (car corner)))))
                (rho (if (eq (cdr corner) 'inner) inner radius)))
            (push (list (+ cx (* rho (cos angle))) y (+ cz (* rho (sin angle)))) points)))))
    (nreverse points)))

(defun horizon-ui-scene--faces (thing phase)
  "The faces of THING from far to near, at PHASE of its movement (0 to 1).
Each is (SHADE . POINTS) with points (X Y Z); SHADE is `top', `left',
`right', `far', `hole', `flat', or `round' and `ball' for what is curved:
then POINTS are what `horizon-ui-scene--curved' needs."
  (pcase-let* ((shape (plist-get thing :shape))
               (`(,x ,y ,z) (horizon-ui-scene--numbers (plist-get thing :at) 3 0))
               (`(,w ,d ,h) (horizon-ui-scene--numbers (plist-get thing :size) 3 1))
               (move (plist-get thing :move))
               (z (+ z (if (eq move 'bob) (* 0.14 (+ 1 (sin (* 2 float-pi phase)))) 0)
                     (if (plist-get thing :lifted) 0.16 0)))
               (x1 (+ x w)) (y1 (+ y d)) (z1 (+ z h))
               (cx (+ x (/ w 2))) (cy (+ y (/ d 2))))
    (pcase shape
      ('prism
       ;; A roof: its ridge runs along x.
       (list (cons 'top (list (list x y z) (list x1 y z) (list x1 cy z1) (list x cy z1)))
             (cons 'left (list (list x y1 z) (list x1 y1 z) (list x1 cy z1) (list x cy z1)))
             (cons 'right (list (list x1 y z) (list x1 y1 z) (list x1 cy z1)))))
      ('pyramid
       (let ((tip (list cx cy z1)))
         (list (cons 'far (list (list x y z) (list x1 y z) tip))
               (cons 'far (list (list x y z) (list x y1 z) tip))
               (cons 'left (list (list x y1 z) (list x1 y1 z) tip))
               (cons 'right (list (list x1 y z) (list x1 y1 z) tip)))))
      ((or 'cylinder 'cone)
       (list (list 'round shape cx cy z (/ (min w d) 2) h)))
      ('sphere
       (list (list 'ball cx cy z (/ (min w d h) 2))))
      ('gear
       ;; It stands and faces the lower left; its thickness is its depth.
       (let* ((radius (/ (min w h) 2)) (cz (+ z radius))
              (teeth (max 6 (round (* 6 radius))))
              ;; One tooth on in a round of frames: then it turns without a jump.
              (turn (* 2 float-pi (if (eq move 'spin) (/ phase teeth) 0)))
              (thick (min d 0.5))
              (hub (lambda (at share count)
                     (cl-loop for n below count
                              collect (let ((angle (* 2 float-pi (/ n (float count)))))
                                        (list (+ cx (* share radius (cos angle))) at
                                              (+ cz (* share radius (sin angle)))))))))
         (list (cons 'right (horizon-ui-scene--gear cx y cz radius teeth turn))
               (cons 'left (horizon-ui-scene--gear cx (+ y thick) cz radius teeth turn))
               (cons 'top (funcall hub (+ y thick) 0.46 24))
               (cons 'hole (funcall hub (+ y thick) 0.22 20)))))
      ('arrow
       ;; Flat on its height, from `at' to `to'.
       (pcase-let* ((`(,tx ,ty ,_tz) (horizon-ui-scene--numbers (or (plist-get thing :to) (list (+ x 2) y z)) 3 0))
                    (length (max 0.01 (sqrt (+ (expt (- tx x) 2) (expt (- ty y) 2)))))
                    (ux (/ (- tx x) length)) (uy (/ (- ty y) length))
                    (nx (- uy)) (ny ux)
                    (half 0.11) (head (min 0.5 (* 0.45 length))) (wide 0.3)
                    (bx (- tx (* head ux))) (by (- ty (* head uy)))
                    (z (+ z 0.02)))
         (list (cons 'flat (list (list (+ x (* half nx)) (+ y (* half ny)) z)
                                 (list (+ bx (* half nx)) (+ by (* half ny)) z)
                                 (list (+ bx (* wide nx)) (+ by (* wide ny)) z)
                                 (list tx ty z)
                                 (list (- bx (* wide nx)) (- by (* wide ny)) z)
                                 (list (- bx (* half nx)) (- by (* half ny)) z)
                                 (list (- x (* half nx)) (- y (* half ny)) z))))))
      (_
       (list (cons 'top (list (list x y z1) (list x1 y z1) (list x1 y1 z1) (list x y1 z1)))
             (cons 'left (list (list x y1 z) (list x1 y1 z) (list x1 y1 z1) (list x y1 z1)))
             (cons 'right (list (list x1 y z) (list x1 y1 z) (list x1 y1 z1) (list x1 y z1))))))))

(defun horizon-ui-scene--corners (thing)
  "Points (X Y Z) that hold all of THING: for its room in the picture."
  (pcase-let* ((`(,x ,y ,z) (horizon-ui-scene--numbers (plist-get thing :at) 3 0))
               (`(,w ,d ,h) (horizon-ui-scene--numbers (plist-get thing :size) 3 1)))
    (if (eq (plist-get thing :shape) 'arrow)
        (pcase-let ((`(,tx ,ty ,_) (horizon-ui-scene--numbers (or (plist-get thing :to) (list (+ x 2) y z)) 3 0)))
          (list (list (- x 0.3) (- y 0.3) z) (list (+ x 0.3) (+ y 0.3) z)
                (list (- tx 0.3) (- ty 0.3) z) (list (+ tx 0.3) (+ ty 0.3) z)))
      (let ((h (+ h 0.5)))
        (cl-loop for dx in (list 0 w)
                 append (cl-loop for dy in (list 0 d)
                                 append (list (list (+ x dx) (+ y dy) z) (list (+ x dx) (+ y dy) (+ z h)))))))))

(defun horizon-ui-scene--depth (thing)
  "How near THING is: what is nearer is drawn later."
  (pcase-let* ((`(,x ,y ,z) (horizon-ui-scene--numbers (plist-get thing :at) 3 0))
               (`(,w ,d ,_h) (horizon-ui-scene--numbers (plist-get thing :size) 3 1)))
    (if (eq (plist-get thing :shape) 'arrow)
        ;; What lies flat is under what stands.
        (+ -100 x y)
      (+ x (/ w 2) y (/ d 2) (* 0.01 z)))))

;;;; Colours

(defun horizon-ui-scene--base (tone accent)
  "The colour a solid of TONE has in a scene whose colour is ACCENT."
  (pcase tone
    ('light (horizon-ui-mix accent "#ffffff" 0.42))
    ('dark (horizon-ui-mix accent "#000000" 0.34))
    ('plain (horizon-ui-mix (horizon-ui--back) (horizon-ui--front) 0.42))
    ('second (horizon-ui-series-colour 1))
    ('third (horizon-ui-series-colour 3))
    (_ accent)))

(defun horizon-ui-scene--shade (shade base)
  "The colour of a face of SHADE on a solid whose colour is BASE."
  (pcase shade
    ('top (horizon-ui-mix base "#ffffff" 0.30))
    ('right (horizon-ui-mix base "#000000" 0.30))
    ('far (horizon-ui-mix base "#000000" 0.12))
    ('hole (horizon-ui-mix base "#000000" 0.52))
    ('flat (horizon-ui-mix base "#000000" 0.18))
    (_ base)))

;;;; Drawing

(defun horizon-ui-scene--path (points to-pixel)
  "POINTS (X Y Z) as the d of a closed path, through TO-PIXEL."
  (concat (mapconcat (lambda (point)
                       (let ((at (funcall to-pixel point))) (format "%.1f %.1f" (car at) (cdr at))))
                     points " L")
          "Z"))

(defun horizon-ui-scene--curved (face base stroke to-pixel scale gradient)
  "The SVG of FACE, what is round, in the colour BASE, edged with STROKE.
TO-PIXEL puts a point into the picture, SCALE is pixels a unit, and
GRADIENT a name no other face of the picture has."
  (pcase face
    (`(round ,shape ,cx ,cy ,z ,radius ,h)
     (let* ((low (funcall to-pixel (list cx cy z))) (high (funcall to-pixel (list cx cy (+ z h))))
            (rx (* 1.2247 radius scale)) (ry (* 0.7071 radius scale))
            (left (horizon-ui-scene--shade 'left base)) (right (horizon-ui-scene--shade 'right base)))
       (concat
        (format "<defs><linearGradient id=\"%s\" x1=\"0\" x2=\"1\" y1=\"0\" y2=\"0\"><stop offset=\"0\" stop-color=\"%s\"/><stop offset=\"0.45\" stop-color=\"%s\"/><stop offset=\"1\" stop-color=\"%s\"/></linearGradient></defs>"
                gradient (horizon-ui-mix left "#ffffff" 0.12) left right)
        (if (eq shape 'cone)
            (format "<path d=\"M%.1f %.1f A%.1f %.1f 0 0 0 %.1f %.1f L%.1f %.1f Z\" fill=\"url(#%s)\" stroke=\"%s\"/>"
                    (- (car low) rx) (cdr low) rx ry (+ (car low) rx) (cdr low)
                    (car high) (cdr high) gradient stroke)
          (concat
           (format "<path d=\"M%.1f %.1f L%.1f %.1f A%.1f %.1f 0 0 0 %.1f %.1f L%.1f %.1f Z\" fill=\"url(#%s)\" stroke=\"%s\"/>"
                   (- (car high) rx) (cdr high) (- (car low) rx) (cdr low) rx ry
                   (+ (car low) rx) (cdr low) (+ (car high) rx) (cdr high) gradient stroke)
           (format "<ellipse cx=\"%.1f\" cy=\"%.1f\" rx=\"%.1f\" ry=\"%.1f\" fill=\"%s\" stroke=\"%s\"/>"
                   (car high) (cdr high) rx ry (horizon-ui-scene--shade 'top base) stroke))))))
    (`(ball ,cx ,cy ,z ,radius)
     (let* ((centre (funcall to-pixel (list cx cy (+ z radius)))) (r (* 1.0 radius scale)))
       (concat
        (format "<defs><radialGradient id=\"%s\" cx=\"0.35\" cy=\"0.3\" r=\"0.8\"><stop offset=\"0\" stop-color=\"%s\"/><stop offset=\"0.55\" stop-color=\"%s\"/><stop offset=\"1\" stop-color=\"%s\"/></radialGradient></defs>"
                gradient (horizon-ui-mix base "#ffffff" 0.5) base (horizon-ui-scene--shade 'right base))
        (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"%.1f\" fill=\"url(#%s)\" stroke=\"%s\"/>"
                (car centre) (cdr centre) r gradient stroke))))))

(defun horizon-ui-scene--outline (thing faces to-pixel scale)
  "The outline of THING with FACES in the picture: points (X . Y) around it."
  (ignore thing)
  (horizon-ui-scene--hull
   (cl-loop for face in faces
            append (pcase face
                     (`(round ,_ ,cx ,cy ,z ,radius ,h)
                      (let ((low (funcall to-pixel (list cx cy z))) (high (funcall to-pixel (list cx cy (+ z h))))
                            (rx (* 1.2247 radius scale)) (ry (* 0.7071 radius scale)))
                        (list (cons (- (car low) rx) (cdr low)) (cons (+ (car low) rx) (cdr low))
                              (cons (car low) (+ (cdr low) ry))
                              (cons (- (car high) rx) (cdr high)) (cons (+ (car high) rx) (cdr high))
                              (cons (car high) (- (cdr high) ry)))))
                     (`(ball ,cx ,cy ,z ,radius)
                      (let ((centre (funcall to-pixel (list cx cy (+ z radius)))) (r (* radius scale)))
                        (cl-loop for n below 8
                                 collect (cons (+ (car centre) (* r (cos (* n 0.7854))))
                                               (+ (cdr centre) (* r (sin (* n 0.7854))))))))
                     (_ (mapcar to-pixel (cdr face)))))))

(defun horizon-ui-scene--shadow (thing to-pixel scale colour)
  "The shadow THING throws on the ground, as SVG in COLOUR."
  (pcase-let* ((`(,x ,y ,z) (horizon-ui-scene--numbers (plist-get thing :at) 3 0))
               (`(,w ,d ,h) (horizon-ui-scene--numbers (plist-get thing :size) 3 1))
               (shape (plist-get thing :shape))
               ;; The light comes from the upper left: the shadow falls to the right.
               (reach (min 1.2 (* 0.45 h))))
    (ignore z)
    (pcase shape
      ('arrow "")
      ((or 'cylinder 'cone 'sphere)
       (let ((centre (funcall to-pixel (list (+ x (/ w 2) reach) (+ y (/ d 2) (- (* 0.4 reach))) 0)))
             (radius (/ (min w d) 2)))
         (format "<ellipse cx=\"%.1f\" cy=\"%.1f\" rx=\"%.1f\" ry=\"%.1f\" fill=\"%s\"/>"
                 (car centre) (cdr centre) (* 1.2247 radius scale 1.08) (* 0.7071 radius scale 1.08) colour)))
      (_
       (let ((d (if (eq shape 'gear) (min d 0.5) d)))
         (format "<path d=\"M%s\" fill=\"%s\"/>"
                 (horizon-ui-scene--path
                  (list (list x y 0) (list (+ x w reach) (- y (* 0.4 reach)) 0)
                        (list (+ x w reach) (+ y d (- (* 0.4 reach))) 0) (list (+ x w) (+ y d) 0) (list x (+ y d) 0))
                  to-pixel)
                 colour))))))

(defun horizon-ui-scene--tag (at words front back)
  "A small tag with WORDS whose foot is AT, a point of the picture."
  (let* ((cell (horizon-ui--cell)) (size (* 0.66 (cdr cell)))
         (wide (+ (* 0.62 size (string-width words)) 14)) (high (+ size 9))
         (x (- (car at) (/ wide 2))) (y (- (cdr at) high 7)))
    (concat
     (format "<path d=\"M%.1f %.1f l5 6 l5 -6 Z\" fill=\"%s\"/>" (- (car at) 5) (- (cdr at) 8) front)
     (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" rx=\"%.1f\" fill=\"%s\"/>"
             x y wide high (/ high 2) front)
     (horizon-ui--text (car at) (+ y (* 0.72 high)) words back "middle" size "bold"))))

(defun horizon-ui-scene--named (things)
  "THINGS, each with the name it is known by, or nil: its `name' or `id'."
  (mapcar (lambda (thing) (cons (or (plist-get thing :id) (plist-get thing :name)) thing)) things))

(defun horizon-ui-scene--svg (node context phase)
  "The scene NODE as a picture at PHASE: (BODY WIDTH HEIGHT AREAS).
AREAS are nil unless PHASE is 0: the places are the same in every frame."
  (let* ((id (horizon-ui-id node))
         (chosen (horizon-ui-state context id))
         (things (horizon-ui-scene--named (horizon-ui-value node :things context)))
         (labels (horizon-ui-prop node :labels 'hover))
         (accent (horizon-ui-series-colour (let ((hue (horizon-ui-prop node :hue 0))) (if (integerp hue) hue 0))))
         (front (horizon-ui--front)) (back (horizon-ui--back))
         (ground (horizon-ui-mix back accent 0.16))
         (width (min (horizon-ui--pixels context 720) (max 160 (horizon-ui-prop node :width 520))))
         (height (max 120 (min 520 (horizon-ui-prop node :height 300))))
         (flat (cl-loop for (_ . thing) in things
                        append (mapcar #'horizon-ui-scene--flat (horizon-ui-scene--corners thing))))
         (flat (or flat (list (cons 0 0) (cons 1 1))))
         (min-x (apply #'min (mapcar #'car flat))) (max-x (apply #'max (mapcar #'car flat)))
         (min-y (apply #'min (mapcar #'cdr flat))) (max-y (apply #'max (mapcar #'cdr flat)))
         (pad 26)
         (scale (min (/ (- width (* 2 pad)) (max 0.5 (- max-x min-x)))
                     (/ (- height (* 2 pad)) (max 0.5 (- max-y min-y)))))
         (left (+ pad (/ (- width (* 2 pad) (* scale (- max-x min-x))) 2)))
         (top (+ pad (/ (- height (* 2 pad) (* scale (- max-y min-y))) 2)))
         (to-pixel (lambda (point)
                     (let ((at (horizon-ui-scene--flat point)))
                       (cons (+ left (* scale (- (car at) min-x))) (+ top (* scale (- (cdr at) min-y)))))))
         (ordered (sort (copy-sequence things)
                        (lambda (a b) (< (horizon-ui-scene--depth (cdr a)) (horizon-ui-scene--depth (cdr b))))))
         (shadow (horizon-ui-mix ground "#000000" 0.16))
         (count 0) parts tags areas)
    (push (format "<rect x=\"0.5\" y=\"0.5\" width=\"%d\" height=\"%d\" rx=\"14\" fill=\"%s\"/>" (1- width) (1- height) ground)
          parts)
    ;; All shadows lie under all solids.
    (pcase-dolist (`(,_ . ,thing) ordered)
      (push (horizon-ui-scene--shadow thing to-pixel scale shadow) parts))
    (pcase-dolist (`(,name . ,thing) ordered)
      (let* ((is-lit (and name (horizon-ui-lit-p node context name)))
             (is-chosen (and name (equal chosen name)))
             (thing (if is-lit (append (list :lifted t) thing) thing))
             (base (horizon-ui-scene--base (plist-get thing :tone) accent))
             (base (if is-lit (horizon-ui-mix base "#ffffff" 0.12) base))
             (edge (if (or is-lit is-chosen) front (horizon-ui-mix base "#000000" 0.42)))
             (stroke (format "%s\" stroke-width=\"%s\" stroke-linejoin=\"round" edge (if (or is-lit is-chosen) "2.2" "1")))
             (faces (horizon-ui-scene--faces thing phase))
             (outline (horizon-ui-scene--outline thing faces to-pixel scale)))
        (dolist (face faces)
          (push (if (memq (car face) '(round ball))
                    (horizon-ui-scene--curved face base stroke to-pixel scale
                                              (format "horizon-scene-%d-%d" (abs (sxhash id)) (cl-incf count)))
                  (format "<path d=\"M%s\" fill=\"%s\" stroke=\"%s\"/>"
                          (horizon-ui-scene--path (cdr face) to-pixel)
                          (horizon-ui-scene--shade (car face) base) stroke))
                parts))
        (when (and name outline)
          (when (or is-lit is-chosen (eq labels 'always))
            (let ((peak (cl-reduce (lambda (a b) (if (< (cdr a) (cdr b)) a b)) outline))
                  (middle (/ (+ (apply #'min (mapcar #'car outline)) (apply #'max (mapcar #'car outline))) 2.0)))
              (push (horizon-ui-scene--tag (cons (max 40 (min (- width 40) middle)) (max 30 (cdr peak)))
                                           (or (plist-get thing :name) name) front back)
                    tags)))
          (when (zerop phase)
            (when-let* ((area (horizon-ui-spot
                               context node :sub name
                               :act (or (plist-get thing :action) (list 'set id name))
                               :title (or (plist-get thing :name) name)
                               :info (plist-get thing :info)
                               :text (format "%s: %s" (or (plist-get thing :name) name) (or (plist-get thing :info) ""))
                               :does (if (plist-get thing :action) "do it" "choose it"))))
              ;; What is nearer is asked first where two overlap.
              (push (list (cons 'poly (vconcat (cl-loop for point in outline
                                                        append (list (round (car point)) (round (cdr point))))))
                          area '(pointer hand))
                    areas))))))
    (list (concat (string-join (nreverse parts)) (string-join (nreverse tags))) width height areas)))

(defun horizon-ui-scene--moves-p (node context)
  "Non-nil when the scene NODE is to move now, by CONTEXT."
  (let ((things (horizon-ui-scene--named (horizon-ui-value node :things context))))
    (and (cl-some (lambda (entry) (memq (plist-get (cdr entry) :move) '(spin bob))) things)
         (pcase (horizon-ui-prop node :moving 'hover)
           ('always t)
           ('never nil)
           (_ (cl-some (lambda (entry) (and (car entry) (horizon-ui-lit-p node context (car entry)))) things))))))

(defun horizon-ui-scene--problems (node)
  "What is wrong with the scene NODE, as sentences."
  (let ((things (horizon-ui-prop node :things)) names problems)
    (when (and (listp things) (> (length things) 24))
      (push "has more than 24 things: a scene is read at a glance" problems))
    (cl-loop for thing in (and (listp things) things) for n from 1
             do (let ((name (or (plist-get thing :id) (plist-get thing :name))))
                  (when (and name (member name names))
                    (push (format "thing %d has the name of another: %s" n name) problems))
                  (when name (push name names))
                  (dolist (key '(:at :size :to))
                    (let ((value (plist-get thing key)))
                      (when (and value (not (and (listp value) (cl-every #'numberp value)))
                                 (not (horizon-ui-live-p value)))
                        (push (format "thing %d: %s must be a list of numbers" n (substring (symbol-name key) 1))
                              problems))))
                  (when (and (eq (plist-get thing :shape) 'arrow) (not (plist-get thing :to)))
                    (push (format "thing %d is an arrow without `to'" n) problems))))
    (nreverse problems)))

(defun horizon-ui-live-p (value)
  "Non-nil when VALUE is worked out while the view is shown."
  (or (horizon-ui-lisp-p value) (horizon-ui-expr-p value)))

(horizon-ui-define scene
    "An illustration, not a diagram: a few solids on a ground, seen from above
at an angle, in the shades of one colour, lit from the upper left, each with
its shadow.  Use it to open a course, an introduction or a lesson with the
subject as a thing one would like to pick up, and wherever a picture should
make curious before it explains: a machine made of the parts of the idea, a
stack whose layers are the layers of the subject, a path of blocks for a
process, a small landscape.  Say what stands where; the faces, shades and
shadows are worked out for you.  x runs to the lower right, y to the lower
left, z up; one unit is the edge of a small cube; stay within eight units,
let things stand on the ground (z 0) or on each other, and let them touch
or overlap a little rather than float apart.  Three to nine things read
best.  Every thing with a name is a place: under the mouse it lifts and
says its name and its `info'; a click chooses it, and the scene says under
the picture what it is.  The scene holds the name of the chosen thing, so a
text beside it can follow with [\"=\", [\"state\", ID], \"that-name\"].
Give every thing that means something a name and an info that says what it
stands for in the subject, not what shape it is."
  :group figure
  :props ((title string "Words above it." :live t)
          (text string "What it shows, in words, for who has no pictures." :required t)
          (things (list (object (shape (enum box prism pyramid cylinder cone sphere gear arrow)
                                       "What it is.  box: a block, a slab, a beam, a tile, by its size.  prism: a roof, its ridge along x.  gear: a wheel with teeth that stands.  arrow: lies flat, from `at' to `to'."
                                       :required t)
                                (at (list number) "Where its far lower corner is: x, y, z." :required t)
                                (size (list number) "How large: along x, along y, and how high.  1 1 1 without.")
                                (to (list number) "Where an arrow points: x, y, z.")
                                (name string "What it stands for; shown in a tag.")
                                (id string "Its name in the state, if it is to differ from `name'.")
                                (info text "A sentence on what it stands for in the subject, shown under the mouse and when chosen.")
                                (tone (enum accent light dark plain second third)
                                      "accent: the scene's colour; light and dark: shades of it; plain: grey; second, third: two other colours, for the one thing that is to stand out.")
                                (move (enum none spin bob) "spin: a gear turns; bob: it rises and sinks.")
                                (action action "What a click on it does instead of choosing it.")))
                  "The solids, in any order." :required t :live t)
          (hue integer "The scene's colour, 0 to 5 among the colours of the theme." :default 0)
          (labels (enum hover always none) "When the names are shown in tags." :default hover)
          (moving (enum hover always never) "When what moves moves." :default hover)
          (value string "The name of the thing chosen from the start.")
          (width integer "How many pixels wide at most." :default 520)
          (height integer "How many pixels high." :default 300))
  :example (:type scene :id "compiler"
            :props (:text "A compiler as a small machine: source goes in, a tree is built, code comes out."
                    :things ((:shape box :at (0 1 0) :size (1.6 1.2 0.5) :name "Source" :tone light
                              :info "What you write: text, and nothing the machine can run yet.")
                             (:shape arrow :at (1.7 1.6 0) :to (2.9 1.6 0) :tone dark)
                             (:shape prism :at (3 0.6 0) :size (2 2 1.8) :name "Parser"
                              :info "Reads the text and builds the tree of what it means.")
                             (:shape gear :at (5.3 1.2 0) :size (1.4 0.3 1.4) :name "Optimiser" :tone dark :move spin
                              :info "Turns the tree into a smaller one that does the same.")
                             (:shape cylinder :at (6.4 0.4 0) :size (1.2 1.2 1.4) :name "Code" :tone second
                              :info "What comes out: instructions the machine runs."))))
  :problems #'horizon-ui-scene--problems
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node))
                 (things (horizon-ui-scene--named (horizon-ui-value node :things context)))
                 (chosen (horizon-ui-state context id))
                 ;; A thing without a name is none that can be chosen.
                 (told (and chosen (cdr (assoc chosen things))))
                 (width (plist-get context :width))
                 (caption
                  (cond (told
                         (horizon-ui-wrap
                          (concat (propertize (or (plist-get told :name) chosen) 'face 'horizon-ui-accent)
                                  (if-let* ((info (plist-get told :info))) (concat "  " (horizon-ui-markup info)) ""))
                          width))
                        ((cl-some #'car things)
                         (list (propertize "Point at a part of it, or click one." 'face 'horizon-ui-dim))))))
            (append
             (horizon-ui--title-lines node context)
             (if (not (horizon-ui--graphical-p context))
                 ;; Without pictures: what it shows, and its parts as a list.
                 (append (list (propertize (format "[%s]" (horizon-ui-prop node :text "an illustration")) 'face 'horizon-ui-dim))
                         (cl-loop for (name . thing) in things
                                  when name
                                  collect (horizon-ui-live
                                           (format "- %s%s" (or (plist-get thing :name) name)
                                                   (if-let* ((info (plist-get thing :info))) (concat ": " info) ""))
                                           node :sub name :act (or (plist-get thing :action) (list 'set id name))
                                           :title (or (plist-get thing :name) name) :info (plist-get thing :info)
                                           :does "choose it")))
               (pcase-let* ((`(,body ,wide ,high ,areas) (horizon-ui-scene--svg node context 0))
                            (line (horizon-ui-picture body wide high areas context)))
                 (when (horizon-ui-scene--moves-p node context)
                   (let ((frames (cl-loop for n below horizon-ui-scene--frames
                                          collect (pcase-let ((`(,body ,wide ,high ,_)
                                                               (horizon-ui-scene--svg
                                                                node context (/ n (float horizon-ui-scene--frames)))))
                                                    (get-text-property
                                                     0 'display (horizon-ui-picture body wide high areas context))))))
                     (setq line (propertize line 'horizon-ui-frames frames 'horizon-ui-frame 0 'horizon-ui-every 0.12))
                     (horizon-ui-animate)))
                 (list line)))
             caption))))

(provide 'horizon-ui-scene)
;;; horizon-ui-scene.el ends here
