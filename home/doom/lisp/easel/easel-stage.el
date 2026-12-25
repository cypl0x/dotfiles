;;; easel-stage.el --- A picture to zoom, move and pull at -*- lexical-binding: t; -*-

;;; Commentary:

;; easel paints shapes.  A stage is a picture of easel's with a camera and
;; hands: what is drawn is said in units of its own (the world), the stage
;; says where that is on the screen, and the mouse and the keys move the
;; camera and the things:
;;
;;   wheel          nearer and back, around where the mouse is
;;   pinch          the same with two fingers
;;   drag           the ground: move the view (it glides on when let go)
;;                  a thing: pull it somewhere
;;   click          choose a thing; twice: come nearer there
;;   right click    a menu
;;   + - = 0        nearer, back, all of it;  S-arrows move the view
;;
;;   (easel-stage-insert 600 400
;;     :items (lambda (_stage) things)            ; each (ID X Y RADIUS)
;;     :draw (lambda (stage shapes)
;;             (pcase-dolist (`(,_ ,x ,y ,r) things)
;;               (easel-circle shapes (easel-stage-x stage x) (easel-stage-y stage y)
;;                             (easel-stage-length stage r) #xff338ced)))
;;     :on-move (lambda (_stage id x y) …))       ; the thing ID was pulled to X Y
;;   (easel-stage-fit stage)
;;
;; In a buffer that is one stage, `easel-stage-mode' binds all of it.  A
;; stage among text carries the keymap on its picture; where Evil takes the
;; mouse first, the owner binds the commands itself (they find their stage
;; by the event).  `easel-demo' shows one to try.

;;; Code:

(require 'cl-lib)
(eval-and-compile
  (unless (featurep 'easel)
    (require 'easel (expand-file-name "easel" (file-name-directory (macroexp-file-name))))))

(cl-defstruct (easel-stage (:constructor easel-stage--make) (:copier nil))
  picture draw items (zoom 1.0) (ox 0.0) (oy 0.0) (least 0.05) (most 40.0)
  on-click on-hover on-move on-menu hovered said (shapes (easel-shapes)) (pinched 1.0) glide data)

(defvar easel-stage-step 1.3 "By how much one step comes nearer.")
(defvar easel-stage-smooth t "Non-nil: a step nearer or back is made in a few frames.")
(defvar-local easel-stage--here nil "The stage of a buffer that is one stage.")

;;;; Where things are

(defsubst easel-stage-width (stage) (easel-picture-width (easel-stage-picture stage)))
(defsubst easel-stage-height (stage) (easel-picture-height (easel-stage-picture stage)))

(defsubst easel-stage-x (stage x)
  "Where X of the world is on STAGE, in quarters of a pixel as easel takes them."
  (round (* 4 (+ (easel-stage-ox stage) (* (easel-stage-zoom stage) x)))))

(defsubst easel-stage-y (stage y)
  "Where Y of the world is on STAGE, in quarters of a pixel."
  (round (* 4 (+ (easel-stage-oy stage) (* (easel-stage-zoom stage) y)))))

(defsubst easel-stage-length (stage length)
  "LENGTH of the world on STAGE, in quarters of a pixel; never nothing."
  (max 1 (round (* 4 (easel-stage-zoom stage) length))))

(defun easel-stage-world (stage px py)
  "The place in the world under the pixel PX PY of STAGE, as a cons."
  (cons (/ (- px (easel-stage-ox stage)) (easel-stage-zoom stage))
        (/ (- py (easel-stage-oy stage)) (easel-stage-zoom stage))))

(defun easel-stage--items (stage)
  (when-let* ((items (easel-stage-items stage))) (funcall items stage)))

(defun easel-stage-at (stage px py)
  "The id of the thing of STAGE under the pixel PX PY, or nil.
A small thing is as wide as a fingertip; of two, the nearer one."
  (let (best (near 1e9))
    (pcase-dolist (`(,id ,x ,y ,r) (easel-stage--items stage))
      (let* ((dx (- px (+ (easel-stage-ox stage) (* (easel-stage-zoom stage) x))))
             (dy (- py (+ (easel-stage-oy stage) (* (easel-stage-zoom stage) y))))
             (far (sqrt (+ (* dx dx) (* dy dy)))))
        (when (and (<= far (max 9.0 (* (easel-stage-zoom stage) (or r 0)))) (<= far near))
          (setq best id near far))))
    best))

;;;; The camera

(defun easel-stage-redraw (stage)
  "Paint STAGE as it is now."
  (let ((shapes (easel-stage-shapes stage)))
    (easel-clear shapes)
    (when-let* ((draw (easel-stage-draw stage))) (funcall draw stage shapes))
    (easel-show (easel-stage-picture stage) shapes)))

(defun easel-stage-zoom-by (stage factor &optional px py)
  "Come nearer on STAGE by FACTOR; what is under the pixel PX PY stays there.
Without them the middle stays.  Not paint."
  (let* ((px (or px (/ (easel-stage-width stage) 2.0))) (py (or py (/ (easel-stage-height stage) 2.0)))
         (old (easel-stage-zoom stage))
         (new (max (easel-stage-least stage) (min (easel-stage-most stage) (* old factor))))
         (k (/ new old)))
    (setf (easel-stage-zoom stage) new
          (easel-stage-ox stage) (- px (* k (- px (easel-stage-ox stage))))
          (easel-stage-oy stage) (- py (* k (- py (easel-stage-oy stage)))))
    new))

(defun easel-stage-pan (stage dx dy)
  "Move the view of STAGE by DX DY pixels.  Not paint."
  (cl-incf (easel-stage-ox stage) dx)
  (cl-incf (easel-stage-oy stage) dy))

(defun easel-stage-bounds (stage)
  "The box around all things of STAGE: (X0 Y0 X1 Y1), or nil without any."
  (when-let* ((items (easel-stage--items stage)))
    (list (apply #'min (mapcar (pcase-lambda (`(,_ ,x ,_ ,r)) (- x (or r 0))) items))
          (apply #'min (mapcar (pcase-lambda (`(,_ ,_ ,y ,r)) (- y (or r 0))) items))
          (apply #'max (mapcar (pcase-lambda (`(,_ ,x ,_ ,r)) (+ x (or r 0))) items))
          (apply #'max (mapcar (pcase-lambda (`(,_ ,_ ,y ,r)) (+ y (or r 0))) items)))))

(defun easel-stage-fit (stage &optional bounds margin)
  "Show all of BOUNDS (default: all things) on STAGE, MARGIN pixels around it."
  (pcase-let* ((`(,x0 ,y0 ,x1 ,y1) (or bounds (easel-stage-bounds stage) '(0 0 1 1)))
               (margin (or margin 28)) (w (easel-stage-width stage)) (h (easel-stage-height stage))
               (zoom (min (/ (max 1.0 (- w (* 2.0 margin))) (max 1e-6 (- x1 x0)))
                          (/ (max 1.0 (- h (* 2.0 margin))) (max 1e-6 (- y1 y0)))))
               (zoom (max (easel-stage-least stage) (min (easel-stage-most stage) zoom))))
    (setf (easel-stage-zoom stage) zoom
          (easel-stage-ox stage) (- (/ w 2.0) (* zoom (/ (+ x0 x1) 2.0)))
          (easel-stage-oy stage) (- (/ h 2.0) (* zoom (/ (+ y0 y1) 2.0))))
    (easel-stage-redraw stage)))

(defun easel-stage-centre (stage x y)
  "Bring X Y of the world to the middle of STAGE."
  (setf (easel-stage-ox stage) (- (/ (easel-stage-width stage) 2.0) (* (easel-stage-zoom stage) x))
        (easel-stage-oy stage) (- (/ (easel-stage-height stage) 2.0) (* (easel-stage-zoom stage) y)))
  (easel-stage-redraw stage))

;;;; Making one

(defvar easel-stage-map)

(defun easel-stage-insert (width height &rest plist)
  "Insert a stage of WIDTH x HEIGHT pixels at point and return it.
PLIST: :draw, a function of the stage and the shapes to fill; :items, a
function of the stage that gives the things one can point at, each (ID X Y
RADIUS) in the world; :on-click (STAGE ID EVENT; ID nil: the ground),
:on-hover (STAGE ID; a string it gives stays in the echo area while the
mouse is there), :on-move (STAGE ID X Y: it was pulled there),
:on-menu (STAGE ID), which gives menu items (LABEL . FUNCTION); :data, yours."
  (let* ((picture (easel-insert width height))
         (stage (easel-stage--make :picture picture :draw (plist-get plist :draw) :items (plist-get plist :items)
                                   :on-click (plist-get plist :on-click) :on-hover (plist-get plist :on-hover)
                                   :on-move (plist-get plist :on-move) :on-menu (plist-get plist :on-menu)
                                   :data (plist-get plist :data))))
    (with-silent-modifications
      (add-text-properties (easel-picture-from picture) (easel-picture-to picture)
                           (list 'easel-stage stage 'keymap easel-stage-map)))
    ;; The mouse says where it is without a button held.
    (setq-local track-mouse t)
    stage))

(defun easel-stage--of (&optional event)
  "The stage EVENT happened on, else the one at point or the buffer's."
  (let* ((posn (and (consp event) (event-start event)))
         (window (and posn (posn-window posn))))
    (or (and (windowp window) (integerp (posn-point posn))
             (with-current-buffer (window-buffer window)
               (or (get-text-property (posn-point posn) 'easel-stage) easel-stage--here)))
        (get-text-property (point) 'easel-stage)
        easel-stage--here
        (user-error "No picture to move here"))))

(defun easel-stage--pixel (event)
  "Where in its picture EVENT happened, as a cons of pixels, or nil."
  (let ((posn (and (consp event) (event-start event))))
    (and posn (posn-image posn) (posn-object-x-y posn))))

;;;; The hands

(defun easel-stage--step (stage factor &optional px py)
  "Come nearer on STAGE by FACTOR around PX PY, in a few frames if wanted."
  (if (not (and easel-stage-smooth (display-graphic-p) (not noninteractive)))
      (progn (easel-stage-zoom-by stage factor px py) (easel-stage-redraw stage))
    (let ((part (expt factor 0.25)) (buffer (easel-picture-buffer (easel-stage-picture stage))))
      (dotimes (n 4)
        (run-at-time (* n 0.016) nil
                     (lambda ()
                       (when (buffer-live-p buffer)
                         (easel-stage-zoom-by stage part px py)
                         (easel-stage-redraw stage))))))))

(defun easel-stage-zoom-in (&optional event)
  "Come nearer; EVENT says where." (interactive (list last-nonmenu-event))
  (let ((at (easel-stage--pixel event)))
    (easel-stage--step (easel-stage--of event) easel-stage-step (car at) (cdr at))))

(defun easel-stage-zoom-out (&optional event)
  "Step back; EVENT says where." (interactive (list last-nonmenu-event))
  (let ((at (easel-stage--pixel event)))
    (easel-stage--step (easel-stage--of event) (/ 1.0 easel-stage-step) (car at) (cdr at))))

(defun easel-stage-show-all (&optional event)
  "Show all of it; EVENT says which picture." (interactive (list last-nonmenu-event))
  (easel-stage-fit (easel-stage--of event)))

(defun easel-stage--move (dx dy)
  (let ((stage (easel-stage--of)))
    (easel-stage-pan stage (* dx (/ (easel-stage-width stage) 6.0)) (* dy (/ (easel-stage-height stage) 6.0)))
    (easel-stage-redraw stage)))

(defun easel-stage-left () "See what lies to the left." (interactive) (easel-stage--move 1 0))
(defun easel-stage-right () "See what lies to the right." (interactive) (easel-stage--move -1 0))
(defun easel-stage-up () "See what lies above." (interactive) (easel-stage--move 0 1))
(defun easel-stage-down () "See what lies below." (interactive) (easel-stage--move 0 -1))

(defun easel-stage-wheel (event)
  "The wheel comes nearer and steps back where the mouse is; EVENT is its turn.
Turned sideways it moves the view."
  (interactive "e")
  (let ((stage (easel-stage--of event)) (at (easel-stage--pixel event)))
    (pcase (event-basic-type event)
      ((or 'wheel-up 'mouse-4) (easel-stage-zoom-by stage easel-stage-step (car at) (cdr at)))
      ((or 'wheel-down 'mouse-5) (easel-stage-zoom-by stage (/ 1.0 easel-stage-step) (car at) (cdr at)))
      ((or 'wheel-left 'mouse-6) (easel-stage-pan stage 40 0))
      ((or 'wheel-right 'mouse-7) (easel-stage-pan stage -40 0)))
    (easel-stage-redraw stage)))

(defun easel-stage-pinch (event)
  "Two fingers apart come nearer, together step back; EVENT is the pinch."
  (interactive "e")
  (let* ((stage (easel-stage--of event)) (at (easel-stage--pixel event))
         (scale (float (or (nth 4 event) 1.0)))
         ;; A gesture begins at 1 and says how far it has come since.
         (before (if (and (eql 0 (nth 2 event)) (eql 0 (nth 3 event)) (= scale 1.0)) 1.0 (easel-stage-pinched stage))))
    (setf (easel-stage-pinched stage) scale)
    (when (> before 0)
      (easel-stage-zoom-by stage (/ scale before) (car at) (cdr at))
      (easel-stage-redraw stage))))

(defun easel-stage--over (stage px py)
  "The mouse is at the pixel PX PY of STAGE, or off it (nil): say what it is on."
  (let ((id (and px (easel-stage-at stage px py))))
    (unless (equal id (easel-stage-hovered stage))
      (setf (easel-stage-hovered stage) id)
      (easel-pointer (easel-stage-picture stage) (if id 'hand 'arrow))
      (setf (easel-stage-said stage)
            (when-let* ((say (easel-stage-on-hover stage)) (words (funcall say stage id)) ((stringp words))) words))
      (easel-stage-redraw stage))
    ;; With every movement: Emacs wipes the echo area when the next arrives.
    (when-let* ((words (easel-stage-said stage)))
      (let ((message-log-max nil)) (message "%s" words)))))

(defun easel-stage-hover (event)
  "Say which thing the mouse is on; EVENT is its movement."
  (interactive "e")
  (when-let* ((stage (ignore-errors (easel-stage--of event))))
    (let ((at (easel-stage--pixel event)))
      (easel-stage--over stage (car at) (cdr at))))
  (setq this-command last-command))

(defun easel-stage--glide (stage vx vy)
  "Let the view of STAGE go on at VX VY pixels a second, ever slower."
  (let ((token (list nil)) (buffer (easel-picture-buffer (easel-stage-picture stage))))
    (setf (easel-stage-glide stage) token)
    (cl-labels ((go ()
                  (when (and (buffer-live-p buffer) (eq token (easel-stage-glide stage))
                             (> (+ (abs vx) (abs vy)) 30))
                    (easel-stage-pan stage (* vx 0.016) (* vy 0.016))
                    (easel-stage-redraw stage)
                    (setq vx (* vx 0.9) vy (* vy 0.9))
                    (run-at-time 0.016 nil #'go))))
      (go))))

(defun easel-stage-press (event)
  "Click, pull or move: what begins with the button pressed in EVENT.
On a thing a drag pulls it along, on the ground it moves the view.  What
is short and small is a click, for a hand trembles."
  (interactive "e")
  (let* ((stage (easel-stage--of event)) (spot (easel-stage--pixel event))
         (window (posn-window (event-start event))))
    (when (window-live-p window) (select-window window))
    (when spot
      (let* ((id (easel-stage-at stage (car spot) (cdr spot))) (from (mouse-pixel-position)) (last from)
             (began (float-time)) (painted 0.0) (ox (easel-stage-ox stage)) (oy (easel-stage-oy stage))
             (echo-keystrokes 0) moved trail e)
        (setf (easel-stage-glide stage) nil)
        (track-mouse
          (while (progn (setq e (read-event nil nil 0.016))
                        (or (null e) (mouse-movement-p e)
                            (memq (car-safe e) '(switch-frame select-window help-echo focus-in focus-out))))
            (when-let* ((at (mouse-pixel-position)) ((cadr at)) ((cddr at)) ((not (equal at last))))
              (setq last at)
              (let* ((dx (- (cadr at) (cadr from))) (dy (- (cddr at) (cddr from))) (far (+ (* dx dx) (* dy dy))))
                (when (and (not moved) (or (> far 144) (and (> far 25) (> (- (float-time) began) 0.25))))
                  (setq moved t))
                (when moved
                  (if id
                      (when-let* ((pull (easel-stage-on-move stage)))
                        (let ((to (easel-stage-world stage (+ (car spot) dx) (+ (cdr spot) dy))))
                          (funcall pull stage id (car to) (cdr to))))
                    (setf (easel-stage-ox stage) (+ ox dx) (easel-stage-oy stage) (+ oy dy))
                    (push (list (float-time) (cadr at) (cddr at)) trail))
                  (when (> (- (float-time) painted) 0.016)
                    (easel-stage-redraw stage)
                    (setq painted (float-time))))))))
        ;; No movement is told after a pull: what is under the mouse now?
        (when moved
          (easel-stage--over stage (+ (car spot) (- (cadr last) (cadr from))) (+ (cdr spot) (- (cddr last) (cddr from)))))
        (cond ((not moved)
               (when-let* ((click (easel-stage-on-click stage))
                           ((eq (event-basic-type e) 'mouse-1)))
                 (funcall click stage id e)))
              (id (easel-stage-redraw stage))
              (t (easel-stage-redraw stage)
                 ;; Let go while moving: the view goes on a little.
                 (when-let* ((new (car trail)) (old (nth (min 4 (1- (length trail))) trail))
                             ((< (- (float-time) (car new)) 0.06))
                             (dt (- (car new) (car old))) ((> dt 0.005)))
                   (easel-stage--glide stage (/ (- (nth 1 new) (nth 1 old)) dt) (/ (- (nth 2 new) (nth 2 old)) dt)))))))))

(defun easel-stage-nearer (event)
  "Come much nearer where EVENT, the second of two clicks, was."
  (interactive "e")
  (let ((at (easel-stage--pixel event)))
    (easel-stage--step (easel-stage--of event) (* easel-stage-step easel-stage-step) (car at) (cdr at))))

(defun easel-stage-menu (event)
  "Show what can be done where the right button was pressed; EVENT is the press."
  (interactive "e")
  (let* ((stage (easel-stage--of event)) (at (easel-stage--pixel event))
         (id (and at (easel-stage-at stage (car at) (cdr at))))
         (own (when-let* ((menu (easel-stage-on-menu stage))) (funcall menu stage id)))
         (items (append own (and own '(("--")))
                        `(("Come nearer  (+)" . ,(lambda () (easel-stage--step stage easel-stage-step (car at) (cdr at))))
                          ("Step back  (-)" . ,(lambda () (easel-stage--step stage (/ 1.0 easel-stage-step) (car at) (cdr at))))
                          ("Show all of it  (=)" . ,(lambda () (easel-stage-fit stage))))))
         (chosen (x-popup-menu event (list "Picture" (cons "" items)))))
    (when (functionp chosen) (funcall chosen))))

(defvar-keymap easel-stage-map
  :doc "Keys and mouse on a stage."
  "+" #'easel-stage-zoom-in "-" #'easel-stage-zoom-out "=" #'easel-stage-show-all "0" #'easel-stage-show-all
  "S-<left>" #'easel-stage-left "S-<right>" #'easel-stage-right "S-<up>" #'easel-stage-up "S-<down>" #'easel-stage-down
  "<down-mouse-1>" #'easel-stage-press "<mouse-1>" #'ignore "<drag-mouse-1>" #'ignore
  "<double-down-mouse-1>" #'ignore "<double-mouse-1>" #'easel-stage-nearer
  "<triple-down-mouse-1>" #'ignore "<triple-mouse-1>" #'ignore
  "<down-mouse-3>" #'ignore "<mouse-3>" #'easel-stage-menu
  "<wheel-up>" #'easel-stage-wheel "<wheel-down>" #'easel-stage-wheel
  "<wheel-left>" #'easel-stage-wheel "<wheel-right>" #'easel-stage-wheel
  "<mouse-4>" #'easel-stage-wheel "<mouse-5>" #'easel-stage-wheel
  "<pinch>" #'easel-stage-pinch "<mouse-movement>" #'easel-stage-hover)

(defvar easel-stage-mode-map (let ((map (make-sparse-keymap))) (set-keymap-parent map easel-stage-map) map)
  "The keys of a buffer that is one stage.")

(declare-function evil-make-intercept-map "ext:evil-core" (keymap &optional state aux))
(declare-function evil-normalize-keymaps "ext:evil-core" (&optional state))

(define-minor-mode easel-stage-mode
  "The keys and the mouse of a stage, in a buffer that is one."
  :lighter " Stage" :keymap easel-stage-mode-map
  ;; Evil would take the mouse and + and - first.
  (when (and easel-stage-mode (bound-and-true-p evil-local-mode) (fboundp 'evil-make-intercept-map))
    (evil-make-intercept-map easel-stage-mode-map)
    (evil-normalize-keymaps)))

;;;; One to try

(defun easel-demo (&optional count)
  "Show a stage with COUNT discs (default 40) to zoom, move and pull at."
  (interactive "P")
  (let* ((count (if count (prefix-numeric-value count) 40))
         (things (cl-loop for n below count
                          for angle = (* n 2.399963) for far = (* 26 (sqrt (1+ n)))
                          collect (list n (* far (cos angle)) (* far (sin angle)) (+ 6.0 (mod (* n 7) 9)))))
         (colours (vector (easel-color "#51afef") (easel-color "#98be65") (easel-color "#c678dd") (easel-color "#ecbe7b")))
         (ground (easel-color "#21242b")) (ink (easel-color "#dfdfdf")) chosen)
    (pop-to-buffer (get-buffer-create "*easel demo*"))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert "wheel: nearer and back   drag: move, or pull a disc   click: choose   right click: menu   + - = keys\n")
      (let ((stage (easel-stage-insert
                    (max 320 (- (window-body-width nil t) 24)) (max 240 (- (window-body-height nil t) 96))
                    :items (lambda (_stage) things)
                    :draw (lambda (stage shapes)
                            (easel-rect shapes 0 0 (* 4 (easel-stage-width stage)) (* 4 (easel-stage-height stage)) 32 ground)
                            (pcase-dolist (`(,id ,x ,y ,r) things)
                              (let ((sx (easel-stage-x stage x)) (sy (easel-stage-y stage y)))
                                (when (or (eql id chosen) (eql id (easel-stage-hovered stage)))
                                  (easel-ring shapes sx sy (+ 14 (easel-stage-length stage r)) (if (eql id chosen) 10 6) ink))
                                (easel-circle shapes sx sy (easel-stage-length stage r) (aref colours (mod id 4)))
                                (when (> (* (easel-stage-zoom stage) r) 12)
                                  (easel-text shapes sx sy (max 36 (easel-stage-length stage (* 0.8 r))) ground 1 0
                                              (number-to-string id))))))
                    :on-move (lambda (_stage id x y)
                               (let ((thing (assq id things))) (setf (nth 1 thing) x (nth 2 thing) y)))
                    :on-click (lambda (stage id _event)
                                (setq chosen id)
                                (easel-stage-redraw stage)
                                (message (if id "Disc %d" "The ground") id))
                    :on-hover (lambda (_stage id) (when id (format "Disc %d   click: choose   drag: pull" id)))
                    :on-menu (lambda (stage id)
                               (when id
                                 `((,(format "Bring disc %d to the middle" id)
                                    . ,(lambda () (let ((thing (assq id things)))
                                                    (easel-stage-centre stage (nth 1 thing) (nth 2 thing)))))))))))
        (insert "\n")
        (setq-local easel-stage--here stage cursor-type nil)
        (easel-stage-mode 1)
        (easel-stage-fit stage)
        stage))))

(provide 'easel-stage)
;;; easel-stage.el ends here
