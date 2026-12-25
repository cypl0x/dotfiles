;;; easel.el --- Paint shapes into a picture, fast -*- lexical-binding: t; -*-

;;; Commentary:

;; A picture that moves needs a new frame every 16 ms or so.  Drawn as SVG a
;; graph of two hundred notes takes twice that and more: the text is written,
;; read, drawn and copied each time.  So a dynamic module, easel.c, paints with
;; cairo: into a canvas image, whose pixels a module may write in Emacs 32, or
;; where these don't work (easel/package.nix) into a PPM file, which every Emacs
;; shows.  The files are in the runtime directory: in memory, the user's own.  As
;; strings they would be megabytes of garbage in every frame.
;;
;; What is painted is a list of shapes, a vector the caller fills:
;;
;;   (let ((shapes (easel-shapes)))
;;     (easel-rect shapes 0 0 400 300 0 #xff282c34)
;;     (easel-circle shapes 200 200 40 #xff338ced)
;;     (easel-show picture shapes))
;;
;; Lengths are whole quarters of a pixel (so nothing is allocated for them),
;; colours 0xAARRGGBB.  Without the module the same shapes become an SVG image:
;; slower, never missing.

;;; Code:

(require 'cl-lib)
(require 'svg)
(require 'image)
(require 'subr-x)

(declare-function easel--paint "ext:easel-module" (canvas width height shapes))
(declare-function easel--ppm "ext:easel-module" (file width height shapes))
(declare-function canvas-refresh "image.c" (image &optional reload-data))
(declare-function image-flush "image.c" (spec &optional frame))

(defvar easel-module-file
  (expand-file-name "easel/easel-module.so" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "The compiled easel.c.")

(defvar easel-ways '(canvas ppm svg)
  "The ways to show a picture that may be used; the first possible one is.")

(defun easel--way ()
  "The way to show a picture here, one of `easel-ways'.
Loads the module the first time."
  (when (and (not (featurep 'easel-module)) (fboundp 'module-load) (file-exists-p easel-module-file))
    (condition-case err
        ;; By its true name: a new build is another file.
        (module-load (file-truename easel-module-file))
      (error (message "easel: %s" (error-message-string err)))))
  (or (seq-find (pcase-lambda (way)
                  (pcase way
                    ('canvas (and (fboundp 'easel--paint) (fboundp 'canvas-refresh)))
                    ('ppm (and (fboundp 'easel--ppm) (image-type-available-p 'pbm)))
                    (_ t)))
                easel-ways)
      'svg))

;;;; Shapes

(cl-defstruct (easel-shapes (:constructor easel--make-shapes) (:copier nil))
  (items (make-vector 4096 0)) (end 0))

(defun easel-shapes ()
  "An empty list of shapes."
  (easel--make-shapes))

(defsubst easel-clear (shapes)
  "Empty SHAPES, to be filled again."
  (setf (easel-shapes-end shapes) 0))

(defun easel--room (shapes)
  "Make sure that another shape fits into SHAPES; return its vector."
  (let ((items (easel-shapes-items shapes)))
    (if (< (+ (easel-shapes-end shapes) 10) (length items)) items
      (setf (easel-shapes-items shapes) (vconcat items (make-vector (length items) 0))))))

(defmacro easel--define (name operation arguments doc)
  "Define NAME, which adds OPERATION with ARGUMENTS to a list of shapes.
DOC is its documentation."
  (declare (indent 3) (doc-string 4))
  `(defun ,name (shapes ,@arguments)
     ,doc
     (let ((items (easel--room shapes)) (i (easel-shapes-end shapes)))
       (aset items i ,operation)
       ,@(cl-loop for a in arguments for k from 1 collect `(aset items (+ i ,k) ,a))
       (setf (easel-shapes-end shapes) (+ i ,(1+ (length arguments)))))))

(easel--define easel-rect 1 (x y w h radius color)
  "Add to SHAPES a rectangle at X Y, W wide and H high, its corners RADIUS round.
COLOR fills it.")
(easel--define easel-line 2 (x1 y1 x2 y2 width color)
  "Add to SHAPES a line from X1 Y1 to X2 Y2, WIDTH thick, in COLOR.")
(easel--define easel-dash 3 (x1 y1 x2 y2 width color)
  "Add to SHAPES a dashed line from X1 Y1 to X2 Y2, WIDTH thick, in COLOR.")
(easel--define easel-circle 4 (x y r color)
  "Add to SHAPES a disc around X Y with radius R in COLOR.")
(easel--define easel-ring 5 (x y r width color)
  "Add to SHAPES a circle around X Y with radius R, WIDTH thick, in COLOR.")
(easel--define easel-text 6 (x y size color style halo text)
  "Add to SHAPES the TEXT, its middle line at Y, SIZE high, in COLOR.
STYLE is a sum of 1 (centred on X, else it begins there), 2 (bold) and 4 (with
a halo in the color HALO).")
(easel--define easel-triangle 7 (x1 y1 x2 y2 x3 y3 color)
  "Add to SHAPES a triangle X1 Y1, X2 Y2, X3 Y3 in COLOR.")

(defun easel-color (color &optional alpha)
  "COLOR, a name or #rrggbb, as a number with ALPHA (0 to 1, default 1)."
  (pcase-let ((`(,r ,g ,b) (or (color-values color) '(32896 32896 32896))))
    (logior (ash (round (* 255 (or alpha 1))) 24) (ash (ash r -8) 16) (ash (ash g -8) 8) (ash b -8))))

;;;; The picture as SVG

(defun easel--n (quarters)
  "QUARTERS of a pixel as SVG writes them."
  (if (zerop (logand quarters 3)) (number-to-string (ash quarters -2)) (format "%.2f" (/ quarters 4.0))))

(defun easel--paint-svg (what color)
  "SVG attributes that give WHAT (fill or stroke) the COLOR."
  (let ((alpha (logand (ash color -24) 255)))
    (concat (format " %s=\"#%06x\"" what (logand color #xffffff))
            (if (= alpha 255) "" (format " %s-opacity=\"%.2f\"" what (/ alpha 255.0))))))

(defun easel-svg (shapes width height)
  "SHAPES in a picture of WIDTH x HEIGHT pixels, as the text of an SVG."
  (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" stroke-linecap=\"round\" font-family=\"sans-serif\">%s</svg>"
          width height (easel-svg-body shapes)))

(defun easel-svg-body (shapes)
  "SHAPES as the elements of an SVG, without the element around them.
For a picture that brings its own frame: its size, its font, its map of
places under the mouse."
  (let ((v (easel-shapes-items shapes)) (end (easel-shapes-end shapes)) (i 0))
    (cl-flet ((n (k) (easel--n (aref v (+ i k)))) (c (what k) (easel--paint-svg what (aref v (+ i k)))))
      (with-temp-buffer
        (while (< i end)
          (cl-incf
           i
           (pcase-exhaustive (aref v i)
             (1 (insert "<rect x=\"" (n 1) "\" y=\"" (n 2) "\" width=\"" (n 3) "\" height=\"" (n 4) "\" rx=\"" (n 5) "\""
                        (c "fill" 6) "/>")
                7)
             ((and op (or 2 3))
              (insert "<line x1=\"" (n 1) "\" y1=\"" (n 2) "\" x2=\"" (n 3) "\" y2=\"" (n 4) "\" stroke-width=\"" (n 5) "\""
                      (if (= op 3) " stroke-dasharray=\"4,4\"" "") (c "stroke" 6) "/>")
              7)
             (4 (insert "<circle cx=\"" (n 1) "\" cy=\"" (n 2) "\" r=\"" (n 3) "\"" (c "fill" 4) "/>") 5)
             (5 (insert "<circle cx=\"" (n 1) "\" cy=\"" (n 2) "\" r=\"" (n 3) "\" fill=\"none\" stroke-width=\"" (n 4) "\""
                        (c "stroke" 5) "/>")
                6)
             (6 (let ((style (aref v (+ i 5))))
                  (insert "<text x=\"" (n 1) "\" y=\"" (easel--n (+ (aref v (+ i 2)) (/ (aref v (+ i 3)) 3)))
                          "\" font-size=\"" (n 3) "\"" (c "fill" 4)
                          (if (zerop (logand style 1)) "" " text-anchor=\"middle\"")
                          (if (zerop (logand style 2)) "" " font-weight=\"bold\"")
                          (if (zerop (logand style 4)) ""
                            (concat " paint-order=\"stroke\" stroke-width=\"3\"" (c "stroke" 6)))
                          ">" (svg--encode-text (aref v (+ i 7))) "</text>"))
                8)
             (7 (insert "<path d=\"M" (n 1) " " (n 2) "L" (n 3) " " (n 4) "L" (n 5) " " (n 6) "Z\"" (c "fill" 7) "/>") 8))))
        (buffer-string)))))

;;;; Showing it

(cl-defstruct (easel-picture (:constructor easel--make-picture) (:copier nil))
  buffer from to image width height way files (pointer 'arrow) (count 0))

(defun easel-insert (width height)
  "Insert a picture of WIDTH x HEIGHT pixels at point and return it.
`easel-show' paints it, `easel-resize' changes its size."
  (let ((picture (easel--make-picture :buffer (current-buffer) :width width :height height :way (easel--way)))
        (from (point)))
    (insert (propertize " " 'easel t))
    (setf (easel-picture-from picture) (copy-marker from)
          (easel-picture-to picture) (copy-marker (point)))
    picture))

(defun easel-resize (picture width height)
  "Give PICTURE the size WIDTH x HEIGHT; it needs an `easel-show' then."
  (when-let* ((image (easel-picture-image picture))) (easel--drop picture image))
  (setf (easel-picture-width picture) width (easel-picture-height picture) height
        ;; Another canvas: the pixels of one must not change their number.
        (easel-picture-image picture) nil))

(defun easel--drop (picture image)
  "Let Emacs forget IMAGE, which PICTURE shows or showed.
Frames share one image cache.  `image-flush' on all of them frees it on
the first, perhaps a popup nobody sees, and only that one is drawn anew.
The one that shows PICTURE would keep the old pixels, because the next image
gets the number that became free."
  (let ((frames (delete-dups (mapcar #'window-frame (get-buffer-window-list (easel-picture-buffer picture) nil t)))))
    (cond ((not (fboundp 'image-flush)))  ; an Emacs without a display
          ((not frames) (image-flush image t))
          (t (image-flush image (car frames))
             (mapc #'redraw-frame (cdr frames))))))

(defun easel--put (picture image)
  "Display IMAGE as PICTURE, and drop what was there."
  (let ((old (easel-picture-image picture)))
    (with-current-buffer (easel-picture-buffer picture)
      (with-silent-modifications
        (put-text-property (easel-picture-from picture) (easel-picture-to picture) 'display image)))
    (setf (easel-picture-image picture) image)
    ;; Each frame would stay in the image cache for minutes.
    (when old (easel--drop picture old))))

(defun easel--file (picture)
  "The file for PICTURE's next frame: two take turns."
  (let ((files (or (easel-picture-files picture)
                   (let* ((run (getenv "XDG_RUNTIME_DIR"))
                          (temporary-file-directory (if (and run (file-writable-p run)) run temporary-file-directory)))
                     (list (make-temp-file "easel" nil ".ppm") (make-temp-file "easel" nil ".ppm"))))))
    (setf (easel-picture-files picture) (reverse files))
    (car files)))

(defun easel-remove (picture)
  "Drop PICTURE's image and files."
  (when-let* ((image (easel-picture-image picture))) (easel--drop picture image))
  (dolist (file (easel-picture-files picture)) (ignore-errors (delete-file file)))
  (setf (easel-picture-files picture) nil (easel-picture-image picture) nil))

(defun easel-show (picture shapes)
  "Paint SHAPES as PICTURE."
  (let ((w (easel-picture-width picture)) (h (easel-picture-height picture)) (way (easel-picture-way picture))
        (pointer (easel-picture-pointer picture))
        (items (substring (easel-shapes-items shapes) 0 (easel-shapes-end shapes))))
    (condition-case err
        (pcase way
          ('canvas
           (unless (easel-picture-image picture)
             (easel--put picture (list 'image :type 'canvas :id (gensym "easel") :data-width w :data-height h
                                       :scale 1 :ascent 'center :pointer pointer)))
           (easel--paint (easel-picture-image picture) w h items)
           (canvas-refresh (easel-picture-image picture)))
          ('ppm (let ((file (easel--file picture)))
                  (easel--ppm file w h items)
                  (easel--put picture (list 'image :type 'pbm :file file :scale 1 :ascent 'center :pointer pointer
                                            ;; The two files take turns: without a number Emacs could find
                                            ;; an old frame in its cache under the same description.
                                            :frame (cl-incf (easel-picture-count picture))))))
          (_ (easel--put picture (list 'image :type 'svg :data (easel-svg shapes w h) :scale 1 :ascent 'center :pointer pointer))))
      ;; Rather the slow picture than none.
      (error (if (eq way 'svg) (signal (car err) (cdr err))
               (message "easel: %s" (error-message-string err))
               (setf (easel-picture-way picture) 'svg)
               (easel-show picture shapes))))))

(defun easel-pointer (picture shape)
  "Let the mouse look like SHAPE (`hand', `arrow' …) over PICTURE.
It does from the next `easel-show' on."
  (setf (easel-picture-pointer picture) shape)
  (when-let* (((eq (easel-picture-way picture) 'canvas)) (image (easel-picture-image picture)))
    ;; In place: another description would be another canvas.  Elsewhere that
    ;; would keep Emacs from finding the picture in its cache to drop it.
    (unless (eq shape (image-property image :pointer)) (setf (image-property image :pointer) shape))))

(provide 'easel)
;;; easel.el ends here
