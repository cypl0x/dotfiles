;;; horizon-icon.el --- A course's icon: drawn by the model, or one of a library -*- lexical-binding: t; -*-

;;; Commentary:

;; A course is known again by its icon: on the home view, over its
;; introduction, wherever it is named.  The model draws one for the topic
;; when the course is planned; until it has, and where it cannot, the course
;; wears one of the library here, chosen by the words of its title.
;;
;; An icon is text and lies in the course file as such:
;;
;;   (:frames ("<circle cx=\"12\" cy=\"12\" r=\"9\"/>…") :move pulse :hue 2
;;    :text "A clock")            drawn for the course
;;   (:name "rocket" :hue 4)      one of the library
;;
;; A frame is the inside of an SVG picture 24 by 24 units large, drawn with
;; lines: nothing is filled and everything is stroked in the colour of the
;; text unless it says otherwise, and the only other colours are "accent" (the
;; icon's own colour, its :hue among the theme's six) and "soft" (a light
;; version of it).  So an icon fits every theme, light or dark, and stays
;; sharp at every size.  PNG or JPEG as base64 would be neither.
;;
;; An icon moves while the mouse is on it: through its frames when it has
;; several, else by its :move (spin, wiggle, pulse, bounce), which makes the
;; frames from the one drawing.  The learner can have all of them move all
;; the time, or none ever (`horizon-icon-moving').  Horizon's own icon has
;; frames of its own: the sun comes up.
;;
;; The part `icon' shows one anywhere in a view; `card' takes one in its
;; title.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui-draw)
(require 'horizon-ui-figure)

(declare-function horizon-pref "horizon-learner")

;;;; The library

(defconst horizon-icon-library
  '(("gear" spin "machine engine mechanic system setting tool config automat process work"
     "<circle cx=\"12\" cy=\"12\" r=\"6.2\"/><circle cx=\"12\" cy=\"12\" r=\"2.2\" stroke=\"accent\"/><path stroke-width=\"2.6\" d=\"M12 2.8v3 M12 18.2v3 M2.8 12h3 M18.2 12h3 M5.5 5.5l2.1 2.1 M16.4 16.4l2.1 2.1 M5.5 18.5l2.1-2.1 M16.4 7.6l2.1-2.1\"/>")
    ("brain" pulse "mind psycholog memory learn think neuro cognit intelligen decision bias"
     "<path d=\"M12 5.5c-1-1.6-3.6-1.9-4.8-.3-1.9.1-3 2-2.3 3.7-1.3 1-1.5 3-.3 4.2-.5 1.7.7 3.5 2.5 3.6.9 1.8 3.6 2 4.9.3z\"/><path d=\"M12 5.5c1-1.6 3.6-1.9 4.8-.3 1.9.1 3 2 2.3 3.7 1.3 1 1.5 3 .3 4.2.5 1.7-.7 3.5-2.5 3.6-.9 1.8-3.6 2-4.9.3z\"/><path stroke=\"accent\" d=\"M8.3 9.8c1 .2 1.8 1 1.9 2 M15.7 9.8c-1 .2-1.8 1-1.9 2 M8.8 14.2c.6-.1 1.1-.4 1.4-.9 M15.2 14.2c-.6-.1-1.1-.4-1.4-.9\"/>")
    ("molecule" wiggle "chemi molecul bond reaction organic compound biochem protein"
     "<path d=\"M7.4 13.9l2.9-4.4 M13.7 9.5l2.9 4.4 M8.5 16h7\"/><circle cx=\"12\" cy=\"7\" r=\"3\" stroke=\"accent\" fill=\"soft\"/><circle cx=\"6\" cy=\"16\" r=\"2.5\"/><circle cx=\"18\" cy=\"16\" r=\"2.5\"/>")
    ("lightbulb" pulse "idea invent creativ insight electric light energy innovat solution"
     "<path d=\"M8.5 14.5c-1.6-1.2-2.5-3-2.5-5a6 6 0 0 1 12 0c0 2-.9 3.8-2.5 5-.5.4-.5 1-.5 1.5h-6c0-.5 0-1.1-.5-1.5z\"/><path d=\"M9.5 18.5h5 M10.5 21h3\"/><path stroke=\"accent\" d=\"M10.3 10.8l1.7 1.7 1.7-1.7 M12 12.5V16\"/>")
    ("book" wiggle "read literatur book writ story language grammar novel poet text history"
     "<path d=\"M12 6.5c-2-1.5-5-1.8-8-1v12.5c3-.8 6-.5 8 1 2-1.5 5-1.8 8-1V5.5c-3-.8-6-.5-8 1z M12 6.5V19\"/><path stroke=\"accent\" d=\"M6.5 9c1.2-.2 2.4-.1 3.5.3 M6.5 12c1.2-.2 2.4-.1 3.5.3 M14 9.3c1.1-.4 2.3-.5 3.5-.3 M14 12.3c1.1-.4 2.3-.5 3.5-.3\"/>")
    ("globe" wiggle "geograph world earth countr climate travel international politic global language"
     "<circle cx=\"12\" cy=\"12\" r=\"9\"/><path d=\"M12 3c2.5 2.6 3.8 5.6 3.8 9s-1.3 6.4-3.8 9c-2.5-2.6-3.8-5.6-3.8-9s1.3-6.4 3.8-9z\"/><path stroke=\"accent\" d=\"M3 12h18 M4.6 7.5h14.8 M4.6 16.5h14.8\"/>")
    ("binoculars" wiggle "observ bird watch explor scout nature field survey"
     "<path d=\"M5.2 12.4l1.3-6.4h3l.5 6 M18.8 12.4l-1.3-6.4h-3l-.5 6 M10.5 9.5h3\"/><circle cx=\"7\" cy=\"15.5\" r=\"3.5\"/><circle cx=\"17\" cy=\"15.5\" r=\"3.5\"/><circle cx=\"7\" cy=\"15.5\" r=\"1\" stroke=\"accent\"/><circle cx=\"17\" cy=\"15.5\" r=\"1\" stroke=\"accent\"/>")
    ("glasses" wiggle "study scholar philosoph theory review detail critic vision"
     "<circle cx=\"7\" cy=\"14\" r=\"3.5\" stroke=\"accent\"/><circle cx=\"17\" cy=\"14\" r=\"3.5\" stroke=\"accent\"/><path d=\"M10.5 13.5c1-.8 2-.8 3 0 M3.5 13.5L5 7 M20.5 13.5L19 7\"/>")
    ("rocket" bounce "space rocket launch start fast physic orbit astronaut begin first project"
     "<path d=\"M12 3c3 2.5 4.5 6 4.5 9.500V16h-9v-3.500C7.5 9 9 5.500 12 3z\"/><path d=\"M7.5 13l-3 3v2.500l3-1.500 M16.5 13l3 3v2.500l-3-1.500\"/><circle cx=\"12\" cy=\"10\" r=\"1.8\" stroke=\"accent\"/><path stroke=\"accent\" d=\"M10.5 18.5c0 1.500.7 2.500 1.500 3.500.8-1 1.500-2 1.500-3.500\"/>")
    ("compass" wiggle "navigat direction orient map path guide ethic strateg find way"
     "<circle cx=\"12\" cy=\"12\" r=\"9\"/><path stroke=\"accent\" fill=\"soft\" d=\"M15.800 8.200l-2.300 5.300-5.300 2.300 2.300-5.300z\"/><circle cx=\"12\" cy=\"12\" r=\".6\"/>")
    ("microscope" wiggle "biolog cell lab research science medicin bacteria micro examin"
     "<path d=\"M11 4l3 1.200-2.600 6.400-3-1.200z M8.600 12.600l3.200 1.300\"/><path d=\"M13.500 9.500c3 1 4.500 4.500 3 7.500-.6 1.200-1.500 2.200-2.500 3 M7 16h6 M5 20h14\"/><path stroke=\"accent\" d=\"M11.600 2.800l3 1.200\"/>")
    ("chess" bounce "chess game strateg tactic logic plan compet opening"
     "<circle cx=\"12\" cy=\"6.500\" r=\"3\" stroke=\"accent\"/><path d=\"M9.300 10.800h5.400 M10.600 10.800c0 3-1 5-2.600 6.700h8c-1.600-1.700-2.600-3.700-2.600-6.700\"/><path d=\"M7 20.500h10 M8 17.500h8\"/>")
    ("puzzle" wiggle "puzzle problem solv riddle combin part fit logic algorithm"
     "<path d=\"M5 9h3.500c-.8-2.500.5-4 2-4s2.800 1.500 2 4H16v3.500c2.500-.8 4 .5 4 2s-1.500 2.800-4 2V20H5z\"/><path stroke=\"accent\" d=\"M8 16.500h4\"/>")
    ("flask" wiggle "experiment chemi lab test trial science mixture solution reaction"
     "<path d=\"M9.500 3.500h5 M10.500 3.500V9L5.500 18a1.500 1.500 0 0 0 1.300 2.500h10.400a1.500 1.500 0 0 0 1.300-2.500L13.500 9V3.500\"/><path stroke=\"accent\" d=\"M7.800 15h8.400\"/><circle cx=\"11\" cy=\"17.700\" r=\".6\" stroke=\"accent\"/><circle cx=\"13.500\" cy=\"17\" r=\".5\" stroke=\"accent\"/>")
    ("pencil" wiggle "writ draw sketch note essay draft edit design author"
     "<path d=\"M5 15.500L16.500 4a2.100 2.100 0 0 1 3 3L8 18.500 M14.500 6l3 3\"/><path stroke=\"accent\" fill=\"soft\" d=\"M4 20l1-4.500 3 3z\"/>")
    ("telescope" wiggle "astronom star planet sky cosmos universe galaxy moon far future"
     "<path d=\"M4 12.500l11-5 1.800 4-11 5z M15 7.500l3.500-1.600 1.800 4-3.500 1.600\"/><path d=\"M11 15l-3 6 M11 15l3 6\"/><path stroke=\"accent\" d=\"M5.500 4v2.400 M4.300 5.200h2.400\"/>")
    ("leaf" wiggle "plant botan garden ecolog nature green grow environment sustain agricultur"
     "<path d=\"M5.500 18.500C5 11 10 5.500 19 5c.5 9-5 14-13.500 13.500z\"/><path stroke=\"accent\" d=\"M4.500 20L14 10 M9.500 14.500H13 M11.500 12.500v-3\"/>")
    ("mountain" bounce "mountain hik climb geolog goal challeng summit outdoor endur"
     "<path d=\"M2.500 19.500l6.500-11 4 6.500 2.500-3.500 6 8z\"/><path stroke=\"accent\" d=\"M7.300 11.400l1.700.9 1.500-1.400\"/>")
    ("sun" spin "sun solar weather day energy summer light warm season"
     "<circle cx=\"12\" cy=\"12\" r=\"4\" stroke=\"accent\" fill=\"soft\"/><path d=\"M12 2.500V5 M12 19v2.500 M2.500 12H5 M19 12h2.500 M5.300 5.300l1.800 1.800 M16.900 16.900l1.800 1.800 M5.300 18.700l1.800-1.800 M16.900 7.100l1.800-1.800\"/>")
    ("code" pulse "code program software lisp python rust java script function compil develop emacs editor vim evil shell regex git"
     "<path d=\"M8.500 7l-5 5 5 5 M15.500 7l5 5-5 5\"/><path stroke=\"accent\" d=\"M13.500 5l-3 14\"/>")
    ("cap" bounce "school universit degree exam course teach educat academ graduat"
     "<path d=\"M2.500 9.500L12 5l9.500 4.500L12 14z\"/><path d=\"M6.500 11.800V16c1.500 1.500 3.500 2.200 5.500 2.200s4-.7 5.500-2.200v-4.200\"/><path stroke=\"accent\" d=\"M21.500 9.500V15\"/>")
    ("clock" wiggle "time clock schedul histor deadline rhythm habit calendar date duration"
     "<circle cx=\"12\" cy=\"12\" r=\"9\"/><path stroke=\"accent\" d=\"M12 7v5l3.500 2\"/>")
    ("key" wiggle "key secur crypt password access secret unlock encrypt auth privacy"
     "<circle cx=\"8\" cy=\"15.500\" r=\"4\"/><path d=\"M11 12.700L20 4 M17 7l2.500 2.500 M14.500 9.500l2 2\"/><circle cx=\"7.300\" cy=\"16.200\" r=\".9\" stroke=\"accent\"/>")
    ("note" bounce "music song instrument harmon rhythm melod sound piano guitar sing audio"
     "<path d=\"M9 17.500V5.500l10-2v12\"/><circle cx=\"6.500\" cy=\"17.500\" r=\"2.500\" stroke=\"accent\" fill=\"soft\"/><circle cx=\"16.500\" cy=\"15.500\" r=\"2.500\" stroke=\"accent\" fill=\"soft\"/>")
    ("tree" wiggle "tree forest wood structure hierarch branch root data recursion family"
     "<path d=\"M12 3.500c3.500 0 6 2.600 6 5.800 0 3-2.400 5.200-6 5.200s-6-2.200-6-5.200c0-3.200 2.500-5.800 6-5.800z\"/><path stroke=\"accent\" d=\"M12 9.500v11 M12 13.500L9.500 11 M12 12l2.500-2.500 M8.500 20.500h7\"/>")
    ("palette" wiggle "art paint colo design draw aesthetic style illustrat creative typograph"
     "<path d=\"M12 3.500c-5 0-9 3.600-9 8.300 0 4.500 3.800 8.200 8.600 8.200 1.600 0 2.200-1 1.700-2.200-.6-1.600.3-2.800 2-2.800h2.200c2 0 3.500-1.500 3.500-3.600 0-4.400-4-7.900-9-7.900z\"/><circle cx=\"7.500\" cy=\"11.500\" r=\"1\" stroke=\"accent\"/><circle cx=\"10\" cy=\"7.800\" r=\"1\"/><circle cx=\"14.500\" cy=\"7.800\" r=\"1\" stroke=\"accent\"/><circle cx=\"17.300\" cy=\"11\" r=\"1\"/>")
    ("shield" pulse "protect safe secur defen law right insur health immun risk"
     "<path d=\"M12 3l7.500 2.800v5.400c0 4.600-3 8-7.500 9.800-4.500-1.800-7.500-5.200-7.500-9.800V5.800z\"/><path stroke=\"accent\" d=\"M8.500 11.800l2.500 2.500 4.500-5\"/>")
    ("star" pulse "star favourit excellen goal reward talent best qualit master"
     "<path stroke=\"accent\" fill=\"soft\" d=\"M12 3.200l2.700 5.600 6.100.8-4.500 4.300 1.100 6.100L12 17.100 6.600 20l1.100-6.100-4.500-4.300 6.100-.8z\"/>")
    ("atom" spin "physic atom quantum particle nuclear electron energy matter science"
     "<ellipse cx=\"12\" cy=\"12\" rx=\"9.500\" ry=\"3.600\"/><ellipse cx=\"12\" cy=\"12\" rx=\"9.500\" ry=\"3.600\" transform=\"rotate(60 12 12)\"/><ellipse cx=\"12\" cy=\"12\" rx=\"9.500\" ry=\"3.600\" transform=\"rotate(120 12 12)\"/><circle cx=\"12\" cy=\"12\" r=\"1.500\" stroke=\"accent\" fill=\"accent\"/>")
    ("magnifier" wiggle "search find investigat analy detect inspect look debug question"
     "<circle cx=\"10.500\" cy=\"10.500\" r=\"6\"/><path d=\"M15 15l5.500 5.500\"/><path stroke=\"accent\" d=\"M7.800 9.300c.5-1.200 1.400-2 2.600-2.300\"/>")
    ("target" pulse "target goal focus aim precis accura objective market hit"
     "<circle cx=\"12\" cy=\"12\" r=\"9\"/><circle cx=\"12\" cy=\"12\" r=\"5.500\"/><circle cx=\"12\" cy=\"12\" r=\"2\" stroke=\"accent\" fill=\"accent\"/>")
    ("flag" wiggle "flag countr nation mileston finish lead politic race sport"
     "<path d=\"M5.500 21V3.500\"/><path stroke=\"accent\" fill=\"soft\" d=\"M5.500 4.500c3-1.500 5 1.500 8 0s4-1 5 0v8c-1-1-2-1.500-5 0s-5-1.500-8 0z\"/>")
    ("map" wiggle "map route plan journey overview terrain cartograph city transport"
     "<path d=\"M3.500 6l5.500-2 6 2 5.500-2v14l-5.500 2-6-2-5.500 2z M9 4v14 M15 6v14\"/><circle cx=\"12\" cy=\"11\" r=\"1.200\" stroke=\"accent\" fill=\"accent\"/>")
    ("chart" pulse "statistic data econom financ market growth analy number probab math trend invest"
     "<path d=\"M4 4v16h16\"/><path stroke=\"accent\" d=\"M7 15l3.500-4 3 2.500L19 7\"/>")
    ("terminal" pulse "terminal shell command linux unix bash system admin server nix devops network"
     "<path d=\"M3.500 5.500h17v13h-17z\"/><path stroke=\"accent\" d=\"M7 10l3 2.500-3 2.500 M12.500 15h4\"/>")
    ("anchor" wiggle "sea ship sail ocean harbour marine naval stabil foundation basic"
     "<circle cx=\"12\" cy=\"5.500\" r=\"2\" stroke=\"accent\"/><path d=\"M12 7.500V20 M8 11h8 M4.500 14c.5 3.500 3.500 6 7.500 6s7-2.500 7.500-6\"/>")
    ("heart" pulse "heart health medic body love care emotion relationship anatom fitness"
     "<path stroke=\"accent\" fill=\"soft\" d=\"M12 20s-7.500-4.600-7.500-10.200A4.300 4.300 0 0 1 12 7.200a4.300 4.300 0 0 1 7.500 2.600C19.500 15.400 12 20 12 20z\"/>")
    ("dice" wiggle "chance probab random game luck risk gambl statistic combinator"
     "<rect x=\"4\" y=\"4\" width=\"16\" height=\"16\" rx=\"3\"/><g stroke=\"accent\" fill=\"accent\"><circle cx=\"8.500\" cy=\"8.500\" r=\".8\"/><circle cx=\"15.500\" cy=\"15.500\" r=\".8\"/><circle cx=\"12\" cy=\"12\" r=\".8\"/><circle cx=\"15.500\" cy=\"8.500\" r=\".8\"/><circle cx=\"8.500\" cy=\"15.500\" r=\".8\"/></g>")
    ("hourglass" wiggle "patien wait duration histor age epoch slow process ferment bak cook"
     "<path d=\"M6.500 3.500h11 M6.500 20.500h11 M7.500 3.500c0 4 4.500 5.500 4.500 8.500s-4.500 4.500-4.500 8.500 M16.500 3.500c0 4-4.500 5.500-4.500 8.500s4.500 4.500 4.500 8.500\"/><path stroke=\"accent\" d=\"M10 18.500h4 M11 7h2\"/>")
    ("lightning" pulse "electric power energy fast speed storm circuit voltage performance quick"
     "<path stroke=\"accent\" fill=\"soft\" d=\"M13 3L5.500 13.500H11L10 21l7.500-10.500H12z\"/>")
    ;; Horizon's own: the sun coming up over the line one looks at.
    ("horizon" pulse "horizon sunrise dawn daybreak morning"
     "<path stroke=\"accent\" fill=\"soft\" d=\"M6.500 15.500a5.500 5.500 0 0 1 11 0z\"/><path stroke=\"accent\" d=\"M12 7.500V5.500 M6.700 10.200L5.300 8.800 M17.300 10.200l1.400-1.400\"/><path d=\"M2.500 15.500h19 M6 18.500h12 M9.500 21.500h5\"/>"))
  "The icons that come with Horizon: lists of NAME, MOVE, WORDS and BODY.
MOVE is how it moves under the mouse.  WORDS are beginnings of words a
course it suits may have in its title, topic or summary.  BODY is the
inside of an SVG picture 24 by 24 units large; see the commentary.")

(defconst horizon-icon-moves '(none spin wiggle pulse bounce)
  "The ways an icon can move without frames of its own.")

(defun horizon-icon-names ()
  "The names of the icons of the library."
  (mapcar #'car horizon-icon-library))

(defun horizon-icon--hash (text)
  "A number from TEXT, the same every time."
  (let ((sum 0))
    (dolist (char (string-to-list (format "%s" text)) sum)
      (setq sum (mod (+ (* 31 sum) char) 1000003)))))

(defun horizon-icon-for (words)
  "The icon of the library that suits WORDS best: a plist with :name and :hue.
The one most of whose words begin a word of WORDS; with none, one that the
words pick, the same one every time."
  (let* ((text (downcase (format "%s" words)))
         (tokens (split-string text "[^[:alnum:]]+" t))
         (scores (mapcar (lambda (entry)
                           (cons (cl-count-if (lambda (stem)
                                                (cl-some (lambda (token) (string-prefix-p stem token)) tokens))
                                              (split-string (nth 2 entry)))
                                 (car entry)))
                         horizon-icon-library))
         (best (apply #'max (mapcar #'car scores)))
         (hash (horizon-icon--hash text)))
    (list :name (if (> best 0) (cdr (assq best scores))
                  (car (nth (mod hash (length horizon-icon-library)) horizon-icon-library)))
          :hue (mod (/ hash 7) 6))))

;;;; What an icon may be

(defconst horizon-icon-colours
  '(("red" ansi-color-red "#d9534f") ("orange" nil "#e08a3c") ("yellow" ansi-color-yellow "#d9a520")
    ("green" ansi-color-green "#5a9e4b") ("cyan" ansi-color-cyan "#3ba3a3") ("blue" ansi-color-blue "#3b78c2")
    ("violet" ansi-color-magenta "#9a62c7") ("white" nil "#f4f4f4") ("black" nil "#1c1c1c") ("grey" nil nil))
  "The colours an icon may name where the thing is known by them (a flag, a
traffic light): each with the face the theme's own is taken from, and what
stands in without one.")

(defun horizon-icon--named (name)
  "The colour NAME of `horizon-icon-colours' in this theme, #rrggbb."
  (pcase-let ((`(,_ ,face ,standby) (assoc name horizon-icon-colours)))
    (cond ((equal name "grey") (horizon-ui--muted))
          ((equal name "orange")
           (horizon-ui-mix (horizon-icon--named "red") (horizon-icon--named "yellow") 0.5))
          ((and face (facep face)) (horizon-ui-colour face :foreground standby))
          (t standby))))

(defun horizon-icon--frame-problem (frame)
  "What is wrong with FRAME, the inside of an icon, or nil."
  (or (horizon-ui--drawing-problem frame)
      (and (> (length frame) 2400) "is longer than 2400 characters")
      (and (string-match-p "<text\\|<image\\|<style\\|style=" frame) "has text, an image or a style sheet")
      (let ((case-fold-search t) (at 0) wrong)
        (while (and (not wrong) (string-match "\\(?:fill\\|stroke\\|color\\)[ \t\n]*=[ \t\n]*[\"']\\([^\"']*\\)[\"']" frame at))
          (setq at (match-end 0))
          (unless (or (member (downcase (match-string 1 frame)) '("none" "currentcolor" "accent" "soft"))
                      (assoc (downcase (match-string 1 frame)) horizon-icon-colours))
            (setq wrong (format "has the colour %s; only none, currentColor, accent, soft and the names %s are there"
                                (match-string 1 frame) (mapconcat #'car horizon-icon-colours ", ")))))
        wrong)))

(defun horizon-icon-problems (icon)
  "What is wrong with ICON, a plist, as a list of sentences; nil when it is fine."
  (let ((name (plist-get icon :name)) (frames (plist-get icon :frames)) (move (plist-get icon :move)))
    (delq nil
          (append
           (list (cond ((and name (not (assoc name horizon-icon-library)))
                        (format "The library has no icon \"%s\"." name))
                       ((and (null name) (null frames)) "It has neither frames nor a name.")
                       ((> (length frames) 6) "It has more than 6 frames."))
                 (and move (not (memq move horizon-icon-moves))
                      (format "It cannot move by \"%s\"; there are: %s." move
                              (mapconcat #'symbol-name horizon-icon-moves ", ")))
                 (and (plist-get icon :hue) (not (and (integerp (plist-get icon :hue)) (<= 0 (plist-get icon :hue) 5)))
                      "Its hue is not a whole number from 0 to 5."))
           (cl-loop for frame in frames for n from 1
                    for problem = (horizon-icon--frame-problem frame)
                    when problem collect (format "Frame %d %s." n problem))))))

(defun horizon-icon-checked (icon)
  "ICON when it can be shown, else nil."
  (and icon (listp icon) (null (horizon-icon-problems icon)) icon))

(defun horizon-icon-from-json (json)
  "The icon the object JSON describes, as a plist; not checked."
  (let ((get (lambda (key) (let ((value (cdr (assq key json)))) (if (eq value :false) nil value)))))
    (append (when-let* ((name (funcall get 'name))) (list :name (format "%s" name)))
            (when-let* ((frames (funcall get 'frames)))
              (list :frames (mapcar (lambda (frame) (format "%s" frame)) (append frames nil))))
            (when-let* ((move (funcall get 'move))) (list :move (intern (downcase (format "%s" move)))))
            (when-let* ((hue (funcall get 'hue))) (list :hue (if (numberp hue) (round hue) hue)))
            (when-let* ((text (funcall get 'text))) (list :text (format "%s" text))))))

;;;; Showing one

(defun horizon-icon--sunrise (body)
  "The frames of Horizon's own icon: BODY, then the sun coming up to it.
The first is BODY, which is what stands while nothing moves.  Then the sun
is under the line and comes up, its rays grow, and it rests a while with
the rays breathing before it begins again."
  (cl-flet ((frame (below rays)
              ;; The sun is a circle of 5.5 around a point BELOW the line at
              ;; 15.5; what is over the line is the arc on the chord there.
              (let ((half (sqrt (max 0.0 (- (* 5.5 5.5) (* below below))))))
                (concat
                 (format "<path stroke=\"accent\" fill=\"soft\" d=\"M%.3f 15.500a5.500 5.500 0 0 1 %.3f 0z\"/>"
                         (- 12 half) (* 2 half))
                 (if (> rays 0)
                     (let ((slant (* 0.7 rays)))
                       (format "<path stroke=\"accent\" d=\"M12 7.500v%.3f M6.700 10.200l%.3f %.3f M17.300 10.200l%.3f %.3f\"/>"
                               (- rays) (- slant) (- slant) slant (- slant)))
                   "")
                 "<path d=\"M2.500 15.500h19 M6 18.500h12 M9.500 21.500h5\"/>"))))
    (append (list body)
            (mapcar (lambda (below) (frame below 0)) '(5.0 4.3 3.5 2.7 1.9 1.1 0.4 0))
            (mapcar (lambda (rays) (frame 0 rays)) '(0.6 1.2 1.7 2.0))
            (mapcar (lambda (rays) (frame 0 rays)) '(2.3 2.5 2.3 2.0 1.8 2.0 2.3 2.5 2.3 2.0)))))

(defconst horizon-icon-library-frames '(("horizon" . horizon-icon--sunrise))
  "Icons of the library that move in a way of their own: NAME and a function.
The function is given the icon's drawing and returns its frames, the first
of them the drawing itself.")

(defun horizon-icon-moving (asked)
  "When an icon moves that was ASKED to move `hover', `always' or `never'.
The learner's word in the settings goes before what a view asked for."
  (pcase (and (fboundp 'horizon-pref) (horizon-pref :icons-moving))
    ('never 'never)
    ('always 'always)
    (_ (or asked 'hover))))

(defun horizon-icon--bodies (icon)
  "The frames ICON goes through while it moves, each the inside of a picture."
  (let* ((entry (assoc (plist-get icon :name) horizon-icon-library))
         (own (and entry (not (plist-get icon :frames))
                   (cdr (assoc (car entry) horizon-icon-library-frames))))
         (frames (or (cl-remove-if #'horizon-icon--frame-problem (plist-get icon :frames))
                     (and own (funcall own (nth 3 entry)))
                     (and entry (list (nth 3 entry)))
                     (list (nth 3 (assoc "star" horizon-icon-library)))))
         (move (or (plist-get icon :move) (and entry (not (plist-get icon :frames)) (nth 1 entry)) 'none))
         (body (car frames)))
    (if (cdr frames) frames
      (cl-flet ((each (format-string values)
                  (mapcar (lambda (value) (format format-string value body)) values)))
        (pcase move
          ;; A whole turn in steps small beside any symmetry a drawing may
          ;; have: with bigger ones eight teeth would seem to stand still
          ;; or to jump to and fro.
          ('spin (each "<g transform=\"rotate(%s 12 12)\">%s</g>" (number-sequence 0 345 15)))
          ('wiggle (each "<g transform=\"rotate(%s 12 12)\">%s</g>" '(0 -7 0 7)))
          ('pulse (mapcar (lambda (scale)
                            (format "<g transform=\"translate(12 12) scale(%s) translate(-12 -12)\">%s</g>" scale body))
                          '(1 1.07 1.13 1.07)))
          ('bounce (each "<g transform=\"translate(0 %s)\">%s</g>" '(0 -1.2 -2 -1.2)))
          (_ frames))))))

(defun horizon-icon--accent (icon)
  "The colour of ICON's own, #rrggbb."
  (horizon-ui-series-colour
   (let ((hue (plist-get icon :hue)))
     (if (integerp hue) hue
       (horizon-icon--hash (or (plist-get icon :name) (car (plist-get icon :frames)) ""))))))

(defun horizon-icon--svg (body size accent)
  "BODY, the inside of an icon, SIZE pixels large with the colour ACCENT."
  (let* ((front (horizon-ui--front))
         (soft (horizon-ui-mix (horizon-ui--back) accent 0.32))
         (case-fold-search t)
         (painted (replace-regexp-in-string
                   (concat "\\(fill\\|stroke\\|color\\)[ \t\n]*=[ \t\n]*[\"']\\(currentcolor\\|accent\\|soft\\|"
                           (mapconcat #'car horizon-icon-colours "\\|") "\\)[\"']")
                   (lambda (found)
                     (format "%s=\"%s\"" (match-string 1 found)
                             (pcase (downcase (match-string 2 found))
                               ("accent" accent) ("soft" soft) ("currentcolor" front)
                               (name (horizon-icon--named name)))))
                   body t t)))
    (format "<g transform=\"scale(%.4f)\" fill=\"none\" stroke=\"%s\" stroke-width=\"1.7\" stroke-linecap=\"round\" stroke-linejoin=\"round\">%s</g>"
            (/ size 24.0) front painted)))

(defun horizon-icon-picture (icon node context &rest plist)
  "ICON as a picture in a line, drawn for NODE by CONTEXT; nil without pictures.
PLIST: :size in pixels (one line high without it); :sub, the name of the
place it is in NODE (\"icon\"); :moving, `hover' (it moves while the mouse
or the keyboard is on it; so without), `always' or `never'; and what a
place takes: :act, :title, :info, :does, :menu."
  (when (horizon-ui--graphical-p context)
    (let* ((size (max 12 (min 256 (or (plist-get plist :size) (cdr (horizon-ui--cell))))))
           (sub (or (plist-get plist :sub) "icon"))
           (moving (horizon-icon-moving (plist-get plist :moving)))
           (accent (horizon-icon--accent icon))
           (bodies (horizon-icon--bodies icon))
           (area (horizon-ui-spot context node :sub sub :skip (not (plist-get plist :act))
                                  :act (plist-get plist :act)
                                  :title (or (plist-get plist :title) "Icon")
                                  :info (or (plist-get plist :info) (plist-get icon :text)
                                            (plist-get icon :name))
                                  :does (plist-get plist :does) :menu (plist-get plist :menu)))
           (areas (horizon-ui--area 0 0 size size area))
           (lines (mapcar (lambda (body)
                            (horizon-ui-picture (horizon-icon--svg body size accent) size size areas context))
                          bodies))
           (line (car lines)))
      (if (and (cdr lines)
               (or (eq moving 'always)
                   (and (eq moving 'hover) (horizon-ui-lit-p node context sub))))
          (progn
            (horizon-ui-animate)
            (propertize line
                        'horizon-ui-frames (mapcar (lambda (one) (get-text-property 0 'display one)) lines)
                        'horizon-ui-frame 0 'horizon-ui-every 0.1))
        line))))

;;;; The part

(horizon-ui-define icon
    "A small picture that stands for something: a course, a topic, a kind of
thing.  Either one of the library by its `name', or drawn in `frames', each
the inside of an SVG picture 24 by 24 units large, made of lines: nothing is
filled and all is stroked in the colour of the text unless an element says
otherwise, and the only other colours are stroke or fill \"accent\" and
\"soft\".  It moves while the mouse is on it: through its frames, or by
`move' when it has one frame."
  :group figure
  :props ((name string "An icon of the library: gear brain molecule lightbulb book globe binoculars glasses rocket compass microscope chess puzzle flask pencil telescope leaf mountain sun code cap clock key note tree palette shield star atom magnifier target flag map chart terminal anchor heart dice hourglass lightning horizon.")
          (frames (list string) "The frames of an icon drawn here, each the inside of a 24 by 24 SVG picture.")
          (move (enum none spin wiggle pulse bounce) "How an icon of one frame moves under the mouse.")
          (hue integer "Its own colour, 0 to 5 among the colours of the theme.")
          (text string "What it shows, in words.")
          (label string "Words beside it.")
          (marked boolean "Whether it is the one chosen among others; its label says so.")
          (size integer "How many pixels wide and high." :default 40)
          (moving (enum hover always never) "When it moves." :default hover)
          (action any "What a click on it does, if anything."))
  :example (:type icon :props (:name "rocket" :text "A rocket"))
  :problems (lambda (node)
              (horizon-icon-problems (list :name (horizon-ui-prop node :name)
                                           :frames (horizon-ui-prop node :frames)
                                           :move (horizon-ui-prop node :move)
                                           :hue (horizon-ui-prop node :hue))))
  :draw (lambda (node context)
          (let ((icon (list :name (horizon-ui-prop node :name) :frames (horizon-ui-prop node :frames)
                            :move (horizon-ui-prop node :move) :hue (horizon-ui-prop node :hue)
                            :text (horizon-ui-prop node :text))))
            (if-let* ((line (horizon-icon-picture icon node context
                                                  :size (horizon-ui-prop node :size 40)
                                                  :moving (horizon-ui-prop node :moving 'hover)
                                                  :act (horizon-ui-prop node :action)
                                                  :does (and (horizon-ui-prop node :action) "choose it"))))
                (list (if-let* ((label (horizon-ui-prop node :label)))
                          (concat line " "
                                  (propertize label 'face (if (horizon-ui-prop node :marked)
                                                              'horizon-ui-accent 'horizon-ui-dim)))
                        line))
              ;; Without pictures its words stand for it, and do what it does.
              (if-let* ((label (horizon-ui-prop node :label)))
                  (list (if-let* ((action (horizon-ui-prop node :action)))
                            (horizon-ui-live label node :act action :title "Icon"
                                             :info (or (horizon-ui-prop node :text) label) :does "choose it")
                          (propertize label 'face 'horizon-ui-dim)))
                (when-let* ((text (horizon-ui-prop node :text)))
                  (list (propertize (format "[%s]" text) 'face 'horizon-ui-dim))))))))

(provide 'horizon-icon)
;;; horizon-icon.el ends here
