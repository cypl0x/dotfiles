;;; lisp/+screenshot.el --- Screenshots: paste the newest, browse them all -*- lexical-binding: t; -*-
;;
;; Hyprland's Print keys copy a shot to the clipboard *and* save it to
;; ~/Pictures/Screenshots (grimblast copysave).  M-y lists text only, so
;; images get their own keys:
;;
;;   SPC i S    link the newest screenshot right away, no prompt (C-u N:
;;              the Nth newest); also SPC m l p in Org and Markdown
;;   M-Y, SPC i P  insert a screenshot: the clipboard image (as a pasted
;;              attachment, Org's yank-media), a saved one or an image from the
;;              clipboard history (cliphist), newest first,
;;              previewed while you move; Org gets a link, Markdown an image
;;   SPC i T    take one now: drag a region, the shot is linked at point
;;              (C-u: every screen; C-u N: N seconds after dragging);
;;              M-x org-screenshot-take does the same
;;   SPC o S    browse them in dirvish, newest first, preview at point
;;   SPC o C-s  the same as thumbnails (image-dired)
;;
;;; Code:

(declare-function consult--read "ext:consult" (table &rest options))
(declare-function consult--file-preview "ext:consult" ())
(declare-function org-link-preview-region "ol" (&optional include-linked refresh beg end))
(defvar yank-media--registered-handlers)

(defvar +screenshot-dir (expand-file-name "~/Pictures/Screenshots/")
  "Where screenshots are saved (hyprland.conf: $shot).")

(defvar +screenshot-file-regexp "\\.\\(?:png\\|jpe?g\\|webp\\)\\'")

(defun +screenshot-files ()
  "Screenshots in `+screenshot-dir', newest first."
  (let ((files (directory-files +screenshot-dir t +screenshot-file-regexp)))
    (mapcar #'car
            (sort (mapcar (lambda (f) (cons f (file-attribute-modification-time
                                               (file-attributes f))))
                          files)
                  (lambda (a b) (time-less-p (cdr b) (cdr a)))))))

(defun +screenshot--clipboard-image-p ()
  "Non-nil when the clipboard holds an image this buffer can paste."
  (and (executable-find "wl-paste")
       (fboundp 'yank-media)
       (seq-some (lambda (type) (string-prefix-p "image/" type))
                 (ignore-errors (process-lines "wl-paste" "--list-types")))
       (seq-some (lambda (h) (string-match-p (car h) "image/png"))
                 (bound-and-true-p yank-media--registered-handlers))))

(defun +screenshot--age (file)
  (let ((secs (float-time (time-subtract nil (file-attribute-modification-time
                                               (file-attributes file))))))
    (cond ((< secs 3600) (format "%d min ago" (/ secs 60)))
          ((< secs 86400) (format "%d h ago" (/ secs 3600)))
          (t (format "%d days ago" (/ secs 86400))))))

(defun +screenshot-insert-file (file)
  "Insert FILE the way this buffer shows images."
  (let ((path (abbreviate-file-name file)))
    (cond ((derived-mode-p 'org-mode)
           (insert (format "[[file:%s]]" path))
           (when (fboundp 'org-link-preview-region)
             (org-link-preview-region nil t (line-beginning-position) (line-end-position))))
          ((derived-mode-p 'markdown-mode)
           (insert (format "![%s](%s)" (file-name-base file) path)))
          (t (insert path)))))

(defconst +screenshot--clipboard "⎘ Clipboard image (paste it)")

;; Images from the clipboard history too (cliphist, what Win+y shows): an
;; image copied from a browser is in no folder.  The newest
;; `+screenshot-history-max' are decoded to files for the preview; picked,
;; one is kept in `+screenshot-dir' as clip-ID.EXT and linked.
(defvar +screenshot-history-max 20 "Clipboard history images offered at most.")

(defun +screenshot--history-dir ()
  (expand-file-name "emacs-clip-images/" (or (getenv "XDG_RUNTIME_DIR") temporary-file-directory)))

(defun +screenshot--history-images ()
  "Images in the clipboard history, newest first, as decoded files."
  (when (executable-find "cliphist")
    (let ((dir (+screenshot--history-dir)) out)
      (make-directory dir t)
      (catch 'done
        (dolist (line (ignore-errors (process-lines "cliphist" "list")))
          (when (string-match "\\`\\([0-9]+\\)\t\\[\\[ binary data .* \\(png\\|jpe?g\\|webp\\|bmp\\) [0-9]+x[0-9]+ ]]" line)
            (let* ((id (match-string 1 line))
                   (file (expand-file-name (format "%s.%s" id (match-string 2 line)) dir)))
              (unless (file-exists-p file)
                (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert id "\t")
                  (let ((coding-system-for-read 'binary) (coding-system-for-write 'binary))
                    (call-process-region (point-min) (point-max) "cliphist" t t nil "decode"))
                  (write-region nil nil file nil 'silent)))
              (push file out)
              (when (>= (length out) +screenshot-history-max) (throw 'done nil))))))
      (nreverse out))))

(defun +screenshot--saved-twin (file saved)
  "The file in SAVED with FILE's bytes (Print copies a shot and saves it), or FILE.
Only the newest 100 of SAVED are compared, and only those of FILE's size."
  (let ((size (file-attribute-size (file-attributes file))))
    (or (seq-find (lambda (s)
                    (and (eql size (file-attribute-size (file-attributes s)))
                         (equal (with-temp-buffer (set-buffer-multibyte nil)
                                                  (insert-file-contents-literally file)
                                                  (buffer-string))
                                (with-temp-buffer (set-buffer-multibyte nil)
                                                  (insert-file-contents-literally s)
                                                  (buffer-string)))))
                  (seq-take saved 100))
        file)))

(defun +screenshot--keep (file)
  "FILE itself, or for a clipboard history image a copy in `+screenshot-dir'."
  (if (string-prefix-p (+screenshot--history-dir) file)
      (let ((kept (expand-file-name (concat "clip-" (file-name-nondirectory file)) +screenshot-dir)))
        (copy-file file kept t)
        kept)
    file))

;;;###autoload
(defun +screenshot/insert ()
  "Insert the clipboard image or a saved screenshot, newest first."
  (interactive)
  (let* ((files (+screenshot-files))
         (history (delete-dups (mapcar (lambda (f) (+screenshot--saved-twin f files))
                                       (+screenshot--history-images))))
         (cands (append (and (+screenshot--clipboard-image-p) (list +screenshot--clipboard))
                        (mapcar #'abbreviate-file-name history)
                        (mapcar #'abbreviate-file-name (seq-difference files history))))
         (history (seq-difference history files))
         (annotate (lambda (c)
                     (cond ((equal c +screenshot--clipboard) nil)
                           ((member (expand-file-name c) history) "  clipboard history")
                           (t (concat "  " (+screenshot--age (expand-file-name c)))))))
         (pick (if (require 'consult nil t)
                   (consult--read cands :prompt "Screenshot: " :sort nil :require-match t
                                  :category 'file :annotate annotate
                                  :state (consult--file-preview))
                 (let ((completion-extra-properties (list :annotation-function annotate)))
                   (completing-read "Screenshot: " cands nil t)))))
    (if (equal pick +screenshot--clipboard)
        (yank-media)
      (+screenshot-insert-file (+screenshot--keep (expand-file-name pick))))))

;;;###autoload
(defun +screenshot/insert-latest (&optional n)
  "Link the newest screenshot at point, or the Nth newest with a prefix arg."
  (interactive "p")
  (let ((file (nth (1- (max 1 (or n 1))) (+screenshot-files))))
    (unless file
      (user-error "No screenshot number %d in %s" (or n 1) +screenshot-dir))
    (+screenshot-insert-file file)
    (message "Linked %s (%s)" (file-name-nondirectory file) (+screenshot--age file))))

;;;; Take one from here
;;
;; `org-screenshot-take' (org-contrib) runs scrot, an X11 program: not
;; installed, and under Wayland it could not grab the screen anyway.  The
;; same with what is there: slurp to drag the region, grim to shoot it.
;; The shot is filed like the Print key's (same folder, same name, on the
;; clipboard) and linked where point was when you asked.

(defvar +screenshot--taking nil "The slurp process while a region is being chosen.")

(defun +screenshot--new-file ()
  "A fresh file name in `+screenshot-dir', named as the Print key names them."
  (make-directory +screenshot-dir t)
  (expand-file-name (format-time-string "%Y%m%d_%H%M%S.png") +screenshot-dir))

(defun +screenshot--shoot (geometry file)
  "Shoot GEOMETRY (slurp's \"X,Y WxH\"; nil: every screen) into FILE.
Return FILE, also put on the clipboard, or signal what grim said."
  (with-temp-buffer
    (let ((status (apply #'call-process "grim" nil t nil
                         (append (and geometry (list "-g" geometry)) (list file)))))
      (unless (and (eql status 0) (file-exists-p file))
        (user-error "grim failed: %s" (string-trim (buffer-string))))))
  (when (executable-find "wl-copy")
    (ignore-errors
      (call-process "wl-copy" file 0 nil "--type" "image/png")))
  file)

(defun +screenshot--took (file marker)
  "Link FILE at MARKER, if its buffer is still there."
  (if (not (buffer-live-p (marker-buffer marker)))
      (message "Screenshot saved: %s" (abbreviate-file-name file))
    (with-current-buffer (marker-buffer marker)
      (if buffer-read-only
          (message "Screenshot saved: %s" (abbreviate-file-name file))
        (save-excursion
          (goto-char marker)
          (+screenshot-insert-file file))
        (message "Linked %s" (file-name-nondirectory file)))))
  (set-marker marker nil))

;;;###autoload
(defun +screenshot/take (&optional arg)
  "Drag a region of the screen; link the shot at point.
With \\[universal-argument] shoot every screen, no dragging.  With a
number, wait that many seconds after the region is chosen (time to
open a menu or a popup).  Escape while dragging cancels."
  (interactive "P")
  (dolist (program '("grim" "slurp"))
    (unless (executable-find program)
      (user-error "%s is not installed" program)))
  (when (process-live-p +screenshot--taking)
    (user-error "Already choosing a region (Escape there cancels)"))
  (let ((marker (point-marker))
        (file (+screenshot--new-file))
        (delay (and (integerp arg) (max 0 arg))))
    (if (consp arg)
        (+screenshot--took (+screenshot--shoot nil file) marker)
      (let ((out (generate-new-buffer " *slurp*" t)))
        (setq +screenshot--taking
              (make-process
               :name "slurp" :buffer out :command '("slurp") :noquery t
               :connection-type 'pipe
               :sentinel
               (lambda (process _event)
                 (unless (process-live-p process)
                   (let ((geometry (and (buffer-live-p out)
                                        (with-current-buffer out (string-trim (buffer-string))))))
                     (when (buffer-live-p out) (kill-buffer out))
                     (if (or (not (eql (process-exit-status process) 0))
                             (not (string-match-p "\\`-?[0-9]+,-?[0-9]+ [0-9]+x[0-9]+\\'"
                                                  (or geometry ""))))
                         (progn (set-marker marker nil)
                                (message "No screenshot taken"))
                       (when delay (sleep-for delay))
                       (condition-case err
                           (+screenshot--took (+screenshot--shoot geometry file) marker)
                         (error (set-marker marker nil)
                                (message "%s" (error-message-string err))))))))))))))

;; M-x org-screenshot-take, wherever it is asked for, is this one.
(define-advice org-screenshot-take (:override (&optional delay &rest _) +wayland)
  "Take the screenshot with grim and slurp (see `+screenshot/take')."
  (interactive "P")
  (+screenshot/take delay))

;;;###autoload
(defun +screenshot/browse ()
  "Screenshots in dired (dirvish), newest first."
  (interactive)
  (dired +screenshot-dir "-alt"))

;;;###autoload
(defun +screenshot/thumbnails ()
  "Screenshots as thumbnails."
  (interactive)
  (image-dired +screenshot-dir))

;;;; Inline: the image itself in the text ───────────────────────────────────
;;
;; A link to a file is of no use in a prompt written in a scratch buffer and
;; pasted elsewhere: the reader gets a path.  Inline, the picture travels
;; with the text as a data URI, base64:
;;
;;   [[data:image/png;base64,iVBORw0KGgo…]]
;;
;; Org shows it as the picture, in buffers without a file too (a `data'
;; link type with a preview; RET or C-c C-o opens it, HTML export keeps it
;; inline).  Markdown gets ![name](data:…), anything else the bare URI.
;;
;;   SPC i I      the newest screenshot inline (C-u N: the Nth newest)
;;   SPC m l I    Org: turn the file link at point into an inline image
;;
;; Base64 is a third longer than the file and costly as text: an agent
;; that gets it pasted reads roughly one token per two characters, and
;; has to decode it to a file before it sees a picture.  So a shot over
;; `+screenshot-inline-max-bytes' is scaled down and stored as JPEG
;; (ImageMagick), and the echo area says what was inserted.  In Org the
;; base64 is wrapped (`+screenshot-inline-wrap'): one line of 100 000
;; characters makes Emacs slow and trips so-long when the file is opened.

(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-link-preview-clear "ol" (&optional beg end))
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-element-property "org-element-ast" (property node &optional dflt force-undefer))
(declare-function org-element-type "org-element-ast" (node &optional anonymous))
(declare-function org-display-inline-image--width "org" (link))
(declare-function +perf-image-no-upscale "+perf" (width file-or-data &optional data-p))
(defvar image-map)

(defvar +screenshot-inline-max-bytes 150000
  "Images over this many bytes are scaled down before they go inline.")

(defvar +screenshot-inline-max-pixels 1600
  "Longer side, in pixels, of an image that had to be scaled down.")

(defvar +screenshot-inline-wrap 76
  "Columns at which the base64 of an inline image wraps in Org; nil: one line.")

(defun +screenshot--file-bytes (file)
  "FILE's contents as a unibyte string."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file)
    (buffer-string)))

(defun +screenshot--mime (file)
  "The image media type of FILE, by its name."
  (pcase (downcase (or (file-name-extension file) ""))
    ((or "jpg" "jpeg") "image/jpeg")
    ("webp" "image/webp")
    ("gif" "image/gif")
    ("svg" "image/svg+xml")
    (_ "image/png")))

(defun +screenshot--inline-payload (file)
  "(MIME . BYTES) to put inline for FILE: itself, or a smaller JPEG when it
is over `+screenshot-inline-max-bytes' and ImageMagick is there."
  (let ((size (file-attribute-size (file-attributes file)))
        best)
    (when (and (> size +screenshot-inline-max-bytes) (executable-find "magick"))
      ;; Smaller step by step until it fits; a full screen of text may not
      ;; get there at a size one can still read, then the last try stands.
      (catch 'fits
        (dolist (factor '(1.0 0.75 0.5))
          (let ((pixels (round (* factor +screenshot-inline-max-pixels))))
            (with-temp-buffer
              (set-buffer-multibyte nil)
              (let ((coding-system-for-read 'binary))
                (when (and (eql 0 (call-process "magick" nil (list t nil) nil file
                                                "-resize" (format "%dx%d>" pixels pixels)
                                                "-quality" "80" "jpeg:-"))
                           (< 0 (buffer-size) size))
                  (setq best (cons "image/jpeg" (buffer-string)))
                  (when (<= (buffer-size) +screenshot-inline-max-bytes)
                    (throw 'fits nil)))))))))
    (or best (cons (+screenshot--mime file) (+screenshot--file-bytes file)))))

(defun +screenshot-data-uri (mime bytes &optional wrap)
  "The data URI of BYTES, an image of media type MIME.
With WRAP, a number, the base64 breaks into lines of that many columns."
  (let ((base64 (base64-encode-string bytes t)))
    (concat "data:" mime ";base64,"
            (if (and wrap (> wrap 0))
                (string-join (seq-partition base64 wrap) "\n")
              base64))))

(defun +screenshot-data-decode (path)
  "(MIME . BYTES) of PATH, a data URI without its \"data:\"; nil if it is none."
  (when (string-match "\\`[ \t\n]*\\([a-z]+/[-+.a-z0-9]+\\);base64,[ \t\n]*" path)
    (let ((mime (match-string 1 path))
          (base64 (replace-regexp-in-string "[ \t\n\r]+" "" (substring path (match-end 0)))))
      (when-let* ((bytes (ignore-errors (base64-decode-string base64))))
        (cons mime bytes)))))

(defun +screenshot-data-follow (path &optional _arg)
  "Open the image of the data URI PATH in a buffer of its own."
  (let ((decoded (or (+screenshot-data-decode path) (user-error "Not an inline image"))))
    (with-current-buffer (get-buffer-create "*inline image*")
      (let ((inhibit-read-only t))
        (fundamental-mode)
        (erase-buffer)
        (set-buffer-multibyte nil)
        (insert (cdr decoded))
        (image-mode))
      (pop-to-buffer (current-buffer)))))

(defun +screenshot-data-export (path desc backend &optional _info)
  "Export the data URI PATH (DESC its description) for BACKEND: inline in HTML."
  (when (and (eq backend 'html) (+screenshot-data-decode path))
    (format "<img src=\"data:%s\" alt=\"%s\"/>"
            (replace-regexp-in-string "[ \t\n\r]+" "" path) (or desc ""))))

(defun +screenshot-data-preview (ov path link)
  "Show the image of the data URI PATH in overlay OV; LINK is the Org link.
The `:preview' of `data' links (see `org-link-parameters')."
  (when (display-graphic-p)
    (require 'image)
    (when-let* ((decoded (+screenshot-data-decode path))
                (image (ignore-errors
                         (create-image (cdr decoded) nil t
                                       ;; Made smaller, never larger (see +perf.el).
                                       :width (let ((width (ignore-errors
                                                             (org-display-inline-image--width link))))
                                                (if (fboundp '+perf-image-no-upscale)
                                                    (+perf-image-no-upscale width (cdr decoded) t)
                                                  width))
                                       :max-width (max 100 (- (window-body-width nil t) 20))))))
      (overlay-put ov 'display image)
      (overlay-put ov 'face 'default)
      (overlay-put ov 'keymap image-map)
      t)))

;; Doom's :lang org has a preview for this link type as well
;; (`+org-link-preview-image-data-fn').  It writes the image to a cache
;; file first and failed here: the cache directory did not exist
;; (file-missing, 2026-12-24).  Ours shows the bytes as they are; it must
;; come after Doom's, which org's config sets when org loads.
(after! org
  (org-link-set-parameters "data"
                           :preview #'+screenshot-data-preview
                           :follow #'+screenshot-data-follow
                           :export #'+screenshot-data-export))

(defun +screenshot--inline-size (bytes text)
  "What an inline image costs, for the echo area: BYTES as TEXT."
  (format "%d KB as %d KB of text, roughly %dk tokens for an agent that reads it"
          (ceiling (length bytes) 1000) (ceiling (length text) 1000)
          (ceiling (length text) 2000)))

(defun +screenshot-insert-inline (file)
  "Insert FILE's image itself, the way this buffer shows images.
Return what the echo area should say about its size."
  (pcase-let* ((`(,mime . ,bytes) (+screenshot--inline-payload file)))
    (cond ((derived-mode-p 'org-mode)
           (let ((beg (point))
                 (text (format "[[%s]]" (+screenshot-data-uri mime bytes +screenshot-inline-wrap))))
             (insert text)
             (when (fboundp 'org-link-preview-region)
               (ignore-errors (org-link-preview-region nil t beg (point))))
             (+screenshot--inline-size bytes text)))
          ((derived-mode-p 'markdown-mode)
           (let ((text (format "![%s](%s)" (file-name-base file) (+screenshot-data-uri mime bytes))))
             (insert text)
             (+screenshot--inline-size bytes text)))
          (t (let ((text (+screenshot-data-uri mime bytes)))
               (insert text)
               (+screenshot--inline-size bytes text))))))

;;;###autoload
(defun +screenshot/insert-inline (&optional n)
  "Put the newest screenshot itself at point, as base64.
With a prefix arg the Nth newest.  See the commentary above for what
that costs."
  (interactive "p")
  (let ((file (nth (1- (max 1 (or n 1))) (+screenshot-files))))
    (unless file
      (user-error "No screenshot number %d in %s" (or n 1) +screenshot-dir))
    (message "Inline %s (%s): %s" (file-name-nondirectory file) (+screenshot--age file)
             (+screenshot-insert-inline file))))

;;;###autoload
(defun +screenshot/inline-link-at-point ()
  "Replace the Org file link to an image at point by the image itself, inline."
  (interactive)
  (let* ((link (org-element-context))
         (file (and (eq (org-element-type link) 'link)
                    (equal (org-element-property :type link) "file")
                    (expand-file-name (org-element-property :path link)))))
    (unless (and file (string-match-p +screenshot-file-regexp file) (file-exists-p file))
      (user-error "No link to an image file here"))
    (let ((beg (org-element-property :begin link))
          (end (save-excursion (goto-char (org-element-property :end link))
                               (skip-chars-backward " \t") (point))))
      (when (fboundp 'org-link-preview-clear) (ignore-errors (org-link-preview-clear beg end)))
      (delete-region beg end)
      (goto-char beg)
      (message "Inline %s: %s" (file-name-nondirectory file) (+screenshot-insert-inline file)))))

(map! "M-Y" #'+screenshot/insert
      :leader
      :desc "Latest screenshot, inline (base64)" "i I" #'+screenshot/insert-inline
      :desc "Take a screenshot (drag)" "i T" #'+screenshot/take
      :desc "Latest screenshot"      "i S"   #'+screenshot/insert-latest
      :desc "Pick screenshot"        "i P"   #'+screenshot/insert
      :desc "Screenshots"            "o S"   #'+screenshot/browse
      :desc "Screenshot thumbnails"  "o C-s" #'+screenshot/thumbnails)

(map! :after org :map org-mode-map :localleader
      :desc "Latest screenshot" "l p" #'+screenshot/insert-latest
      :desc "Image link → inline (base64)" "l I" #'+screenshot/inline-link-at-point)
(map! :after markdown-mode :map markdown-mode-map :localleader
      :desc "Latest screenshot" "l p" #'+screenshot/insert-latest)

(provide '+screenshot)
;;; +screenshot.el ends here
