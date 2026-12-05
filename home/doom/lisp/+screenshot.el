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

(map! "M-Y" #'+screenshot/insert
      :leader
      :desc "Latest screenshot"      "i S"   #'+screenshot/insert-latest
      :desc "Pick screenshot"        "i P"   #'+screenshot/insert
      :desc "Screenshots"            "o S"   #'+screenshot/browse
      :desc "Screenshot thumbnails"  "o C-s" #'+screenshot/thumbnails)

(map! :after org :map org-mode-map :localleader
      :desc "Latest screenshot" "l p" #'+screenshot/insert-latest)
(map! :after markdown-mode :map markdown-mode-map :localleader
      :desc "Latest screenshot" "l p" #'+screenshot/insert-latest)

(provide '+screenshot)
;;; +screenshot.el ends here
