;;; lisp/+vellumory.el --- Review Vellumory: capture feedback where it happens -*- lexical-binding: t; -*-
;;
;; While testing Vellumory, a thought about the page in front of you becomes a
;; TODO in `+vellumory-feedback-file' with everything needed to act on it
;; later: a link back to the exact page and position, the selected text, and
;; the commit and worker you were testing.
;;
;;   SPC m F   in a Vellumory buffer   capture feedback (`+vellumory/feedback')
;;   SPC X V   anywhere                same, via org-capture
;;   SPC n V                           open the feedback file
;;   SPC m U   in a Vellumory buffer   is something newer out? (`+vellumory/update')
;;   M-x +vellumory/hot-swap           after an upgrade: the new one, no restart
;;
;; The config pins a release or a commit of main (flake.nix ref + packages.el
;; :pin); build info and the check for newer ones read the clone Doom built from.
;;
;;; Code:

(require 'cl-lib)

(defvar org-capture-templates)
(declare-function org-capture-get "org-capture" (prop &optional local))
(defvar vellumory-theme)

(defvar +vellumory-feedback-file
  (expand-file-name "inbox.org" org-directory)
  "Org file Vellumory review notes go to: the inbox, like every capture.")

(after! vellumory
  ;; Pages in the Emacs theme's foreground and background ("theme colours").
  (setq vellumory-theme 'tint))

(defvar +vellumory-checkout
  (expand-file-name "straight/repos/vellumory" (bound-and-true-p doom-local-dir))
  "The clone Doom builds Vellumory's Lisp from: the pinned release (packages.el).")

(defun +vellumory--git (&rest args)
  (when-let* ((default-directory (file-name-as-directory
                                  (expand-file-name +vellumory-checkout)))
              ((file-directory-p default-directory)))
    (with-temp-buffer
      (when (zerop (apply #'process-file "git" nil t nil args))
        (string-trim (buffer-string))))))

(defun +vellumory-build-info ()
  "One line naming the Vellumory under test: branch, commit, dirtiness, worker."
  (format "%s@%s%s, worker %s"
          (or (+vellumory--git "branch" "--show-current") "?")
          (or (+vellumory--git "rev-parse" "--short" "HEAD") "?")
          (if (equal (+vellumory--git "status" "--porcelain") "") "" " (dirty)")
          (or (ignore-errors
                (car (process-lines "vellumory" "--version")))
              "missing")))

(defun +vellumory-feedback-selection ()
  "The text selected in the buffer org-capture started from, as a quote block."
  (when-let* ((buf (org-capture-get :original-buffer))
              (text (with-current-buffer buf
                      (cond ((and (derived-mode-p 'vellumory-mode)
                                  (fboundp 'vellumory-selection-text))
                             (vellumory-selection-text))
                            ((use-region-p)
                             (buffer-substring-no-properties
                              (region-beginning) (region-end)))))))
    (format "#+begin_quote\n%s\n#+end_quote\n" text)))

(after! org-capture
  (add-to-list 'org-capture-templates
               `("V" "Vellumory feedback" entry
                 (file +vellumory-feedback-file)
                 ,(concat "* TODO %^{Feedback}  :vellumory:\n"
                          ":PROPERTIES:\n"
                          ":CREATED:  %U\n"
                          ":BUILD:    %(+vellumory-build-info)\n"
                          ":END:\n"
                          "%a\n"
                          "%(+vellumory-feedback-selection)"
                          "%?")
                 :empty-lines-after 1)
               t))

;;;###autoload
(defun +vellumory/feedback ()
  "Capture feedback about the Vellumory page at point."
  (interactive)
  (org-capture nil "V"))

;;;###autoload
(defun +vellumory/open-feedback ()
  "Open the Vellumory feedback file."
  (interactive)
  (find-file +vellumory-feedback-file))

;;; Newer releases ─────────────────────────────────────────────────────────

(defvar +vellumory-remote "https://github.com/cypl0x/vellumory"
  "Where Vellumory releases (tags vX.Y.Z) are published.")

(defun +vellumory--notify (title body &optional critical)
  (message "%s: %s" title body)
  (when (executable-find "notify-send")
    (apply #'call-process "notify-send" nil 0 nil
           `("-a" "Emacs · Vellumory" ,@(when critical '("-u" "critical")) ,title ,body))))

(defun +vellumory-latest-release (ls-remote-output)
  "The newest (TAG . COMMIT) in LS-REMOTE-OUTPUT of `git ls-remote --tags'.
Annotated tags resolve to their commit (the ^{} line)."
  (let (tags)
    (dolist (line (split-string ls-remote-output "\n" t))
      (when (string-match "\\`\\([0-9a-f]+\\)\trefs/tags/\\(v[0-9.]+\\)\\(\\^{}\\)?\\'" line)
        (let ((sha (match-string 1 line)) (tag (match-string 2 line)))
          ;; The dereferenced commit wins over the tag object.
          (if (match-string 3 line)
              (setf (alist-get tag tags nil nil #'equal) sha)
            (unless (assoc tag tags) (push (cons tag sha) tags))))))
    (car (sort tags (lambda (a b) (version< (substring (car b) 1)
                                            (substring (car a) 1)))))))

(defun +vellumory-main-head (ls-remote-output)
  "The commit of the main branch in LS-REMOTE-OUTPUT of `git ls-remote', or nil."
  (when (string-match "^\\([0-9a-f]+\\)\trefs/heads/main$" ls-remote-output)
    (match-string 1 ls-remote-output)))

(defun +vellumory-update-advice (pinned latest main past)
  "What to say about newer versions: (TITLE BODY), with a third t for a failure.
PINNED is the commit in use, LATEST the newest release as (TAG . COMMIT),
MAIN the commit of the main branch.  PAST is how many commits PINNED is
past LATEST, nil when it is not past it (older, or not to be told)."
  (let ((short (lambda (sha) (if sha (substring sha 0 (min 7 (length sha))) "?")))
        (how "flake.nix ref and packages.el :pin → %s, then nrs, doom sync and M-x +vellumory/hot-swap."))
    (cond ((not latest) (list "Vellumory" "Could not read the releases" t))
          ((equal (cdr latest) pinned)
           (list "Vellumory"
                 (if (and main (not (equal main pinned)))
                     (format "%s is the newest release, and the one in use. main has moved on (%s)."
                             (car latest) (funcall short main))
                   (format "%s is the newest release, and the one in use" (car latest)))))
          ((and past (equal main pinned))
           (list "Vellumory"
                 (format "In use: main (%s), %d past %s. Nothing newer."
                         (funcall short pinned) past (car latest))))
          (past
           (list "Vellumory: main has moved on"
                 (format (concat "In use: %s, %d past %s; main is %s. To take it: " how)
                         (funcall short pinned) past (car latest)
                         (funcall short main) (or main "its commit"))))
          (t
           (list (format "Vellumory %s is out" (car latest))
                 (format (concat "In use: %s. To upgrade: " how)
                         (funcall short pinned) (cdr latest)))))))

(defun +vellumory--past (release)
  "How many commits the clone in use is past the commit RELEASE, or nil.
Nil too when the clone does not know RELEASE: then it is older than it."
  (when (and release (+vellumory--git "merge-base" "--is-ancestor" release "HEAD"))
    (when-let* ((n (+vellumory--git "rev-list" "--count" (concat release "..HEAD"))))
      (string-to-number n))))

;;;###autoload
(defun +vellumory/update ()
  "Check GitHub for a Vellumory newer than the one this config pins.
The dotfiles pin a release or a commit of main (flake.nix:
github:cypl0x/vellumory/REF, and the matching :pin in packages.el); this
tells you what to change, it changes nothing itself."
  (interactive)
  (let ((pinned (+vellumory--git "rev-parse" "HEAD"))
        (buf (generate-new-buffer " *vellumory-ls-remote*")))
    (message "Vellumory: checking %s…" +vellumory-remote)
    (make-process
     :name "vellumory-ls-remote" :buffer buf :noquery t
     :command (list "git" "ls-remote" "--tags" "--heads" +vellumory-remote)
     :sentinel
     (lambda (proc _)
       (unless (process-live-p proc)
         (let* ((out (and (zerop (process-exit-status proc))
                          (with-current-buffer buf (buffer-string))))
                (latest (and out (+vellumory-latest-release out))))
           (kill-buffer buf)
           (apply #'+vellumory--notify
                  (+vellumory-update-advice pinned latest (and out (+vellumory-main-head out))
                                            (+vellumory--past (cdr latest))))))))))

(map! :leader
      :desc "Vellumory feedback" "n V" #'+vellumory/open-feedback)
(map! :after vellumory
      :map vellumory-mode-map
      :localleader
      :desc "Feedback" "F" #'+vellumory/feedback
      :desc "Anything newer?" "U" #'+vellumory/update)
;; zm cycles the page colours (vellumory-evil); zM picks one.  Both were
;; reached through M-x in the usage log (zm 4 times, set-theme 4).
(map! :after vellumory-evil :map vellumory-mode-map :n "zM" #'vellumory-set-theme)


;;;; After an upgrade: the new Vellumory without a restart of Emacs

;; `doom sync' builds the new Lisp and nrs puts the new worker on PATH, but
;; the running Emacs keeps the old Lisp in memory and its old worker process.
;; Tried on 2026-12-25 across 71 commits: unloading the files and loading
;; them again by name gives the new one, with the documents opened again.

(defun +vellumory--buffer-p (buffer)
  (string-prefix-p "vellumory" (symbol-name (buffer-local-value 'major-mode buffer))))

;;;###autoload
(defun +vellumory/hot-swap ()
  "Replace the loaded Vellumory by the installed one, without a restart.
Its buffers are closed, the worker is stopped, the Lisp is unloaded and
loaded again, and the documents are opened again, buried.  Nothing is
done while a document has unsaved changes.  Returns what was done."
  (interactive)
  (let* ((build (file-name-directory (or (locate-library "vellumory")
                                         (user-error "Vellumory is not installed"))))
         (bufs (seq-filter #'+vellumory--buffer-p (buffer-list)))
         (docs (delq nil (mapcar (lambda (b)
                                   (and (eq (buffer-local-value 'major-mode b) 'vellumory-mode)
                                        (buffer-local-value 'buffer-file-name b)))
                                 bufs)))
         (old (seq-filter (lambda (f) (and (string-prefix-p "vellumory" (symbol-name f))
                                           (not (eq f 'vellumory-autoloads))))
                          features))
         notes opened)
    (when-let* ((unsaved (seq-find (lambda (b) (and (buffer-local-value 'buffer-file-name b)
                                                    (buffer-modified-p b)))
                                   bufs)))
      (user-error "%s has unsaved changes: save or revert it first" (buffer-name unsaved)))
    ;; Out of every window, then gone.  A sidebar goes with its document.
    (dolist (b bufs)
      (when (buffer-live-p b)
        (dolist (w (get-buffer-window-list b nil t))
          (when (window-live-p w)
            (if (window-parameter w 'window-side)
                (ignore-errors (delete-window w))
              (switch-to-prev-buffer w 'bury)))))
      (when (buffer-live-p b)
        (let ((kill-buffer-query-functions nil) (kill-buffer-hook nil))
          (kill-buffer b))))
    (dolist (p (process-list))
      (when (string-match-p "\\`vellumory" (process-name p))
        (set-process-sentinel p #'ignore)
        (set-process-filter p #'ignore)
        (ignore-errors (delete-process p))))
    (dolist (f old)
      (condition-case err (unload-feature f t)
        (error (push (format "unload %s: %s" f (error-message-string err)) notes))))
    (load (expand-file-name "vellumory-autoloads" build) nil t)
    ;; What the old Evil setup left to run after each file calls this; until
    ;; the keys are back it does nothing, and the module's setup below gives
    ;; every loaded file its keys.
    (unless (fboundp 'vellumory-evil--view-keys)
      (fset 'vellumory-evil--view-keys #'ignore))
    ;; Every file by name, in the order they first came: a function a
    ;; natively compiled file left behind is defined anew this way, which an
    ;; autoload or a `require' would not do.
    (dolist (f (append (seq-filter (lambda (f) (memq f old)) '(vellumory vellumory-evil))
                       (reverse old)))
      (unless (featurep f)
        (condition-case err (load (expand-file-name (symbol-name f) build) nil t)
          (error (push (format "load %s: %s" f (error-message-string err)) notes)))))
    (let ((config (expand-file-name "modules/tools/vellumory/config.el" doom-user-dir)))
      (when (file-exists-p config) (load config nil t)))
    (dolist (file '("+vellumory" "+pdf-ask"))
      (load (expand-file-name (concat "lisp/" file) doom-user-dir) nil t))
    (dolist (file docs)
      (condition-case err (progn (bury-buffer (find-file-noselect file)) (push file opened))
        (error (push (format "open %s: %s" (file-name-nondirectory file) (error-message-string err))
                     notes))))
    (message "Vellumory swapped: %d files loaded, %d document%s opened again%s"
             (length old) (length opened) (if (= (length opened) 1) "" "s")
             (if notes (concat "; " (string-join (nreverse notes) "; ")) ""))
    (list :loaded (length old) :reopened (length opened) :notes notes)))


;;;; Reading: a screen at a time, or hands off

;; The log: 3,948 small scrolls (j, <down>) against 192 page turns: pages
;; read by holding j.  RET now turns a screen (12% kept for the eye, as
;; DEL already turned back; RET was `evil-ret', which does nothing on a
;; page).  A scrolls by itself, like a teleprompter: j / k faster or
;; slower while it runs, A or ESC stops, the end of the document too.

(declare-function vellumory-next-screen "ext:vellumory" ())
(declare-function vellumory-scroll "ext:vellumory" (pixels))
(declare-function vellumory--absolute-position "ext:vellumory" (&optional window))

(defvar +vellumory-auto-scroll-speed 40
  "Pixels a second for `+vellumory-auto-scroll-mode'; kept between uses.")
(defvar-local +vellumory--auto-timer nil)

(defun +vellumory--auto-step (buffer window)
  (if (not (and (buffer-live-p buffer) (window-live-p window) (eq (window-buffer window) buffer)))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (+vellumory-auto-scroll-mode -1)))
    (with-selected-window window
      (let ((before (vellumory--absolute-position)))
        (vellumory-scroll (/ +vellumory-auto-scroll-speed 30.0))
        (when (equal before (vellumory--absolute-position))     ; the end
          (+vellumory-auto-scroll-mode -1))))))

(defvar +vellumory-auto-scroll-mode-map (make-sparse-keymap))

(define-minor-mode +vellumory-auto-scroll-mode
  "Scroll the document by itself; j / k faster or slower, A or ESC stops."
  :lighter " Auto"
  (when (timerp +vellumory--auto-timer) (cancel-timer +vellumory--auto-timer))
  (setq +vellumory--auto-timer
        (and +vellumory-auto-scroll-mode
             (run-with-timer 0 (/ 1.0 30) #'+vellumory--auto-step (current-buffer) (selected-window))))
  ;; Evil reads which minor-mode maps apply only when told: j / k / ESC.
  (when (fboundp 'evil-normalize-keymaps) (evil-normalize-keymaps))
  (message (if +vellumory-auto-scroll-mode
               "Scrolling at %d px/s: j faster, k slower, A or ESC stops"
             "Scrolling stopped (%d px/s kept)")
           +vellumory-auto-scroll-speed))

(defun +vellumory/auto-scroll-faster ()
  "Scroll faster (a quarter more)." (interactive)
  (setq +vellumory-auto-scroll-speed (min 2000 (round (* 1.25 +vellumory-auto-scroll-speed))))
  (message "%d px/s" +vellumory-auto-scroll-speed))

(defun +vellumory/auto-scroll-slower ()
  "Scroll slower (a fifth less)." (interactive)
  (setq +vellumory-auto-scroll-speed (max 5 (round (* 0.8 +vellumory-auto-scroll-speed))))
  (message "%d px/s" +vellumory-auto-scroll-speed))

(defun +vellumory/auto-scroll-stop () "Stop scrolling." (interactive)
  (+vellumory-auto-scroll-mode -1))

(map! :after vellumory-evil :map vellumory-mode-map
      :n "RET" #'vellumory-next-screen
      :n "A"   #'+vellumory-auto-scroll-mode)
(map! :map +vellumory-auto-scroll-mode-map
      :n "j" #'+vellumory/auto-scroll-faster
      :n "k" #'+vellumory/auto-scroll-slower
      :n "A" #'+vellumory/auto-scroll-stop
      :n [escape] #'+vellumory/auto-scroll-stop)


;;;; M-ß in a PDF: the selection and the page are the context

;; The buffer text of a Vellumory buffer is image layout, so familiar-ask's
;; default "around point" told the model nothing; a selection there isn't an
;; Emacs region either.  These give it what you see.

(declare-function vellumory--rpc "ext:vellumory" (method params callback))
(defvar vellumory--current-page)
(defvar familiar-ask-context-functions)

(defvar +vellumory-ask-page-timeout 2
  "Seconds to wait for the worker's page text when asking.")

(defun +vellumory-page-text (page)
  "PAGE's text (0-based) from the worker, waiting at most a moment."
  (let (text done)
    (vellumory--rpc "text" `((page . ,page))
                    (lambda (reply)
                      (setq text (alist-get 'text (alist-get 'result reply)) done t)))
    (with-timeout (+vellumory-ask-page-timeout nil)
      (while (not done) (accept-process-output nil 0.05)))
    text))

(defun +vellumory-ask-selection ()
  "The selection, as what \"this\" refers to."
  (when-let* (((derived-mode-p 'vellumory-mode))
              (text (and (fboundp 'vellumory-selection-text) (vellumory-selection-text)))
              ((not (string-blank-p text))))
    (list :title (format "Selected in the PDF %s (what \"this\" refers to)" (buffer-name))
          :text text :primary t)))

(defun +vellumory-ask-page ()
  "The text of the page on screen, as background."
  (when-let* (((derived-mode-p 'vellumory-mode))
              (page (or vellumory--current-page 0))
              (text (ignore-errors (+vellumory-page-text page))))
    (list :title (format "Text of page %d, on screen (background, not the question)" (1+ page))
          :text text :primary t)))

(after! familiar-ask
  (add-hook 'familiar-ask-context-functions #'+vellumory-ask-selection)
  (add-hook 'familiar-ask-context-functions #'+vellumory-ask-page 90))

;; A white/black frame around part of the page after scrolling: the box
;; cursor drawn around the image tile under point.  Vellumory hides evil's
;; cursor buffer-locally, but evil-collection's ultra-scroll integration
;; (Doom's :ui smooth-scroll) hides it while scrolling and then
;; `kill-local-variable's the evil cursor variables, Vellumory's included,
;; so the global box comes back.  Vellumory never wants a cursor: keep that
;; hook out of its buffers.  (Upstream: vellumory or evil-collection.)
(declare-function evil-collection-ultra-scroll--set-cursor-visible "ext:evil-collection-ultra-scroll" (arg))
(defvar ultra-scroll-hide-functions)

(defun +vellumory-keep-cursor-hidden-h ()
  "Keep evil-collection's ultra-scroll cursor restore out of this buffer."
  (when (boundp 'ultra-scroll-hide-functions)
    (setq-local ultra-scroll-hide-functions
                (remq #'evil-collection-ultra-scroll--set-cursor-visible
                      (default-value 'ultra-scroll-hide-functions)))))

(add-hook 'vellumory-mode-hook #'+vellumory-keep-cursor-hidden-h)
(provide '+vellumory)
;;; +vellumory.el ends here
