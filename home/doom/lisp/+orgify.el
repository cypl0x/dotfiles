;;; lisp/+orgify.el --- AI-powered prose → Org conversion -*- lexical-binding: t; -*-
;;
;; SPC m O (in any text buffer): send the buffer or region to the AI
;; and get back a full Org document with headings, lists, links, code
;; blocks, tables, and markup derived from the prose content.
;;
;;; Code:

(declare-function familiar-request "familiar" (prompt &rest args))

(defconst +orgify-system
  "You convert plain text into well-structured Org-mode markup.  Analyze the \
content and produce headings (* ** ***), lists (- or 1.), links ([[url][text]]), \
code blocks (#+begin_src LANG ... #+end_src), tables (| col | col |), and \
inline markup (*bold*, /italic/, ~code~, =verbatim=).  Infer structure from \
the text: paragraphs about different topics become sections, instructions \
become numbered lists, technical terms become ~code~.  Keep the original \
language (German stays German).  Reply with ONLY the Org text, nothing else.")

;;;###autoload
(defun +orgify/dwim ()
  "Convert the buffer or region from prose to Org-mode via AI."
  (interactive)
  (let* ((region (use-region-p))
         (text (if region
                   (buffer-substring-no-properties (region-beginning) (region-end))
                 (buffer-substring-no-properties (point-min) (point-max))))
         (source-buf (current-buffer)))
    (when (string-empty-p (string-trim text))
      (user-error "Nothing to orgify"))
    (message "Orgifying %s…" (if region "region" "buffer"))
    (familiar-request
     (format "Convert this text to Org-mode:\n\n%s" text)
     :task 'transform :system +orgify-system
     :callback
     (lambda (response _info)
       (when (stringp response)
         (let ((org-text (string-trim response))
               (buf (get-buffer-create
                     (format "*orgified: %s*"
                             (file-name-nondirectory
                              (or (buffer-file-name source-buf)
                                  (buffer-name source-buf)))))))
           (with-current-buffer buf
             (let ((inhibit-read-only t))
               (erase-buffer)
               (insert org-text "\n")
               (org-mode)
               (goto-char (point-min))))
           (pop-to-buffer buf)
           (message "Orgified — C-c C-c to apply, q to discard")))))))

(map! :leader (:prefix "P" :desc "Orgify (prose → Org)" "O" #'+orgify/dwim))

(provide '+orgify)
;;; +orgify.el ends here
