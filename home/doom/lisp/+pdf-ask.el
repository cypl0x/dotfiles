;;; lisp/+pdf-ask.el --- Questions about PDFs open in Vellumory -*- lexical-binding: t; -*-
;;
;; familiar-document.el (in lisp/familiar) reads PDFs, answers from them and
;; links the pages it cites.  This tells it about Vellumory: which file a
;; buffer shows, the page and selection on screen, annotations; and makes
;; the links open there.
;;
;;   SPC m A   in a PDF, or on files in Dired   summarize, review, translate…
;;             (SPC u before it: several of the open ones)
;;   M-ß       in a PDF                          any question
;;   SPC m A   in the PDF with text selected     the same about the selection
;;
;;; Code:

(require 'cl-lib)

(declare-function vellumory--document-file "ext:vellumory" ())
(declare-function vellumory-selection-text "ext:vellumory-select" ())
(declare-function vellumory--rpc "ext:vellumory" (method params callback &optional id))
(defvar vellumory--current-page)
(defvar familiar-document-buffer-functions)
(defvar familiar-document-page-functions)
(defvar familiar-document-selection-functions)
(defvar familiar-document-extra-functions)
(defvar familiar-document-link-function)

(defun +pdf-ask-file ()
  "The PDF this Vellumory buffer shows."
  (when (derived-mode-p 'vellumory-mode)
    (vellumory--document-file)))

(defun +pdf-ask-page ()
  "The page on screen in this Vellumory buffer, from 1."
  (when (derived-mode-p 'vellumory-mode)
    (1+ (or vellumory--current-page 0))))

(defun +pdf-ask-selection ()
  "The text selected in this Vellumory buffer, or nil."
  (when (derived-mode-p 'vellumory-mode)
    (let ((text (vellumory-selection-text)))
      (and text (not (string-blank-p text)) text))))

(defun +pdf-ask-link (file page)
  "A link's target that shows PAGE of FILE in Vellumory."
  (format "vellumory:%s::%d" (abbreviate-file-name file) page))

(defun +pdf-ask--annotation-text (annotations)
  "ANNOTATIONS, the worker's alists, as lines; nil if none says anything."
  (let ((lines (cl-loop for a in (append annotations nil)
                        for said = (alist-get 'contents a)
                        when (and (stringp said) (not (string-blank-p said)))
                        collect (format "[%s%s] %s" (or (alist-get 'type a) "note")
                                        (let ((author (alist-get 'author a)))
                                          (if (member author '(nil "")) "" (concat " by " author)))
                                        (string-clean-whitespace said)))))
    (and lines (concat "Annotations on this page:\n" (string-join lines "\n")))))

(defvar +pdf-ask-annotations-timeout 0.5
  "Seconds to wait for a page's annotations.")

(defvar +pdf-ask--annotations (make-hash-table :test #'equal)
  "(FILE TIME PAGE) → its annotations' text or `none'.")

(defun +pdf-ask-annotations (file page)
  "What was written on PAGE of FILE, if it is open in Vellumory."
  (when-let* ((buffer (cl-find-if (lambda (b)
                                    (with-current-buffer b
                                      (and (derived-mode-p 'vellumory-mode)
                                           (equal (expand-file-name file)
                                                  (expand-file-name (or (vellumory--document-file) "/"))))))
                                  (buffer-list)))
              (key (list file (file-attribute-modification-time (file-attributes file)) page)))
    (unless (gethash key +pdf-ask--annotations)
      (let (reply)
        (with-current-buffer buffer
          (vellumory--rpc "annotations" `((page . ,(1- page))) (lambda (r) (setq reply (or r t)))))
        (with-timeout (+pdf-ask-annotations-timeout nil)
          (while (not reply) (accept-process-output nil 0.02)))
        ;; Not answered in time: asked again the next time.
        (when (consp reply)
          (puthash key (or (+pdf-ask--annotation-text (alist-get 'annotations (alist-get 'result reply))) 'none)
                   +pdf-ask--annotations))))
    (let ((text (gethash key +pdf-ask--annotations)))
      (and (stringp text) text))))

(after! familiar-document
  (add-hook 'familiar-document-buffer-functions #'+pdf-ask-file)
  (add-hook 'familiar-document-page-functions #'+pdf-ask-page)
  (add-hook 'familiar-document-selection-functions #'+pdf-ask-selection)
  (add-hook 'familiar-document-extra-functions #'+pdf-ask-annotations)
  (setq familiar-document-link-function #'+pdf-ask-link))

(autoload 'familiar-document-ask "familiar-document" nil t)
(map! :after vellumory-evil :map vellumory-mode-map
      :localleader :desc "Ask: summarize, review…" "A" #'familiar-document-ask)
(map! :after dired :map dired-mode-map
      :localleader :desc "Ask about the PDFs" "A" #'familiar-document-ask)

(provide '+pdf-ask)
;;; +pdf-ask.el ends here
