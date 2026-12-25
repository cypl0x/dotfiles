;;; familiar-document-test.el --- Tests for familiar-document -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; PDFs in a question: reading, naming pages, the tools, cited pages as links.
;; Poppler is faked, but for one test that runs it if it is there.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'familiar-mention)
(require 'familiar-document)

(defvar test-document--available (require 'familiar-ask nil t))
(defvar test-document--calls nil "The programs called, the latest first.")

(defmacro test-document--with (&rest body)
  "Run BODY with a.pdf (3 pages, contents) and b.pdf (2 pages) in `dir'."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "familiar-document" t))))
          (default-directory dir) (inhibit-message t)
          (familiar-document--cache nil) (test-document--calls nil)
          (a (expand-file-name "a.pdf" dir)) (b (expand-file-name "b.pdf" dir)))
     (unwind-protect
         (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) t))
                   ((symbol-function 'familiar-document--call)
                    (lambda (program &rest args)
                      (push program test-document--calls)
                      (let ((one (seq-some (lambda (arg) (string-suffix-p "a.pdf" arg)) args)))
                        (pcase program
                          ("pdftotext" (if one "Intro on ﬁbres\nand uni-\nverses\fThe kernel\nis verified. A kernel!\fEnd of universes\f"
                                         "Another kernel\fNothing\f"))
                          ("pdftohtml" (if one "<outline>\n<item page=\"1\">1 Intro &amp; aims</item>\n<outline>\n<item page=\"2\">1.1 Kernel</item>\n</outline>\n</outline>"
                                         "")))))))
           (with-temp-file a (insert "%PDF a")) (with-temp-file b (insert "%PDF b"))
           ,@body)
       (delete-directory dir t))))

(defun test-document--named (text)
  "What the one mention in TEXT stands for."
  (familiar-mention-resolve (car (familiar-mention-parse text default-directory))))

(ert-deftest familiar-document/reads-pages-and-contents-once ()
  (test-document--with
    (let ((doc (familiar-document-read a)))
      (should (= (length (plist-get doc :pages)) 3))
      (should (string-prefix-p "Intro on fibres" (aref (plist-get doc :pages) 0)))
      (should (equal (plist-get doc :outline) '((0 "1 Intro & aims" 1) (1 "1.1 Kernel" 2))))
      (familiar-document-read a)
      (should (= (length test-document--calls) 2))
      ;; Changed on disk: read again.
      (with-temp-file a (insert "%PDF a, longer"))
      (familiar-document-read a)
      (should (= (length test-document--calls) 4)))))

(ert-deftest familiar-document/a-prompt-names-pages ()
  (test-document--with
    (let ((whole (test-document--named "@a.pdf")) (part (test-document--named "@a.pdf:2-9")))
      (should (string-match-p "\\[page 1\\]\nIntro\\(?:.\\|\n\\)*\\[page 3\\]" (plist-get whole :text)))
      (should (equal (plist-get whole :note) ""))
      (should (string-match-p "a\\.pdf, 3 pages (cite" (plist-get whole :title)))
      (should (string-suffix-p ", pages 2-3" (plist-get part :title)))
      (should-not (string-search "[page 1]" (plist-get part :text))))
    (should (string-search "3 pages only" (plist-get (test-document--named "@a.pdf:7") :error)))
    (should (string-suffix-p ", page 2" (plist-get (test-document--named "@a.pdf::verified") :title)))
    (should (string-search "not in it" (plist-get (test-document--named "@a.pdf::zebra") :error)))))

(ert-deftest familiar-document/a-long-one-is-cut-by-pages-and-says-so ()
  (test-document--with
    (let* ((familiar-mention-max-chars 60) (part (test-document--named "@a.pdf")))
      (should (string-search "[page 1]" (plist-get part :text)))
      (should-not (string-search "[page 2]" (plist-get part :text)))
      (should (string-search "1.1 Kernel (p. 2)" (plist-get part :text)))
      (should (string-match-p "only page 1 went along" (plist-get part :note))))))

(ert-deftest familiar-document/finds-phrases-then-words ()
  (test-document--with
    (let ((doc (familiar-document-read a)))
      ;; Divided at the line's end, and across lines.
      (should (equal (sort (mapcar #'car (familiar-document--find doc "universes")) #'<) '(1 3)))
      (should (equal (mapcar #'car (familiar-document--find doc "Kernel is verified")) '(2)))
      (should (equal (caar (familiar-document--find doc "verified proof kernel")) 2))
      (should-not (familiar-document--find doc "zebra"))
      (should-not (familiar-document--find doc "")))))

(ert-deftest familiar-document/tools-read-the-documents-named-and-no-others ()
  (skip-unless test-document--available)
  (test-document--with
    (let* ((tools (familiar-document--tools (list a b)))
           (call (lambda (name &rest args)
                   (apply (gptel-tool-function (seq-find (lambda (tool) (equal (gptel-tool-name tool) name)) tools)) args))))
      (should (string-search "1.1 Kernel (p. 2)" (funcall call "document_outline" "a.pdf")))
      (should (string-search "p. 1: Another kernel" (funcall call "document_outline" "b")))
      (let ((found (funcall call "document_search" "kernel")))
        (should (string-match-p "a\\.pdf: 1 page\n\\[page 2\\]\\(?:.\\|\n\\)*b\\.pdf: 1 page\n\\[page 1\\]" found)))
      (should (string-match-p "\\`\\[page 1\\]\\(?:.\\|\n\\)*\\[page 3\\]" (funcall call "document_read" "1, 3-99999" "a.pdf")))
      (should-error (funcall call "document_read" "1"))
      (should-error (funcall call "document_read" "all" "a.pdf"))
      (should-error (funcall call "document_read" "1" "/etc/secret.pdf"))
      (let ((familiar-document-tool-max-chars 40))
        (should (string-match-p "no room for pages 2-3" (funcall call "document_read" "1-3" "a.pdf")))))))

(ert-deftest familiar-document/cited-pages-become-links ()
  (skip-unless test-document--available)
  (test-document--with
    (cl-flet ((linked (text files &optional turn)
                (with-temp-buffer
                  (let ((org-inhibit-startup t)) (ignore org-inhibit-startup) (delay-mode-hooks (org-mode)))
                  (setq familiar-document--named files familiar-document--turn turn)
                  (insert (propertize text 'gptel 'response))
                  (familiar-document-link-citations (point-min) (point-max))
                  (should-not (text-property-not-all (point-min) (point-max) 'gptel 'response))
                  (replace-regexp-in-string (regexp-quote (abbreviate-file-name dir)) "" (buffer-substring-no-properties (point-min) (point-max))))))
      (should (equal (linked "So [p. 2]." (list a)) "So [[docview:a.pdf::2][p. 2]]."))
      (should (equal (linked "[pp. 1-2, 3]" (list a)) "[[docview:a.pdf::1][p. 1-2]], [[docview:a.pdf::3][p. 3]]"))
      (should (equal (linked "[a.pdf, p. 1; b, p. 2]" (list a b)) "[[docview:a.pdf::1][a.pdf, p. 1]], [[docview:b.pdf::2][b, p. 2]]"))
      ;; No such page; which document; a link already; code.
      (dolist (text '("[p. 9]" "[see above]" "[[x][p. 1]]" "[p. 1](x)" "#+begin_src c\na[p. 1]\n#+end_src\n"))
        (should (equal (linked text (list a)) text)))
      (should (equal (linked "[p. 1]" (list a b)) "[p. 1]"))
      (should (equal (linked "[p. 1]" (list a b) (list b)) "[[docview:b.pdf::1][p. 1]]")))))

(ert-deftest familiar-document/a-scan-is-said-to-be-one ()
  (test-document--with
    (cl-letf (((symbol-function 'familiar-document--pages) (lambda (_) ["" "" ""])))
      (should (string-search "no text" (plist-get (test-document--named "@a.pdf") :note))))))

(ert-deftest familiar-document/usual-questions-name-the-pages ()
  (skip-unless test-document--available)
  (test-document--with
    (let (asked)
      (cl-letf (((symbol-function 'familiar-ask) (lambda (prompt _fresh origin) (setq asked (cons prompt origin)))))
        (familiar-document-ask (list a) "Summarize" ":2-3")
        (should (string-match-p "Summarize only pages 2-3 of @\"[^\"]*a\\.pdf\":2-3:" (car asked)))
        (should (= (length (plist-get (cdr asked) :attached)) 1))
        (should (plist-get (car (plist-get (cdr asked) :attached)) :document))
        (familiar-document-ask (list a b) "Compare")
        (should (= (length (plist-get (cdr asked) :attached)) 2))))))

(ert-deftest familiar-document/poppler-reads-a-real-one ()
  (skip-unless (executable-find "pdftotext"))
  (let ((file (make-temp-file "familiar" nil ".pdf"
                              (concat "%PDF-1.4\n1 0 obj<</Type/Catalog/Pages 2 0 R>>endobj\n"
                                      "2 0 obj<</Type/Pages/Kids[3 0 R]/Count 1>>endobj\n"
                                      "3 0 obj<</Type/Page/Parent 2 0 R/MediaBox[0 0 300 200]/Contents 4 0 R/Resources<</Font<</F 5 0 R>>>>>>endobj\n"
                                      "4 0 obj<</Length 39>>stream\nBT /F 18 Tf 20 100 Td (Hello page) Tj ET\nendstream endobj\n"
                                      "5 0 obj<</Type/Font/Subtype/Type1/BaseFont/Helvetica>>endobj\ntrailer<</Root 1 0 R>>\n%%EOF\n")))
        (familiar-document--cache nil))
    (unwind-protect
        (progn
          (should (equal (plist-get (familiar-document-read file) :pages) ["Hello page"]))
          (when (executable-find "pdftoppm")
            (let ((image (familiar-document-image file 1)))
              (should (> (file-attribute-size (file-attributes image)) 100))
              (delete-file image)))
          (write-region "no pdf at all" nil file nil 'quiet)
          (should-error (familiar-document-read file)))
      (delete-file file))))

(provide 'familiar-document-test)
;;; familiar-document-test.el ends here
