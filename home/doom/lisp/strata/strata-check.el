;;; strata-check.el --- Play the record back and see whether it is right -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; The record is right if playing it back gives, at each save, the text that
;; was saved.  `strata-check-store' does that for every document of a store
;; and counts; `strata-check-batch' prints it, from a shell:
;;
;;   emacs -Q --batch -L lisp/strata -l strata-check -f strata-check-batch
;;
;; Only numbers are printed, no text and no names of files.

;;; Code:

(require 'cl-lib)
(require 'strata-store)

(defun strata-check--document (store steps)
  "Play STEPS (a vector) back from STORE; return a plist of what was found."
  (let ((wanted (make-hash-table)) (states (make-hash-table))
        (marks 0) (bad 0) (misfit 0) (holes 0) (last 0) (lost nil))
    (cl-loop for step across steps
             when (plist-get step :ref) do (puthash (plist-get step :ref) t wanted))
    (with-temp-buffer
      (buffer-disable-undo)
      (cl-loop
       for step across steps
       for seq = (plist-get step :seq) for hash = (plist-get step :hash) do
       (unless (= seq (1+ last)) (cl-incf holes))
       (setq last seq)
       (pcase (plist-get step :kind)
         ('base (let ((body (strata-store-body store hash)))
                  (erase-buffer)
                  (set-buffer-multibyte (not (eql 0 (plist-get step :pos))))
                  (if (null body) (setq lost t)
                    (insert (if enable-multibyte-characters body
                              (string-to-unibyte body)))
                    (setq lost nil))))
         ('goto (let ((text (gethash (plist-get step :ref) states)))
                  (erase-buffer)
                  (if text (insert text) (setq lost t))))
         ((or 'mark 'close))
         (_ (let* ((pos (plist-get step :pos)) (del (plist-get step :del))
                   (end (+ pos (length del))))
              (if (not (and (<= end (point-max))
                            (equal del (buffer-substring-no-properties pos end))))
                  (cl-incf misfit)
                (goto-char pos)
                (delete-region pos end)
                (insert (plist-get step :ins))))))
       (when hash
         (cl-incf marks)
         (unless (and (not lost) (equal hash (buffer-hash))) (cl-incf bad)))
       (when (gethash seq wanted) (puthash seq (buffer-string) states))))
    (list :steps (length steps) :marks marks :bad bad :misfit misfit :holes holes)))

(defun strata-check-store (store)
  "Play back all of STORE; return a plist of numbers."
  (let* ((all (strata-store-load store)) (who (plist-get all :who))
         (sum (list :docs 0 :steps 0 :marks 0 :bad 0 :misfit 0 :holes 0
                    :broken (plist-get all :broken)))
         (kinds nil) (authors nil) (from nil) (times (make-vector 24 0))
         (spent nil) (worst 0) (wrong 0) (errors 0) (mended 0))
    (maphash
     (lambda (_doc steps)
       (cl-incf (plist-get sum :docs))
       (cl-loop for (key value) on (strata-check--document store steps) by #'cddr
                do (plist-put sum key (+ (plist-get sum key) value)))
       (cl-loop for step across steps
                for author = (gethash (plist-get step :who) who) do
                (cl-incf (alist-get (plist-get step :kind) kinds 0))
                (when (plist-get step :pos)
                  (cl-incf (alist-get (plist-get author :author) authors 0))
                  (when (eq (plist-get author :author) 'unknown)
                    (cl-incf (alist-get (plist-get author :from) from 0 nil #'equal))))))
     (plist-get all :steps))
    ;; Older notes timed an edit from before to after it, with all that
    ;; others did between: where there are newer ones, they alone count.
    (dolist (stat (let ((stats (plist-get all :stats)))
                    (or (seq-filter (lambda (stat) (plist-get (cdr stat) :own)) stats) stats)))
      (let ((data (cdr stat)))
        (cl-loop for n in (plist-get data :times) for i from 0 do (cl-incf (aref times i) n))
        (setq worst (max worst (or (plist-get data :worst) 0)))
        (cl-incf wrong (or (plist-get data :wrong) 0))
        (cl-incf errors (or (plist-get data :errors) 0))
        (cl-incf mended (or (plist-get data :mended) 0))
        (dolist (part (plist-get data :stores))
          (let ((entry (or (assq (car part) spent)
                           (car (push (list (car part) 0 0.0) spent)))))
            (cl-incf (nth 1 entry) (nth 1 part))
            (cl-incf (nth 2 entry) (nth 2 part))))))
    (append sum (list :kinds kinds :authors authors :unknown from
                      :median (strata-check--quantile times 0.5)
                      :p99 (strata-check--quantile times 0.99)
                      :worst worst :wrong wrong :errors errors :mended mended
                      :per-write (mapcar (lambda (entry)
                                           (cons (car entry)
                                                 (/ (nth 2 entry) (max 1 (nth 1 entry)))))
                                         spent)))))

(defun strata-check--quantile (times part)
  "The time in ms that PART of the steps counted in TIMES stayed under."
  (let ((total (cl-reduce #'+ times)) (seen 0))
    (if (zerop total) 0
      (cl-loop for n across times for i from 0
               do (cl-incf seen n)
               when (>= seen (* part total)) return (/ (expt 2.0 i) 1000)))))

(defun strata-check-batch ()
  "Check every store in the directory on the command line, or the usual one."
  (let ((directory (or (pop command-line-args-left) strata-directory)))
    (dolist (type '(sqlite files))
      (let ((store (strata-store-open type directory)) (began (float-time)))
        (princ (format "%s\n" type))
        (cl-loop for (key value) on (strata-check-store store) by #'cddr
                 do (princ (format "  %-10s %S\n" (substring (symbol-name key) 1) value)))
        (princ (format "  %-10s %.1f s\n" "took" (- (float-time) began)))
        (when (eq type 'sqlite) (sqlite-close (strata-store-handle store)))))))

(provide 'strata-check)
;;; strata-check.el ends here
