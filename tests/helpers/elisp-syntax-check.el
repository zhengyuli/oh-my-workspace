;;; elisp-syntax-check.el -*- lexical-binding: t; -*-
;; Sexp scan for Emacs Lisp sources used by tests/config-validation.bats.
;;
;; Why not byte-compile: batch-byte-compile EVALUATES top-level (require ...)
;; forms, which fail on machines without the melpa packages installed.
;; A sexp scan is purely syntactic, zero-dependency, and fully offline.
;;
;; Why not a single inline --eval: quoting a multiline Lisp expression
;; through bash is error-prone; a file loaded with -l keeps the logic
;; reviewable and testable on its own.
;;
;; Usage:
;;   emacs --batch -Q -l tests/helpers/elisp-syntax-check.el -f omw-elisp-syntax-scan-all \
;;     file1.el file2.el ...
;;
;; Exit code: 0 when every file scans clean, 1 otherwise.

(defun omw-syntax-scan-file (file)
  "Scan FILE for balanced sexps; signal an error on imbalance.

`forward-sexp' is a silent no-op at point-max, so the loop is bounded
by point-max and a no-progress guard rather than by an error alone."
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (goto-char (point-min))
    (condition-case err
        (progn
          (while (< (point) (point-max))
            (let ((p (point)))
              (forward-sexp)
              (when (= (point) p)
                (error "no progress at position %d" p))))
          t)
      (scan-error
       (error "unbalanced syntax near position %d" (nth 2 err))))))

(defun omw-elisp-syntax-scan-all ()
  "Scan every file in `command-line-args-left'; exit non-zero on failure."
  (let ((failed 0))
    (while command-line-args-left
      (let ((file (pop command-line-args-left)))
        (condition-case err
            (omw-syntax-scan-file file)
          (error
           (message "FAIL: %s — %s" file err)
           (setq failed (1+ failed))))))
    (kill-emacs (if (> failed 0) 1 0))))

(provide 'elisp-syntax-check)

;;; elisp-syntax-check.el ends here
