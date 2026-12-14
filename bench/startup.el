;;; startup.el --- per-file / per-package startup timing  -*- lexical-binding: t; -*-
;; Usage: emacs --batch -l bench/startup.el   (see `just bench')
;; Loads the real init.el, timing every `load-file' (the init files) and every
;; `use-package' expansion's `require'/`load' of a package (inclusive times).

(defvar bench--rows nil)
(defvar bench--depth 0)

(defun bench--timed (label fn &rest args)
  (let ((t0 (float-time)) (bench--depth (1+ bench--depth)))
    (prog1 (apply fn args)
      (push (list label (* 1000 (- (float-time) t0)) bench--depth) bench--rows))))

(advice-add 'load-file :around
            (lambda (fn f) (bench--timed (file-name-nondirectory f) fn f)))
(advice-add 'require :around
            (lambda (fn feat &rest r)
              (if (featurep feat) (apply fn feat r)
                (apply #'bench--timed (format "require %s" feat) fn feat r))))

(let ((user-emacs-directory (file-name-directory
                             (directory-file-name
                              (file-name-directory (or load-file-name buffer-file-name)))))
      (t0 (float-time)))
  (load (expand-file-name "init.el" user-emacs-directory) nil t)
  (let ((total (* 1000 (- (float-time) t0))))
    (princ (format "\n== init files (ms) ==\n"))
    (dolist (r (reverse bench--rows))
      (when (string-suffix-p ".el" (car r))
        (princ (format "%8.1f  %s\n" (nth 1 r) (car r)))))
    (princ (format "\n== top 25 requires, inclusive (ms) ==\n"))
    (dolist (r (seq-take (sort (seq-filter (lambda (r) (string-prefix-p "require" (car r)))
                                           bench--rows)
                               (lambda (a b) (> (nth 1 a) (nth 1 b))))
                         25))
      (princ (format "%8.1f  %s\n" (nth 1 r) (car r))))
    (princ (format "\nTOTAL init.el: %.1f ms   gcs: %d (%.2fs)\n" total gcs-done gc-elapsed))))
