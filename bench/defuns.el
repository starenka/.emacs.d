;;; defuns.el --- micro-benchmarks for the side-effect-free sta: defuns  -*- lexical-binding: t; -*-
;; Usage: emacs --batch -l bench/defuns.el   (see `just bench-defuns')
;; Only an explicit allowlist runs, each in a temp buffer with the kill ring and
;; `message' isolated.  Anything that restarts the daemon, upgrades packages, opens
;; browsers/shells, edits files or needs a live UI is skipped, never called.

(require 'cl-lib)
(let ((root (file-name-directory (directory-file-name
                                  (file-name-directory (or load-file-name buffer-file-name))))))
  (load (expand-file-name "bench.el" root) nil t)
  (load (expand-file-name "defuns.el" root) nil t)
  (setq bench-defuns--root root))

(defvar bench-defuns--root)
(defconst bench-defuns--text "line one\nline two\nline three\nline four\n")

(defmacro bench-defuns--in-buffer (&rest body)
  `(lambda ()
     (with-temp-buffer
       (insert bench-defuns--text)
       (goto-char (point-min)) (forward-line 1)
       (let ((kill-ring nil) (kill-ring-yank-pointer nil) (inhibit-message t))
         (cl-letf (((symbol-function 'message) #'ignore)) ,@body)))))

(let* ((tmp (make-temp-file "bench-defuns" nil nil "a\nb\nc\nd\n"))
       (cases
        `((sta:shuffle-list . ,(lambda () (sta:shuffle-list (number-sequence 1 200))))
          (sta:move-line-up . ,(bench-defuns--in-buffer (sta:move-line-up)))
          (sta:move-line-down . ,(bench-defuns--in-buffer (sta:move-line-down)))
          (sta:kill-start-of-line . ,(bench-defuns--in-buffer (end-of-line) (sta:kill-start-of-line)))
          (sta:kill-line-no-kr . ,(bench-defuns--in-buffer (sta:kill-line-no-kr)))
          (sta:delete-line-no-kill . ,(bench-defuns--in-buffer (sta:delete-line-no-kill)))
          (sta:copy-line . ,(bench-defuns--in-buffer (sta:copy-line)))
          (sta:copy-as-kill . ,(bench-defuns--in-buffer (sta:copy-as-kill 'buffer-name)))
          (sta:file-line-reference
           . ,(bench-defuns--in-buffer
               (cl-letf (((symbol-function 'projectile-project-p) #'ignore))
                 (sta:file-line-reference "/tmp/x.el"))))
          (sta:vc-normalize-forge-type . ,(lambda () (sta:vc-normalize-forge-type 'forgejo)))
          (sta:llm-offtopic-stamp . ,#'sta:llm-offtopic-stamp)
          (sta:zone-allowed-p . ,#'sta:zone-allowed-p)
          (sta:native-comp-busy-p . ,#'sta:native-comp-busy-p)
          (sta:get-random-line-from-file . ,(lambda () (sta:get-random-line-from-file tmp)))
          ;; spawns iconv per call, so it is the one worth watching
          (sta:ascii-translit-region
           . ,(bench-defuns--in-buffer (sta:ascii-translit-region (point-min) (point-max))))
          (sta:snakecase-translit-region
           . ,(bench-defuns--in-buffer (sta:snakecase-translit-region (point-min) (point-max))))))
       rows)
  (unwind-protect
      (dolist (c cases)
        (let* ((runs (if (memq (car c) '(sta:ascii-translit-region sta:snakecase-translit-region)) 20 2000))
               (r (condition-case e (sta:benchmark (cdr c) runs) (error (format "ERROR %S" e)))))
          (push (cons (car c) r) rows)))
    (delete-file tmp))
  (princ "== defuns (ms/run, slowest first) ==\n")
  (dolist (r (sort rows (lambda (a b) (> (if (listp (cdr a)) (plist-get (cdr a) :per-run) 0)
                                         (if (listp (cdr b)) (plist-get (cdr b) :per-run) 0)))))
    (if (stringp (cdr r))
        (princ (format "  %-34s %s\n" (car r) (cdr r)))
      (princ (format "  %10.4f  %-34s (%d runs, %d gc)\n" (* 1000 (plist-get (cdr r) :per-run))
                     (car r) (plist-get (cdr r) :runs) (plist-get (cdr r) :gcs)))))
  (let ((all (with-temp-buffer (insert-file-contents (expand-file-name "defuns.el" bench-defuns--root))
                               (cl-loop while (re-search-forward "^(defun \\(sta:[^ ]+\\)" nil t)
                                        collect (intern (match-string 1))))))
    (princ (format "\nbenchmarked %d of %d sta: defuns in defuns.el; the other %d are skipped (side effects, UI, or need live state)\n"
                   (length cases) (length all) (- (length all) (length cases))))))
