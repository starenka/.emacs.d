;;; defuns-tests.el --- ERT tests for defuns.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(load-file (expand-file-name "../defuns.el"
                              (file-name-directory (or load-file-name buffer-file-name))))

;;; sta:last-term-buffer

(ert-deftest defuns-test-last-term-buffer-finds-vterm ()
  (let ((term-buf (generate-new-buffer "*fake-vterm*"))
        (other-buf (generate-new-buffer "*other*")))
    (unwind-protect
        (progn
          (with-current-buffer term-buf (setq major-mode 'vterm-mode))
          (should (eq (sta:last-term-buffer (list other-buf term-buf)) term-buf)))
      (kill-buffer term-buf)
      (kill-buffer other-buf))))

(ert-deftest defuns-test-last-term-buffer-none-found ()
  (let ((other-buf (generate-new-buffer "*other*")))
    (unwind-protect
        (should (null (sta:last-term-buffer (list other-buf))))
      (kill-buffer other-buf))))

(ert-deftest defuns-test-last-term-buffer-empty-list ()
  (should (null (sta:last-term-buffer nil))))

;;; sta:shuffle-list

(ert-deftest defuns-test-shuffle-list-preserves-elements ()
  (let* ((original '(1 2 3 4 5))
         (shuffled (sta:shuffle-list (copy-sequence original))))
    (should (equal (sort (copy-sequence shuffled) #'<) original))
    (should (= (length shuffled) (length original)))))

(ert-deftest defuns-test-shuffle-list-single-element ()
  (should (equal (sta:shuffle-list (list 1)) (list 1))))

(ert-deftest defuns-test-shuffle-list-empty ()
  (should (null (sta:shuffle-list nil))))

;;; sta:get-random-line-from-file

(ert-deftest defuns-test-get-random-line-from-file ()
  (let ((tmpfile (make-temp-file "defuns-test")))
    (unwind-protect
        (progn
          (with-temp-file tmpfile (insert "line-a\nline-b\nline-c\n"))
          (should (member (sta:get-random-line-from-file tmpfile)
                           '("line-a" "line-b" "line-c"))))
      (delete-file tmpfile))))

(ert-deftest defuns-test-get-random-line-from-file-single-line ()
  (let ((tmpfile (make-temp-file "defuns-test")))
    (unwind-protect
        (progn
          (with-temp-file tmpfile (insert "only-line\n"))
          (should (equal (sta:get-random-line-from-file tmpfile) "only-line")))
      (delete-file tmpfile))))

;;; sta:get-file-python-path

(defmacro defuns-tests--with-python-project (relative-file &rest body)
  "Create a temp project with a pyproject.toml and RELATIVE-FILE, run BODY.
BODY sees `root' and `fpath' bound to the project root and the created file."
  (declare (indent 1))
  `(let* ((root (make-temp-file "defuns-test-py" t))
          (fpath (expand-file-name ,relative-file root)))
     (unwind-protect
         (progn
           (make-directory (file-name-directory fpath) t)
           (with-temp-file (expand-file-name "pyproject.toml" root) (insert ""))
           (with-temp-file fpath (insert ""))
           ,@body)
       (delete-directory root t))))

(ert-deftest defuns-test-get-file-python-path ()
  (defuns-tests--with-python-project "pkg/sub/mod.py"
    (should (equal (sta:get-file-python-path fpath) "pkg.sub.mod"))))

(ert-deftest defuns-test-get-file-python-path-src-layout ()
  (defuns-tests--with-python-project "src/pkg/mod.py"
    (should (equal (sta:get-file-python-path fpath) "pkg.mod"))))

(ert-deftest defuns-test-get-file-python-path-src-only-stripped-at-root ()
  (defuns-tests--with-python-project "pkg/src/mod.py"
    (should (equal (sta:get-file-python-path fpath) "pkg.src.mod"))))

(ert-deftest defuns-test-get-file-python-path-init-is-package ()
  (defuns-tests--with-python-project "pkg/sub/__init__.py"
    (should (equal (sta:get-file-python-path fpath) "pkg.sub"))))

(ert-deftest defuns-test-get-file-python-path-init-src-layout ()
  (defuns-tests--with-python-project "src/pkg/__init__.py"
    (should (equal (sta:get-file-python-path fpath) "pkg"))))

(ert-deftest defuns-test-get-file-python-path-outside-project ()
  (let ((root (make-temp-file "defuns-test-nopy" t)))
    (unwind-protect
        (let ((fpath (expand-file-name "mod.py" root)))
          (with-temp-file fpath (insert ""))
          (should (null (sta:get-file-python-path fpath))))
      (delete-directory root t))))

;;; sta:kill-start-of-line / kill-line-no-kr / delete-line-no-kill

(ert-deftest defuns-test-kill-start-of-line ()
  (with-temp-buffer
    (insert "hello world")
    (goto-char (+ (point-min) 5))
    (sta:kill-start-of-line)
    (should (equal (buffer-string) " world"))))

(ert-deftest defuns-test-kill-line-no-kr ()
  (with-temp-buffer
    (insert "hello world")
    (goto-char (+ (point-min) 5))
    (let ((kill-ring nil))
      (sta:kill-line-no-kr)
      (should (equal (buffer-string) "hello"))
      (should (null kill-ring)))))

(ert-deftest defuns-test-delete-line-no-kill ()
  (with-temp-buffer
    (insert "first\nsecond")
    (goto-char (point-min))
    (let ((kill-ring nil))
      (sta:delete-line-no-kill)
      (should (equal (buffer-string) "second"))
      (should (null kill-ring)))))

;;; sta:copy-line

(ert-deftest defuns-test-copy-line ()
  (with-temp-buffer
    (insert "line one\nline two\n")
    (goto-char (point-min))
    (let ((kill-ring nil))
      (sta:copy-line)
      (should (equal (current-kill 0) "line one\n"))
      (should (equal (buffer-string) "line one\nline two\n")))))

;;; sta:move-line-up / sta:move-line-down

(ert-deftest defuns-test-move-line-up ()
  (with-temp-buffer
    (fundamental-mode)
    (insert "first\nsecond\n")
    (goto-char (point-min))
    (forward-line 1)
    (sta:move-line-up)
    (should (equal (buffer-string) "second\nfirst\n"))))

(ert-deftest defuns-test-move-line-down ()
  (with-temp-buffer
    (fundamental-mode)
    (insert "first\nsecond\n")
    (goto-char (point-min))
    (sta:move-line-down)
    (should (equal (buffer-string) "second\nfirst\n"))))

;;; sta:go-to-scratch / sta:go-to-text-scratch

(ert-deftest defuns-test-go-to-scratch ()
  (let ((scratch (get-buffer-create "*scratch*")))
    (save-window-excursion
      (with-temp-buffer
        (sta:go-to-scratch)
        (should (eq (current-buffer) scratch))))))

(ert-deftest defuns-test-go-to-text-scratch ()
  (unwind-protect
      (save-window-excursion
        (sta:go-to-text-scratch)
        (should (equal (buffer-name) "*itchy-scratch*"))
        (should (eq major-mode 'text-mode)))
    (when (get-buffer "*itchy-scratch*")
      (kill-buffer "*itchy-scratch*"))))

;;; sta:reset-zoom

(ert-deftest defuns-test-reset-zoom ()
  (with-temp-buffer
    (text-scale-set 3)
    (sta:reset-zoom)
    (should (= text-scale-mode-amount 0))))

;;; sta:copy-as-kill

(ert-deftest defuns-test-copy-as-kill-file-path ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/some/path/file.txt")
          (kill-ring nil))
      (sta:copy-as-kill 'file-path)
      (should (equal (current-kill 0) "/tmp/some/path/file.txt")))))

(ert-deftest defuns-test-copy-as-kill-file-name ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/some/path/file.txt")
          (kill-ring nil))
      (sta:copy-as-kill 'file-name)
      (should (equal (current-kill 0) "file.txt")))))

(ert-deftest defuns-test-copy-as-kill-directory ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/some/path/file.txt")
          (kill-ring nil))
      (sta:copy-as-kill 'directory)
      (should (equal (current-kill 0) "/tmp/some/path/")))))

(ert-deftest defuns-test-copy-as-kill-dired-uses-file-at-point ()
  (with-temp-buffer
    (let ((kill-ring nil))
      (setq major-mode 'dired-mode)
      (cl-letf (((symbol-function 'dired-get-filename)
                 (lambda (&rest _) "/tmp/dired/file.txt")))
        (sta:copy-as-kill 'file-path))
      (should (equal (current-kill 0) "/tmp/dired/file.txt")))))

(ert-deftest defuns-test-copy-as-kill-python-path ()
  (defuns-tests--with-python-project "pkg/mod.py"
    (with-temp-buffer
      (let ((buffer-file-name fpath)
            (kill-ring nil))
        (sta:copy-as-kill 'python-path)
        (should (equal (current-kill 0) "pkg.mod"))))))

;;; sta:buffer-path

(ert-deftest defuns-test-buffer-path-projectile-project ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'projectile-project-p) (lambda () t))
              ((symbol-function 'projectile-project-root) (lambda () "/proj/root/")))
      (should (equal (sta:buffer-path) "/proj/root/")))))

(ert-deftest defuns-test-buffer-path-non-project-file ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/some/path/file.txt"))
      (cl-letf (((symbol-function 'projectile-project-p) (lambda () nil)))
        (should (equal (sta:buffer-path) "/tmp/some/path/"))))))

(ert-deftest defuns-test-buffer-path-no-file-no-project ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'projectile-project-p) (lambda () nil)))
      (should (null (sta:buffer-path))))))

;;; sta:nuke-stale-elc

(ert-deftest defuns-test-nuke-stale-elc-deletes-elc-files ()
  (let ((root (make-temp-file "defuns-test-elc" t)))
    (unwind-protect
        (let* ((elpa (expand-file-name "elpa" root))
               (elc-file (expand-file-name "pkg/foo.elc" elpa))
               (el-file (expand-file-name "pkg/foo.el" elpa)))
          (make-directory (file-name-directory elc-file) t)
          (with-temp-file elc-file (insert ""))
          (with-temp-file el-file (insert ""))
          (let ((user-emacs-directory root))
            (sta:nuke-stale-elc))
          (should-not (file-exists-p elc-file))
          (should (file-exists-p el-file)))
      (delete-directory root t))))

;;; sta:recompile-packages / sta:refresh-package-bytecode

(ert-deftest defuns-test-recompile-packages-compiles-elpa-and-straight-build ()
  (let* ((root (make-temp-file "defuns-test-recompile" t))
         (build (expand-file-name "straight/build" root))
         (user-emacs-directory root)
         elpa-recompiled compiled-dirs)
    (unwind-protect
        (progn
          (make-directory build t)
          (cl-letf (((symbol-function 'package-recompile-all)
                     (lambda () (setq elpa-recompiled t)))
                    ((symbol-function 'byte-recompile-directory)
                     (lambda (dir &rest _) (push dir compiled-dirs))))
            (sta:recompile-packages))
          (should elpa-recompiled)
          (should (member build (mapcar #'directory-file-name compiled-dirs))))
      (delete-directory root t))))

(ert-deftest defuns-test-recompile-packages-skips-missing-straight-build ()
  (let* ((root (make-temp-file "defuns-test-recompile" t))
         (user-emacs-directory root)
         compiled-dirs)
    (unwind-protect
        (cl-letf (((symbol-function 'package-recompile-all) #'ignore)
                  ((symbol-function 'byte-recompile-directory)
                   (lambda (dir &rest _) (push dir compiled-dirs))))
          (sta:recompile-packages)
          (should-not compiled-dirs))
      (delete-directory root t))))

(ert-deftest defuns-test-refresh-package-bytecode-nukes-then-recompiles ()
  (let (calls)
    (cl-letf (((symbol-function 'sta:nuke-stale-elc)
               (lambda () (push 'nuke calls)))
              ((symbol-function 'sta:recompile-packages)
               (lambda () (push 'recompile calls))))
      (sta:refresh-package-bytecode))
    (should (equal (nreverse calls) '(nuke recompile)))))

;;; sta:native-comp-busy-p / sta:after-native-comp

(defvar comp-files-queue)
(defvar comp-async-compilations)
(defvar native-comp-async-all-done-hook)

(ert-deftest defuns-test-native-comp-busy-p-reflects-queue-and-jobs ()
  (let ((comp-files-queue nil)
        (comp-async-compilations (make-hash-table :test 'equal)))
    (should-not (sta:native-comp-busy-p))
    (let ((comp-files-queue '("foo.el")))
      (should (sta:native-comp-busy-p)))
    (puthash "foo.el" 'proc comp-async-compilations)
    (should (sta:native-comp-busy-p))))

(ert-deftest defuns-test-after-native-comp-runs-now-when-idle ()
  (let ((comp-files-queue nil)
        (comp-async-compilations (make-hash-table :test 'equal))
        (native-comp-async-all-done-hook nil)
        ran)
    (sta:after-native-comp (lambda () (setq ran t)))
    (should ran)
    (should-not native-comp-async-all-done-hook)))

(ert-deftest defuns-test-after-native-comp-defers-once-when-busy ()
  (let ((comp-files-queue '("foo.el"))
        (comp-async-compilations (make-hash-table :test 'equal))
        (native-comp-async-all-done-hook nil)
        (count 0))
    (sta:after-native-comp (lambda () (cl-incf count)))
    (should (= count 0))
    (should (= (length native-comp-async-all-done-hook) 1))
    (run-hooks 'native-comp-async-all-done-hook)
    (run-hooks 'native-comp-async-all-done-hook)
    (should (= count 1))
    (should-not native-comp-async-all-done-hook)))

;;; sta:package-upgradable / sta:package-install-upgrades

(require 'package)

(defun defuns-tests--desc (name version)
  (package-desc-create :name name :version (version-to-list version)
                       :kind 'tar :archive "melpa"))

(ert-deftest defuns-test-package-upgradable-lists-only-newer-archive-versions ()
  (let ((package-alist `((a ,(defuns-tests--desc 'a "1.0"))
                         (b ,(defuns-tests--desc 'b "2.0"))
                         (c ,(defuns-tests--desc 'c "1.0"))))
        (package-archive-contents `((a ,(defuns-tests--desc 'a "1.1"))
                                    (b ,(defuns-tests--desc 'b "2.0")))))
    (should (equal (sta:package-upgradable) '((a "1.0" "1.1"))))))

(ert-deftest defuns-test-package-install-upgrades-deletes-only-older-versions ()
  (let* ((old (defuns-tests--desc 'a "1.0"))
         (new (defuns-tests--desc 'a "1.1"))
         (package-alist (list (list 'a old)))
         (package-archive-contents (list (list 'a new)))
         installed deleted)
    (cl-letf (((symbol-function 'package-install)
               (lambda (desc &rest _)
                 (push desc installed)
                 (push desc (cdr (assq 'a package-alist)))))
              ((symbol-function 'package-delete)
               (lambda (desc &rest _) (push desc deleted))))
      (should-not (sta:package-install-upgrades '(a))))
    (should (equal installed (list new)))
    (should (equal deleted (list old)))))

(ert-deftest defuns-test-package-install-upgrades-skips-already-current ()
  ;; An earlier install may have pulled this one in as a dependency.
  (let* ((cur (defuns-tests--desc 'a "1.1"))
         (package-alist (list (list 'a cur)))
         (package-archive-contents (list (list 'a cur)))
         called)
    (cl-letf (((symbol-function 'package-install) (lambda (&rest _) (setq called t)))
              ((symbol-function 'package-delete) (lambda (&rest _) (setq called t))))
      (should-not (sta:package-install-upgrades '(a))))
    (should-not called)))

(ert-deftest defuns-test-package-install-upgrades-reports-failures-and-continues ()
  (let* ((package-alist (list (list 'a (defuns-tests--desc 'a "1.0"))
                              (list 'b (defuns-tests--desc 'b "1.0"))))
         (package-archive-contents (list (list 'a (defuns-tests--desc 'a "1.1"))
                                         (list 'b (defuns-tests--desc 'b "1.1"))))
         installed)
    (cl-letf (((symbol-function 'package-install)
               (lambda (desc &rest _)
                 (when (eq (package-desc-name desc) 'a) (error "boom"))
                 (push (package-desc-name desc) installed)))
              ((symbol-function 'package-delete) #'ignore)
              ((symbol-function 'message) #'ignore))
      (should (equal (sta:package-install-upgrades '(a b)) '(a))))
    (should (equal installed '(b)))))

;;; sta:package-batch

(ert-deftest defuns-test-package-batch-runs-batch-emacs-and-reports-exit ()
  (let (cmd sentinel result)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq cmd (plist-get args :command)
                       sentinel (plist-get args :sentinel))
                 'fake-proc))
              ((symbol-function 'process-status) (lambda (_) 'exit))
              ((symbol-function 'process-exit-status) (lambda (_) 0)))
      (sta:package-batch " *defuns-test-batch*" '((foo 1))
                         (lambda (ok buf) (setq result (list ok (bufferp buf)))))
      (should (member "--batch" cmd))
      (should (string-match-p "(foo 1)" (car (last cmd))))
      (should (string-match-p "package-initialize" (car (last cmd))))
      (funcall sentinel 'fake-proc "finished\n")
      (should (equal result '(t t))))
    (when (get-buffer " *defuns-test-batch*")
      (kill-buffer " *defuns-test-batch*"))))

(ert-deftest defuns-test-package-batch-sentinel-ignores-running-state ()
  (let (sentinel called)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args) (setq sentinel (plist-get args :sentinel)) 'p))
              ((symbol-function 'process-status) (lambda (_) 'run)))
      (sta:package-batch " *defuns-test-batch*" nil (lambda (&rest _) (setq called t)))
      (funcall sentinel 'p "stopped\n"))
    (should-not called)
    (kill-buffer " *defuns-test-batch*")))

;;; sta:package-upgrade-all

(defmacro defuns-tests--with-batch-capture (&rest body)
  "Run BODY with `sta:package-batch' recording calls in `batches'."
  `(let (batches)
     (cl-letf (((symbol-function 'sta:package-batch)
                (lambda (name forms callback)
                  (push (list name forms callback) batches))))
       ,@body)))

(ert-deftest defuns-test-package-upgrade-all-does-not-block-and-installs-after-confirm ()
  (defuns-tests--with-batch-capture
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
             ((symbol-function 'message) #'ignore))
     (sta:package-upgrade-all)
     (should (= (length batches) 1))
     (let ((buf (generate-new-buffer " *defuns-test-check*")))
       (unwind-protect
           (progn
             (with-current-buffer buf
               (insert "noise\nsta:result ((a \"1.0\" \"1.1\"))\n"))
             (funcall (nth 2 (car batches)) t buf))
         (kill-buffer buf)))
     (should (= (length batches) 2))
     (should (string-match-p (regexp-quote "(sta:package-install-upgrades '(a))")
                             (prin1-to-string (nth 1 (car batches))))))))

(ert-deftest defuns-test-package-upgrade-all-declined-installs-nothing ()
  (defuns-tests--with-batch-capture
   (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) nil))
             ((symbol-function 'message) #'ignore))
     (sta:package-upgrade-all)
     (let ((buf (generate-new-buffer " *defuns-test-check*")))
       (unwind-protect
           (progn
             (with-current-buffer buf (insert "sta:result ((a \"1.0\" \"1.1\"))\n"))
             (funcall (nth 2 (car batches)) t buf))
         (kill-buffer buf)))
     (should (= (length batches) 1)))))

(ert-deftest defuns-test-package-upgrade-all-up-to-date-installs-nothing ()
  (defuns-tests--with-batch-capture
   (let (msgs)
     (cl-letf (((symbol-function 'message)
                (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
       (sta:package-upgrade-all)
       (let ((buf (generate-new-buffer " *defuns-test-check*")))
         (unwind-protect
             (progn
               (with-current-buffer buf (insert "sta:result nil\n"))
               (funcall (nth 2 (car batches)) t buf))
           (kill-buffer buf)))
       (should (= (length batches) 1))
       (should (member "All packages are up to date" msgs))))))

;;; sta:file-line-reference

(defmacro defuns-tests--with-project-buffer (file &rest body)
  "Run BODY in a temp buffer of five lines visiting FILE in project /proj/root/."
  (declare (indent 1))
  `(with-temp-buffer
     (insert "one\ntwo\nthree\nfour\nfive\n")
     (let ((buffer-file-name ,file))
       (cl-letf (((symbol-function 'projectile-project-p) (lambda () t))
                 ((symbol-function 'projectile-project-root) (lambda () "/proj/root/")))
         ,@body))))

(defun defuns-tests--goto-line (n)
  (goto-char (point-min))
  (forward-line (1- n)))

(ert-deftest defuns-test-file-line-reference-current-line ()
  (defuns-tests--with-project-buffer "/proj/root/sub/file.el"
    (defuns-tests--goto-line 3)
    (should (equal (sta:file-line-reference buffer-file-name) "sub/file.el:3"))))

(ert-deftest defuns-test-file-line-reference-region ()
  (defuns-tests--with-project-buffer "/proj/root/sub/file.el"
    (defuns-tests--goto-line 2)
    (set-mark (point))
    (defuns-tests--goto-line 4)
    (end-of-line)
    (activate-mark)
    (should (equal (sta:file-line-reference buffer-file-name) "sub/file.el:2-4"))))

(ert-deftest defuns-test-file-line-reference-region-ending-at-line-start ()
  (defuns-tests--with-project-buffer "/proj/root/sub/file.el"
    (defuns-tests--goto-line 2)
    (set-mark (point))
    (defuns-tests--goto-line 5)
    (activate-mark)
    (should (equal (sta:file-line-reference buffer-file-name) "sub/file.el:2-4"))))

(ert-deftest defuns-test-file-line-reference-region-within-one-line ()
  (defuns-tests--with-project-buffer "/proj/root/sub/file.el"
    (defuns-tests--goto-line 3)
    (set-mark (point))
    (end-of-line)
    (activate-mark)
    (should (equal (sta:file-line-reference buffer-file-name) "sub/file.el:3"))))

(ert-deftest defuns-test-file-line-reference-outside-project ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (let ((buffer-file-name "/tmp/loose/file.el"))
      (cl-letf (((symbol-function 'projectile-project-p) (lambda () nil)))
        (defuns-tests--goto-line 2)
        (should (equal (sta:file-line-reference buffer-file-name)
                       "/tmp/loose/file.el:2"))))))

(ert-deftest defuns-test-copy-as-kill-line-reference ()
  (defuns-tests--with-project-buffer "/proj/root/sub/file.el"
    (defuns-tests--goto-line 3)
    (let ((kill-ring nil))
      (sta:copy-as-kill 'line-reference)
      (should (equal (current-kill 0) "sub/file.el:3")))))

;;; sta:copy-as-kill (remaining branches)

(ert-deftest defuns-test-copy-as-kill-python-import ()
  (defuns-tests--with-python-project "pkg/mod.py"
    (with-temp-buffer
      (let ((buffer-file-name fpath)
            (kill-ring nil))
        (sta:copy-as-kill 'python-import)
        (should (equal (current-kill 0) "from pkg.mod import "))))))

(ert-deftest defuns-test-copy-as-kill-buffer-name ()
  (with-temp-buffer
    (rename-buffer "my-special-buffer" t)
    (let ((kill-ring nil))
      (sta:copy-as-kill 'buffer-name)
      (should (equal (current-kill 0) "my-special-buffer")))))

(ert-deftest defuns-test-copy-as-kill-major-mode ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (let ((kill-ring nil))
      (sta:copy-as-kill 'major-mode)
      (should (equal (current-kill 0) "emacs-lisp-mode")))))

(ert-deftest defuns-test-copy-as-kill-without-file-does-not-kill ()
  (with-temp-buffer
    (let ((kill-ring nil) (msg nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
        (sta:copy-as-kill 'file-path))
      (should (null kill-ring))
      (should (equal msg "Nothing to copy")))))

(ert-deftest defuns-test-copy-as-kill-outside-python-project-does-not-kill ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/not-a-project/mod.py")
          (kill-ring nil))
      (cl-letf (((symbol-function 'message) #'ignore))
        (sta:copy-as-kill 'python-import))
      (should (null kill-ring)))))

;;; sta:find-file-dired

(ert-deftest defuns-test-find-file-dired-with-dir ()
  (let (called)
    (cl-letf (((symbol-function 'sta:buffer-path) (lambda () "/some/dir/"))
              ((symbol-function 'find-dired) (lambda (dir args) (setq called (list dir args)))))
      (sta:find-file-dired "*.py")
      (should (equal called (list "/some/dir/" (concat "-name " (shell-quote-argument "*.py"))))))))

(ert-deftest defuns-test-find-file-dired-no-dir ()
  (let (msg)
    (cl-letf (((symbol-function 'sta:buffer-path) (lambda () nil))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (sta:find-file-dired "*.py")
      (should (equal msg "No valid directory found.")))))

;;; sta:zone-choose

(ert-deftest defuns-test-zone-choose ()
  (require 'zone)
  (let (captured)
    (cl-letf (((symbol-function 'zone) (lambda () (setq captured zone-programs))))
      (sta:zone-choose "zone-pgm-jitter")
      (should (equal captured '(zone-pgm-jitter))))))

;;; sta:prev-window

(ert-deftest defuns-test-prev-window ()
  (let (arg)
    (cl-letf (((symbol-function 'other-window) (lambda (n) (setq arg n))))
      (sta:prev-window)
      (should (= arg -1)))))

;;; er-byte-compile-init-dir

(ert-deftest defuns-test-byte-compile-init-dir ()
  (let (args)
    (cl-letf (((symbol-function 'byte-recompile-directory) (lambda (&rest a) (setq args a))))
      (er-byte-compile-init-dir)
      (should (equal args (list user-emacs-directory 0))))))

;;; sta:diff-last-two-kills

(ert-deftest defuns-test-diff-last-two-kills ()
  (let (diff-args)
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'diff) (lambda (old new &rest args) (setq diff-args (list old new args)))))
            ;; current-kill reads via kill-ring-yank-pointer, not kill-ring
            ;; directly, so both need to be bound together
            (let* ((kill-ring (list "second-kill" "first-kill"))
                   (kill-ring-yank-pointer kill-ring))
              (sta:diff-last-two-kills)))
          (should (equal diff-args '("/tmp/old-kill" "/tmp/new-kill" ("-u" t))))
          (should (equal (with-temp-buffer (insert-file-contents "/tmp/new-kill") (buffer-string))
                          "second-kill"))
          (should (equal (with-temp-buffer (insert-file-contents "/tmp/old-kill") (buffer-string))
                          "first-kill")))
      (when (file-exists-p "/tmp/new-kill") (delete-file "/tmp/new-kill"))
      (when (file-exists-p "/tmp/old-kill") (delete-file "/tmp/old-kill")))))

;;; sta:reformat-xml

(ert-deftest defuns-test-reformat-xml ()
  (with-temp-buffer
    (insert "<a><b>1</b></a>")
    (sgml-mode)
    (sta:reformat-xml)
    (should (string-match-p "<a>" (buffer-string)))
    (should (string-match-p "<b>1" (buffer-string)))))

;;; sta:ascii-translit-region / sta:snakecase-translit-region

(ert-deftest defuns-test-ascii-translit-region ()
  (with-temp-buffer
    (let (cmd)
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (start end command &optional _out replace &rest _)
                   (setq cmd command)
                   (when replace (delete-region start end) (goto-char start) (insert "translit-result")))))
        (insert "hello")
        (sta:ascii-translit-region (point-min) (point-max))
        (should (equal cmd "iconv -t ASCII//TRANSLIT"))
        (should (equal (buffer-string) "translit-result"))))))

(ert-deftest defuns-test-snakecase-translit-region ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'shell-command-on-region)
               (lambda (start end command &optional _out replace &rest _)
                 (when replace (delete-region start end) (goto-char start) (insert "hello world")))))
      (insert "Hello World")
      (sta:snakecase-translit-region (point-min) (point-max))
      (should (equal (buffer-string) "hello_world")))))

;;; bookmark helpers

(ert-deftest defuns-test-ido-switch-bookmark ()
  (let (jumped)
    (cl-letf (((symbol-function 'bookmark-all-names) (lambda () '("a" "b")))
              ((symbol-function 'completing-read) (lambda (&rest _) "a"))
              ((symbol-function 'bookmark-jump) (lambda (name) (setq jumped name))))
      (sta:ido-switch-bookmark)
      (should (equal jumped "a")))))

(ert-deftest defuns-test-ido-delete-bookmark ()
  (let (deleted)
    (cl-letf (((symbol-function 'bookmark-all-names) (lambda () '("a" "b")))
              ((symbol-function 'completing-read) (lambda (&rest _) "b"))
              ((symbol-function 'bookmark-delete) (lambda (name) (setq deleted name))))
      (sta:ido-delete-bookmark)
      (should (equal deleted "b")))))

(ert-deftest defuns-test-projectile-bookmark-set ()
  (let (set-name)
    (cl-letf (((symbol-function 'bookmark-set) (lambda (name) (setq set-name name))))
      (sta:projectile-bookmark-set "myproj/")
      (should (equal set-name "myproj/")))))

;;; sta:yank-pop

(ert-deftest defuns-test-yank-pop ()
  (with-temp-buffer
    (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "picked-entry")))
      (sta:yank-pop))
    (should (equal (buffer-string) "picked-entry"))))

;;; sta:tree

(ert-deftest defuns-test-tree ()
  (provide 'treemacs)
  (let (called)
    (cl-letf (((symbol-function 'treemacs-add-and-display-current-project-exclusively)
               (lambda () (setq called t))))
      (sta:tree)
      (should called))))

;;; sta:get-term

(ert-deftest defuns-test-get-term-switches-to-existing-term ()
  (let ((term-buf (generate-new-buffer "*fake-vterm*")))
    (unwind-protect
        (progn
          (with-current-buffer term-buf (setq major-mode 'vterm-mode))
          (cl-letf (((symbol-function 'multi-vterm) (lambda (&rest _) (error "should not be called"))))
            (with-temp-buffer
              (sta:get-term)
              (should (eq (current-buffer) term-buf)))))
      (kill-buffer term-buf))))

(ert-deftest defuns-test-get-term-spawns-when-none-found ()
  (let (called)
    (cl-letf (((symbol-function 'multi-vterm) (lambda (&rest _) (setq called t))))
      (with-temp-buffer
        (sta:get-term)
        (should called)))))

(ert-deftest defuns-test-get-term-spawns-when-already-in-vterm ()
  (let ((term-buf (generate-new-buffer "*fake-vterm2*")) called)
    (unwind-protect
        (progn
          (with-current-buffer term-buf (setq major-mode 'vterm-mode))
          (cl-letf (((symbol-function 'multi-vterm) (lambda (&rest _) (setq called t))))
            (with-current-buffer term-buf
              (sta:get-term)
              (should called))))
      (kill-buffer term-buf))))

;;; window-split commands (split-window-* work fine in plain -batch)

(ert-deftest defuns-test-two-col-split ()
  (save-window-excursion
    (delete-other-windows)
    (sta:two-col-split)
    (should (= (length (window-list)) 2))))

(ert-deftest defuns-test-epic-split ()
  (save-window-excursion
    (delete-other-windows)
    (cl-letf (((symbol-function 'multi-vterm)
               (lambda (&rest _) (switch-to-buffer (generate-new-buffer "*fake-vterm*")))))
      (unwind-protect
          (progn
            (sta:epic-split)
            (should (= (length (window-list)) 3)))
        (when (get-buffer "*fake-vterm*") (kill-buffer "*fake-vterm*"))))))

(ert-deftest defuns-test-wterm-split ()
  (save-window-excursion
    (delete-other-windows)
    (cl-letf (((symbol-function 'multi-vterm)
               (lambda (&rest _) (switch-to-buffer (generate-new-buffer "*fake-vterm2*")))))
      (unwind-protect
          (progn
            (sta:wterm-split)
            (should (= (length (window-list)) 2)))
        (when (get-buffer "*fake-vterm2*") (kill-buffer "*fake-vterm2*"))))))

;;; sta:awesome-run / browser launchers

(ert-deftest defuns-test-awesome-run ()
  (let (mp-args cp-args)
    (cl-letf (((symbol-function 'make-process) (lambda (&rest args) (setq mp-args args)))
              ((symbol-function 'call-process) (lambda (&rest args) (setq cp-args args))))
      (sta:awesome-run "echo hi" 4)
      (should (equal (plist-get mp-args :command) (list shell-file-name shell-command-switch "echo hi")))
      (should (equal (car (last cp-args))
                      "awesome-client 'awful.screen.focused().tags[4]:view_only()'")))))

(ert-deftest defuns-test-vivaldi-calls-awesome-run ()
  (let (cap)
    (cl-letf (((symbol-function 'sta:awesome-run) (lambda (cmd tag) (setq cap (list cmd tag)))))
      (sta:vivaldi "https://x.com")
      (should (equal cap '("vivaldi https\\://x.com > /dev/null" 4))))))

(ert-deftest defuns-test-firefox-calls-awesome-run ()
  (let (cap)
    (cl-letf (((symbol-function 'sta:awesome-run) (lambda (cmd tag) (setq cap (list cmd tag)))))
      (sta:firefox "https://y.com")
      (should (equal cap '("firefox --new-tab https\\://y.com > /dev/null" 3))))))

(ert-deftest defuns-test-google-uses-vivaldi ()
  (let (cap)
    (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
      (sta:google "foo bar")
      (should (equal cap "https://www.google.com/search?q=foo bar")))))

(ert-deftest defuns-test-translate-uses-vivaldi ()
  (let (cap)
    (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
      (sta:translate "cs" "en" "ahoj")
      (should (equal cap "http://translate.google.com/#cs/en/ahoj")))))

(ert-deftest defuns-test-translate-to-en-uses-translate ()
  (let (cap)
    (cl-letf (((symbol-function 'sta:translate) (lambda (from to str) (setq cap (list from to str)))))
      (sta:translate-to-en "ahoj")
      (should (equal cap '("cs" "en" "ahoj"))))))

(ert-deftest defuns-test-region-to-browser ()
  (with-temp-buffer
    (let (cap)
      (insert "hello region")
      (cl-letf (((symbol-function 'sta:firefox) (lambda (s &rest _) (setq cap s))))
        (sta:region-to-browser (point-min) (point-max)))
      (should (equal cap "hello region")))))

(ert-deftest defuns-test-show-http-response-in-browser-no-buffer ()
  (should-not (get-buffer "*HTTP Response*"))
  (let (msg)
    (cl-letf (((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (sta:show-http-response-in-browser))
    (should (equal msg "No *HTTP Response* buffer found, sorry."))))

(ert-deftest defuns-test-show-http-response-in-browser-with-buffer ()
  (let ((buf (generate-new-buffer "*HTTP Response*")) fname)
    (with-current-buffer buf (insert "<html>hi</html>"))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'sta:firefox) (lambda (f &rest _) (setq fname f))))
            (sta:show-http-response-in-browser))
          (should (equal fname "/tmp/emacs_http_response.html"))
          (should (file-exists-p fname))
          (should-not (buffer-live-p buf)))
      (when (file-exists-p "/tmp/emacs_http_response.html")
        (delete-file "/tmp/emacs_http_response.html")))))

;;; sta:vc-forge-type / sta:vc-web-repo-url / sta:goto-forge-*
;;
;; git-link is a real dependency here (not stubbed) - `require'd directly
;; since these tests exercise git-link's own remote-parsing/host-detection
;; logic together with the sta: wrappers built on top of it. Only the two
;; functions that shell out to `git' (git-link--remote / git-link--remote-url)
;; are mocked, so real parsing/handler-lookup logic still runs.

(require 'git-link)
(require 'magit-log)
(require 'magit-files)

;;; sta:git-history-dwim

(ert-deftest defuns-test-git-history-dwim-uses-current-line-without-region ()
  (with-temp-buffer
    (insert "one\ntwo\nthree\n")
    (goto-char (point-min))
    (forward-line 1)
    (let (args)
      (cl-letf (((symbol-function 'magit-log-buffer-file)
                 (lambda (&rest call-args) (setq args call-args))))
        (sta:git-history-dwim))
      (should (equal args '(nil 2 2))))))

(ert-deftest defuns-test-git-history-dwim-uses-selected-lines ()
  (with-temp-buffer
    (let ((buffer-file-name "/tmp/example")
          (transient-mark-mode t))
      (insert "one\ntwo\nthree\n")
      (goto-char (point-min))
      (push-mark (point) t t)
      (forward-line 2)
      (let (args)
        (cl-letf (((symbol-function 'magit-log-buffer-file)
                   (lambda (&rest call-args) (setq args call-args))))
          (sta:git-history-dwim))
        (should (equal args '(nil 1 2)))))))

;;; sta:git-browse-revisions

(ert-deftest defuns-test-git-browse-revisions-starts-at-previous-blob ()
  (let (called)
    (cl-letf (((symbol-function 'magit-blob-previous)
               (lambda () (setq called t))))
      (sta:git-browse-revisions))
    (should called)))

(defmacro defuns-test--with-remote-url (url &rest body)
  "Run BODY with the current repo's resolved remote URL mocked to URL."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'git-link--remote) (lambda () "origin"))
             ((symbol-function 'git-link--remote-url) (lambda (&rest _) ,url)))
     ,@body))

(ert-deftest defuns-test-vc-forge-type-github-ssh ()
  (defuns-test--with-remote-url "git@github.com:someuser/somerepo.git"
    (should (eq (sta:vc-forge-type) 'github))))

(ert-deftest defuns-test-vc-forge-type-github-https ()
  (defuns-test--with-remote-url "https://github.com/someuser/somerepo.git"
    (should (eq (sta:vc-forge-type) 'github))))

(ert-deftest defuns-test-vc-forge-type-gitlab ()
  (defuns-test--with-remote-url "git@gitlab.com:someuser/somerepo.git"
    (should (eq (sta:vc-forge-type) 'gitlab))))

(ert-deftest defuns-test-vc-forge-type-codeberg-is-gitea-family ()
  ;; codeberg.org runs Forgejo; git-link (and thus we) treat it as the
  ;; canonical example of the gitea/forgejo URL scheme
  (defuns-test--with-remote-url "git@codeberg.org:someuser/somerepo.git"
    (should (eq (sta:vc-forge-type) 'gitea))))

(ert-deftest defuns-test-vc-forge-type-bitbucket ()
  (defuns-test--with-remote-url "git@bitbucket.org:someuser/somerepo.git"
    (should (eq (sta:vc-forge-type) 'bitbucket))))

(ert-deftest defuns-test-vc-forge-type-sourcehut ()
  (defuns-test--with-remote-url "git@git.sr.ht:~someuser/somerepo"
    (should (eq (sta:vc-forge-type) 'sourcehut))))

(ert-deftest defuns-test-vc-forge-type-unrecognized-host ()
  (defuns-test--with-remote-url "git@git.unknown-host.test:someuser/somerepo.git"
    (should (null (sta:vc-forge-type)))))

(ert-deftest defuns-test-vc-forge-type-self-hosted-registered-via-raw-alist ()
  ;; advanced/manual fallback: directly registering with git-link's own
  ;; alists (e.g. for a forge outside sta:vc-forge-alist) still works
  (let ((git-link-remote-alist (cons '("git\\.mycompany\\.com" git-link-gitea) git-link-remote-alist)))
    (defuns-test--with-remote-url "git@git.mycompany.com:someteam/somerepo.git"
      (should (eq (sta:vc-forge-type) 'gitea)))))

;;; sta:forge-type dir-local + sta:vc-forge-alist-driven registration
;;
;; This is the primary, documented self-hosted-forge mechanism (see
;; sta:forge-type's docstring and the .dir-locals.el note in global.el) -
;; unlike the raw-alist test above, the user only names the forge software;
;; the hostname is read from the (mocked) git remote automatically.

(ert-deftest defuns-test-vc-forge-type-dir-local-registers-and-resolves ()
  (let ((sta:forge-type 'gitea))
    (defuns-test--with-remote-url "git@git.mycompany.com:someteam/somerepo.git"
      (should (eq (sta:vc-forge-type) 'gitea))
      (should (equal (sta:vc-web-repo-url) "https://git.mycompany.com/someteam/somerepo")))))

(ert-deftest defuns-test-vc-forge-type-forgejo-alias-normalizes-to-gitea ()
  (let ((sta:forge-type 'forgejo))
    (defuns-test--with-remote-url "git@git.mycompany.com:someteam/somerepo.git"
      (should (eq (sta:vc-forge-type) 'gitea)))))

(ert-deftest defuns-test-vc-forge-type-dir-local-covers-multiple-hosts-independently ()
  ;; the /www/vitek use case: one sta:forge-type setting, many repos with
  ;; different hostnames/paths, each resolved from its own actual remote
  (let ((sta:forge-type 'forgejo))
    (defuns-test--with-remote-url "git@code.ciw.cz:ciw/agent-skills.git"
      (should (equal (sta:vc-web-repo-url) "https://code.ciw.cz/ciw/agent-skills")))
    (defuns-test--with-remote-url "git@code.ciw.cz:yg/infra.git"
      (should (equal (sta:vc-web-repo-url) "https://code.ciw.cz/yg/infra")))))

(ert-deftest defuns-test-vc-forge-type-unknown-value-errors ()
  (let ((sta:forge-type 'not-a-real-forge))
    (defuns-test--with-remote-url "git@git.mycompany.com:someteam/somerepo.git"
      (should-error (sta:vc-forge-type) :type 'user-error))))

(ert-deftest defuns-test-goto-forge-file-honors-forge-type-dir-local ()
  (let ((sta:forge-type 'gitea)
        (git-link-remote-alist nil))
    (defuns-test--with-remote-url "git@git.mycompany.com:someteam/somerepo.git"
      (sta:vc--ensure-forge-registered)
      (should (eq (git-link--handler git-link-remote-alist "git.mycompany.com") 'git-link-gitea)))))

;;; sta:vc-web-repo-url

(ert-deftest defuns-test-vc-web-repo-url-ssh ()
  (defuns-test--with-remote-url "git@github.com:someuser/somerepo.git"
    (should (equal (sta:vc-web-repo-url) "https://github.com/someuser/somerepo"))))

(ert-deftest defuns-test-vc-web-repo-url-https ()
  ;; regression: the old sta:magit-get-github-web-repo-url produced a
  ;; malformed URL for https remotes - git-link's parser handles both
  ;; consistently
  (defuns-test--with-remote-url "https://github.com/someuser/somerepo.git"
    (should (equal (sta:vc-web-repo-url) "https://github.com/someuser/somerepo"))))

(ert-deftest defuns-test-vc-web-repo-url-gitlab ()
  (defuns-test--with-remote-url "git@gitlab.com:someuser/somerepo.git"
    (should (equal (sta:vc-web-repo-url) "https://gitlab.com/someuser/somerepo"))))

(ert-deftest defuns-test-vc-web-repo-url-unrecognized-host-errors ()
  (defuns-test--with-remote-url "git@git.unknown-host.test:someuser/somerepo.git"
    (should-error (sta:vc-web-repo-url) :type 'user-error)))

;;; sta:goto-forge-repo / -issues / -prs / -org

(ert-deftest defuns-test-goto-forge-repo ()
  (let (cap)
    (defuns-test--with-remote-url "git@github.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-repo)))
    (should (equal cap "https://github.com/foo/bar"))))

(ert-deftest defuns-test-goto-forge-issues-github ()
  (let (cap)
    (defuns-test--with-remote-url "git@github.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-issues)))
    (should (equal cap "https://github.com/foo/bar/issues"))))

(ert-deftest defuns-test-goto-forge-issues-gitlab ()
  (let (cap)
    (defuns-test--with-remote-url "git@gitlab.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-issues)))
    (should (equal cap "https://gitlab.com/foo/bar/-/issues"))))

(ert-deftest defuns-test-goto-forge-issues-gitea ()
  (let (cap)
    (defuns-test--with-remote-url "git@codeberg.org:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-issues)))
    (should (equal cap "https://codeberg.org/foo/bar/issues"))))

(ert-deftest defuns-test-goto-forge-issues-bitbucket ()
  (let (cap)
    (defuns-test--with-remote-url "git@bitbucket.org:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-issues)))
    (should (equal cap "https://bitbucket.org/foo/bar/issues"))))

(ert-deftest defuns-test-goto-forge-issues-sourcehut-errors ()
  (defuns-test--with-remote-url "git@git.sr.ht:~foo/bar"
    (should-error (sta:goto-forge-issues) :type 'user-error)))

(ert-deftest defuns-test-goto-forge-prs-github ()
  (let (cap)
    (defuns-test--with-remote-url "git@github.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-prs)))
    (should (equal cap "https://github.com/foo/bar/pulls"))))

(ert-deftest defuns-test-goto-forge-prs-gitlab ()
  (let (cap)
    (defuns-test--with-remote-url "git@gitlab.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-prs)))
    (should (equal cap "https://gitlab.com/foo/bar/-/merge_requests"))))

(ert-deftest defuns-test-goto-forge-prs-gitea ()
  (let (cap)
    (defuns-test--with-remote-url "git@codeberg.org:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-prs)))
    (should (equal cap "https://codeberg.org/foo/bar/pulls"))))

(ert-deftest defuns-test-goto-forge-prs-bitbucket ()
  (let (cap)
    (defuns-test--with-remote-url "git@bitbucket.org:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-prs)))
    (should (equal cap "https://bitbucket.org/foo/bar/pull-requests"))))

(ert-deftest defuns-test-goto-forge-prs-sourcehut-errors ()
  (defuns-test--with-remote-url "git@git.sr.ht:~foo/bar"
    (should-error (sta:goto-forge-prs) :type 'user-error)))

(ert-deftest defuns-test-goto-forge-org ()
  (let (cap)
    (defuns-test--with-remote-url "git@github.com:foo/bar.git"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-org)))
    (should (equal cap "https://github.com/foo"))))

(ert-deftest defuns-test-goto-forge-org-sourcehut ()
  ;; the ~-prefixed sourcehut user segment falls out of plain path
  ;; truncation with no special-casing needed
  (let (cap)
    (defuns-test--with-remote-url "git@git.sr.ht:~foo/bar"
      (cl-letf (((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap url))))
        (sta:goto-forge-org)))
    (should (equal cap "https://git.sr.ht/~foo"))))

;;; sta:goto-forge-file

(ert-deftest defuns-test-goto-forge-file-delegates-to-git-link ()
  (let (called)
    (cl-letf (((symbol-function 'git-link) (lambda (&rest _args) (interactive) (setq called t))))
      (call-interactively #'sta:goto-forge-file))
    (should called)))

;;; sta:rae-wotd

(ert-deftest defuns-test-rae-wotd-success ()
  (let* ((tmpdir (make-temp-file "rae-test" t))
         (html-file (expand-file-name "out.html" tmpdir))
         opened scaled)
    (unwind-protect
        (progn
          (with-temp-file html-file (insert "<html></html>"))
          (cl-letf (((symbol-function 'call-process)
                     (lambda (_prog &optional _infile dest _display &rest _args)
                       (when dest (insert html-file))
                       0))
                    ((symbol-function 'eww-open-file)
                     (lambda (f) (setq opened f) (switch-to-buffer (generate-new-buffer "*eww-fake*"))))
                    ((symbol-function 'text-scale-adjust) (lambda (n) (setq scaled n))))
            (sta:rae-wotd))
          (should (equal opened html-file))
          (should (= scaled 7))
          ;; regression: buffer-display side effects must survive past the
          ;; with-temp-buffer that captures the script's output
          (should (equal (buffer-name) "*RAE-WOTD*")))
      (delete-directory tmpdir t)
      (when (get-buffer "*RAE-WOTD*") (kill-buffer "*RAE-WOTD*")))))

(ert-deftest defuns-test-rae-wotd-script-failure ()
  (let (msg)
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) (insert "boom") 1))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (sta:rae-wotd))
    (should (string-match-p "Failed to execute Python script" msg))))

(ert-deftest defuns-test-rae-wotd-no-html-file ()
  (let (msg)
    (cl-letf (((symbol-function 'call-process) (lambda (&rest _) (insert "/no/such/file.html") 0))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (sta:rae-wotd))
    (should (equal msg "No HTML file returned from the script."))))

;;; sta:sudo-edit

(ert-deftest defuns-test-sudo-edit-no-buffer-file ()
  (with-temp-buffer
    (let (called (buffer-file-name nil))
      (cl-letf (((symbol-function 'ido-read-file-name) (lambda (&rest _) "/some/file"))
                ((symbol-function 'find-file) (lambda (path) (setq called path))))
        (sta:sudo-edit)
        (should (equal called "/sudo:root@localhost:/some/file"))))))

(ert-deftest defuns-test-sudo-edit-with-buffer-file ()
  (with-temp-buffer
    (let (called (buffer-file-name "/tmp/foo.txt"))
      (cl-letf (((symbol-function 'find-alternate-file) (lambda (path) (setq called path))))
        (sta:sudo-edit)
        (should (equal called "/sudo:root@localhost:/tmp/foo.txt"))))))

(ert-deftest defuns-test-sudo-edit-prefix-arg-forces-prompt ()
  (with-temp-buffer
    (let (called (buffer-file-name "/tmp/foo.txt"))
      (cl-letf (((symbol-function 'ido-read-file-name) (lambda (&rest _) "/some/other/file"))
                ((symbol-function 'find-file) (lambda (path) (setq called path))))
        (sta:sudo-edit t)
        (should (equal called "/sudo:root@localhost:/some/other/file"))))))

;;; sta:restart-emacs-daemon

(ert-deftest defuns-test-restart-emacs-daemon-not-a-daemon ()
  (cl-letf (((symbol-function 'daemonp) (lambda () nil)))
    (should-error (sta:restart-emacs-daemon) :type 'user-error)))

(ert-deftest defuns-test-restart-emacs-daemon-via-systemctl ()
  (let (msg)
    (cl-letf (((symbol-function 'daemonp) (lambda () t))
              ((symbol-function 'save-some-buffers) (lambda (&rest _) nil))
              ((symbol-function 'executable-find) (lambda (p) (when (equal p "systemctl") "/usr/bin/systemctl")))
              ((symbol-function 'call-process)
               (lambda (_prog &rest args)
                 (cond ((member "is-active" args) 0) ((member "restart" args) 0))))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (sta:restart-emacs-daemon)
      (should (equal msg "Emacs daemon restart requested")))))

(ert-deftest defuns-test-restart-emacs-daemon-systemctl-restart-fails ()
  (cl-letf (((symbol-function 'daemonp) (lambda () t))
            ((symbol-function 'save-some-buffers) (lambda (&rest _) nil))
            ((symbol-function 'executable-find) (lambda (p) (when (equal p "systemctl") "/usr/bin/systemctl")))
            ((symbol-function 'call-process)
             (lambda (_prog &rest args)
               (cond ((member "is-active" args) 0) ((member "restart" args) 1)))))
    (should-error (sta:restart-emacs-daemon) :type 'user-error)))

(ert-deftest defuns-test-restart-emacs-daemon-fallback-to-nohup ()
  (let (shell-cmd killed)
    (cl-letf (((symbol-function 'daemonp) (lambda () t))
              ((symbol-function 'save-some-buffers) (lambda (&rest _) nil))
              ((symbol-function 'executable-find) (lambda (_p) nil))
              ((symbol-function 'file-executable-p) (lambda (_p) t))
              ((symbol-function 'call-process-shell-command) (lambda (cmd &rest _) (setq shell-cmd cmd)))
              ((symbol-function 'kill-emacs) (lambda (&rest _) (setq killed t))))
      (sta:restart-emacs-daemon)
      (should killed)
      (should (string-match-p "--daemon" shell-cmd)))))

(ert-deftest defuns-test-restart-emacs-daemon-cannot-determine-how ()
  (cl-letf (((symbol-function 'daemonp) (lambda () t))
            ((symbol-function 'save-some-buffers) (lambda (&rest _) nil))
            ((symbol-function 'executable-find) (lambda (_p) nil))
            ((symbol-function 'file-executable-p) (lambda (_p) nil)))
    (should-error (sta:restart-emacs-daemon) :type 'user-error)))

;;; sta:treemacs-ignore-stale-dom

(ert-deftest defuns-test-treemacs-ignore-stale-dom-swallows-dom-error ()
  (should-not (sta:treemacs-ignore-stale-dom
               (lambda (&rest _) (signal 'wrong-type-argument '(treemacs-dom-node nil))))))

(ert-deftest defuns-test-treemacs-ignore-stale-dom-passes-result-and-args ()
  (should (equal '(1 2) (sta:treemacs-ignore-stale-dom #'list 1 2))))

(ert-deftest defuns-test-treemacs-ignore-stale-dom-swallows-project-error ()
  (should-not (sta:treemacs-ignore-stale-dom
               (lambda (&rest _) (signal 'wrong-type-argument '(treemacs-project nil))))))

(ert-deftest defuns-test-treemacs-ignore-stale-dom-keeps-other-errors ()
  (should-error (sta:treemacs-ignore-stale-dom (lambda (&rest _) (error "boom"))))
  (should-error (sta:treemacs-ignore-stale-dom
                 (lambda (&rest _) (signal 'wrong-type-argument '(stringp 1))))
                :type 'wrong-type-argument)
  ;; a real (non-nil) wrong value is a bug, not a stale buffer
  (should-error (sta:treemacs-ignore-stale-dom
                 (lambda (&rest _) (signal 'wrong-type-argument '(treemacs-project 42))))
                :type 'wrong-type-argument))

;;; sta:browse-url-choose

(defun defuns-tests--browse-choice (char)
  "Return (BROWSER . URL) after answering the chooser prompt with CHAR."
  (let (cap)
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) char))
              ((symbol-function 'w3m-browse-url) (lambda (url &rest _) (setq cap (cons 'w3m url))))
              ((symbol-function 'sta:vivaldi) (lambda (url &rest _) (setq cap (cons 'vivaldi url))))
              ((symbol-function 'sta:firefox) (lambda (url &rest _) (setq cap (cons 'firefox url)))))
      (sta:browse-url-choose "https://z.com")
      cap)))

(ert-deftest defuns-test-browse-url-choose-w3m ()
  (should (equal (defuns-tests--browse-choice ?w) '(w3m . "https://z.com"))))

(ert-deftest defuns-test-browse-url-choose-ret-is-internal ()
  (should (equal (defuns-tests--browse-choice ?\r) '(w3m . "https://z.com"))))

(ert-deftest defuns-test-browse-url-choose-vivaldi ()
  (should (equal (defuns-tests--browse-choice ?v) '(vivaldi . "https://z.com"))))

(ert-deftest defuns-test-browse-url-choose-firefox ()
  (should (equal (defuns-tests--browse-choice ?f) '(firefox . "https://z.com"))))

(provide 'defuns-tests)
;;; sta:dimmer-skip-unresolved-face

(ert-deftest defuns-test-dimmer-skip-unresolved-face-swallows-symbol-colors ()
  ;; forge faces use :foreground reset, which dimmer feeds to `color-defined-p'.
  (let ((orig (lambda (_face _frac) (color-defined-p 'reset))))
    (should-not (sta:dimmer-skip-unresolved-face orig 'some-face 0.4))))

(ert-deftest defuns-test-dimmer-skip-unresolved-face-passes-result-through ()
  (let ((orig (lambda (face frac) (list face frac))))
    (should (equal '(some-face 0.4)
                   (sta:dimmer-skip-unresolved-face orig 'some-face 0.4)))))

;;; sta:zone-allowed-p

(ert-deftest defuns-test-zone-allowed-p-no-client-frames ()
  (cl-letf (((symbol-function 'frame-list) (lambda () '(f1)))
            ((symbol-function 'frame-terminal) (lambda (_f) 'initial))
            ((symbol-function 'terminal-name)
             (lambda (_t) "initial_terminal"))
            ((symbol-function 'frame-visible-p) (lambda (_f) t)))
    (should-not (sta:zone-allowed-p))))

(ert-deftest defuns-test-zone-allowed-p-visible-client-frame ()
  (cl-letf (((symbol-function 'frame-list) (lambda () '(f1 f2)))
            ((symbol-function 'frame-terminal) (lambda (f) f))
            ((symbol-function 'terminal-name)
             (lambda (f) (if (eq f 'f1) "initial_terminal" "/dev/pts/3")))
            ((symbol-function 'frame-visible-p) (lambda (_f) t)))
    (should (sta:zone-allowed-p))))

(ert-deftest defuns-test-zone-allowed-p-hidden-client-frame ()
  (cl-letf (((symbol-function 'frame-list) (lambda () '(f1 f2)))
            ((symbol-function 'frame-terminal) (lambda (f) f))
            ((symbol-function 'terminal-name)
             (lambda (f) (if (eq f 'f1) "initial_terminal" "/dev/pts/3")))
            ((symbol-function 'frame-visible-p)
             (lambda (f) (eq f 'f1))))
    (should-not (sta:zone-allowed-p))))

;;; sta:zone-when-idle

(require 'zone)

(ert-deftest defuns-test-zone-when-idle-skips-without-frames ()
  (let (zoned timer-fn)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_secs _repeat fn) (setq timer-fn fn) 'timer))
              ((symbol-function 'sta:zone-allowed-p) (lambda () nil))
              ((symbol-function 'zone) (lambda () (setq zoned t))))
      (let ((zone-timer nil))
        (sta:zone-when-idle 300)
        (funcall timer-fn)
        (should-not zoned)))))

(ert-deftest defuns-test-zone-when-idle-zones-with-frame ()
  (let (zoned timer-fn)
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_secs _repeat fn) (setq timer-fn fn) 'timer))
              ((symbol-function 'sta:zone-allowed-p) (lambda () t))
              ((symbol-function 'zone) (lambda () (setq zoned t))))
      (let ((zone-timer nil))
        (sta:zone-when-idle 300)
        (funcall timer-fn)
        (should zoned)))))

;;; defuns-tests.el ends here

;;; sta:llm-offtopic-session-dir

(defmacro defuns-tests--with-llm-root (var &rest body)
  "Run BODY with VAR bound to a not-yet-existing session root."
  (declare (indent 1))
  `(let* ((base (make-temp-file "llm-root-" t))
          (,var (expand-file-name "sessions/" base)))
     (unwind-protect (progn ,@body)
       (delete-directory base t))))

;;; sta:llm-offtopic-stamp

(ert-deftest defuns-test-llm-offtopic-stamp-format ()
  (should (equal (sta:llm-offtopic-stamp (encode-time 5 4 3 14 10 2026))
                 "2026-10-14_030405")))

;;; sta:llm-offtopic-session-dir

(ert-deftest defuns-test-llm-offtopic-session-dir-named ()
  (defuns-tests--with-llm-root root
    (let ((dir (sta:llm-offtopic-session-dir "tramp hang" root)))
      (should (equal dir (expand-file-name "tramp hang/" root)))
      (should (file-directory-p dir)))))

(ert-deftest defuns-test-llm-offtopic-session-dir-defaults-to-stamp ()
  (defuns-tests--with-llm-root root
    (dolist (blank '(nil "" "   "))
      (let ((dir (sta:llm-offtopic-session-dir blank root)))
        (should (string-match-p "/[0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}_[0-9]\\{6\\}\\(-[0-9]+\\)?/\\'" dir))))))

(ert-deftest defuns-test-llm-offtopic-session-dir-sanitizes-name ()
  (defuns-tests--with-llm-root root
    (should (equal (sta:llm-offtopic-session-dir " a/b/../c " root)
                   (expand-file-name "a-b-..-c/" root)))
    (should (equal (sta:llm-offtopic-session-dir ".hidden" root)
                   (expand-file-name "hidden/" root)))))

(ert-deftest defuns-test-llm-offtopic-session-dir-avoids-collision ()
  (defuns-tests--with-llm-root root
    (let ((a (sta:llm-offtopic-session-dir "x" root))
          (b (sta:llm-offtopic-session-dir "x" root))
          (c (sta:llm-offtopic-session-dir "x" root)))
      (should (equal a (expand-file-name "x/" root)))
      (should (equal b (expand-file-name "x-2/" root)))
      (should (equal c (expand-file-name "x-3/" root)))
      (should (file-directory-p b)))))

;;; llm-offtopic

(ert-deftest defuns-test-llm-offtopic-uses-random-tmp-dir ()
  (defuns-tests--with-llm-root root
    (let ((sta:llm-offtopic-tmp-root root) args)
      (cl-letf (((symbol-function 'start-process)
                 (lambda (&rest a) (setq args a))))
        (llm-offtopic)
        (should (string-search root (car (last args))))
        (should (= 1 (length (directory-files root nil directory-files-no-dot-files-regexp))))
        (should-not (car (directory-files root nil "\\`[0-9]\\{4\\}-")))))))

;;; sta:llm-offtopic-launch

(ert-deftest defuns-test-llm-offtopic-launch-names-frame-for-wm-rule ()
  ;; The frame name becomes the X WM_CLASS instance, which the awesome rule
  ;; matches to make this a small floating side frame; the nil fullscreen stops
  ;; Emacs requesting a maximize (default-frame-alist) that overrides the rule.
  (let (args)
    (cl-letf (((symbol-function 'start-process)
               (lambda (&rest a) (setq args a))))
      (sta:llm-offtopic-launch "/tmp/x/")
      (let ((i (member "-F" args)))
        (should i)
        (should (equal (car (read-from-string (cadr i)))
                       '((name . "llm-offtopic") (fullscreen) (width . 100) (height . 43))))))))

;;; sta:read-string-preselected

(defun defuns-tests--preselected-after (command)
  "Run `sta:read-string-preselected' with a fake minibuffer; return its text after COMMAND."
  (with-temp-buffer
    (setq-local transient-mark-mode t) ; off by default in batch
    (cl-letf (((symbol-function 'read-string)
               (lambda (_prompt initial &rest _)
                 (insert initial)
                 (run-hooks 'minibuffer-setup-hook)
                 (should (use-region-p))
                 (let ((this-command command))
                   (run-hooks 'pre-command-hook))
                 (buffer-string))))
      (sta:read-string-preselected "p: " "STAMP"))))

(ert-deftest defuns-test-read-string-preselected-typing-replaces-initial ()
  (should (equal (defuns-tests--preselected-after 'self-insert-command) "")))

(ert-deftest defuns-test-read-string-preselected-motion-keeps-initial ()
  (should (equal (defuns-tests--preselected-after 'forward-char) "STAMP")))

;;; llm-offtopic-persistent

(ert-deftest defuns-test-llm-offtopic-persistent-uses-given-name ()
  (defuns-tests--with-llm-root root
    (let ((sta:llm-offtopic-root root) args)
      (cl-letf (((symbol-function 'start-process)
                 (lambda (&rest a) (setq args a))))
        (llm-offtopic-persistent "my chat")
        (should (string-search (expand-file-name "my chat/" root) (car (last args))))
        (should (file-directory-p (expand-file-name "my chat" root)))))))

(ert-deftest defuns-test-llm-offtopic-persistent-prompt-prefilled-with-stamp ()
  (let (initial)
    (cl-letf (((symbol-function 'sta:read-string-preselected)
               (lambda (_prompt init) (setq initial init) "x"))
              ((symbol-function 'sta:llm-offtopic-stamp) (lambda (&rest _) "STAMP")))
      (should (equal (eval (cadr (interactive-form 'llm-offtopic-persistent)) t)
                     '("x")))
      (should (equal initial "STAMP")))))

;;; sta:diagnose

(ert-deftest defuns-test-diagnose-fd-summary-groups-by-type ()
  (let* ((proc (make-pipe-process :name "diag-pipe" :noquery t))
         (summary (unwind-protect (sta:diagnose-fd-summary)
                    (delete-process proc))))
    (should (> (alist-get "pipe" summary nil nil #'equal) 0))
    (should (> (apply #'+ (mapcar #'cdr summary)) 2))))

(ert-deftest defuns-test-diagnose-report-has-all-sections ()
  (let* ((proc (start-process "diag-cat" nil "cat"))
         (report (unwind-protect (sta:diagnose-report)
                   (delete-process proc))))
    (dolist (s '("== fds" "== processes" "== timers" "== backtrace" "== messages"))
      (should (string-match-p (regexp-quote s) report)))
    (should (string-match-p "diag-cat" report))
    (should (string-match-p "soft limit" report))))

(ert-deftest defuns-test-diagnose-writes-report-and-returns-path ()
  (let* ((file (make-temp-file "diag-test-"))
         (path (unwind-protect (sta:diagnose file)
                 nil)))
    (unwind-protect
        (progn
          (should (equal path file))
          (with-temp-buffer
            (insert-file-contents file)
            (should (string-match-p "== fds" (buffer-string)))))
      (delete-file file))))

(ert-deftest defuns-test-diagnose-default-path-is-under-temporary-directory ()
  (let ((path (sta:diagnose)))
    (unwind-protect
        (progn
          (should (file-exists-p path))
          (should (string-prefix-p (file-name-as-directory temporary-file-directory)
                                   (file-name-directory path))))
      (ignore-errors (delete-file path)))))

;;; sta:new-project

(defmacro defuns-tests--with-new-project (&rest body)
  "Run BODY with ROOT a temp dir, `wk' mocked (calls pushed on WK-CALLS) and
`projectile-add-and-switch-project' mocked (dirs pushed on SWITCHED)."
  `(let* ((root (make-temp-file "newproj" t))
          (wk-calls nil) (switched nil)
          (orig (symbol-function 'call-process)))
     (unwind-protect
         (cl-letf (((symbol-function 'projectile-add-and-switch-project)
                    (lambda (d &rest _) (push d switched)))
                   ((symbol-function 'call-process)
                    (lambda (prog &rest args)
                      (if (equal prog "wk")
                          (progn (push (nthcdr 3 args) wk-calls) 0)
                        (apply orig prog args)))))
           ,@body)
       (delete-directory root t))))

(ert-deftest defuns-test-new-project-runs-wk-init-and-switches ()
  (defuns-tests--with-new-project
   (let ((dir (expand-file-name "prac/dino" root)))
     (sta:new-project (concat dir "/"))
     (should (equal wk-calls (list (list "init" dir))))
     (should (equal switched (list (file-name-as-directory dir)))))))

(ert-deftest defuns-test-new-project-wk-failure-is-a-user-error ()
  (defuns-tests--with-new-project
   (cl-letf (((symbol-function 'call-process) (lambda (&rest _) 1)))
     (should-error (sta:new-project (expand-file-name "x" root)) :type 'user-error)
     (should-not switched))))

;;; sta:projectile-prune-known-projects

(ert-deftest defuns-test-prune-projects-drops-missing-dirs ()
  (let ((root (make-temp-file "prune" t)))
    (unwind-protect
        (let ((live (file-name-as-directory root))
              (dead (file-name-as-directory (expand-file-name "gone" root))))
          (should (equal (sta:projectile-prune-known-projects (list live dead))
                         (list (list live) (list dead) nil))))
      (delete-directory root t))))

(ert-deftest defuns-test-prune-projects-dedupes-symlinks-keeping-first ()
  (let* ((root (make-temp-file "prune" t))
         (real (file-name-as-directory (expand-file-name "real" root)))
         (link (file-name-as-directory (expand-file-name "link" root))))
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real (directory-file-name link))
          (should (equal (sta:projectile-prune-known-projects (list link real))
                         (list (list link) nil (list real))))
          (should (equal (sta:projectile-prune-known-projects (list real link))
                         (list (list real) nil (list link)))))
      (delete-directory root t))))

(ert-deftest defuns-test-prune-projects-dedupes-missing-trailing-slash ()
  (let ((root (make-temp-file "prune" t)))
    (unwind-protect
        (should (equal (car (sta:projectile-prune-known-projects
                             (list (file-name-as-directory root) root)))
                       (list (file-name-as-directory root))))
      (delete-directory root t))))

(ert-deftest defuns-test-prune-projects-keeps-remote-untouched ()
  (should (equal (car (sta:projectile-prune-known-projects '("/ssh:host:/srv/app/")))
                 '("/ssh:host:/srv/app/"))))

;;; sta:project-layout

(defvar defuns-tests--layout-sent nil)
(defvar defuns-tests--layout-dirs nil)

(defmacro defuns-tests--with-project-layout (&rest body)
  "Run BODY with magit/treemacs/vterm replaced by fakes that reuse buffers by name."
  `(let ((defuns-tests--layout-sent nil)
         (defuns-tests--layout-dirs nil)
         ;; load first: requiring inside the body would overwrite the fakes
         (_ (require 'multi-vterm))
         (magit-display-buffer-function nil))
     (unwind-protect
         (cl-letf* (((symbol-function 'projectile-project-name) (lambda (&rest _) "proj"))
                    ((symbol-function 'sta:tree)
                     ;; the real treemacs shows up as a left side window
                     ;; like real treemacs it also leaves a foreign buffer current
                     (lambda () (select-window
                                 (display-buffer-in-side-window
                                  (get-buffer-create "*t-tree*") '((side . left))))
                       (set-buffer "*t-tree*")
                       (setq default-directory "/elsewhere/")))
                    ((symbol-function 'magit-log-arguments) (lambda (&rest _) (list '("--graph") nil)))
                    ((symbol-function 'magit-log-setup-buffer)
                     (lambda (revs args files &rest _)
                       (should (and (listp revs) (equal args '("--graph")) (null files)))
                       (push (cons 'log default-directory) defuns-tests--layout-dirs)
                       (let ((b (get-buffer-create "*t-log*")))
                         (funcall magit-display-buffer-function b) b)))
                    ((symbol-function 'magit-status-setup-buffer)
                     (lambda (&optional dir)
                       (push (cons 'status (or dir default-directory)) defuns-tests--layout-dirs)
                       (let ((b (get-buffer-create "*t-status*")))
                         (funcall magit-display-buffer-function b) b)))
                    ((symbol-function 'multi-vterm-project-get-buffer-name) (lambda () "*t-vterm*"))
                    ((symbol-function 'multi-vterm-get-buffer)
                     (lambda (&rest _)
                       (push (cons 'vterm default-directory) defuns-tests--layout-dirs)
                       (get-buffer-create "*t-vterm*")))
                    ((symbol-function 'multi-vterm-internal) #'ignore)
                    ((symbol-function 'vterm-send-string)
                     (lambda (s &rest _) (push s defuns-tests--layout-sent)))
                    ((symbol-function 'vterm-send-return) #'ignore))
           (save-window-excursion
             (delete-other-windows)
             ,@body))
       (dolist (b '("*t-tree*" "*t-log*" "*t-status*" "*t-vterm*"))
         (when (get-buffer b) (kill-buffer b))))))

(defun defuns-tests--win (name)
  (get-buffer-window name))

(ert-deftest defuns-test-project-layout-arranges-windows ()
  (defuns-tests--with-project-layout
   (sta:project-layout "/tmp/")
   (let ((tree (defuns-tests--win "*t-tree*")) (log (defuns-tests--win "*t-log*"))
         (status (defuns-tests--win "*t-status*")) (vt (defuns-tests--win "*t-vterm*")))
     (should (and tree log status vt))
     (should (= 4 (length (window-list))))
     (should (window-parameter tree 'window-side))
     ;; tree | log | status, left to right; only log and status on top
     (should (< (window-left-column tree) (window-left-column log) (window-left-column status)))
     (should (= (window-top-line log) (window-top-line status)))
     ;; vterm under log+status, spanning both
     (should (> (window-top-line vt) (window-top-line log)))
     (should (= (window-left-column vt) (window-left-column log)))
     (should (= (+ (window-left-column vt) (window-total-width vt))
                (+ (window-left-column status) (window-total-width status))))
     ;; the log pane is the active one
     (should (eq (selected-window) log)))))

(ert-deftest defuns-test-project-layout-uses-project-root ()
  (defuns-tests--with-project-layout
   (sta:project-layout "/tmp")
   (should (equal (sort (mapcar #'car defuns-tests--layout-dirs) #'string<)
                  '(log status vterm)))
   (dolist (e defuns-tests--layout-dirs)
     (should (equal (cdr e) "/tmp/")))))

(ert-deftest defuns-test-project-layout-sends-workon-once ()
  (defuns-tests--with-project-layout
   (sta:project-layout "/tmp/")
   (should (equal defuns-tests--layout-sent '("workon proj")))
   ;; vterm buffer now exists: a second switch must not type into it again
   (sta:project-layout "/tmp/")
   (should (equal defuns-tests--layout-sent '("workon proj")))))

(ert-deftest defuns-test-project-layout-is-idempotent ()
  (defuns-tests--with-project-layout
   (sta:project-layout "/tmp/")
   (let ((bufs (buffer-list)) (edges (mapcar #'window-edges (window-list))))
     (sta:project-layout "/tmp/")
     (should (equal (buffer-list) bufs))
     (should (equal (mapcar #'window-edges (window-list)) edges))
     (should (eq (selected-window) (defuns-tests--win "*t-log*"))))))

;;; sta:otp — wrappers over the `otp' CLI (/prac/letools/otp)

;; call-process DESTINATION: a buffer, t (current), or (REAL-DEST ERROR-DEST).
(defun defuns-tests--proc-buffer (dest)
  (let ((d (if (consp dest) (car dest) dest)))
    (if (eq d t) (current-buffer) d)))

(defmacro defuns-tests--with-otp-cli (status output &rest body)
  "Run BODY with `call-process' faking the otp CLI; calls land in `calls'.
OUTPUT is (STDOUT . STDERR) or just STDOUT; STDERR honours the destination form."
  (declare (indent 2))
  `(let ((calls nil))
     (cl-letf (((symbol-function 'call-process)
                (lambda (prog _in buf _disp &rest args)
                  (push (cons prog args) calls)
                  (let* ((out ,output)
                         (stdout (if (consp out) (car out) out))
                         (stderr (if (consp out) (cdr out) "")))
                    (with-current-buffer (defuns-tests--proc-buffer buf) (insert stdout))
                    (pcase buf
                      (`(,_ ,(and (pred stringp) file))
                       (let ((file-name-handler-alist nil))
                         (write-region stderr nil file nil 'silent)))
                      (`(,_ t) (with-current-buffer (defuns-tests--proc-buffer buf)
                                 (insert stderr)))))
                  ,status)))
       ,@body)))

(defmacro defuns-tests--with-make-process (&rest body)
  "Run BODY with `make-process' recorded into `spec' and stdin into `sent'."
  `(let ((spec nil) (sent nil) (eof nil))
     (cl-letf (((symbol-function 'make-process)
                (lambda (&rest args) (setq spec args) 'fake-proc))
               ((symbol-function 'process-send-string)
                (lambda (_p s) (push (copy-sequence s) sent)))
               ((symbol-function 'process-send-eof) (lambda (_p) (setq eof t)))
               ((symbol-function 'display-buffer) #'ignore))
       ,@body)))

(ert-deftest defuns-test-otp-names ()
  (defuns-tests--with-otp-cli 0 "otp/GitHub/alice\notp/solo\n"
    (should (equal (sta:otp-names) '("otp/GitHub/alice" "otp/solo")))
    (should (equal (car calls) '("otp" "list")))))

(ert-deftest defuns-test-otp-names-failure ()
  (defuns-tests--with-otp-cli 2 '("" . "otp: password store isn't initialised\n")
    (let ((err (should-error (sta:otp-names) :type 'user-error)))
      (should (string-search "isn't initialised" (cadr err))))))

(ert-deftest defuns-test-otp-ignores-uv-stderr-noise ()
  ;; uv reports (re)installing the script's deps on stderr
  (defuns-tests--with-otp-cli 0 '("otp/a\n" . "Installed 3 packages in 29ms\n")
    (should (equal (sta:otp-names) '("otp/a"))))
  (defuns-tests--with-otp-cli 0 '("123456\n" . "Installed 3 packages in 29ms\n")
    (should (equal (sta:otp-code "otp/a") "123456"))))

(ert-deftest defuns-test-otp-code ()
  (defuns-tests--with-otp-cli 0 "123456\n"
    (should (equal (sta:otp-code "otp/a") "123456"))
    (should (equal (car calls) '("otp" "code" "otp/a")))))

(ert-deftest defuns-test-otp-code-failure ()
  (defuns-tests--with-otp-cli 1 '("" . "otp: pass otp otp/a failed: passfile not found\n")
    (let ((err (should-error (sta:otp-code "otp/a") :type 'user-error)))
      (should (string-search "passfile not found" (cadr err))))))

(ert-deftest defuns-test-otp-code-rejects-non-numeric-output ()
  (defuns-tests--with-otp-cli 0 "gpg: WARNING: something\n123456\n"
    (should-error (sta:otp-code "otp/a") :type 'user-error)))

(ert-deftest defuns-test-otp-copy ()
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (messages nil))
    (cl-letf (((symbol-function 'sta:otp-code) (lambda (_) "654321"))
              ((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (sta:otp-copy "otp/GitHub/alice")
      (should (equal (current-kill 0 t) "654321"))
      (should (string-match-p "otp/GitHub/alice.*s left" (car messages))))))

(ert-deftest defuns-test-otp-import-files ()
  (defuns-tests--with-make-process
    (sta:otp-import '("/tmp/a.png" "~/b.jpg"))
    (should (equal (plist-get spec :command)
                   (list "otp" "import" "/tmp/a.png" (expand-file-name "~/b.jpg"))))
    (should (equal (buffer-name (plist-get spec :buffer)) "*otp import*"))))

(ert-deftest defuns-test-otp-import-webcam ()
  (defuns-tests--with-make-process
    (sta:otp-import nil)
    (should (equal (plist-get spec :command) '("otp" "import")))))

(ert-deftest defuns-test-otp-import-uri-goes-over-stdin ()
  (defuns-tests--with-make-process
    (let ((uri (copy-sequence "otpauth-migration://offline?data=SECRET")))
      (sta:otp-import-uri uri)
      (should (equal (plist-get spec :command) '("otp" "import" "-")))
      (should (equal sent '("otpauth-migration://offline?data=SECRET\n")))
      (should eof)
      ;; the caller's copy of the seed blob is wiped
      (should-not (string-search "SECRET" uri)))))
