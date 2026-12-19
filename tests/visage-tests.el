;;; visage-tests.el --- ERT tests for visage.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

;; visage.el's `use-package' forms (ace-window etc.) may touch real
;; packages - stub the macro out for the duration of the load so only the
;; plain defuns get defined.
(cl-letf (((symbol-function 'use-package) (cons 'macro (lambda (&rest _) nil))))
  (load-file (expand-file-name "../visage.el"
                                (file-name-directory (or load-file-name buffer-file-name)))))

;;; sta:save-last-theme

(ert-deftest visage-test-save-last-theme ()
  (let* ((dir (make-temp-file "visage-test" t))
         (sta:last-theme-file (expand-file-name "last-theme" dir)))
    (unwind-protect
        (progn
          (sta:save-last-theme 'doom-old-hope)
          (should (equal (with-temp-buffer
                            (insert-file-contents sta:last-theme-file)
                            (buffer-string))
                          "doom-old-hope")))
      (delete-directory dir t))))

;;; sta:disable-themes

(ert-deftest visage-test-disable-themes-calls-disable-theme-for-each ()
  (let ((disabled nil))
    (cl-letf (((symbol-function 'disable-theme)
               (lambda (theme) (push theme disabled)))
              (custom-enabled-themes '(foo-theme bar-theme)))
      (sta:disable-themes)
      (should (equal (sort disabled #'string<) '(bar-theme foo-theme))))))

(ert-deftest visage-test-disable-themes-noop-when-none-enabled ()
  (let ((disabled nil))
    (cl-letf (((symbol-function 'disable-theme)
               (lambda (theme) (push theme disabled)))
              (custom-enabled-themes nil))
      (sta:disable-themes)
      (should (null disabled)))))

;;; sta:load-default-theme

(ert-deftest visage-test-load-default-theme-uses-saved-theme ()
  (let* ((dir (make-temp-file "visage-test" t))
         (sta:last-theme-file (expand-file-name "last-theme" dir))
         (loaded nil))
    (unwind-protect
        (progn
          (with-temp-file sta:last-theme-file (insert "monokai\n"))
          (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
                    ((symbol-function 'disable-theme) (lambda (_) nil))
                    (custom-enabled-themes nil))
            (sta:load-default-theme)
            (should (eq loaded 'monokai))))
      (delete-directory dir t))))

(ert-deftest visage-test-load-default-theme-falls-back-when-no-saved-file ()
  (let* ((dir (make-temp-file "visage-test" t))
         (sta:last-theme-file (expand-file-name "does-not-exist" dir))
         (sta:themes '((twilight-bright :selected t) (tsdh-light :selected t)))
         (loaded nil))
    (unwind-protect
        (progn
          (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
                    ((symbol-function 'disable-theme) (lambda (_) nil))
                    (custom-enabled-themes nil))
            (sta:load-default-theme)
            (should (eq loaded 'twilight-bright))))
      (delete-directory dir t))))

;;; sta:reload-theme

(ert-deftest visage-test-reload-theme-reloads-current ()
  (let ((loaded nil))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              ((symbol-function 'force-mode-line-update) (lambda (&rest _) nil))
              (custom-enabled-themes '(hemisu-light)))
      (sta:reload-theme)
      (should (eq loaded 'hemisu-light)))))

(ert-deftest visage-test-reload-theme-noop-when-none-enabled ()
  (let ((loaded nil))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              ((symbol-function 'force-mode-line-update) (lambda (&rest _) nil))
              (custom-enabled-themes nil))
      (sta:reload-theme)
      (should (null loaded)))))

;;; sta:cycle-themes

(ert-deftest visage-test-cycle-themes-goes-to-next ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (tsdh-light :selected t) (alect-light :selected t))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes '(twilight-bright)))
      (sta:cycle-themes)
      (should (eq loaded 'tsdh-light)))))

(ert-deftest visage-test-cycle-themes-wraps-around ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (tsdh-light :selected t) (alect-light :selected t))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes '(alect-light)))
      (sta:cycle-themes)
      (should (eq loaded 'twilight-bright)))))

(ert-deftest visage-test-cycle-themes-none-enabled-starts-at-first ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (tsdh-light :selected t) (alect-light :selected t))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes nil))
      (sta:cycle-themes)
      (should (eq loaded 'twilight-bright)))))

;;; sta:cycle-all-themes

(ert-deftest visage-test-cycle-all-themes-includes-other-themes ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (hemisu-dark :selected t)
                      (tsdh-light) (monokai))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes '(hemisu-dark)))
      (sta:cycle-all-themes)
      (should (eq loaded 'tsdh-light)))))

(ert-deftest visage-test-cycle-all-themes-wraps-to-first-selected ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (hemisu-dark :selected t)
                      (tsdh-light) (monokai))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes '(monokai)))
      (sta:cycle-all-themes)
      (should (eq loaded 'twilight-bright)))))

(ert-deftest visage-test-cycle-themes-skips-unselected-themes ()
  (let ((loaded nil)
        (sta:themes '((twilight-bright :selected t) (hemisu-dark :selected t)
                      (tsdh-light))))
    (cl-letf (((symbol-function 'load-theme) (lambda (theme &rest _) (setq loaded theme)))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              (custom-enabled-themes '(hemisu-dark)))
      (sta:cycle-themes)
      (should (eq loaded 'twilight-bright)))))

;;; sta:ensure-theme-packages

(ert-deftest visage-test-ensure-theme-packages-installs-missing-only ()
  (let ((installed nil)
        (sta:themes '((a :package pkg-a) (b :package pkg-b) (c :package pkg-a) (tsdh-light)))
        (package-pinned-packages nil))
    (cl-letf (((symbol-function 'package-installed-p) (lambda (p &rest _) (eq p 'pkg-b)))
              ((symbol-function 'package-install) (lambda (p &rest _) (push p installed)))
              ((symbol-function 'require) (lambda (&rest _) t)))
      (sta:ensure-theme-packages)
      (should (equal installed '(pkg-a pkg-a))))))

(ert-deftest visage-test-ensure-theme-packages-pins-archive ()
  (let ((sta:themes '((monokai :package monokai-theme :pin "melpa")))
        (package-pinned-packages nil))
    (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) t))
              ((symbol-function 'require) (lambda (&rest _) t)))
      (sta:ensure-theme-packages)
      (should (equal package-pinned-packages '((monokai-theme . "melpa")))))))

(ert-deftest visage-test-ensure-theme-packages-survives-install-failure ()
  (let ((sta:themes '((a :package pkg-a)))
        (messages nil))
    (cl-letf (((symbol-function 'package-installed-p) (lambda (&rest _) nil))
              ((symbol-function 'package-install) (lambda (&rest _) (error "offline")))
              ((symbol-function 'package-refresh-contents) (lambda (&rest _) nil))
              ((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) messages))))
      (sta:ensure-theme-packages)
      (should (string-match-p "pkg-a unavailable" (car messages))))))

;;; sta:cycle-theme-list

(ert-deftest visage-test-cycle-theme-list-messages-new-theme ()
  (let ((messages nil))
    (cl-letf (((symbol-function 'load-theme) (lambda (&rest _) nil))
              ((symbol-function 'disable-theme) (lambda (_) nil))
              ((symbol-function 'message) (lambda (fmt &rest args) (push (apply #'format fmt args) messages)))
              (custom-enabled-themes '(a)))
      (sta:cycle-theme-list '(a b))
      (should (equal messages '("Theme: b"))))))

;;; sta:apply-theme-face-overrides

(ert-deftest visage-test-apply-theme-face-overrides-applies-matching-theme ()
  (let ((applied nil)
        (sta:theme-face-overrides '((foo (bar ((t (:background "red"))))))))
    (cl-letf (((symbol-function 'custom-theme-set-faces)
               (lambda (&rest args) (setq applied args))))
      (sta:apply-theme-face-overrides 'foo)
      (should (equal applied '(foo (bar ((t (:background "red")))))))
      (setq applied nil)
      (sta:apply-theme-face-overrides 'other)
      (should (null applied)))))

(provide 'visage-tests)
;;; visage-tests.el ends here
