;;; pythons-tests.el --- ERT tests for pythons.el python env wiring -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(defconst pythons-tests--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(load-file (expand-file-name "../defuns.el" pythons-tests--dir))

;; stub use-package so loading pythons.el doesn't install/require packages
(cl-letf (((symbol-function 'use-package) (cons 'macro (lambda (&rest _) nil))))
  (load-file (expand-file-name "../pythons.el" pythons-tests--dir)))

;;; sta:python-lsp-fallback

(defvar lsp-pylsp-server-command)

(ert-deftest pythons-test-lsp-fallback-resets-nil-command ()
  ;; pet sets (list (pet-executable-find "pylsp")) buffer-locally, which is
  ;; (nil) when the project venv has no pylsp - fall back to the global one
  (with-temp-buffer
    (let ((lsp-pylsp-server-command "/global/pylsp"))
      (setq-local lsp-pylsp-server-command (list nil))
      (sta:python-lsp-fallback)
      (should (equal lsp-pylsp-server-command "/global/pylsp"))
      (should-not (local-variable-p 'lsp-pylsp-server-command)))))

(ert-deftest pythons-test-lsp-fallback-keeps-venv-command ()
  (with-temp-buffer
    (let ((lsp-pylsp-server-command "/global/pylsp"))
      (setq-local lsp-pylsp-server-command '("/proj/.venv/bin/pylsp"))
      (sta:python-lsp-fallback)
      (should (equal lsp-pylsp-server-command '("/proj/.venv/bin/pylsp"))))))

(ert-deftest pythons-test-lsp-fallback-no-local-value ()
  (with-temp-buffer
    (let ((lsp-pylsp-server-command "/global/pylsp"))
      (sta:python-lsp-fallback)
      (should (equal lsp-pylsp-server-command "/global/pylsp")))))

;;; pythons.el wiring

(ert-deftest pythons-test-pet-runs-before-fallback-before-lsp ()
  ;; pet must set up the env before the fallback and before lsp-deferred
  ;; starts a server; hook depth decides the order
  (let ((hooks (default-value 'python-base-mode-hook)))
    (should (memq 'pet-mode hooks))
    (should (memq 'sta:python-lsp-fallback hooks))
    (should (< (cl-position 'pet-mode hooks)
               (cl-position 'sta:python-lsp-fallback hooks)))))

(ert-deftest pythons-test-pyvenv-gone ()
  (should-not (featurep 'pyvenv))
  (with-temp-buffer
    (insert-file-contents (expand-file-name "../pythons.el" pythons-tests--dir))
    (should-not (search-forward "pyvenv" nil t))))

;;; pythons-tests.el ends here
