;;; -*- lexical-binding: t; -*-
(use-package python
  :bind (:map python-mode-map
              ("M-i" . python-add-import)))

;; pet (installed in global.el) picks the project's .venv per buffer.
;; Depth matters: pet must configure the buffer before the fallback, and both
;; before lsp-deferred (on python-mode-hook, which runs after the base hook).
(add-hook 'python-base-mode-hook #'pet-mode -10)
(add-hook 'python-base-mode-hook #'sta:python-lsp-fallback -5)

(setq python-indent-guess-indent-offset nil
      python-indent-guess-indent-offset-verbose nil)

;; django templates
;;(use-package pony-mode :ensure t)
