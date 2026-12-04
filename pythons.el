(use-package python
  :bind (:map python-mode-map
              ("M-i" . python-add-import)))

(add-hook 'python-mode-hook (lambda () ;; M-x devdocs-install
                              (setq-local devdocs-current-docs '(
                                                                 "django~6.0"
                                                                 ;;"elisp"
                                                                 "html"
                                                                 "http"
                                                                 ;;"javascript"
                                                                 "lua~5.4"
                                                                 "postgresql~18"
                                                                 "python~3.14"
                                                                 "python~3.9"
                                                                 "numpy~2.4"
                                                                 "redis"))))


;; Picks the project's .venv (also uv/poetry/pipenv/pyenv/conda) per buffer and
;; points flycheck, formatters and lsp at it. Needs `dasel' on PATH.
(use-package pet :ensure t)

;; Depth matters: pet must configure the buffer before the fallback, and both
;; before lsp-deferred (on python-mode-hook, which runs after the base hook).
(add-hook 'python-base-mode-hook #'pet-mode -10)
(add-hook 'python-base-mode-hook #'sta:python-lsp-fallback -5)

(setq python-indent-guess-indent-offset nil
      python-indent-guess-indent-offset-verbose nil)

;; django templates
;;(use-package pony-mode :ensure t)
