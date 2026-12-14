;;; -*- lexical-binding: t; -*-
;; Python: pylsp lives in a dedicated venv, ~/.emacs.d/.pylsp (gitignored).
;; Create it once (re-run to upgrade):
;;   uv venv ~/.emacs.d/.pylsp
;;   uv pip install -p ~/.emacs.d/.pylsp -U 'python-lsp-server[all,websockets]' pylsp-rope
;; Without it lsp-mode silently starts only ruff + semgrep, and
;; go-to-definition fails ("does not support method textDocument/definition").
(use-package lsp-mode
  :ensure t
  :init
  :hook ((python-mode . lsp-deferred)
         (python-ts-mode . lsp-deferred)
         (lua-mode . lsp-deferred)
         (clojure-mode . lsp-deferred) ;; lsp-install-server ...
         (java-mode . lsp-deferred)
         (rust-ts-mode . lsp-deferred) ;; $ rustup component add rust-analyzer
         ;; bun add -g typescript@6.0.3 typescript-language-server (installs into ~/.bun/bin, needs to be on PATH)
         ;; pin typescript to a 6.x release: unpinned `latest` resolves to the
         ;; typescript@7 native/Go rewrite, which drops the classic CommonJS
         ;; API (ts.sys etc.) that typescript-language-server and
         ;; svelte-language-server both still require, crashing them on start
         (typescript-ts-mode . lsp-deferred)
         (tsx-ts-mode . lsp-deferred)
         (js-ts-mode . lsp-deferred)
         (svelte-mode . lsp-deferred) ;; bun add -g svelte-language-server
         (lsp-mode . lsp-enable-which-key-integration))
  :config
  (setq
   ;; ruff is multi-root by default: on start it gets *every* folder from
   ;; ~/.emacs.d/.lsp-session-v1 and indexes them all (slow). One root per project.
   ;; Must be set before lsp-ruff loads (it is read at client registration).
   lsp-ruff-multi-root nil
   ;; nil: prompt instead of silently adding site-packages/stubs/~ as roots
   lsp-auto-guess-root nil
   ;; https://emacs-lsp.github.io/lsp-mode/tutorials/how-to-turn-off/
   lsp-modeline-diagnostics-mode nil
   lsp-headerline-breadcrumb-enable nil
   lsp-modeline-code-actions-enable nil
   lsp-ui-sideline-show-code-actions nil
   lsp-ui-doc-enable nil
   lsp-diagnostics-disabled-modes '(python-mode python-ts-mode) ;; let me do flycheck myself
   lsp-file-watch-threshold 2000
   ;; Keep pylsp focused on IDE features; lint/format belongs to ruff.
   ;; install instructions: top of this file
   lsp-pylsp-server-command (expand-file-name ".pylsp/bin/pylsp" user-emacs-directory)
   lsp-pylsp-plugins-autopep8-enabled nil
   lsp-pylsp-plugins-flake8-enabled nil
   lsp-pylsp-plugins-isort-enabled nil
   lsp-pylsp-plugins-mccabe-enabled nil
   lsp-pylsp-plugins-pycodestyle-enabled nil
   lsp-pylsp-plugins-pydocstyle-enabled nil
   lsp-pylsp-plugins-pyflakes-enabled nil
   lsp-pylsp-plugins-pylint-enabled nil
   lsp-pylsp-plugins-rope-autoimport-enabled nil
   lsp-pylsp-plugins-rope-completion-enabled nil
   lsp-pylsp-plugins-yapf-enabled nil
   ;;lsp-pylsp-plugins-jedi-use-pyenv-environment t ;; just stick venv dir in your project

   lsp-completion-provider :none ; Disable default completion
   )
  :bind (
         ("C-c g" . lsp-find-definition)
         ("C-c f" . xref-find-definitions-other-window)
         ("C-c r" . lsp-ui-peek-find-references)
         ("C-c d" . lsp-describe-thing-at-point)
         ("C-c h" . lsp-ui-doc-glance))
  :commands lsp)

;; Guard against a race where a debounced pull-diagnostics request fires while
;; buffer-file-name is transiently nil (e.g. auto-revert with preserve-modes),
;; which otherwise crashes with (wrong-type-argument stringp nil) in
;; lsp-diagnostics--update-path.
(advice-add 'lsp-diagnostics--request-pull-diagnostics :around
            (lambda (orig-fn workspace)
              (when (buffer-file-name)
                (funcall orig-fn workspace))))

(use-package lsp-ui :ensure t :commands lsp-ui-mode)
