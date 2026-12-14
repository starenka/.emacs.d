;;; -*- lexical-binding: t; -*-
(use-package vterm
  :ensure t
  :defer t
  :init
  ;; read at load time: without this a fresh install (or batch run) blocks on a y-or-n prompt
  (setq vterm-always-compile-module t)
  :config
  (setq
   vterm-max-scrollback 30000)
)

;; No X frame means `x-select-enable-clipboard' is a no-op (e.g. Emacs run
;; `-nw' by kitty's `eless' scrollback pager), so shell out to xclip/xsel to
;; still reach the system clipboard.
(use-package xclip
  :ensure t
  :if (not (display-graphic-p))
  :config
  (xclip-mode 1))

(use-package multi-vterm
  :ensure t
  :defer t
  :config
  (setq multi-vterm-dedicated-window-height-percent 32))

(defun my-term-shell-setup ()
  (when (derived-mode-p 'term-mode)
    (setq term-buffer-maximum-size 50000)
    (define-key term-raw-map (kbd "C-y") 'term-paste)
    (yas-minor-mode -1) ;; workaround a bug in yas
    (abbrev-mode -1)
    (electric-indent-local-mode -1))
  (ansi-color-for-comint-mode-on)
  (display-line-numbers-mode -1)
  (hl-line-mode -1))

(dolist (hook '(term-mode-hook vterm-mode-hook shell-mode-hook eshell-mode-hook agent-shell-mode-hook))
  (add-hook hook #'my-term-shell-setup))
