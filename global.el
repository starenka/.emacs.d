;;; -*- lexical-binding: t; -*-
(require 'server)
;; Daemon mode already provides the server; only start it for regular sessions.
(unless (daemonp)
  (unless (server-running-p)
    (server-start)))
(setopt use-short-answers t) ;; "y or n" instead of "yes or no" (Emacs 28+)
(menu-bar-mode -1) ;; no menu bar
(tool-bar-mode -1) ;; no toolbar
(scroll-bar-mode -1) ;; no scrollbar
;; Ask the WM to maximize both the first GUI frame and any later frames.
;; Awesome still needs a matching client rule because Emacs also publishes
;; character-cell size hints, which can otherwise leave gaps around the frame.
(add-to-list 'default-frame-alist '(fullscreen . maximized)) ;; start maximized
(add-to-list 'initial-frame-alist '(fullscreen . maximized)) ;; initial frame too
(desktop-save-mode 1) ;; save on exit
(global-auto-revert-mode t) ;; sync buffers on disk change
(set-default 'fill-column 90) ;; Line-wrapping
(windmove-default-keybindings) ;;navigate between windows w/ shift+arrows
(pixel-scroll-precision-mode 1) ;; emacs 29
;;(initial-buffer-choice "~/TODO")

(make-directory "/tmp/emacs" t)

(setq
  inhibit-startup-message t ;; Don't show the startup screen
  ring-bell-function 'ignore ;; turn off hells & bells
  column-number-mode t ;; Display line and column numbers
  backup-directory-alist '(("." . "~/.emacs.d/.tmp/backups/")) ;; Make sure all backup files only live in one place
  auto-save-file-name-transforms '((".*" "~/.emacs.d/.tmp/auto-saves/" t)) ;; dont litter autosave files
  auto-save-list-file-prefix "~/.emacs.d/.tmp/auto-saves/.auto-save-list-"
  create-lockfiles t
  flycheck-temp-prefix "/tmp/emacs"
  lock-file-name-transforms '(("\\`/.*/\\([^/]+\\)\\'" "/tmp/emacs/\\1" t))
  bookmark-save-flag 1 ;; save bmarks
  load-prefer-newer t ;; always get newest files
  gc-cons-threshold 100000000 ;; http://bling.github.io/blog/2016/01/18/why-are-you-changing-gc-cons-threshold/
  ;; gc-cons-threshold most-positive-fixnum
  undo-limit 633459
  frame-inhibit-implied-size t ;; Don't resize frame as i use tiling manager (saves startup time)
  ;; Important with Awesome: let the WM size the frame in pixels instead of
  ;; snapping to text-cell geometry, otherwise "maximized" may not fill space.
  frame-resize-pixelwise t ;; let WM maximize to exact screen pixels
  read-process-output-max (* 1024 1024) ;; 1mb https://emacs-lsp.github.io/lsp-mode/page/performance/
  auto-window-vscroll nil ;; https://emacs.stackexchange.com/a/28746
  tab-stop-list (number-sequence 4 200 4)
  indent-line-function 'insert-tab
  windmove-wrap-around t
  warning-minimum-level :error ;; don't shout at me if not necessary (esp. native-comp is loud)
  find-file-visit-truename t
  initial-scratch-message
  (concat ";; evaluate & print      C-j\n"
          ";; evaluate defun        C-M-x\n\n"
           ) ;; don't fuck w/ my scratches
)

;; dont autoindent after nl in this modes
(dolist (hook '(markdown-mode-hook org-mode-hook text-mode-hook))
  (add-hook hook (lambda () (electric-indent-local-mode -1))))


(setq-default
 bidi-paragraph-direction 'left-to-right  ;; speeds up long-line rendering (obsoletes bidi-display-reordering)
 bidi-inhibit-bpa t                       ;; further bidi speedup, safe when direction is fixed
 abbrev-mode nil
 indent-tabs-mode nil
 tab-width 4
 kill-read-only-ok t ;; sta:copy-line (see defuns)
)

(use-package exec-path-from-shell
  :ensure t
  ;; GUI frames don't inherit shell PATH; daemon sessions get PATH from the
  ;; systemd unit override (~/.config/systemd/user/emacs.service.d/override.conf)
  ;; so the shell import here is redundant for daemonp and was adding ~500ms
  ;; to every daemon restart.
  :if (memq window-system '(mac ns x))
  ;; defer to after-init to avoid spawning a shell subprocess during startup
  :hook (after-init . exec-path-from-shell-initialize))

;; file lib
(use-package f :ensure t :demand)

;; pimp my modeline
(use-package delight
  :ensure t
  :init
  (delight '((abbrev-mode nil "abbrev")
            (eldoc-mode nil "eldoc")
            (apheleia-mode nil)
            (dot-mode nil)
            ;;(super-save-mode nil "super-save")
            (overwrite-mode " Ov" t))))

;; minor modes as menu
;;(use-package minions
;;    :ensure t
;;    :custom
;;    (minions-mode-line-lighter "…")
;;   (minions-mode-line-delimiters '("" . ""))
;;    :config
;;    (minions-mode +1))

;; show matching parens
(use-package paren-face
  :ensure t
  :config
  (show-paren-mode t)
  (global-paren-face-mode t))

(global-display-line-numbers-mode t)

;; hl line on idle
(use-package hl-line+
  :straight '(hl-line+
              :type git
              :host github
              :repo "starenka/hl-line-")
  :config
  (toggle-hl-line-when-idle ))

(use-package tramp
  :custom
  (tramp-default-method "ssh"))

(put 'downcase-region 'disabled nil)
(put 'upcase-region 'disabled nil)

;;(use-package super-save
;;  :ensure t
;;  :config
;;  (super-save-mode +1))

;; large file handling
(use-package vlf-setup :ensure vlf :defer)

;; jumping to last modified lines
(use-package goto-chg
  :ensure t
  :bind ("C-M-r" . goto-last-change))

;; moving buffers
(use-package buffer-move :ensure t)

;; easy line/region duplication
(use-package duplicate-thing
  :ensure t
  :bind ("C-S-d" . duplicate-thing))

;; apt install ripgrep
(use-package rg
  :ensure t
  :config
  ;; https://github.com/Wilfred/deadgrep/issues/24#issuecomment-942290197
  (defun sta:deadgrep--include-args (rg-args)
  "Adds flags to rigrep"
  ;;(push "--hidden" rg-args) ;; consider hidden folders/files
  (push "--multiline" rg-args))
  (advice-add 'deadgrep--arguments :filter-return #'sta:deadgrep--include-args))

(use-package deadgrep
  :ensure t
  :pin melpa
  :bind (:map deadgrep-mode-map
              ("t" . sta:deadgrep-file-type)))

(use-package treemacs
  :ensure t
  :defer t
  :hook
  (treemacs-mode . (lambda ()
                     (display-line-numbers-mode -1)))
  :config
  (defun my-hidden-stuff (filename absolute-path)
    (or (string-equal filename "__pycache__")
        (string-prefix-p "/HOLD/MY/BEER/" absolute-path)))
  (add-to-list 'treemacs-ignored-file-predicates #'my-hidden-stuff)
  ;; treemacs-find-file-node is where a frame without the changed file's
  ;; project blows up (project is nil); the timer is the other place such
  ;; refreshes surface ("Error running timer").
  (dolist (fn '(treemacs-do-delete-single-node
                treemacs-do-insert-single-node
                treemacs--recursive-refresh-descent
                treemacs-update-single-file-git-state
                treemacs-find-visible-node
                treemacs-find-file-node
                treemacs--process-file-events
                treemacs-apply-single-annotation))
    (advice-add fn :around #'sta:treemacs-ignore-stale-dom))
  (progn
    (setq treemacs-buffer-name-function            #'treemacs-default-buffer-name
          treemacs-buffer-name-prefix              " *Treemacs-Buffer-"
          treemacs-collapse-dirs                   (if treemacs-python-executable 3 0)
          treemacs-deferred-git-apply-delay        0.5
          treemacs-directory-name-transformer      #'identity
          treemacs-display-in-side-window          t
          treemacs-eldoc-display                   'simple
          treemacs-file-event-delay                2000
          treemacs-file-extension-regex            treemacs-last-period-regex-value
          treemacs-file-follow-delay               0.2
          treemacs-file-name-transformer           #'identity
          treemacs-follow-after-init               t
          treemacs-expand-after-init               t
          treemacs-find-workspace-method           'find-for-file-or-pick-first
          treemacs-git-command-pipe                ""
          treemacs-goto-tag-strategy               'refetch-index
          treemacs-header-scroll-indicators        '(nil . "^^^^^^")
          treemacs-hide-dot-git-directory          nil
          treemacs-hide-gitignored-files-mode      nil
          treemacs-indentation                     2
          treemacs-indentation-string              " "
          treemacs-is-never-other-window           t
          treemacs-max-git-entries                 5000
          treemacs-missing-project-action          'ask
          treemacs-move-files-by-mouse-dragging    nil
          treemacs-move-forward-on-expand          nil
          treemacs-no-png-images                   t
          treemacs-no-delete-other-windows         t
          treemacs-project-follow-cleanup          nil
          treemacs-persist-file                    (expand-file-name ".cache/treemacs-persist" user-emacs-directory)
          treemacs-position                        'left
          treemacs-read-string-input               'from-child-frame
          treemacs-recenter-distance               0.1
          treemacs-recenter-after-file-follow      nil
          treemacs-recenter-after-tag-follow       nil
          treemacs-recenter-after-project-jump     'always
          treemacs-recenter-after-project-expand   'on-distance
          treemacs-litter-directories              '("/node_modules" "/.venv" "/.cask")
          treemacs-project-follow-into-home        nil
          treemacs-show-cursor                     nil
          treemacs-show-hidden-files               t
          treemacs-silent-filewatch                t
          treemacs-silent-refresh                  t
          treemacs-sorting                         'alphabetic-asc
          treemacs-select-when-already-in-treemacs 'move-back
          treemacs-space-between-root-nodes        t
          treemacs-tag-follow-cleanup              t
          treemacs-tag-follow-delay                1.5
          treemacs-text-scale                      nil
          treemacs-user-mode-line-format           nil
          treemacs-user-header-line-format         nil
          treemacs-wide-toggle-width               70
          treemacs-width                           35
          treemacs-width-increment                 1
          treemacs-width-is-initially-locked       nil
          treemacs-workspace-switch-cleanup        nil)

    (treemacs-follow-mode t)
    (treemacs-filewatch-mode t)
    (treemacs-fringe-indicator-mode 'always)

    (pcase (cons (not (null (executable-find "git")))
                 (not (null treemacs-python-executable)))
      (`(t . t)
       (treemacs-git-mode 'deferred))
      (`(t . _)
       (treemacs-git-mode 'simple)))

    ))


(use-package treemacs-projectile
  :after (treemacs projectile)
  :ensure t)

(use-package treemacs-magit
  :after (treemacs magit)
  :ensure t)

;; buffer name handling
(use-package uniquify
  :custom
  (uniquify-buffer-name-style 'post-forward)
  (uniquify-separator "/"))

;; widen currently used window
;; (use-package golden-ratio
;;   :ensure t
;;   :hook (after-init . golden-ratio-mode)
;;   :delight
;;   :custom
;;   (golden-ratio-auto-scale t)
;;   (golden-ratio-exclude-modes '(occur-mode)))

;; yasnippets everywhere
(use-package yasnippet
  :ensure t
  :delight yas-minor-mode
  :bind ("M-s" . yas-expand)
  :custom
  (yas-prompt-functions '(yas/ido-prompt))
  :config
  (yas-global-mode 1))

(use-package vundo
  :ensure t
  :defer t
  :config
  (setq vundo-glyph-alist vundo-unicode-symbols)
  :bind (("C-x u"   . vundo)))

(use-package undo-fu-session
  :ensure t
  :config
  (defun sta:undo-fu-session-save-compatible-buffers ()
    "Persist undo data for file buffers whose contents match disk."
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (and (bound-and-true-p undo-fu-session-mode)
                   buffer-file-name
                   (not (buffer-modified-p)))
          (undo-fu-session-save)))))
  (add-hook 'kill-emacs-hook #'sta:undo-fu-session-save-compatible-buffers)
  (undo-fu-session-global-mode))

;; show help while pressing part of the chord f.e M-q
(use-package which-key
  :ensure t
  :delight
  :custom
  (which-key-show-early-on-C-h t)
  (which-key-idle-delay 0.5)
  (which-key-idle-secondary-delay 0.05)
  :config
  (which-key-mode))

(use-package hydra :commands defhydra :ensure t)

(use-package winner :ensure t :config (winner-mode t))

;; help on stereoids
(use-package helpful
  :ensure t
  :bind (("C-h f"   . helpful-callable)
         ("C-h v"   . helpful-variable)
         ("C-h k"   . helpful-key)
         ("C-c C-d" . helpful-at-point)
         ("C-h F"   . helpful-function)
         ("C-h C"   . helpful-command)))

;; find symbol at point
(use-package smartscan
  :ensure t
  :config
  (global-smartscan-mode 1))

(use-package dot-mode
  :ensure t
  :init
  (add-hook 'find-file-hook 'dot-mode-on))

;; camel, snake, etc 
(use-package string-inflection :ensure t)


;; info pages more readable
(use-package info-colors
  :ensure t
  :config
  (add-hook 'Info-selection-hook 'info-colors-fontify-node))

;; apt install git
(use-package magit
  :ensure t
  ;; :custom
  ;;(magit-diff-auto-show 't) ; dont show diffs on comit and such
  :bind ("C-x c" . magit-status))

;; `N` (or `'`) in magit buffers opens the forge dispatch. Needs a token in
;; ~/.authinfo: machine api.github.com login USER^forge password TOKEN
(use-package forge
  :ensure t
  :after magit)

(use-package diff-hl
  :ensure t
  :after magit
  :config
  (global-diff-hl-mode)
  (add-hook 'dired-mode-hook #'diff-hl-dired-mode)
  (add-hook 'magit-post-refresh-hook #'diff-hl-magit-post-refresh))

;; builds forge-correct (github/gitlab/gitea/forgejo/bitbucket/sourcehut/...)
;; URLs from the current git remote - see sta:goto-forge-* in defuns.el for
;; the issues/PRs/org wrappers this doesn't cover itself, and
;; `sta:vc-forge-alist' there for the single table all forge-specific
;; knowledge lives in. Self-hosted instances (gitea/forgejo/bitbucket -
;; GitHub/GitLab are auto-recognized by hostname, even self-hosted) need
;; telling apart per-project via the `sta:forge-type' dir-local, e.g. one
;; .dir-locals.el at the root of a directory holding many Forgejo repos:
;;   ((nil . ((sta:forge-type . forgejo))))
;; The hostname itself is read from each repo's own .git/config
;; automatically - `sta:forge-type' only says what software it runs. See
;; `sta:forge-type''s docstring in defuns.el for the full explanation.
(use-package git-link
  :ensure t
  :custom
  (git-link-open-in-browser #'sta:vivaldi))

;; mini frame on otop instead of minibuffer
;;(use-package mini-frame
;;  :ensure t
;;  :config
;;  (mini-frame-mode +1))

;; Picks the project's .venv (also uv/poetry/pipenv/pyenv/conda) per buffer and
;; points flycheck, formatters and lsp at it. Needs `dasel' on PATH.
(use-package pet :ensure t)

;; dash
(use-package devdocs
  :ensure t
  :config
  ;; M-x devdocs-install
  (setq-default devdocs-current-docs '("django~6.0"
                                       ;;"elisp"
                                       "html"
                                       "http"
                                       ;;"javascript"
                                       "lua~5.4"
                                       "postgresql~18"
                                       "python~3.14"
                                       "python~3.9"
                                       "numpy~2.4"
                                       "redis"))
  (add-hook 'devdocs-mode-hook (lambda () (text-scale-set 2))))

;; jump to char/word
(use-package avy
  :ensure t
  :bind ("s-." . avy-goto-char-2)
  :custom
  (avy-all-windows t))

;; jump troigh windows
(use-package ace-window
  :ensure t
  :bind ("s-j" . ace-select-window)
  :init (setq aw-dispatch-always t))

;; MELPA's 20260618 snapshot crashes Emacs 30.2 during client-frame creation.
(use-package dimmer
  :ensure t
  :pin melpa-stable
  :load-path "~/.emacs.d/elpa/dimmer-0.4.3"
  :custom
  (dimmer-fraction .4)
  :config
  (dimmer-configure-which-key)
  (advice-add 'dimmer-face-color :around #'sta:dimmer-skip-unresolved-face)
  (dimmer-mode 1))

(use-package whitespace-cleanup-mode :ensure t)
(use-package ascii-table :ensure t)

(use-package editorconfig
  :ensure t
  :config
  (editorconfig-mode 1))

;; lua support
(use-package lua-mode
  :ensure t
  :mode ("\\.lua$" . lua-mode)
  :config
  (add-to-list 'interpreter-mode-alist '("lua" . lua-mode)))

;; clojure
(use-package clojure-mode :ensure t :defer)
(use-package cider :ensure t :defer)

;;rust
(use-package rust-mode :ensure t :defer)

;;this is java
(use-package cc-mode
  :config
  (add-hook 'java-mode-hook (lambda ()
              (setq-local indent-tabs-mode t
                          tab-width 2
                          c-basic-offset 2))))
(use-package lsp-java :ensure t :defer)
(use-package gradle-mode :ensure t :defer)

;; kotlin
(use-package kotlin-mode :ensure t :mode ("\\.kts?\\'" . kotlin-mode))

;; godot
(use-package gdscript-mode :ensure t :mode ("\\.gd\\'" . gdscript-mode))

;; markdown support
(use-package markdown-mode
  :ensure t
  :defer
  :mode (("\\.text\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode)
         ("\\.md\\'" . markdown-mode))
  :config
  ;; markdown-preview calls browse-url-of-buffer which switches to the HTML
  ;; output buffer, so setq-local won't reach it. cl-letf on default-value
  ;; overrides the global default seen by all buffers without a local binding.
  ;; Named function (not lambda) so reloading replaces the advice instead of
  ;; stacking a new anonymous one on top of the old.
  (defun sta:markdown-preview-advice (orig &rest args)
    ;; pandoc --standalone warns and emits an empty <title> without one.
    (let ((markdown-command (append markdown-command
                                    (list "--metadata"
                                          (concat "pagetitle="
                                                  (or (save-excursion
                                                        (goto-char (point-min))
                                                        (when (re-search-forward "^#[ \t]+\\(.+?\\)[ \t#]*$" nil t)
                                                          (match-string-no-properties 1)))
                                                      (file-name-base (buffer-name)))
                                                  " (" (format-time-string "%F %R") ")")))))
      (cl-letf (((default-value 'browse-url-browser-function) 'sta:firefox))
        (apply orig args))))
  (advice-add 'markdown-preview :around #'sta:markdown-preview-advice)
  :custom
  ;; pandoc's built-in stylesheet hardcodes body max-width: 36em (not a template
  ;; variable), so override it via header-includes, which lands after it.
  ;; Tables are children of body, so body's max-width can't be exceeded by
  ;; plain widths; they're sized to their content and centred on the viewport
  ;; (left:50% + translateX) so they can break out of the column up to 95vw.
  ;; pandoc makes them display:block;width:100%, hence the display reset.
  ;; A list, not a string: markdown-mode splits strings on whitespace without
  ;; a shell, so shell-style quotes would end up literally in the HTML.
  (markdown-command
   (list "pandoc" "-f" "markdown" "-t" "html5" "--standalone" "--highlight-style=tango"
         "-V" (concat "header-includes=<style>"
                      "body{max-width:50em}"
                      "table{display:table;width:max-content;min-width:100%;max-width:95vw;"
                      "position:relative;left:50%;transform:translateX(-50%)}"
                      "</style>"))))  ;; apt install pandoc

;; rst support
(use-package rst
  :ensure t
  :defer
  :mode (("\\.txt\\'" . rst-mode)
         ("\\.rst\\'" . rst-mode)
         ("\\.rest\\'" . rst-mode)))

;; adoc support
(use-package adoc-mode
  :ensure t
  :defer
  :mode ("\\.adoc\\'" . adoc-mode))

;; elastic support
(use-package es-mode
  :ensure t
  :mode (("\\.elastic$" . es-mode)
         ("\\.es$" . es-mode)))
  ;;:config
  ;;(add-hook 'es-mode-hook (lambda () (company-mode))))


;; (use-package jq-mode
;;   :ensure t
;;   :straight (:host github :repo "emacsmirror/jq-mode")
;;   :mode "\\.jq\\'")

;; postman for big boys
(use-package restclient
  :straight (:host github :repo "pashky/restclient.el"
                   :commit "b9b373c8fbd5c5f764e34541d1b496e1bb0d7dc1")
  ;;straight (:host github :repo "emacsorphanage/restclient"
  ;;                :commit "master")
  :mode (("\\.rest$" . restclient-mode)
         ("\\.http$" . restclient-mode))
  :config
  (add-hook 'restclient-mode-hook (lambda ()
              (setq-local indent-tabs-mode t
                    tab-width 2))))

(use-package consult-jq
  :straight (:host github :repo "bigbuger/consult-jq")
  :after consult
  :config
  (setq consult-jq-completion-styles '(basic partial-completion)))


;; systemd units support
(use-package systemd
  :ensure t
  :defer
  :mode ("\\.service$" . systemd-mode))

;; ;; ansible
(use-package poly-ansible
  :ensure t
  :defer
  :config
  (add-hook 'yaml-mode-hook '(lambda () (ansible 1))))

(use-package yaml-pro
  :ensure t
  :after yaml-mode
  :hook (yaml-mode . yaml-pro-mode))

(use-package ansible
  :ensure t
  :defer
  :config
  (add-hook 'yaml-mode-hook '(lambda () (ansible 1))))


;; dockerfile
(use-package dockerfile-mode :ensure t :defer)

;; direnv
(use-package direnv
  :ensure t
  :config
  (direnv-mode))

(use-package just-mode
  :ensure t
  :mode ("\\(?:[Jj]ustfile\\|\\.just\\)\\'" . just-mode))

(use-package csv-mode :ensure t)

;; epub
(use-package nov
  :ensure t
  :defer
  :mode ("\\.epub\\'" . nov-mode))

;; html/js/css/django...
(use-package web-mode ;; https://web-mode.org
  :ensure t
  :defer
  :mode ("\\.html?\\'" . web-mode)
  :custom
  (web-mode-markup-indent-offset 2)
  (web-mode-css-indent-offset 2)
  (web-mode-code-indent-offset 2)
  (web-mode-enable-current-column-highlight t)
  (web-mode-engines-alist '(("django" . "\\.html\\'"))))

(use-package js-auto-format-mode
  :ensure t
  :defer
  :config
  (add-hook 'js-mode-hook #'js-auto-format-mode))

;; typescript/tsx/js via built-in tree-sitter modes
(use-package treesit-auto
  :ensure t
  :custom
  (treesit-auto-install 'prompt)
  :config
  (treesit-auto-add-to-auto-mode-alist '(tsx typescript js))
  (global-treesit-auto-mode))

(use-package svelte-mode
  :ensure t
  :defer
  :mode ("\\.svelte\\'" . svelte-mode))

;; the one format-on-save mechanism (ruff, prettier), kept separate from lsp
;; (same split as pylsp/ruff above)
(use-package apheleia
  :ensure t
  :config
  (setf (alist-get 'prettier apheleia-formatters)
        '("prettier" "--stdin-filepath" filepath))
  ;; stock `ruff' adds --line-length from fill-column, overriding pyproject.toml
  (setf (alist-get 'ruff-pyproject apheleia-formatters)
        '("ruff" "format" "--silent" "--stdin-filename" filepath "-"))
  (dolist (mode '(python-mode python-ts-mode))
    (setf (alist-get mode apheleia-mode-alist) '(ruff-pyproject)))
  (dolist (mode '(js-ts-mode typescript-ts-mode tsx-ts-mode svelte-mode))
    (setf (alist-get mode apheleia-mode-alist) '(prettier)))
  ;; not apheleia-global-mode: that turns it on in every buffer (agent-shell,
  ;; magit...). Only editing buffers, and no lisp reindent-on-save.
  (dolist (mode '(emacs-lisp-mode lisp-mode lisp-interaction-mode))
    (setf (alist-get mode apheleia-mode-alist nil 'remove) nil))
  (dolist (hook '(prog-mode-hook yaml-mode-hook yaml-ts-mode-hook svelte-mode-hook))
    (add-hook hook #'apheleia-mode)))

(use-package sqlite-mode-extras
  :ensure t
  :bind (:map
         sqlite-mode-map
         ("n" . next-line)
         ("p" . previous-line)
         ("b" . sqlite-mode-extras-backtab-dwim)
         ("f" . sqlite-mode-extras-tab-dwim)
         ("+" . sqlite-mode-extras-add-row)
         ("D" . sqlite-mode-extras-delete-row-dwim)
         ("C" . sqlite-mode-extras-compose-and-execute)
         ("E" . sqlite-mode-extras-execute)
         ("S" . sqlite-mode-extras-execute-and-display-select-query)
         ("DEL" . sqlite-mode-extras-delete-row-dwim)
         ("g" . sqlite-mode-extras-refresh)
         ("<backtab>" . sqlite-mode-extras-backtab-dwim)
         ("<tab>" . sqlite-mode-extras-tab-dwim)
         ("RET" . sqlite-mode-extras-ret-dwim)))

;; packer
(use-package hcl-mode :ensure t :defer)

;; browser
(use-package w3m
  :ensure t
  :defer
  :custom
  (browse-url-browser-function #'sta:browse-url-choose)
  :config
  (autoload 'w3m-browse-url "w3m" "Ask a WWW browser to show a URL." t))

;; nicer pdf rendering
(use-package pdf-tools
  :ensure t
  :pin melpa
  :defer
  :init
  (setq
   pdf-info-epdfinfo-program "/usr/bin/epdfinfo" ;; apt install elpa-pdf-tools-server
   pdf-view-incompatible-modes '(display-line-numbers-mode))
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook
  ((pdf-view-mode-hook . pdf-view-fit-height-to-window)
   (pdf-view-mode-hook . pdf-links-minor-mode)
   (pdf-view-mode-hook . pdf-annot-minor-mode)
   (pdf-view-mode-hook . pdf-view-auto-slice-minor-mode)
   (pdf-view-mode-hook . (lambda ()
                           (when (eq
                                  (frame-parameter nil 'background-mode)
                                  'dark)
                             (pdf-view-midnight-minor-mode))))))

;; well...
(use-package xkcd :ensure t :defer)
(use-package snow :ensure t :defer)
(use-package fireplace :ensure t :defer)

;; screensaver
(use-package zone
  :ensure t
  :init
  (setq zone-programs [zone-pgm-putz-with-case
                       zone-pgm-drip-fretfully
                       zone-pgm-random-life
                       zone-pgm-drip])
  :config
  (sta:zone-when-idle 300))

;; bun install -g @agentclientprotocol/claude-agent-acp @zed-industries/codex-acp @openai/codex @github/copilot
;; mistral vibe (free tier): uv tool install mistral-vibe, then run `vibe --setup' once
;; to store the API key in ~/.vibe/.env (agent-shell uses the CLI's own credentials).
(use-package agent-shell
  :ensure t
  :bind (:map agent-shell-mode-map
         ("C-c C-y" . agent-shell-copy-last-output)
         ("C-c C-d" . agent-shell-copy-as-markdown))
  :config
  (setq agent-shell-agent-configs
        (list #'agent-shell-anthropic-make-claude-code-config
              #'agent-shell-github-make-copilot-config
              #'agent-shell-mistral-make-config
              #'agent-shell-openai-make-codex-config)
        agent-shell-chat-mode-enabled nil)
  ;; Always start fresh: skips the resume-session / "New shell" prompts on every
  ;; entry point (C-x l a, llm-offtopic, project switches). To resume an old
  ;; session, bind this to `prompt' for one call.
  (setopt agent-shell-session-strategy 'new))

;; (use-package eca
;;   :vc (:url "https://github.com/editor-code-assistant/eca-emacs" :rev :newest))

;; (package-vc-install '(ultra-scroll :vc-backend Git :url  "https://github.com/jdtsmith/ultra-scroll"))
(use-package ultra-scroll
  :ensure t
  ;:load-path "~/code/emacs/ultra-scroll" ; if you git clone'd instead of package-vc-install
  :init
  (setq scroll-conservatively 101 ; important!
        scroll-margin 0)
  :config
  (ultra-scroll-mode 1))

;; show cursor on win change
(use-package beacon
  :ensure t
  :delight
  :config
  (beacon-mode 1))
