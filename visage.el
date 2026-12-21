;;; -*- lexical-binding: t; -*-
;;(advice-add 'load-theme :before (lambda (&rest _) (sta:disable-themes)))

;; Theme sources with screenshots:
;;   https://pawelbx.github.io/emacs-theme-gallery/
;;   https://emacsthemes.com
;; C-q / h cycles all of these; C-q t only those with `:selected t'.
;; `:package' names the package providing the theme, which gets installed
;; automatically (`:pin' picks the archive); themes without it ship with Emacs.
;; Not `use-package' syntax: `:pin' merely mirrors its keyword and takes the
;; archive as a string.  Installing is done by `sta:ensure-theme-packages'.
(defvar sta:themes
  '((twilight-bright :selected t :package twilight-bright-theme)
    (hemisu-dark :package hemisu-theme)
    (adwaita-dark :selected t :package adwaita-dark-theme)
    (hemisu-light :package hemisu-theme)
    (alect-light :package alect-themes)
    (monokai :package monokai-theme :pin "melpa")
    (tsdh-light)
    (tsdh-dark)
    (misterioso)))


(with-eval-after-load 'ace-window
  (custom-set-faces
   '(aw-leading-char-face ((t (:inherit region
                                        :box (:line-width 2)
                                        :height 1.6
                                        :weight bold))))))

(with-eval-after-load "twilight-bright-theme"
  (custom-theme-set-faces
   'twilight-bright
   '(hl-line ((nil :foreground "black" :background "#e3f4ff")))
   '(web-mode-current-column-highlight-face ((nil :background "#e3f4ff")))
   '(deadgrep-match-face ((nil :foreground "#cf7900" :background "#fdf9f2")))))

(with-eval-after-load "monokai-theme"
  (custom-theme-set-faces
   'monokai
   ;;'(mode-line ((nil :foreground "black" :background "goldenrod1")))
   ;;'(mode-line-buffer-id ((nil :foreground "gray")))
   '(deadgrep-match-face ((nil :foreground "black" :background "goldenrod1")))
   '(vertico-current ((nil :foreground "black" :background "goldenrod1")))))


(set-face-attribute 'default nil
                    :family "DejaVu Sans Mono"
                    :height 80
                    :weight 'normal
                    :width 'normal)

(set-face-attribute 'fixed-pitch nil
                    :family "DejaVu Sans Mono"
                    :height 1.0 ;; relative to default
                    :weight 'normal
                    :width 'normal)

(set-face-attribute 'variable-pitch nil
                    :family "Noto Sans"
                    :height 1.0 ;; relative to default
                    :weight 'normal
                    :width 'normal)

(setq-default cursor-type '(box . 4))


(defun sta:theme-names (&optional selected-only)
  (cl-loop for (name . props) in sta:themes
           when (or (not selected-only) (plist-get props :selected))
           collect name))

(defun sta:install-theme-package (pkg)
  (unless (package-installed-p pkg)
    (condition-case nil
        (package-install pkg)
      (error (package-refresh-contents)
             (package-install pkg)))))

(defun sta:ensure-theme-packages ()
  "Install (and load) the packages providing the themes in `sta:themes'."
  (dolist (props (mapcar #'cdr sta:themes))
    (when-let* ((pkg (plist-get props :package)))
      (when-let* ((archive (plist-get props :pin)))
        (add-to-list 'package-pinned-packages (cons pkg archive)))
      (condition-case err
          (progn (sta:install-theme-package pkg)
                 (require pkg nil t))
        (error (message "Theme package %s unavailable: %s"
                        pkg (error-message-string err)))))))

(defvar sta:last-theme-file (expand-file-name "var/last-theme" user-emacs-directory))

(defun sta:save-last-theme (theme &rest _)
  (make-directory (file-name-directory sta:last-theme-file) t)
  (with-temp-file sta:last-theme-file
    (insert (symbol-name theme))))

(advice-add 'load-theme :after #'sta:save-last-theme)

;; hemisu paints header-line black even in its light variant, which makes
;; header texts (e.g. agent-shell's) unreadable.  Specs here are re-applied on
;; every enable since reloading a theme wipes its settings.
(defvar sta:theme-face-overrides
  '((hemisu-light (header-line ((t (:background "grey90")))))))

(defun sta:apply-theme-face-overrides (theme)
  (when-let* ((specs (alist-get theme sta:theme-face-overrides)))
    (apply #'custom-theme-set-faces theme specs)))

(add-hook 'enable-theme-functions #'sta:apply-theme-face-overrides)

;; vterm bakes concrete colour values into the text it draws, so after a theme
;; change only rows the terminal redraws pick up the new palette.  Resizing the
;; emulator back and forth damages the whole visible screen (scrollback keeps
;; its old colours).
(defun sta:refresh-vterm-colors ()
  (when (featurep 'vterm)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when-let* (((derived-mode-p 'vterm-mode))
                    ((not vterm-copy-mode))
                    (windows (get-buffer-window-list buf nil t))
                    (proc (get-buffer-process buf))
                    (size (ignore-errors
                            (vterm--window-adjust-process-window-size proc windows))))
          (let ((inhibit-read-only t))
            (vterm--set-size vterm--term (cdr size) (1+ (car size)))
            (vterm--set-size vterm--term (cdr size) (car size))))))))

;; The agent-shell header is an SVG with the theme's colours baked in.
(defun sta:refresh-agent-shell-headers ()
  (when (featurep 'agent-shell)
    (dolist (buf (buffer-list))
      (with-current-buffer buf
        (when (derived-mode-p 'agent-shell-mode)
          (with-demoted-errors "agent-shell header refresh: %S"
            (agent-shell--update-header-and-mode-line)))))))

;; Org's org-level-N inherit outline-N, but monokai has outline-N inherit
;; org-level-N.  While its faces are recomputed one by one that is a transient
;; inheritance cycle, which aborts load-theme on graphical frames and leaves a
;; half-loaded theme behind that breaks the following ones.
(defun sta:switch-theme (theme)
  "Disable the current theme(s) and load THEME."
  (let ((levels (seq-filter #'facep
                            (mapcar (lambda (i) (intern (format "org-level-%d" i)))
                                    (number-sequence 1 8)))))
    (unwind-protect
        (progn
          (dolist (face levels)
            (set-face-attribute face nil :inherit 'unspecified))
          (sta:disable-themes)
          (load-theme theme t))
      (mapc #'custom-theme-recalc-face levels))
    (sta:refresh-vterm-colors)
    (sta:refresh-agent-shell-headers)))

(defun sta:load-default-theme ()
  (let ((theme (or (and (file-exists-p sta:last-theme-file)
                        (intern (string-trim
                                 (with-temp-buffer
                                   (insert-file-contents sta:last-theme-file)
                                   (buffer-string)))))
                   (car (sta:theme-names t)))))
    (sta:switch-theme theme)))

(add-hook 'after-init-hook #'sta:load-default-theme)
;; add-hook prepends, so packages are installed before the theme loads.
(add-hook 'after-init-hook #'sta:ensure-theme-packages)

(defun sta:disable-themes ()
  (mapc 'disable-theme custom-enabled-themes))

(defun sta:reload-theme ()
  (interactive)
  (when-let* ((theme (car custom-enabled-themes)))
    (sta:switch-theme theme)
    (force-mode-line-update t)))

(defun sta:cycle-theme-list (themes)
  (let ((next-theme (or (cadr (memq (car custom-enabled-themes) themes))
                        (car themes))))
    (sta:switch-theme next-theme)
    (message "Theme: %s" next-theme)))

(defun sta:cycle-themes ()
  "Cycle through the themes flagged :selected in `sta:themes'."
  (interactive)
  (sta:cycle-theme-list (sta:theme-names t)))

(defun sta:cycle-all-themes ()
  "Cycle through every theme in `sta:themes'."
  (interactive)
  (sta:cycle-theme-list (sta:theme-names)))
