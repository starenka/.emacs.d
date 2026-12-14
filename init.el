;;; -*- lexical-binding: t; -*-
;; packaging

;; https://jeffkreeftmeijer.com/emacs-native-comp-log/
(setq native-comp-async-report-warnings-errors nil)
(setq straight-repository-branch "develop")
;; keep the existing clone (savannah origin) instead of the github mirror straight now defaults to
(setq straight-recipes-nongnu-elpa-url "https://git.savannah.gnu.org/git/emacs/nongnu.git")

(require 'package)
(setq package-install-upgrade-built-in t) ;; allow upgrading built-ins (e.g. transient for magit)
(setq package-archives '(("gnu" . "https://elpa.gnu.org/packages/")
                         ("nongnu" . "https://elpa.nongnu.org/nongnu/")
                         ("melpa" . "https://melpa.org/packages/")
                         ("melpa-stable" . "https://stable.melpa.org/packages/")
                         ("jcs-elpa" . "https://jcs-emacs.github.io/jcs-elpa/packages/"))

      package-archive-priorities
      '(("melpa" . 10)
        ("melpa-stable" . 5)
        ("gnu" . 1)
        ("nongnu" . 1)
        ("jcs-elpa" . 0)))
                          
(package-initialize)

;; Emacs 30 ships use-package with :vc support.
(require 'use-package)

;; Redirect packages' state/config files to var/ and etc/ instead of the top level.
;; Must load before any package that writes state.
(use-package no-littering
  :ensure t
  :demand t
  :config (no-littering-theme-backups)) ; backups -> var/backup, auto-saves -> var/auto-save

;; straigt.el
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))

;; https://mail.gnu.org/archive/html/help-gnu-emacs/2024-04/msg00211.html
;; (setq package-check-signature nil)

;; func to load other init files
(defconst user-init-dir
  (cond ((boundp 'user-emacs-directory)
         user-emacs-directory)
        ((boundp 'user-init-directory)
         user-init-directory)
        (t "~/.emacs.d/")))

(defun load-user-file (file)
  "Load a file in current user's configuration directory"
  (interactive "f")
  (load-file (expand-file-name file user-init-dir)))

;; store customized vars in separate file
(setq custom-file "~/.emacs.d/custom.el")
(load custom-file 'noerror)

(load-user-file "defuns.el")
(load-user-file "idle-hl-line.el")
(load-user-file "global.el")
(load-user-file "term.el")

(load-user-file "select-ac.el")
(load-user-file "projectile.el")
(load-user-file "flycheck.el")
(load-user-file "proced.el")

(load-user-file "lsp.el")
;;(load-user-file "py-autoruff.el")
(load-user-file "pythons.el")
(load-user-file "lisp.el")

(load-user-file "debug.el")

(load-user-file "visage.el")
(load-user-file "keys.el")

;; my modes
(load-user-file "alzheimer.el")
