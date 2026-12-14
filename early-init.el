;;; -*- lexical-binding: t; -*-
(setenv "LSP_USE_PLISTS" "true")
(setq load-prefer-newer t)

;; init.el calls (package-initialize) itself; loading package.el earlier makes
;; straight warn about loading packages twice.
(setq package-enable-at-startup nil)

;; Silences the warning for third-party files without a lexical-binding cookie
;; that load AFTER early-init (e.g. the 2013-era themes). It cannot reach
;; Debian's /etc/emacs/site-start.d/*: Emacs loads site-start before early-init.
(add-to-list 'warning-inhibit-types '(files missing-lexbind-cookie))
