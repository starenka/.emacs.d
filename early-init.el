;;; -*- lexical-binding: t; -*-
(setenv "LSP_USE_PLISTS" "true")
(setq load-prefer-newer t)

;; init.el calls (package-initialize) itself; loading package.el earlier makes
;; straight warn about loading packages twice.
(setq package-enable-at-startup nil)

;; Third-party files without a lexical-binding cookie (Debian site-start.d,
;; 2013-era themes) can't be fixed here; the warning fires for every one of
;; them on each start. Must be set this early: site-start.d loads before init.el.
(add-to-list 'warning-inhibit-types '(files missing-lexbind-cookie))
