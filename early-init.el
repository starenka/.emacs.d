;;; -*- lexical-binding: t; -*-
(setenv "LSP_USE_PLISTS" "true")
(setq load-prefer-newer t)

;; init.el calls (package-initialize) itself; loading package.el earlier makes
;; straight warn about loading packages twice.
(setq package-enable-at-startup nil)
