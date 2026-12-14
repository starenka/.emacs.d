;;; -*- lexical-binding: t; -*-
(setenv "LSP_USE_PLISTS" "true")
(setq load-prefer-newer t)

;; No GC while loading the config (saves ~50ms); the steady-state value is set
;; once startup is done, so global.el must not lower it mid-init.
;; http://bling.github.io/blog/2016/01/18/why-are-you-changing-gc-cons-threshold/
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold 100000000)))

;; init.el calls (package-initialize) itself; loading package.el earlier makes
;; straight warn about loading packages twice.
(setq package-enable-at-startup nil)

;; Silences the warning for third-party files without a lexical-binding cookie
;; that load AFTER early-init (e.g. the 2013-era themes). It cannot reach
;; Debian's /etc/emacs/site-start.d/*: Emacs loads site-start before early-init.
(add-to-list 'warning-inhibit-types '(files missing-lexbind-cookie))

;; Keep native-comp output out of the top level (must be set this early).
(when (fboundp 'startup-redirect-eln-cache)
  (startup-redirect-eln-cache
   (convert-standard-filename (expand-file-name "var/eln-cache/" user-emacs-directory))))
