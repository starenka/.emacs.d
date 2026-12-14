;;; idle-hl-line.el --- highlight the current line when idle -*- lexical-binding: t; -*-

(require 'hl-line)

(defcustom idle-hl-line-delay 5
  "Seconds of idle time before the current line is highlighted."
  :type 'number
  :group 'hl-line)

(defcustom idle-hl-line-excluded-modes '(treemacs-mode)
  "Major modes (or derived) in which the idle highlight is never shown."
  :type '(repeat symbol)
  :group 'hl-line)

(defvar idle-hl-line-timer nil
  "Idle timer driving `idle-hl-line-mode'.")

(defun idle-hl-line-unhighlight ()
  "Clear the idle highlight and stop watching for the next command."
  (remove-hook 'pre-command-hook #'idle-hl-line-unhighlight t)
  (unless (or hl-line-mode global-hl-line-mode)
    (hl-line-unhighlight)))

(defun idle-hl-line-highlight ()
  "Highlight the current line until the next command.
Does nothing in the minibuffer, in `idle-hl-line-excluded-modes', or where
`hl-line-mode' already manages it."
  (unless (or hl-line-mode global-hl-line-mode (window-minibuffer-p)
              (apply #'derived-mode-p idle-hl-line-excluded-modes))
    (let ((hl-line-mode t))
      (hl-line-highlight))
    (add-hook 'pre-command-hook #'idle-hl-line-unhighlight nil t)))

(define-minor-mode idle-hl-line-mode
  "Highlight the current line once Emacs has been idle for a while.
Own take on hl-line+'s `toggle-hl-line-when-idle', without the fork."
  :global t
  (when idle-hl-line-timer
    (cancel-timer idle-hl-line-timer)
    (setq idle-hl-line-timer nil))
  (when idle-hl-line-mode
    (setq idle-hl-line-timer
          (run-with-idle-timer idle-hl-line-delay t
                               #'idle-hl-line-highlight))))

(provide 'idle-hl-line)
;;; idle-hl-line.el ends here
