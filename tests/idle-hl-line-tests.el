;;; idle-hl-line-tests.el --- ERT tests for idle-hl-line.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(load-file (expand-file-name "../idle-hl-line.el"
                              (file-name-directory (or load-file-name buffer-file-name))))

;;; idle-hl-line

(ert-deftest idle-hl-line-test-highlight-and-clear ()
  (with-temp-buffer
    (insert "one\ntwo\n")
    (idle-hl-line-highlight)
    (should (overlayp hl-line-overlay))
    (should (overlay-buffer hl-line-overlay))
    (should (memq #'idle-hl-line-unhighlight pre-command-hook))
    (idle-hl-line-unhighlight)
    (should-not (and hl-line-overlay (overlay-buffer hl-line-overlay)))
    (should-not (memq #'idle-hl-line-unhighlight pre-command-hook))))

(ert-deftest idle-hl-line-test-leaves-hl-line-mode-alone ()
  (with-temp-buffer
    (insert "one\n")
    (hl-line-mode 1)
    (let ((ov hl-line-overlay))
      (idle-hl-line-highlight)
      (should-not (memq #'idle-hl-line-unhighlight pre-command-hook))
      (idle-hl-line-unhighlight)
      (should (eq (overlay-buffer ov) (current-buffer))))))

(ert-deftest idle-hl-line-test-mode-toggles-timer ()
  (unwind-protect
      (progn
        (idle-hl-line-mode 1)
        (should (timerp idle-hl-line-timer))
        (should (memq idle-hl-line-timer timer-idle-list))
        (idle-hl-line-mode 1)
        (should (= 1 (cl-count #'idle-hl-line-highlight timer-idle-list
                               :key #'timer--function)))
        (idle-hl-line-mode -1)
        (should-not idle-hl-line-timer)
        (should-not (cl-find #'idle-hl-line-highlight timer-idle-list
                             :key #'timer--function)))
    (idle-hl-line-mode -1)))

(define-derived-mode idle-hl-line-tests--excluded-mode special-mode "Excl")

(ert-deftest idle-hl-line-test-skips-excluded-modes ()
  (let ((idle-hl-line-excluded-modes '(idle-hl-line-tests--excluded-mode)))
    (with-temp-buffer
      (idle-hl-line-tests--excluded-mode)
      (let ((inhibit-read-only t)) (insert "one\n"))
      (idle-hl-line-highlight)
      (should-not (and hl-line-overlay (overlay-buffer hl-line-overlay)))
      (should-not (memq #'idle-hl-line-unhighlight pre-command-hook)))
    (with-temp-buffer
      (insert "one\n")
      (idle-hl-line-highlight)
      (should (overlay-buffer hl-line-overlay))
      (idle-hl-line-unhighlight))))

(ert-deftest idle-hl-line-test-treemacs-excluded-by-default ()
  (should (memq 'treemacs-mode idle-hl-line-excluded-modes)))
