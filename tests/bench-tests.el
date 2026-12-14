;;; bench-tests.el --- ERT tests for bench.el -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)

(load-file (expand-file-name "../bench.el"
                              (file-name-directory (or load-file-name buffer-file-name))))

;;; sta:profiler-toggle

;; load the real library first so the lazy `require' can't clobber the mocks
(require 'profiler)

(ert-deftest defuns-test-profiler-toggle-is-a-command ()
  ;; the toggles hydra calls it via `call-interactively'
  (should (commandp 'sta:profiler-toggle)))

(ert-deftest defuns-test-profiler-toggle-starts-when-idle ()
  (let (started)
    (cl-letf (((symbol-function 'profiler-running-p) (lambda (&rest _) nil))
              ((symbol-function 'profiler-start) (lambda (mode) (setq started mode)))
              ((symbol-function 'message) #'ignore))
      (should (eq (sta:profiler-toggle) 'started))
      (should (eq started 'cpu+mem)))))

(ert-deftest defuns-test-profiler-toggle-stops-and-reports-when-running ()
  (let (calls)
    (cl-letf (((symbol-function 'profiler-running-p) (lambda (&rest _) t))
              ((symbol-function 'profiler-stop) (lambda () (push 'stop calls)))
              ((symbol-function 'profiler-report) (lambda () (push 'report calls)))
              ((symbol-function 'message) #'ignore))
      (should (eq (sta:profiler-toggle) 'stopped))
      (should (equal (nreverse calls) '(stop report))))))

;;; sta:benchmark

(ert-deftest defuns-test-benchmark-runs-function-n-times ()
  (let ((n 0))
    (sta:benchmark (lambda () (cl-incf n)) 7)
    (should (= n 7))))

(ert-deftest defuns-test-benchmark-result-shape ()
  (let ((r (sta:benchmark #'ignore 3)))
    (should (= (plist-get r :runs) 3))
    (should (numberp (plist-get r :total)))
    (should (<= (abs (- (plist-get r :per-run) (/ (plist-get r :total) 3))) 1e-9))
    (should (integerp (plist-get r :gcs)))
    (should (numberp (plist-get r :gc-time)))))

(ert-deftest defuns-test-benchmark-defaults-to-one-run ()
  (should (= (plist-get (sta:benchmark #'ignore) :runs) 1)))

(ert-deftest defuns-test-benchmark-rejects-bad-count ()
  (should-error (sta:benchmark #'ignore 0)))

;;; sta:benchmark-format

(ert-deftest defuns-test-benchmark-format-mentions-runs-and-per-run-ms ()
  (let ((s (sta:benchmark-format '(:runs 10 :total 0.5 :per-run 0.05 :gcs 2 :gc-time 0.01))))
    (should (string-match-p "10 runs" s))
    (should (string-match-p "50\\.00 ms/run" s))
    (should (string-match-p "2 gc" s))))

;;; sta:benchmark-command

(ert-deftest defuns-test-benchmark-command-runs-commands-that-take-arguments ()
  ;; a command like `load-file' needs its interactive spec evaluated; plain
  ;; funcall-interactively with no args signals wrong-number-of-arguments
  (let ((calls 0) (msg nil))
    (cl-letf (((symbol-function 'bench-test-cmd)
               (lambda (n) (interactive "p") (setq calls (+ calls n))))
              ((symbol-function 'message) (lambda (fmt &rest a) (setq msg (apply #'format fmt a)))))
      (sta:benchmark-command 'bench-test-cmd 3)
      (should (= calls 3))
      (should (string-match-p "3 runs" msg)))))

(ert-deftest defuns-test-benchmark-command-runs-plain-functions ()
  (let ((calls 0))
    (cl-letf (((symbol-function 'bench-test-fn) (lambda () (setq calls (1+ calls))))
              ((symbol-function 'message) #'ignore))
      (sta:benchmark-command 'bench-test-fn 2)
      (should (= calls 2)))))
