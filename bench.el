;;; bench.el --- profiling and benchmarking helpers -*- lexical-binding: t; -*-

;; Not loaded by init.el: keys.el autoloads these on first use.

(defun sta:profiler-toggle ()
  "Start the built-in profiler (cpu+mem), or stop it and show the report.
Returns `started' or `stopped'."
  (interactive)
  (require 'profiler)
  (if (profiler-running-p)
      (progn (profiler-stop)
             (profiler-report)
             (message "profiler: stopped")
             'stopped)
    (profiler-start 'cpu+mem)
    (message "profiler: started (toggle again to see the report)")
    'started))

(defun sta:benchmark (fn &optional runs)
  "Call FN RUNS times (default 1); return plist :runs :total :per-run :gcs :gc-time.
Times are in seconds. FN gets no arguments."
  (let ((runs (or runs 1)))
    (unless (and (integerp runs) (> runs 0))
      (error "RUNS must be a positive integer, got %S" runs))
    (pcase-let ((`(,total ,gcs ,gc-time) (benchmark-call fn runs)))
      (list :runs runs :total total :per-run (/ total runs)
            :gcs gcs :gc-time gc-time))))

(defun sta:benchmark-format (result)
  "Format a `sta:benchmark' RESULT for the echo area."
  (format "%d runs, %.2f ms/run (%.3f s total), %d gc, %.3f s in gc"
          (plist-get result :runs)
          (* 1000 (plist-get result :per-run))
          (plist-get result :total)
          (plist-get result :gcs)
          (plist-get result :gc-time)))

(defun sta:benchmark-command (fn runs)
  "Benchmark the command or function FN, RUNS times, and echo the result."
  (interactive (list (intern (completing-read "Benchmark function: " obarray #'fboundp t))
                     (read-number "Runs: " 10)))
  (message "%s: %s" fn (sta:benchmark-format
                        (sta:benchmark (lambda () (if (commandp fn) (call-interactively fn) (funcall fn))) runs))))

(provide 'bench)
;;; bench.el ends here
