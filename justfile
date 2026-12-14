## run all ERT tests in batch mode
test:
    emacs -Q -batch -l tests/run-tests.el -f ert-run-tests-batch-and-exit

## opt-in: load init.el against an empty package dir (needs network, slow)
test-bootstrap:
    tests/bootstrap.sh

## startup profile: per-file and per-require load times of the real init.el
bench:
    emacs --batch -l bench/startup.el 2>&1 | sed -n '/== init files/,$p'
