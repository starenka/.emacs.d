## show available targets
default:
    @just --list

## run all ERT tests in batch mode
test:
    emacs -Q -batch -l tests/run-tests.el -f ert-run-tests-batch-and-exit

## opt-in: load init.el against an empty package dir (needs network, slow)
test-bootstrap:
    tests/bootstrap.sh

## startup profile: per-file and per-require load times of the real init.el
bench:
    emacs --batch -l bench/startup.el 2>&1 | sed -n '/== init files/,$p'

## micro-benchmark the side-effect-free sta: defuns (allowlist in bench/defuns.el)
bench-defuns:
    emacs --batch -Q -l tests/run-tests.el --eval '(setq ert-batch-backtrace-right-margin 0)' -l bench/defuns.el 2>&1 | sed -n '/== defuns/,$p'

## create/upgrade the pylsp venv in ~/.emacs.d/.pylsp (see top of lsp.el)
update-pylsp:
    uv venv --allow-existing .pylsp
    uv pip install -p .pylsp -U 'python-lsp-server[all,websockets]' pylsp-rope
