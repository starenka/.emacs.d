#!/usr/bin/env bash
# Opt-in: load init.el in batch against an EMPTY package dir, so every
# use-package :ensure t has to install from scratch. Needs network and takes
# minutes, hence not part of `just test`. Fails on non-zero exit or any
# "Error"/"Cannot open load file" line in the log.
set -u
root=$(cd "$(dirname "$0")/.." && pwd)
dir=$(mktemp -d "${TMPDIR:-/tmp}/emacs-bootstrap.XXXXXX")
log=${BOOTSTRAP_LOG:-$dir/bootstrap.log}
trap '[ -n "${KEEP:-}" ] || rm -rf "$dir"' EXIT

# config files only: tracked + untracked-not-ignored, no elpa/ straight/
(cd "$root" && git ls-files -co --exclude-standard -z) | (cd "$root" && xargs -0 cp --parents -t "$dir")

emacs -Q --batch --init-directory="$dir" -l "$dir/init.el" >"$log" 2>&1
rc=$?
if [ $rc -ne 0 ] || grep -qE '^(Error|.*Cannot open load file)|\(error ' "$log"; then
    echo "bootstrap FAILED (exit $rc) — log: $log"; tail -20 "$log"
    KEEP=1; exit 1
fi
echo "bootstrap OK ($(ls "$dir/elpa" 2>/dev/null | wc -l) packages installed) — log: $log"
