# AGENTS.md

Personal Emacs config (Emacs 31.x, GNU/Linux). Everything here is loaded into a
long-running daemon, so a broken defun costs a restart — hence the test suite.

## On every issue start

1. `/issue start <name>` (Codex: `$issue start <name>`) — `.issues/<slug>/` is
   the source of truth for state and is **gitignored**, so it never shows up in
   a diff. Keep `tasks.md` / `progress.md` / `meta.md` live as you work.
2. `git status` — should be clean apart from your own work. Runtime junk
   (`last-theme`, `nohup.out`, `projectile-frecency.eld`, `forge-database.sqlite`,
   `auto-save-list/`, `*~`) is gitignored; if a new kind appears, add it to
   `.gitignore` rather than committing or deleting it.
3. `just test` — establish a green baseline *before* touching anything, so a
   pre-existing failure never gets blamed on your change.
4. Find the owning file (see Layout) and its existing tests
   (`grep -n 'defun-name' tests/`), so you extend coverage instead of
   duplicating it.
5. Don't commit unless asked.

## Layout

`init.el` loads the others in a fixed order (`load-user-file`); a defun must be
defined in a file loaded *before* its first use.

| File | Holds |
| --- | --- |
| `early-init.el`, `init.el` | package managers (package.el + straight.el), load order |
| `defuns.el` | all general-purpose `sta:` functions — the main place logic goes |
| `global.el` | global settings, `use-package` declarations for most packages |
| `keys.el` | every keybinding, plus the hydras (UI layer) |
| `visage.el` | themes and faces |
| `term.el`, `lsp.el`, `pythons.el`, `lisp.el`, `flycheck.el`, `projectile.el`, `proced.el`, `select-ac.el` | per-domain setup |
| `debug.el` | debugging helpers, loaded just before `visage.el` |
| `alzheimer.el` | homegrown minor mode |
| `idle-hl-line.el` | idle-only current-line highlight (replaces the hl-line+ fork); loaded right after `defuns.el` because `global.el` enables it |
| `eless-extras.el` | **not loaded by `init.el`** — pulled in by the `eless` kitty scrollback pager, which runs `emacs -Q` |
| `custom.el` | `custom-set-variables` dump — gitignored, never hand-edit |

Load order in `init.el`: `defuns` → `idle-hl-line` → `global` → `term` → `select-ac` →
`projectile` → `flycheck` → `proced` → `lsp` → `pythons` → `lisp` → `debug` →
`visage` → `keys` → `alzheimer`. `keys.el` comes late because it references
functions and packages from all the others.

Conventions:

- Namespace every defun/defvar `sta:` (mode-specific files use their own
  prefix, e.g. `alzheimer-`).
- **Logic in `defuns.el`, UI in `keys.el`.** A command takes plain arguments
  and stays free of `interactive` prompts where practical; the hydra or keymap
  entry in `keys.el` supplies the interaction. This is what makes things
  testable in `-batch` without loading hydra.
- Prefer a hydra over an `(interactive "c")` char prompt for anything with more
  than ~3 choices — see `sta:toggles`, `sta:windows`, `sta:copy-as-kill`. Blue
  (`:color blue`) for one-shot actions, default red for repeatable ones.
- Install packages with `use-package ... :ensure t`.
- Modern elisp: `pcase` over `cond` chains, `when-let*` / `if-let*`,
  `derived-mode-p` over `(eq major-mode 'x)`, `setopt` over `setq` for
  defcustoms. Return `nil` on "not applicable" rather than signalling.
- Comments explain *why*, not *what*. Most defuns need none.

## TDD: red / green / refactor

The suite is ERT. `tests/run-tests.el` loads every `tests/*-tests.el`
automatically — a new test file needs no registration.

```sh
just test                 # emacs -Q -batch -l tests/run-tests.el -f ert-run-tests-batch-and-exit
```

To run one test while iterating:

```sh
emacs -Q -batch -l tests/run-tests.el --eval '(ert-run-tests-batch-and-exit "defuns-test-copy-as-kill")'
```

(The selector is a regexp over test names. Go through `run-tests.el` rather
than loading a single test file directly — `-Q` alone leaves installed packages
off `load-path` and some test files `require` them.)

**Red.** Write the test first, against the API you *want* — including the
renamed function, the new argument shape, the edge case. Run the suite and read
the failures: they should fail for the reason you expect, not because of a
typo. A test that passes before you implement anything is testing nothing.

**Green.** Write the smallest implementation that satisfies the tests. Run the
whole suite, not just the new file — renames break `tests/keys-tests.el`, which
parses `keys.el`'s shortcut alist as text.

**Refactor.** Clean up with the tests as the safety net. Green after every step.

Then, because batch tests can't see a UI: smoke-test anything interactive in a
real Emacs (or at minimum `emacs -batch` with the package loaded and the
command called via `call-interactively`), and say plainly if you couldn't.

### Test conventions

- One `;;; sta:function-name` comment section per function under test.
- Each test file `load-file`s its target relative to its own location:
  `(load-file (expand-file-name "../defuns.el" (file-name-directory (or load-file-name buffer-file-name))))`.
- Mock with `cl-letf` on `symbol-function`; capture `message` output by
  rebinding it when asserting on user feedback.
- Filesystem tests: `make-temp-file` + `unwind-protect` + `delete-directory`.
  Factor repeated scaffolding into a `defuns-tests--with-...` macro.
- Kill-ring tests bind `kill-ring` to nil; `current-kill` reads through
  `kill-ring-yank-pointer`, so bind both when seeding existing kills.
- Test behavior through the public defun, not internals. Don't grep source
  files for text (as the removed `global-tests.el` did): it pins formatting,
  not behavior. `keys-tests.el` parsing the shortcut alist is the one exception.

## Gotchas

- Two package managers coexist (package.el, straight.el). Add new
  packages via `use-package`/package.el; don't add a third.
- `run-tests.el` disables native-comp JIT and trampolines on purpose — a
  background compile collides with `make-process` mocks. Leave that alone.
- Python LSP: `lsp.el` expects `pylsp` in `~/.emacs.d/.pylsp` (gitignored,
  not created by anything — install steps are at the top of `lsp.el`). If it's
  missing, lsp-mode silently starts only ruff + semgrep and go-to-definition
  dies with "does not support method textDocument/definition".
- `just test` runs `-Q`, but `run-tests.el` calls `package-initialize` itself so
  installed deps are on `load-path`.
- The config runs as a daemon: after a change, the user reloads or restarts it.
  Nothing you edit takes effect in their session automatically. Variables
  already set in the daemon keep their old value until re-evaluated, so even
  `lsp-workspace-restart` won't pick up a changed `setq`.
- Commits: no `Co-Authored-By` trailer, regardless of tool defaults.
