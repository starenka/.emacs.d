# AGENTS.md

Personal Emacs config (Emacs 30.x, GNU/Linux). Everything here is loaded into a
long-running daemon, so a broken defun costs a restart — hence the test suite.

## On every issue start

1. `/issue start <name>` (Codex: `$issue start <name>`) — `.issues/<slug>/` is
   the source of truth for state and is **gitignored**, so it never shows up in
   a diff. Keep `tasks.md` / `progress.md` / `meta.md` live as you work.
2. `git status` — the working tree usually carries untracked runtime junk
   (`last-theme`, `nohup.out`, `projectile-frecency.eld`). Don't clean it up,
   don't commit it.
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
| `early-init.el`, `init.el` | package managers (package.el + el-get + straight.el), load order |
| `defuns.el` | all general-purpose `sta:` functions — the main place logic goes |
| `global.el` | global settings, `use-package` declarations for most packages |
| `keys.el` | every keybinding, plus the hydras (UI layer) |
| `visage.el` | themes and faces |
| `term.el`, `lsp.el`, `pythons.el`, `lisp.el`, `flycheck.el`, `projectile.el`, `proced.el`, `select-ac.el` | per-domain setup |
| `alzheimer.el` | homegrown minor mode |
| `custom.el` | `custom-set-variables` dump — gitignored, never hand-edit |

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
- Test behavior through the public defun, not internals.

## Gotchas

- Three package managers coexist (package.el, el-get, straight.el). Add new
  packages via `use-package`/package.el; don't add a fourth.
- `run-tests.el` disables native-comp JIT and trampolines on purpose — a
  background compile collides with `make-process` mocks. Leave that alone.
- `just test` runs `-Q`, but `run-tests.el` calls `package-initialize` itself so
  installed deps are on `load-path`.
- The config runs as a daemon: after a change, the user reloads or restarts it.
  Nothing you edit takes effect in their session automatically.
