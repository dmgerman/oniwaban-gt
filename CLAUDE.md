# CLAUDE.md — oniwaban-gt

Runs interactive Emacs commands by voice, on top of earwig
(`~/.emacs.d/modules/earwig`, upstream https://github.com/thndrbrrr/earwig).
User documentation: `readme.org`.  Design: `ai/design.org`.  Work is
tracked in the ~/.emacs.d beads, epic emacs-54f.2 "oniwaban-gt: proof
of concept" (label `oniwaban-gt`).

## Rules

- **Claude commits in this repository** (the user's instruction of
  2026-11-26, until the user says otherwise), following the commit
  rules of `~/.emacs.d/CLAUDE.md`: commit only when a bead is closed or
  the user asks, only that bead's changes, no attribution trailers.
  Never push without being asked.
- **The design is `ai/design.org`.**  Implement what it says; when the
  implementation shows the design is wrong or incomplete, change the
  design in the same bead and say so.
- **Generic package.**  Code must not depend on the user's own Emacs
  configuration; their setup is only a test case.
- **Tests with every change.**  Each bead adds tests for what it adds.
  Most behaviour is tested without a microphone, by giving earwig the
  text of a command (`earwig-find-command`, `earwig-run-command`) and
  stubbing the recording.  Run `make check-ci` (Emacs 30 and 31) before
  saying a change is done.
- **earwig is pinned.**  The Makefile clones earwig at `EARWIG_REV`
  into `.deps/earwig`.  Never make the tests pick up
  `~/.emacs.d/modules/earwig` by themselves; another checkout is used
  only when named with `EARWIG_DIR=`.
- **No GitHub Actions yet** (the user, 2026-11-26): do not add a
  workflow until the user asks.  `make check-ci` runs the checks
  locally on Emacs 30 and 31.
- **earwig internals.**  The design accepts depending on some internal
  earwig functions (listed in `ai/design.org`, "Implementation
  constraints accepted").  Keep that list current when another one is
  used.
- **Functional style.**  Prefer functions without mutation of local
  variables.  Global state for the pending question and the history is
  approved (the user, 2026-11-26).
- **Makefile.common is shared.**  It is a copy of
  `~/.emacs.d/modules/dmg/Makefile.common`, kept identical by
  `../sync-makefile-common.sh`; never edit it here.

## Running tests and checks

```sh
make               # byte-compile and the Info manual
make test          # ERT suite (clones earwig first)
make check         # compile, lint, checkdoc, check-declare, test
make check-ci      # make check on Emacs 30 and 31
```
