# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with
code in this repository.

## What this is

lvi — a minimal vi editor in Common Lisp. Normal and insert modes, the
`hjkl`/`w`/`b`/`0`/`$`/`gg`/`G` motions, `x`/`dd`/`i`/`a`/`o`/`u` editing, and
the `:w`/`:q`/`:q!`/`:wq`/`:x` ex commands. SBCL only.

Three ASDF systems in one `lvi.asd`: `lvi`, `lvi/cli` (the `bin/lvi`
executable), `lvi/test`.

## Build & test

```sh
ocicl install                                        # restore deps
make test                                            # the suite
make build                                           # -> bin/lvi
sbcl --non-interactive --eval '(asdf:test-system :lvi)'
```

Dependencies: `alexandria`, and `fiveam` for the tests. `ocicl.csv` is
committed; `ocicl/` and `bin/` are not.

## Architecture

Load order matters and is `:serial t` throughout.

* `src/package.lisp` — the one `#:lvi` package; every other src file starts
  with `(in-package #:lvi)`.
* `src/buffer.lisp` — the line vector, `load-buffer`, `save-buffer`, the
  `lvi-error` condition.
* `src/editor.lisp` — the `editor` struct, `clamp-cursor`, `ensure-visible`.
* `src/motion.lisp` — motions as pure functions of `(buffer line col)`.
* `src/edit.lisp` — mutations and the single-level undo snapshot.
* `src/ex.lisp` — `execute-ex`.
* `src/keys.lisp` — `feed-key`, the mode state machine.
* `src/render.lisp` — `render`, pure.
* `src/term.lisp` — termios, `TIOCGWINSZ`, ANSI output, the key decoder.
* `src/main.lisp` — the event loop.
* `src/cli.lisp` — `lvi/cli:main` (in the `lvi/cli` system only).

## Conventions specific to this codebase

**Nothing above `term.lisp` in the load order may call into it.** That is the
one architectural rule. The editor core is terminal-free, which is why the
suite can drive it directly; breaking the rule breaks the test strategy, not
just a test.

**The buffer's line vector is never empty.** A buffer with no text is one
empty string, not zero lines. Motions, `dd` and the renderer all assume it.
`delete-line-at` on the last line blanks it rather than removing it.

**`render` is pure.** It allocates a fresh vector and mutates nothing.
Scrolling belongs to `ensure-visible`, which `feed-key` calls; do not move it
into `render` for convenience.

**Every command may move the cursor sloppily.** `clamp-cursor` runs at the end
of `feed-key` and owns the "you cannot walk off the end of a line" rule, along
with the normal-vs-insert difference in the last legal column. Do not
re-implement those checks per command.

**Undo is one snapshot, and `u` swaps rather than pops** — that is what gives
authentic vi toggle semantics. `save-undo` is called once per *logical* change:
before `x`, before `dd`, and on *entering* insert mode, so a whole typing
session undoes at once. A command that turns out to change nothing must not
have taken a snapshot, or it destroys the previous one.

**The sticky column** (`goal-col`) is only preserved by `j` and `k`; every
other cursor motion resets it. `$` parks it at `most-positive-fixnum`.

**Errors reach the user as status-line messages, never as signals.** A Lisp
debugger opening on a terminal in raw mode is unrecoverable. `lvi-error` is
caught in `execute-ex` and again in the event loop.

**The `ioctl` declaration is variadic on purpose.** `%ioctl-winsize` has an
`&optional` before its last argument. Removing it silently breaks
`terminal-size` on Apple arm64 — the call returns -1 and the editor falls back
to forking `stty` on every keystroke. Verified by measurement; there is a
regression test in `test/keys-tests.lisp` that skips without a tty.

**Comments explain why.** The non-obvious choices here — the two `tcgetattr`
calls, the variadic `ioctl`, `ISIG` off, swallowing unknown CSI sequences —
each carry the reason they are that way. Keep that.

## Tests

`test/`, ten files plus `package.lisp` and `helpers.lisp`. Package `#:lvi/test`
uses `#:cl #:fiveam #:lvi`; root suite `all-tests` with one sub-suite per
module. Test names are lowercase hyphenated sentences describing the assertion
(`dd-on-the-only-line-leaves-one-empty-line`), not `test-dd`.

`helpers.lisp` provides `make-ed`, `at`, `feed-keys`, `text-of`, `cursor-of`,
`screen-of`, `text-rows-of`, `with-temp-file`, `byte-source` and `decode-keys`.
It is `make-ed`, not `ed`, because `cl:ed` is in the standard and SBCL locks
the package.

The `:perform` clause signals on failure — ASDF ignores a `test-op`'s return
value, so returning `nil` would leave `asdf:test-system` green on a failing
suite.
