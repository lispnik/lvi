# lvi

A minimal vi for the terminal, in Common Lisp.

Two modes, ten motions, six editing commands and the ex commands you need to
leave again. It opens a file, lets you change it, and writes it back — nothing
more. There are no counts, no registers, no search and no `:s///`; the point is
not to be Vim but to be a complete, correct, small one.

The interesting part is the shape rather than the feature list. A vi clone is
normally untestable: it is a knot of termios calls, escape sequences and a
screen, and the only way to find out whether `dd` on the last line leaves the
cursor in the right place is to run it and look. lvi is built the other way
round. The buffer, the motions, the key state machine and the screen renderer
never touch a terminal:

* `feed-key` drives the whole editor as a state machine over plain data, so a
  test types at it directly — `(feed-keys editor "ddu")`.
* `render` is a **pure function** returning the screen as a vector of strings,
  so scrolling, the `~` filler, line truncation and the status line are all
  checked with `string=`.
* the escape-sequence decoder reads from an injectable byte source, so a mouse
  report or a truncated CSI sequence is a list of integers in a test rather
  than something you have to provoke a terminal into sending.

What is left over — raw mode, one `ioctl`, and the write that paints a frame —
is about 250 lines in `src/term.lisp`, and it is the only part the
535-assertion suite does not cover.

Dependencies are `alexandria` and, for the tests, `fiveam`. Terminal handling
is hand-rolled on `sb-posix`, so **lvi requires SBCL**.

## Installation

```sh
ocicl install                     # restore the deps pinned in ocicl.csv
sbcl --eval '(asdf:load-system :lvi)'
```

Then either edit from the REPL:

```lisp
(lvi:vi "notes.txt")
```

or build the standalone binary:

```sh
make build        # -> bin/lvi
./bin/lvi notes.txt
```

## Commands

### Normal mode

| Key | |
|---|---|
| `h` `j` `k` `l` | left, down, up, right (the arrow keys work too) |
| `w` `b` | forward, back one word |
| `0` `$` | start, end of line |
| `gg` `G` | first, last line |
| `x` | delete the character under the cursor |
| `dd` | delete the current line |
| `i` `a` | insert before, after the cursor |
| `o` | open a line below and insert |
| `u` | undo — and again to redo |
| `:` | start an ex command |

### Insert mode

Type. `Return` splits the line, `Backspace` deletes backwards (and stops at
column zero, as vi does by default), `ESC` returns to normal mode.

### Ex commands

| Command | |
|---|---|
| `:w [file]` | write |
| `:q` | quit, refusing to discard unsaved changes |
| `:q!` | quit, discarding them |
| `:wq` `:x` | write and quit |

### Faithful details

Small things that separate a vi from a toy, all of them tested:

* **The sticky column.** After `$`, a run of `j` tracks the right-hand edge of
  ragged lines. After moving to a column explicitly, `j` through a short line
  and back out returns to the column you were holding.
* **`u` toggles.** One level of undo, as in the original vi, so `uu` puts you
  back where you started. An entire insert-mode session is one change.
* **Words are runs of one class.** `foo.bar` is three words, and a word never
  spans a line break. A blank line is a word, so `w` and `b` stop on one.
* **`:q` on a modified buffer refuses**, with `E37`.
* **Unknown escape sequences are swallowed whole.** A mouse report or a
  bracketed-paste marker never gets typed into your file.

## Layout

```
lvi.asd              ; systems lvi, lvi/cli, lvi/test
src/package.lisp     ; the one package, with a sectioned export list
src/buffer.lisp      ; the line vector and file I/O
src/editor.lisp      ; editor state, cursor invariants, scrolling
src/motion.lisp      ; motions, as pure functions of (buffer line col)
src/edit.lisp        ; mutations and the undo snapshot
src/ex.lisp          ; the : command line
src/keys.lisp        ; feed-key, the mode state machine
src/render.lisp      ; the pure screen renderer
src/term.lisp        ; termios, TIOCGWINSZ, ANSI, the key decoder
src/main.lisp        ; the event loop
src/cli.lisp         ; bin/lvi (the lvi/cli system only)
test/                ; ten files, one per module
```

Nothing above `term.lisp` in the load order may call into it. That rule is
what keeps the editor testable, and it is the only architectural constraint
worth remembering.

## Running the tests

```sh
make test
```

or directly:

```sh
sbcl --non-interactive --eval '(asdf:test-system :lvi)'
```

Both exit non-zero on failure — the test system's `:perform` signals rather
than returning `nil`, because ASDF discards a `test-op`'s return value and a
suite that merely returned `nil` would leave CI green.

## Implementation notes

**`TIOCGWINSZ` needs a variadic declaration.** `ioctl` is variadic in C.
Declared to `sb-alien` with fixed arity — the obvious way, and the way every
other project in this account does it — SBCL passes the third argument in a
register. That is correct on x86-64 and on Linux, but wrong on Apple arm64,
where variadic arguments go on the stack. Measured on macOS 15 / arm64 /
SBCL 2.6.7 inside a pty set to 41×137:

| declaration | result |
|---|---|
| fixed arity | `rc = -1`, struct untouched |
| `&optional` before the last argument | `rc = 0`, rows 41, cols 137 |

`&optional` marks where the variadic arguments begin so SBCL uses the varargs
convention, and it is a no-op where the two conventions already agree — so it
is the right declaration everywhere, not a Darwin patch. `test/keys-tests.lisp`
has a regression test that compares the ioctl against `stty size`, and skips
itself when there is no controlling terminal.

`terminal-size` still falls back to parsing `stty size`, and then to 24×80, for
the case where the ioctl genuinely fails. That path forks, so it would be far
too slow per keystroke — but by then `have-tty-p` has already established there
is a terminal, and a terminal that answers `tcgetattr` answers `TIOCGWINSZ`.

**Two `tcgetattr` calls.** `sb-posix` has no `copy-termios`, so mutating the
object you intend to restore from destroys the only record of the terminal's
original settings. `enter-raw-mode` reads the attributes twice: one copy is
saved untouched, the other is modified.

**`ISIG` is off**, so `C-c` arrives as a keystroke rather than killing the
editor with an unsaved buffer.

## License

MIT. See [LICENSE](LICENSE).
