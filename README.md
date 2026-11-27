# lvi

A vi clone in Common Lisp. POSIX vi/ex behaviour is the baseline, with the
vim conveniences that fit the vi model (multi-level undo, visual mode, text
objects), and Common Lisp as the extension language. One SBCL executable,
no curses or terminfo.

## Building

Requirements: SBCL (2.2 or newer, with threads), ocicl, a UTF-8 xterm-compatible terminal.

```sh
ocicl install cl-ppcre swank fiveam   # once; records versions in ocicl.csv
make                            # builds ./lvi
make test                       # fiveam suite
make install                    # copies lvi to ~/.local/bin
```

`make` and `make test` rely on the ocicl runtime that `ocicl setup` puts in
`~/.sbclrc`; any other ASDF source registry that provides `cl-ppcre`, `swank`
(from SLIME) and `fiveam` works too. The build compiles the `swank-repl` contrib
into the executable. From a REPL: `(asdf:load-system :lvi)` and
`(asdf:test-system :lvi)`.

## Running

```
lvi [+N | + | +/pattern] [-c cmd] [-R] [-r] [-u exrc|NONE] [--swank [PORT]] [file ...]
```

`-r` alone lists swap files; `-r file` recovers one. `--swank` starts a Swank
server inside the editor.

Startup reads `$EXINIT` or `~/.exrc` (ex commands), then
`~/.config/lvi/init.lisp` (Lisp, in package `lvi-user`).

## What is implemented

Normal mode
- Motions: `h j k l w W b B e E ge gE 0 ^ $ | f F t T ; , % G gg H M L { } ( ) [[ ]] + - _ <CR>`,
  `/ ? n N * #` (with `/pat/e+1`-style offsets), `' `` ` and `''`.
- Operators: `d c y < > ! = gq g~ gu gU`, with counts on both sides (`2d3w`), doubled forms (`dd`, `>>`, `guu`).
- Text objects: `iw aw iW aW i( a( ib i[ i{ iB i< i" i' i` ip ap` and their `a` forms.
- Commands: `i a I A o O R x X D C s S Y p P r J gJ ~ u U ^R . m q @ @@ @: & K ZZ ZQ`,
  `^A ^X ^G ^L ^E ^Y ^D ^U ^F ^B zt zz zb ^^ ^Z`, registers `"a`–`"z` (`"A` appends),
  `"0`–`"9`, `"-`, `"_`, `".`, `":`, `"/`, `"%`, `"+` (OSC 52 clipboard).
- vi's operator rules: `cw` acts as `ce`, `dw` stops at end of line, exclusive motions
  ending in column 0 become inclusive or linewise, a failing motion cancels the operator.

Insert/replace mode: `^H ^W ^U ^V ^R{reg} ^T ^D`, arrows, autoindent, abbreviations,
counts (`3ihey<Esc>`), dot-repeat.

Visual mode: `v`, `V`, `^V`; motions, text objects, `o O`, and `d x y c s r J < > = gq ~ u U p : !`.
Blockwise mode works by screen column (tabs and wide characters included) and adds
`I A $ D X Y C`; block yanks put back as rectangles.

Macros record every key, arrows included.

`=` indents with `equalprg` if set, as Lisp if `lisp` is set (automatic for `.lisp .asd
.cl .el .scm ...`, honouring `lispwords` plus any `def*`/`with-*` form), else by brackets.
`gq` reflows paragraphs to `textwidth` (79 if 0), keeping comment leaders (`;; # // -- %`)
and hanging indents.

Ex: addresses `N . $ 'x /re/ ?re? \/ +N -N` with `,` `;` `%`; commands
`w wq x q qa e r f n prev rew args cd pwd d y pu m co t j > < k mark u redo p nu # l =`,
`s & ~ g v normal set map noremap imap inoremap nnoremap unmap ab una ! sh so noh registers
marks suspend version lisp execute autocmd recover preserve`, plus the Lisp commands under
"REPL". `:s` supports `& \0-\9 \u \l \U \L \E \r ~` and flags `g c i I n e &`
with a count; `:g` uses two passes with line marks, so `:g/x/m0` and `:g/x/d` are correct,
and undoes in one step.

Options: `tabstop shiftwidth autoindent expandtab ignorecase smartcase wrapscan magic
number list wrap showmode ruler scrolloff hlsearch fixeol report undolevels timeoutlen
shell readonly textwidth lisp lispwords equalprg swapfile laststatus statusline` (with vi abbreviations, `no`, `inv`, `!`, `?`, `&`, `+=`, `-=`).

Files: UTF-8 with invalid bytes reported as `[converted]`, CRLF files kept CRLF, missing
final newline reported as `[noeol]` (restored on write unless `nofixeol`), atomic writes
that keep file modes and write through symlinks and hard links in place, mtime check before
overwriting.

Status line: `laststatus` 0 never, 1 when a REPL buffer exists as well (default), 2 always.
`statusline` is a vim-style format: `%f %F %t %m %r %y %l %L %c %v %V %p %P %=`, `%%`, a width
(`%5l`, `%-5l`), lvi's `%S` (mode) and `%R` (REPL state), and `%{form}` for any Lisp form. The
default is `" %f %m%r%=%y %R  %l,%c%V  %P "`. Setting `lvi:*statusline-function*` to a
function of the editor replaces the format entirely. In `:set`, `\ ` is a literal space.

Swap files: a modified buffer is saved to `$XDG_STATE_HOME/lvi/swap/` (default
`~/.local/state/lvi/swap/`) after 200 changes or 4 idle seconds, and on SIGHUP or SIGTERM.
Opening a file that has a swap file reports it and uses `.swo`, `.swn`, ... so nothing is
overwritten; `:recover` (or `lvi -r file`) restores it, and writing the buffer removes the
swap file. Output from other Lisp threads goes to `lvi.log` next to the swap directory.

## REPL

lvi talks the SLIME protocol in both directions.

- `--swank [PORT]` or `:swank [PORT]` starts a Swank server in the editor, so Emacs/SLIME,
  another lvi, or lvi itself can connect to the running editor.
- `:repl [host:]port` connects to any Swank server (default `127.0.0.1:4005`, or lvi's own
  port) and opens a REPL buffer. `~/.slime-secret` is sent if present.

In the REPL buffer, Enter submits the input after the prompt once its parentheses balance
(otherwise it inserts a newline), in insert or normal mode. `^P`/`^N` in insert mode walk the
history. Output streams in as it is written, `(read-line)` reads your next input line, and
`(in-package ...)` changes the prompt. An error opens the debugger: the condition, restarts
and backtrace appear in the buffer with a `[1] CL-USER>` prompt; type a restart number, or
`abort`. `^^` / `:e #` switches between the REPL and your file. Servers without the
`swank-repl` contrib are used through `eval-and-grab-output` instead.

From a source buffer: `:eval` evaluates the top-level form at the cursor (or a range),
`:load` and `:compile` load or compile the file in the connected Lisp, `:describe sym` and
`K` describe the symbol under the cursor (`K` runs `man` when not connected), `:interrupt`
interrupts the evaluation, `:disconnect` closes the connection.

Code evaluated in lvi's own Swank server runs on a Swank thread; wrap anything that touches
the editor in `lvi:in-editor`, which runs it on the editor thread between keystrokes:

```lisp
(lvi:in-editor (lvi:set-message lvi:*editor* "hello from the REPL"))
```

## Extending

Everything the editor is built from is available to `init.lisp` or `:lisp`:

```lisp
(in-package :lvi-user)

;; A motion: BODY returns (values line col).
(defmotion next-blank-line ("gb") (:jump t) (ed line col count)
  (let ((b (editor-buffer ed)))
    (values (or (loop for l from (1+ line) below (line-count b)
                      when (string= "" (line-text b l)) return l)
                (motion-failed))
            0)))

;; An ex command.
(defex "wc" (:range :none) (ed inv)
  (set-message ed "~D characters" (buffer-length (editor-buffer ed))))

;; An option.
(defoption keywordprg :type string :default "man" :abbrev "kp")

;; A hook: strip trailing blanks from Lisp files before writing.
(defhook strip-trailing-blanks :buf-write-pre (ed :pattern "*.lisp,*.asd")
  (execute-ex-line ed "%s/\\s\\+$//e" :record nil))
```

`defoperator`, `defcommand`, `deftextobject` and `defvisual` work the same way.

Hook events: `:buf-read-post :buf-write-pre :buf-write-post :buf-enter :insert-enter
:insert-leave :cursor-hold :editor-start :editor-quit`. From ex, `:autocmd Event pattern cmd`
registers the same hooks with vim's event names (`BufReadPost BufWritePre BufWritePost
BufEnter InsertEnter InsertLeave CursorHold VimEnter VimLeave`), `:autocmd [Event]` lists
them and `:autocmd! [Event]` removes them.

`:execute` builds a command from Lisp: strings are used as they are, other forms are
evaluated in `lvi-user` and their printed value spliced in.

```
:execute "normal " (* 2 3) "j"
:exe "s/foo/" (string-upcase "bar") "/g"
```

## Layout

| File | Contents |
| --- | --- |
| `src/rope.lisp` | Persistent AVL rope with cached char/newline counts |
| `src/buffer.lisp` | Buffer, line/offset mapping, marks, Fenwick-tree tracker sets for `:g` |
| `src/files.lisp` | Encoding, CRLF, atomic writes |
| `src/editor.lisp` | Editor state, key sources (terminal, macros, mappings), change groups, undo, `U` |
| `src/remote.lisp` | `call-in-editor` queue for other threads |
| `src/bindings.lisp` | Keymaps, `def*` macros, command parser, `motion->region` rules |
| `src/motions.lisp`, `textobjects.lisp`, `operators.lisp`, `commands.lisp` | Normal mode |
| `src/insert.lisp`, `visual.lisp`, `block.lisp`, `cmdline.lisp` | Other modes |
| `src/reformat.lisp` | `=` (Lisp and bracket indenters) and `gq` |
| `src/regex.lisp`, `search.lisp` | vi patterns translated to cl-ppcre, line-wise search |
| `src/ex-parse.lisp`, `ex-commands.lisp` | Ex language |
| `src/hooks.lisp` | `defhook`, `:autocmd`, `:execute` |
| `src/swap.lisp` | Swap files and recovery |
| `src/repl.lisp` | Swank server, Swank client, REPL buffer, `:eval :load :compile :describe K` |
| `src/terminal.lisp` | Raw mode via sb-posix, key decoding, SIGWINCH (the porting surface) |
| `src/display.lisp` | Render to a cell grid, diff to escape sequences |
| `t/` | fiveam suites: rope model tests, key-driven behaviour, ex, files, display, swap, a live Swank round trip |

## Differences from the design document

- Patterns are translated to cl-ppcre regex strings rather than parse trees.
- Swank (SLIME) instead of Slynk, and lvi is also a Swank client with its own REPL.
- Not implemented: scroll-region output optimization (the cell diff already sends only
  changed cells), vim's undo tree.
- `:normal` accepts `<Esc>`-style key notation.
