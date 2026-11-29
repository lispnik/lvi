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
- Motions: `h j k l w W b B e E ge gE 0 ^ $ | f F t T ; , % G gg H M L { } ( ) [[ ]] [( ]) ]( + - _ <CR>`,
  `/ ? n N * #` (with `/pat/e+1`-style offsets), `' `` ` and `''`.
- Operators: `d c y < > ! = gq g~ gu gU`, with counts on both sides (`2d3w`), doubled forms (`dd`, `>>`, `guu`).
- Text objects: `iw aw iW aW i( a( ib i[ i{ iB i< i" i' i` ip ap ie ae iF aF` and their `a` forms.
- Commands: `i a I A o O R x X D C s S Y p P r J gJ ~ u U ^R . m q @ @@ @: & K ZZ ZQ`,
  `^A ^X ^G ^L ^E ^Y ^D ^U ^F ^B zt zz zb ^^ ^Z ^] ^T`, the `^W` window keys, registers `"a`–`"z` (`"A` appends),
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
marks suspend version lisp execute autocmd recover preserve tag pop tnext tprevious tselect
xref ls buffer bnext bprevious bdelete sbuffer split vsplit new vnew close only`, plus the Lisp commands under "REPL". `:s` supports `& \0-\9 \u \l \U \L \E \r ~` and flags `g c i I n e &`
with a count; `:g` uses two passes with line marks, so `:g/x/m0` and `:g/x/d` are correct,
and undoes in one step.

Options: `tabstop shiftwidth autoindent expandtab ignorecase smartcase wrapscan magic
number list wrap showmode ruler scrolloff hlsearch fixeol report undolevels timeoutlen
shell readonly textwidth lisp lispwords equalprg swapfile laststatus statusline syntax
showmatch hidden cedit` (with vi abbreviations, `no`, `inv`, `!`, `?`, `&`, `+=`, `-=`).

Help: `:help` opens a buffer listing every ex command, normal- and visual-mode key, text
object, register, option (with its current value) and autocmd event. It is generated from
the running editor's tables, so commands, keys and options defined in `init.lisp` appear
too. `:help topic` jumps to an ex command (`:help :s`), a key (`:help dd`, `:help ^]`,
`:help v_o` for visual mode), an option (`:help tabstop`) or a section (`:help options`);
`^^` returns to the file. `(lvi::ex-doc "name" "args" "description")` describes your own ex
command.

Syntax highlighting: Lisp files (`lisp` set, see `=` above) are highlighted when `syntax` is
set (the default; `:set nosyntax` turns it off): comments including nested `#| |#`, strings
and character literals, `:keywords`, `&lambda-list` words, the operators in `lispwords` plus
`def*`, `with-*`, `do-*` and the common special forms, and the name a `def*` form defines.
It is lexical and needs no connection. Lines over 10,000 characters and buffers over 8
million characters are left plain. `showmatch` (default on) highlights the bracket matching
the one at the cursor, or the one just typed in insert mode. In the REPL buffer the input
after the prompt is highlighted. The colours are the
SGR strings in `lvi::*attr-sgr*`, indexes 7–12 (comment, string, keyword, special form,
defined name, matching bracket), which `init.lisp` can change.

Lisp structure: with `lisp` set, the editor tells code from strings, character literals and
comments (whether or not `syntax` is on), and:
- `(` and `)` move by s-expression: `)` to the start of the next element, or to the closing
  bracket after the last one; `(` to the start of the current element, then the previous
  one, then the opening bracket. An element is an atom, string or list with its prefix
  (`'x`, `#'f`, `,@body`).
- `{` and `}` move to the previous and next top-level form (an open paren in column 0).
- `[(` and `])` go to the bracket that opens or closes the enclosing list, and `](` moves
  into the next list. These three work in any file.
- `ie` / `ae` select the element at the cursor (`ae` with adjoining white space), and
  `iF` / `aF` the whole top-level form (`aF` linewise, with the blank lines after it).
- `%`, `showmatch` and the bracket objects `i(` `a(` `i[` `i{` ignore brackets in strings,
  character literals and comments.
Without `lisp`, `( ) { }` are vi's sentence and paragraph motions.

Buffers and windows: every file opened stays loaded in the buffer list, with its cursor
and undo history, until `:bdelete`. `:ls` lists the buffers (`%` current, `#` alternate, `a`
shown in a window, `h` hidden, `+` modified); `:buffer N` or `:buffer name`, `:bnext` and
`:bprevious` show one in the current window, and `:e file` goes to the file's buffer if it
is already loaded (`:e!` rereads the current file). `:split` and `:vsplit` (`^W s`, `^W v`)
divide the current window, optionally opening a file; `:new` and `:vnew` start an empty
buffer. `^W w` / `^W W` cycle, `^W h j k l` move by direction, `^W t` / `^W b` go to the
first and last window, `^W c` or `:close` closes one, `^W o` or `:only` closes the others.
With several windows `:q`, `:x` and `ZZ` close the window and only the last one quits;
`:qa`, `:wa`, `:wqa` and `:xa` act on every buffer. Windows showing the same buffer see each
other's edits. Windows share their parent's space equally; there are no resize commands.
A modified buffer may only leave its window if another window shows it or `hidden` is set;
quitting names any buffer with unsaved changes. The `lisp` option belongs to the buffer.

History window: `q:` (or `^F` typed on the `:` line, which carries over what you typed;
the key is the `cedit` option) opens a window holding every earlier ex command, oldest
first. It is an ordinary buffer, so any vi command edits it; Enter in normal mode closes
the window and runs the line under the cursor, `:q` closes it without running anything.
`q/` and `q?` (or `^F` on the search line, or `:history /`) do the same for searches.
Edits there are not kept: only lines you run join the history.

Files: UTF-8. A file is always written back byte for byte: bytes that are not valid UTF-8
are kept, shown as `<xx>`, and written out unchanged, so editing a binary or Latin-1 file
changes only what you edit. Such files, and files containing NULs, are reported as
`[binary]`; they keep their carriage returns and never gain a final newline. For text, CRLF
files are kept CRLF and a missing
final newline is reported as `[noeol]` (restored on write unless `nofixeol`), atomic writes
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

## Navigation

- `^]` (or `:tag name`) jumps to the definition of the symbol under the cursor and `^T` (or
  `:pop`) returns, through a tag stack. With a connection the Lisp is asked, in the package
  of the nearest `in-package` form above the cursor. Without one, or when the Lisp knows
  nothing, lvi looks for a `(def... name` form in the current buffer and then in a ctags
  `tags` file beside the file or in the working directory.
- When there are several definitions (a generic function and its methods), `^]` goes to the
  first and reports the count; `:tnext` and `:tprevious` step through them, `:tselect N`
  jumps to one, and `:tselect` alone opens them in a list buffer.
- `:xref [kind] [name]` asks the connected Lisp for cross references and opens the list
  buffer. Kinds: `calls` (the default: who calls it), `callees`, `references`, `binds`,
  `sets`, `macroexpands`, `specializes`. The name defaults to the symbol under the cursor.
- In the list buffer Enter jumps to the entry on the cursor line, `^T` comes back to the
  list, and `^^` switches between the list and the file.
- A jump never abandons unsaved changes: it fails with "No write since last change" instead.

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
| `src/syntax.lisp` | Lisp lexer, per-buffer cache of line start states |
| `src/editor.lisp` | Editor state, key sources (terminal, macros, mappings), change groups, undo, `U` |
| `src/window.lisp`, `buffers.lisp` | Split windows, the buffer list, and their commands |
| `src/history.lisp` | The history window (`q:`, `cedit`) |
| `src/remote.lisp` | `call-in-editor` queue for other threads |
| `src/bindings.lisp` | Keymaps, `def*` macros, command parser, `motion->region` rules |
| `src/motions.lisp`, `textobjects.lisp`, `operators.lisp`, `commands.lisp` | Normal mode |
| `src/insert.lisp`, `visual.lisp`, `block.lisp`, `cmdline.lisp` | Other modes |
| `src/reformat.lisp` | `=` (Lisp and bracket indenters) and `gq` |
| `src/sexp.lisp` | S-expression motions and text objects |
| `src/regex.lisp`, `search.lisp` | vi patterns translated to cl-ppcre, line-wise search |
| `src/ex-parse.lisp`, `ex-commands.lisp` | Ex language |
| `src/hooks.lisp` | `defhook`, `:autocmd`, `:execute` |
| `src/swap.lisp` | Swap files and recovery |
| `src/repl.lisp` | Swank server, Swank client, REPL buffer, `:eval :load :compile :describe K` |
| `src/tags.lisp` | `^] ^T :tag :tselect`, tags files, `:xref`, the list buffer |
| `src/help.lisp` | `:help`, built from the command, key and option tables |
| `src/terminal.lisp` | Raw mode via sb-posix, key decoding, SIGWINCH (the porting surface) |
| `src/display.lisp` | Render to a cell grid, diff to escape sequences |
| `t/` | fiveam suites: rope model tests, key-driven behaviour, ex, files, display, syntax and tags, help, windows and buffers, binary round trips, swap, a live Swank round trip |

## Differences from the design document

- Patterns are translated to cl-ppcre regex strings rather than parse trees.
- Swank (SLIME) instead of Slynk, and lvi is also a Swank client with its own REPL.
- Not implemented: scroll-region output optimization (the cell diff already sends only
  changed cells), vim's undo tree.
- `:normal` accepts `<Esc>`-style key notation.
