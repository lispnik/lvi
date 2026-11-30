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
showmatch hidden cedit hexcols hexgroup hexpara hexdecimal hexinspect bigendian` (with vi abbreviations, `no`, `inv`, `!`, `?`, `&`, `+=`, `-=`).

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

Large files: a file of 8 MB or more is not read into memory. Opening it copies it once to a
private file in the swap directory and notes where its lines are; text is then decoded from
that copy as you move through it, and only what you change is held in memory. A 1 GB file
opens in a few seconds with a few tens of megabytes of heap, edits and undo stay immediate,
and `:w` streams unchanged parts straight from the copy. Because the copy is private, the
original can be rewritten underneath without harm. The swap file for such a buffer records
only the changed pieces, so it is as small as your edits; `:recover` rebuilds the buffer
from it and the copy. The copy is deleted when you quit (after a crash it is kept while a
swap file can still use it). Whole-buffer commands (`/`, `:g`, `:%s`) still read the whole
file, at roughly a million lines a second. The threshold is `lvi::*lazy-file-bytes*`.

Hex view: `:hex` (or `lvi -b file`) shows the buffer as bytes, `:nohex` goes back. Each row
is an offset, the bytes in hex, and the same bytes as text; `Tab` moves the cursor between
the two panes. Under the rows an inspector reads the bytes at the cursor as signed and
unsigned 8 to 64 bit integers, 16, 32 and 64 bit floats, binary, octal, a character, a
UTF-8 code point, Unix dates and LEB128 numbers, and in a window of 28 rows or more also
as a DOS date, a Windows FILETIME, an IPv4 and IPv6 address, a GUID and bits; `ge` switches
between little and big endian. It is the same buffer underneath, one character per byte, so undo, registers, swap
files, split windows and large-file loading all work, and a file is written back exactly.

- Moving: `h l` bytes, `j k` rows, `w b` groups, `0 $` row ends, `gg G`, `^F ^B ^D ^U`,
  `{ }` paragraphs; `:N`, `:0x1F40`, `:+16` or `:go` jump to an offset (counts are decimal).
- Changing: `r` and `R` overwrite (two hex digits a byte, or characters in the text pane);
  `i a A` insert and `x X d` delete, which change the file's length (the status line shows
  by how much); `y p P` yank and put bytes, with `"a` to name a register. Changed bytes are
  red until saved. `.` repeats the last change (on as many bytes, if it was made on a
  selection), and `q` and `@` record and play macros.
- Selecting: `v`, then `y d r`, or a `:` command that acts on the selection: `:w file`,
  `:fill 00ff`, `:sum` (CRC32, MD5, SHA-256), `:strings`, `:yankas c|hex|base64|xxd`.
- Operations on a selection: `:xor 5a`, `:and`, `:or` (the bytes given repeat as a key),
  `:not`, `:add 1` or `:add u16 -3`, `:shl 2`, `:shr i32 1`, `:swap 4` (byte order of each
  group), `:reverse`, `:encode base64|hex` and `:decode base64|hex` (which replace the
  selection, changing its length). `:entropy` reports bits of information a byte and the
  commonest bytes; `:histogram` lists every byte value by count.
- Values: `:poke u32 1234`, `:poke f64be 3.14`, `:poke hex de ad`, `:poke text hi` write at
  the cursor; `:find` with the same arguments searches. `/` searches for hex digits in the
  hex pane and for text (`\xNN` for a byte) in the text pane.
- Structure: `:struct u32le magic, u16 version, f32 x, char[8] name, pad[2]` decodes fields
  at the cursor into a list (a leading count reads that many records; Enter on a line goes
  to the field, and its bytes are marked). A count can name an earlier field
  (`u8 n, char[n] name`), `cstr` reads to a NUL, and `u8 kind:3, u8 on:1` are bit fields
  sharing a byte. `:structdef point i16 x, i16 y` names a template, which is then a type:
  `:struct point`, `:struct 4 point`, `:struct u8 n, point[n] path`. `:structload file`
  reads templates written as `struct NAME { TYPE NAME, ... }`; `~/.lvi-structs` and
  `./.lvi-structs` are read automatically.
  More field forms: `bytes[size-8] body` (a count with `+ - * /` and a number), `chunk[*]
  chunks` (as many as reach the end of the file), `u8 kind = 1:file 2:dir` (names for
  values), `time32`, `time64`, `filetime` and `dostime` (numbers shown as dates), and
  pointers: `u32 off -> entry[n]` reads `entry[n]` at the offset the field holds (`~>` counts
  from the start of the record), listed after the record's own fields.
  `:struct auto`, or `:struct` alone the first time, recognises ELF, Mach-O, PNG, ZIP and
  gzip files and reads their headers in the file's own byte order: section and program
  headers, load commands, PNG chunks, and a ZIP's directory followed to each file's header.
  The templates are ordinary ones (`:structdef` lists them) in `src/hex/formats.lisp`; a
  line `magic NAME 89504e47` in a template file adds a format of your own.
  In the list, `:field VALUE` gives the field on the cursor's line a new value and writes it
  to the file: a number, the name of a value, text, hex digits, or the values of an array.
  It is one undo step in the file's window.
  From Lisp (`~/.config/lvi/init.lisp`, `:lisp`), `defhexstruct` defines the same templates
  and `read-hexstruct` returns what one reads as data:

  ```lisp
  (defhexstruct point (x :i16) (y :i16))
  (defhexstruct shape
    (tag (:char 4))
    (n :u8)
    (path (point n))          ; a count can be an earlier field
    (kind :u8 :bits 3)        ; bit fields share a byte
    (on :u8 :bits 1)
    (name :cstr))

  (read-hexstruct 'shape)     ; at the cursor; or :in a buffer or octets, :offset, :count
  ;; => ((:tag . "SHP1") (:n . 3) (:path ((:x . 10) (:y . 20)) ...) (:kind . 5) ...)
  ```

  The buffer need not be in the hex view, so a hook can check a file's header as it opens.
  `(read-hexstruct :auto)` reads whatever the file is recognised as, fields take `:enum`,
  `:->` and `:~>`, and `define-hexmagic` registers a format.
- Strings: `:strings` lists the strings in the buffer or selection with their offset,
  encoding and length: ASCII, UTF-8 and little-endian UTF-16 by default. Arguments narrow
  it: a minimum length (`:strings 8`), encodings (`ascii utf8 utf16 utf16be all`), `z` for
  only strings followed by a zero, and `/pattern/` to keep those matching a regular
  expression (`:strings 6 utf16 /\.dll$/`). As you move through the list the window below
  shows each string in place, marked; `/` searches the list, Enter goes to the string and
  `:q` puts the window back where it was.
- Layout: `hexcols` (bytes a row, 0 fits the window), `hexgroup` (1, 2, 4, 8), `hexpara` (a
  blank row every N rows), `hexdecimal`, `hexinspect`, `bigendian`, and `:hexorigin` to
  start a row at the cursor so records line up after a header.
- Also: `:bookmark name` and `:bookmarks`; `:pastehex`; `:xxdwrite` and `:xxdread`;
  `:hexdiff file` compares two files side by side, with `]c` and `[c` between differences.
  The comparison lines the files up again after inserted or deleted bytes, so only what
  really differs is marked, and the two windows stay on corresponding bytes. After an edit
  only the bytes around it are compared again.

Switching views keeps unsaved changes and the undo history: a change made as text can be
undone in the hex view and the other way round. One exception: in a large (lazily read)
file, some changes made in the hex view can only be undone there, and the editor says so.
A large file changes view without being read into memory: to bytes at once, to text by
writing a private copy. `:help hexview` lists the keys.

Changed text does not pile up in memory either. Once a buffer holds more than 16 million
changed characters (`lvi::*spill-chars*`), they are written to a scratch file beside the
private copy and read back on demand, across the whole undo history. `:%s` on every line of
a 1 GB file therefore runs in bounded memory (it works through the file in batches), and
undoing it is immediate. The price is disk: each such pass adds about the file's size to the
scratch file until you quit. The copy, the scratch file and the swap file are created
readable by you alone, and `:recover` checks a swap file against them before trusting it.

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
| `src/filerope.lisp` | Large files: file-backed rope leaves over a private copy, and the scratch file |
| `src/syntax.lisp` | Lisp lexer, per-buffer cache of line start states |
| `src/editor.lisp` | Editor state, key sources (terminal, macros, mappings), change groups, undo, `U` |
| `src/window.lisp`, `buffers.lisp` | Split windows, the buffer list, and their commands |
| `src/history.lisp` | The history window (`q:`, `cedit`) |
| `src/byteview.lisp` | One buffer as text or as bytes: changing view, and undo across the two |
| `src/hex/data.lisp`, `state.lisp` | Bytes as typed values, checksums; what a buffer remembers while shown as bytes |
| `src/hex/layout.lisp`, `render.lisp`, `search.lisp`, `keys.lisp` | The hex view: rows and cursor, drawing, finding bytes, key commands |
| `src/hex/commands.lisp`, `ops.lisp` | Its ex commands and results window; operations on selected bytes |
| `src/hex/diff.lisp` | Comparing two files |
| `src/hex/struct.lisp`, `formats.lisp` | `:struct` templates; those for ELF, Mach-O, PNG, ZIP and gzip, and how `:struct auto` recognises them |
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
