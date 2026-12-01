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
lvi [options] [file ...]
```

| Option | |
|---|---|
| `+N`, `+`, `+/pattern`, `+cmd` | start at line N, at the last line, at a match, or with an ex command |
| `-c cmd` | run an ex command once the first file is loaded |
| `-t tag` | start at the definition of a name, as `:tag` does |
| `-q file` | read compiler or grep output from a file and start at the first place it names (`:cfile`) |
| `-o`, `-O` | a window for each file, one above the other or side by side |
| `-` | read the text from standard input: `git diff \| lvi -` |
| `-e` | start in ex mode; with commands on standard input, run them with no screen |
| `-R` | read only |
| `-b` | open the first file in the hex view |
| `-n` | keep no swap file |
| `-r` | list swap files; with a file, recover it |
| `-u file` | read ex commands from a file instead of `~/.exrc` (`NONE` for no startup file) |
| `--clean` | read no startup file |
| `--follow` | follow the first file as it grows, like `tail -f` |
| `--theme name` | use a colour theme for this run |
| `--themes` | list the colour themes, with those `init.lisp` defines, and exit |
| `--tutor` | start with the tutorial |
| `--swank [port]` | start a Swank server inside the editor |
| `--`, `--version`, `-h`, `--help` | end of options; version; this list |

A long option's value can also be written `--theme=dark`. An argument that begins with
`-` and is not an option is refused; put `--` before a file with such a name.
`lvi --help` and the STARTUP section of `:help` are written from the options'
own documentation (`defarg` in `src/args.lisp`), which each must have.

Startup reads `$EXINIT` or `~/.exrc` (ex commands), then
`~/.config/lvi/init.lisp` (Lisp, in package `lvi-user`).

The ex commands and searches you type are kept between sessions in
`~/.local/state/lvi/history` (under `$XDG_STATE_HOME` if that is set), so the Up key on
the command line, `q:` and `:history` reach back past this session. It is a text file
that only you can read and that you can edit: each line is `:`, `/` or `?` followed by
what was typed after it, oldest first. The `history` option says how many of each kind
are kept (200; 0 keeps none). The history can also be edited where it is shown: in the
window that `q:`, `q/`, `q?` or `:history` opens, `:w` makes what the window holds the
history, so `dd` on a line and `:w` forgets that line for good. Several lvis running at once each add their own lines when
they exit. `--clean` and `-u NONE` neither read nor write it.

## What is implemented

Normal mode
- Motions: `h j k l w W b B e E ge gE 0 ^ $ | f F t T ; , % G gg H M L { } ( ) [[ ]] [( ]) ]( + - _ <CR>`,
  `/ ? n N * #` (with `/pat/e+1`-style offsets), `' `` ` and `''`.
- Operators: `d c y < > ! = gq g~ gu gU`, with counts on both sides (`2d3w`), doubled forms (`dd`, `>>`, `guu`).
- Text objects: `iw aw iW aW i( a( ib i[ i{ iB i< i" i' i` ip ap ie ae iF aF` and their `a` forms.
- Commands: `i a I A o O R x X D C s S Y p P r J gJ ~ u U ^R g- g+ . m q @ @@ @: & K g? ZZ ZQ`,
  `^A ^X ^G ^L ^E ^Y ^D ^U ^F ^B zt zz zb ^^ ^Z ^] ^T`, the `^W` window keys, registers `"a`–`"z` (`"A` appends),
  `"0`–`"9`, `"-`, `"_`, `".`, `":`, `"/`, `"%`, `"+` (OSC 52 clipboard).
- vi's operator rules: `cw` acts as `ce`, `dw` stops at end of line, exclusive motions
  ending in column 0 become inclusive or linewise, a failing motion cancels the operator.

Insert/replace mode: `^H ^W ^U ^V ^R{reg} ^T ^D`, arrows, autoindent, abbreviations,
counts (`3ihey<Esc>`), dot-repeat. `^N` and `^P` complete the word before the cursor from
the words of the buffer, nearest first (in a Lisp buffer with a connection, from the Lisp:
see "REPL"); pressed again they go on to the next and the previous completion, and round to
what was typed.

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
marks suspend version lisp execute autocmd recover discard preserve tag pop tnext tprevious
tselect xref grep make cfile cnext cprevious cfirst clast cc clist copen ls buffer bnext bprevious bdelete sbuffer split vsplit new vnew close only
earlier later undolist undodiff follow filter sgrep sreplace saveimage colorscheme highlight key whence tutor visual append insert change`, plus the Lisp commands under "REPL". `:s` supports `& \0-\9 \u \l \U \L \E \r ~` and flags `g c i I n e &`
with a count; `:g` uses two passes with line marks, so `:g/x/m0` and `:g/x/d` are correct,
and undoes in one step.

Options: `tabstop shiftwidth autoindent expandtab ignorecase smartcase wrapscan magic
number list wrap showmode ruler scrolloff hlsearch fixeol report undolevels timeoutlen
shell readonly textwidth lisp lispwords equalprg swapfile laststatus statusline syntax
showmatch hidden cedit undofile grepprg makeprg inccommand incsearch arglist termcolors hexcols hexgroup
hexpara hexdecimal hexinspect bigendian` (with vi abbreviations, `no`, `inv`, `!`, `?`, `&`, `+=`, `-=`).

Preview: with `inccommand` (on by default), while `:s`, `:g` or `:v` is being typed the
window marks the matches of the pattern in the lines of the range, and once `:s` has a
replacement it shows those lines as they will be, the new text in red. With `incsearch`
(on by default) `/` and `?` mark their matches and the window goes to the one the search
will find. If no line the command changes is in the window, the window goes to the first.
Nothing changes until Enter; `<Esc>` leaves the window where it was. A command line that a
macro or mapping types is not previewed, nor is one in a file too large to hold in memory.

Completion on the `:` line: Tab completes the word being typed, and Tab again goes on to
the next candidate (`^P` back; after the last comes what was typed). The candidates still
to come are shown after the line. The word is the name of an ex command (`:colo<Tab>`,
after a range too), or an argument of one: a file name for `:e :w :r :split :source :cd`
and the like (a directory gets its slash, so Tab goes on into it), an option for `:set`
(with `no` and `inv`), a theme for `:colorscheme`, a face and then `fg=` `bg=` and colours
for `:highlight`, a loaded file for `:b`, a topic for `:help`, an event for `:autocmd`,
and the fixed words of commands such as `:yankas` and `:xref`. A command says what its
arguments are in its definition (`:complete` in `defex`), so your own commands complete
too. On the `/` and `?` lines Tab is a tab.

Help: the editor documents itself. Whatever adds something you can do must say what it
does: every key in every mode, every ex command, option and hook carries a documentation
string in its definition, and a definition without one is refused (see "Extending").
`:help` and `g?` show that text and nothing written by hand, so it cannot go out of date
and what `init.lisp` adds is described like the rest.

`:help` opens a buffer listing every ex command, every key of normal, visual and insert
mode, the command line and the hex view, every text object, register, option (with its
current value), autocmd event and hook in effect. Each entry is the first line of its
documentation, with any further lines under it. `:help topic` jumps to an ex command
(`:help :s`), a key (`:help dd`, `:help ^]`), an option (`:help tabstop`) or a section
(`:help options`). Keys of other modes take a prefix: `:help v_o` (visual), `:help i_^N`
(insert), `:help c_^W` (command line), `:help hex_ge` (hex view). `^^` returns to the file.
In the help, `^]` on the name of a command, key, option or section goes to what is said
of it, and `^T` comes back.

`:set option?` shows the option's value and, beside it, what the option is for.

`:whence topic` opens the Lisp source at the definition of a key, ex command, option,
theme, face, hook or command line option, named as for `:help` (`:whence dd`,
`:whence :s`, `:whence tabstop`, `:whence i_^N`, `:whence --follow`); `^T` comes back. It
looks in the directory lvi was built from and in `init.lisp`, so it needs the source.

`:tutor` (or `lvi --tutor`) opens the tutorial: eight short lessons to be done, not
read, in a copy that is yours to change.

`g?` (or `:key`) then a key says on the message line what the key is bound to, without
doing it: a command, motion, operator, hex view command or one of your mappings. It reads
keys as normal mode would (`g?dd` stops at `d`, `g?>)` reads both). `:key <C-w>j` describes
keys written out, and with a prefix the keys of another mode: `:key i_<C-n>`, `:key c_<C-w>`,
`:key v_o`, `:key o_iw` (a text object), `:key hex_ge`. `<Esc>` cancels.

Ex mode: `Q` (or `lvi -e`) leaves the screen for a `:` prompt that takes one ex command
after another and prints what each has to say; `:visual` comes back. Enter alone goes to
the next line and shows it, and an address alone (`5`, `$`, `/pattern/`) goes there and
shows the line. `:append`, `:insert` and `:change` take the lines that follow, up to a
line that is `.` alone. When standard input is not a terminal, `lvi -e` reads its
commands from there and never draws a screen, so an edit can be scripted:

```
printf '%%s/colour/color/g\nwq\n' | lvi -e file
```

Such a run ends when its input does (without writing, unless told to); what commands
print goes to standard output, errors to standard error, and the exit status is 1 if a
command failed.

Pasted text: the terminal is asked for bracketed paste, so text pasted from another
program arrives as one key, `<Paste>`, and goes in exactly as it is: nothing in it is
taken for a command, and no mapping, abbreviation or automatic indent is applied. In
normal mode it is inserted before the cursor, in insert mode where you are typing, in
visual mode in place of the selection, and on a command line with its line ends as
spaces. One `u` takes it out and `.` puts it in again.

Mouse: with `mouse` set (the default) a click puts the cursor there, in whichever window
it is; dragging with the button held selects as `v` does; the wheel scrolls the window
under the pointer three lines a notch. In insert mode a click moves the place you are
typing. The terminal's own selection still works in most terminals while Shift (or
Option) is held, and `:set nomouse` gives the mouse back to it altogether. `<Mouse>` and
`<Paste>` are keys like any other: `g?`, `:key` and `:help` describe them in each mode.

Syntax highlighting: Lisp files (`lisp` set, see `=` above) are highlighted when `syntax` is
set (the default; `:set nosyntax` turns it off): comments including nested `#| |#`, strings
and character literals, `:keywords`, `&lambda-list` words, the operators in `lispwords` plus
`def*`, `with-*`, `do-*` and the common special forms, and the name a `def*` form defines.
It is lexical and needs no connection. Lines over 10,000 characters and buffers over 8
million characters are left plain. `showmatch` (default on) highlights the bracket matching
the one at the cursor, or the one just typed in insert mode. In the REPL buffer the input
after the prompt is highlighted.

Colours: `:colorscheme name` draws the screen with a theme, and `:colorscheme` alone says
which is in use and lists them:

| Theme | |
|---|---|
| `default` | the terminal's own foreground, background and sixteen colours; what lvi looks like with no theme |
| `dark`, `light` | soft colours on a dark grey or an off-white background |
| `mono` | no colour: bold, italic, underline and reverse video only |
| `high-contrast` | bright colours on black, each kind of text far from the others |
| `solarized-dark`, `solarized-light` | the Solarized palette |
| `gruvbox-dark`, `gruvbox-light` | the Gruvbox palette |

To start with one, put `colorscheme dark` in `~/.exrc`. A theme says how each *face* is
drawn. The faces are the kinds of text there are: `normal selection search error filler
line-number status inactive-status comment string keyword special-form definition match
changed prompt`. `:highlight` lists them as they are drawn now, and changes one on top of
the theme until the next `:colorscheme`:

```
:highlight comment fg=#808080 italic
:highlight search bg=bright-yellow fg=black bold
:highlight comment NONE
```

A colour is one of the sixteen ANSI names (`red`, `bright-blue`), a number from 0 to 255
of the 256-colour palette, or `#rrggbb`. Themes are drawn with what the terminal has:
24-bit colour if `$COLORTERM` says `truecolor`, 256 colours if `$TERM` ends in `256color`,
otherwise the nearest of the sixteen. `:set termcolors=256` (or 16, or 16777216) overrides
that, and 0 asks the terminal again. A theme that colours the window paints every cell, so
it does not depend on how the terminal clears the screen. `:help themes` and `:help faces`
describe each theme and face.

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

Changing structure: with `lisp` set, these move brackets and elements so that the brackets
stay balanced. "The list" is the one the cursor is in, or whose bracket it is on. All take
a count and repeat with `.`.

| Keys | | Before | After |
|---|---|---|---|
| `>)` | slurp: the list takes in the element after it | `(a b) c` | `(a b c)` |
| `<)` | barf: its last element moves out | `(a b c)` | `(a b) c` |
| `<(` | slurp backward | `a (b c)` | `(a b c)` |
| `>(` | barf backward | `(a b c)` | `a (b c)` |
| `>e` `<e` | move the element at the cursor right or left | `(a b c)` on `a` | `(b a c)` |
| `gr` | raise: the element replaces the list | `(a (b c))` on `c` | `(a c)` |
| `gs` | splice: the list's brackets go | `(a (b c))` | `(a b c)` |
| `gw` | wrap the element in parentheses | `a b` on `a` | `(a) b` |

The first six are spelled like an operator and a motion; without `lisp` they are that
operator and motion, and `>` and `<` take every other motion as before.

Searching by structure: `:sgrep pattern` finds the forms shaped like a pattern, and
`:sreplace pattern => replacement` rewrites them, in the whole buffer or a range.

```
:sgrep (if ?test ?then nil)
:sreplace (if ?test ?then nil) => (when ?test ?then)
:sreplace (not (not ?x)) => ?x
:sreplace (let () ?body...) => (progn ?body...)
```

A pattern is Lisp code. It matches a form with the same elements however the form is
spaced, broken over lines or commented. `?name` matches any one element, and the same name
again must match the same text; `?name...` matches any number of elements, none included;
`?_` and `?_...` match without being remembered. Symbols match without regard to case,
strings and characters exactly, and a prefix (`'x`, `#'f`) is part of the shape. The code
is not read by the Lisp reader, so nothing is interned or evaluated, and what a variable
matched is put back as it was written. Forms inside a rewritten form are rewritten too, an
element that began a line still begins one, at the indentation of its new place, and the
whole command is one undo step. `:sgrep` fills the match list (`:cnext`, `:clist`);
`:sgrep!` shows it.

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
swap file can still use it). Going from the hex view back to text after changing bytes
writes a further copy; each is deleted as soon as neither the text nor an undo step reads
from it, and the change of view is refused if the disk has no room for it. Whole-buffer commands (`/`, `:g`, `:%s`) still read the whole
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
  A field can be conditional: `cstr name if has_name` is there only if what follows `if`
  is not zero. Conditions and counts are arithmetic on the integer fields read so far:
  numbers, field names, `+ - * / % & | == != < > <= >= !` and brackets, as in
  `pad[1] if size & 1` or `bytes[(n + m) * 2] data`. A field left out reads as zero.
  `let strs = u64[shoff + shstrndx * shentsize + 24]` gives a name to a number worked out
  that way, where `TYPE[offset]` is the number at that offset in the file; it takes no
  bytes. `u32 name @ strs` then says the field is an offset into a table of text at
  `strs`, and the text found there is shown beside the number: this is how ELF section
  headers show their names.
  `:struct auto`, or `:struct` alone the first time, recognises ELF, Mach-O, PE, PNG, BMP,
  WAV and other RIFF, ZIP, gzip, tar, SQLite and Java class files and reads their headers
  in the file's own byte order: section and program headers (sections with their names),
  load commands, a PE's section table, PNG and RIFF chunks, a ZIP's directory followed to
  each file's header, and gzip's optional name and comment. For tar it is the first file's
  header, and for a Java class the version and the size of the constant pool.
  The templates are ordinary ones (`:structdef` lists them) in `src/hex/formats.lisp`; a
  line `magic NAME 89504e47` in a template file adds a format of your own.
  In the list, `:field VALUE` gives the field on the cursor's line a new value and writes it
  to the file: a number, the name of a value, text, hex digits, or the values of an array.
  It is one undo step in the file's window. In the hex view itself, `:field NAME VALUE`
  changes the field of that name in what `:struct` last read there (or what `:struct auto`
  reads) without opening the list, and `:field NAME` shows it; the end of a longer name
  will do where only one field has it (`:field width 640`).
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
swap file. `:discard` deletes the swap files earlier sessions left for the current file,
together with the private copies of a large file that they need; `lvi -r` shows how much
those hold. Output from other Lisp threads goes to `lvi.log` next to the swap directory.

Interrupting: `^C` stops a command that is taking long: a search, `:g`, `:%s`, `:sum`,
`:strings`, `:hexdiff`, a change of view or the load of a large file, a macro that never
ends, and the program run by `:grep` or `:make`. What the command had already changed is one
undo step. After a second, the message line says the editor is working. Writing a file is
never interrupted. One command on one very long line (a single regular expression match)
cannot be stopped part way.

Undo tree: a change made after an undo starts another branch, and `u` cannot reach the
changes it left behind. lvi keeps every text the buffer has held (up to `undolevels`),
numbered in the order they were made:
- `g-` and `g+` go to the text made just before or just after this one, whatever branch it
  is on. `u` and `^R` then carry on along that branch.
- `:earlier N` and `:later N` go N texts back or on; `:earlier 10m` goes to the text of ten
  minutes ago (`s` `m` `h` `d`), and `:earlier 1f` to the text the file held one write ago.
- `:undolist` lists the texts, with the one each was made from and when it was made.
- `:undodiff` shows in a window above how the text differs from the file as written, and
  `:undodiff 10m` (or `3`, or `1f`) how it differs from the text of then, as a unified
  diff. `:q` closes the window.
The times are kept in the undo file, so `:earlier 2d` works across sessions; the branches
are not, only the path `u` and `^R` walk. The hex view has `u` and `^R` only.

Persistent undo: with `undofile` (on by default), `:w` also saves the buffer's undo and redo
steps to `$XDG_STATE_HOME/lvi/undo/`, and opening the file again brings them back, so `u`
reaches changes from earlier sessions. Each step is stored as the stretch of text it
replaced, and the history is used only if the file is byte for byte what lvi wrote (a
SHA-256 is kept), so a file changed by another program starts with no history. It covers
files read whole into memory (under 8 MB) written from the text view; steps made in the hex
view are not saved. An undo file not rewritten for 90 days is deleted.

Log files: `:follow` shows the lines another program adds to the file as they are written,
like `tail -f`. A window whose cursor is on the last line stays on the last line; one
elsewhere stays where it is. Only whole lines are shown. A file that is cut short, or
replaced by a new file of the same name, is read again from its start. Changing the
buffer, or `:follow!`, stops it.

`:filter /pattern/` opens a window of only the lines that match (`:filter!` of only those
that do not). It is the file seen through a filter, not a copy: a line changed, deleted or
added there is changed, deleted or added in the file's buffer, as one undo step of the
file, and `u` and `^R` there undo and redo the file. `:%s`, `J`, `dd`, `o` and the rest all
work. Enter goes to the line in the file. A line edited so that it no longer matches stays
until the file is filtered again; a change made in the file's own window shows in the
filter window at the next command given there. Lines that `:follow` adds appear in the
filter window as they arrive, so `:follow` then `:filter /ERROR/` watches a log for errors.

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
`:load` loads the file in the connected Lisp, `:describe sym` and
`K` describe the symbol under the cursor (`K` runs `man` when not connected), `:interrupt`
interrupts the evaluation, `:disconnect` closes the connection. And:

- `^N` and `^P` in insert mode complete the symbol before the cursor from the symbols the
  Lisp knows, in the package of the nearest `in-package` form above. In the REPL buffer,
  where those keys walk the history, Tab completes.
- When a space is typed after `(name`, the message line shows the arguments of `name`
  (the `arglist` option, on by default). `:arglist [name]` shows them on request.
- `:compile` compiles and loads the file. The compiler's notes and warnings become the
  match list, the cursor goes to the first, and `:cnext`, `:cprevious` and `:clist` move
  through them as they do after `:make`. `:compile!` opens the list.
- `:inspect form` evaluates a form and shows its value in a window: its slots, elements or
  parts. Enter on a part goes into it, `^T` comes back, `:q` closes the window. With no
  form it inspects the value of the symbol under the cursor.
- `:macroexpand` replaces the form the cursor is in with its expansion, one step;
  `:macroexpand!` expands it all the way down. It is an ordinary change, so `u` puts the
  form back.

Completion and macro expansion wait up to five seconds for the Lisp's answer; `^C` stops
waiting.

## Navigation

- `^]` (or `:tag name`) jumps to the definition of the symbol under the cursor and `^T` (or
  `:pop`) returns, through a tag stack. With a connection the Lisp is asked, in the package
  of the nearest `in-package` form above the cursor. Without one, or when the Lisp knows
  nothing, lvi looks for a `(def... name` form in the current buffer and then in a ctags
  `tags` file beside the file or in the working directory.
- When there are several definitions (a generic function and its methods), `^]` goes to the
  first and reports the count; `:tnext` and `:tprevious` step through them, `:tselect N`
  jumps to one, and `:tselect` alone opens them in a list buffer.
- `:grep pattern [files]` runs `grepprg` (default `grep -nH`; `rg --vimgrep` works too) and
  `:make [arguments]` runs `makeprg` (default `make`). Lines of the output of the form
  `file:line:text` or `file:line:column:text` become the same list of matches: the cursor
  goes to the first, `:cnext` `:cprevious` `:cfirst` `:clast` `:cc N` move through them, and
  `:clist` (or `:grep!`, `:make!`) opens the list buffer. A `%` on its own in the arguments
  is the current file. `^C` stops the program. `:cfile file` (and `lvi -q file`) reads such
  output from a file instead.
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

Everything the editor is built from is available to `init.lisp` or `:lisp`. Each
definition takes a documentation string where `defun` takes one, and is refused without
it: the first line is what `g?` and the lists in `:help` show, the lines after it appear
under the entry in `:help`.

```lisp
(in-package :lvi-user)

;; A motion: BODY returns (values line col).
(defmotion next-blank-line ("gb") (:jump t) (ed line col count)
  "Forward to the next empty line."
  (let ((b (editor-buffer ed)))
    (values (or (loop for l from (1+ line) below (line-count b)
                      when (string= "" (line-text b l)) return l)
                (motion-failed))
            0)))

;; An ex command. (:args "[file]" would be what :help shows after its name, and
;; :complete :file, or a list of words, what Tab completes after it.)
(defex "wc" (:range :none) (ed inv)
  "Show how many characters the buffer holds."
  (set-message ed "~D characters" (buffer-length (editor-buffer ed))))

;; An option.
(defoption keywordprg :type string :default "man" :abbrev "kp"
  :doc "The program K runs on the word under the cursor.")

;; A hook.
(defhook strip-trailing-blanks :buf-write-pre (ed :pattern "*.lisp,*.asd")
  "Strip trailing blanks from Lisp files before they are written."
  (execute-ex-line ed "%s/\\s\\+$//e" :record nil))

;; A colour theme: what it does not say, the theme it inherits from does.
(deftheme dusk (:inherit dark)
  "The dark theme with amber comments."
  (comment :fg "#d19a66" :italic t))

;; An insert-mode key. The state holds what the insert loop knows.
(definsert insert-date ("<C-l>") (ed state)
  "Insert today's date."
  (lvi::insert-at-cursor ed (lvi::run-shell-capture "date +%F | tr -d '\\n'")))
```

`defoperator`, `defcommand`, `deftextobject`, `defvisual`, `defcmdline` (a key of the
command line) and `defhex` (a key of the hex view) work the same way, as does
`(defface name number "doc")`, which names a kind of text for code of your own to paint
with; `(set-theme "dusk")` chooses a theme from Lisp. A form with no
documentation string signals an error when it is loaded, so the rest of `init.lisp` is not
read and the message line says which definition it was. `add-hook` takes `:doc`; an
`:autocmd` is described by the command it runs.

Hook events: `:buf-read-post :buf-write-pre :buf-write-post :buf-enter :insert-enter
:insert-leave :cursor-hold :editor-start :editor-quit`. From ex, `:autocmd Event pattern cmd`
registers the same hooks with vim's event names (`BufReadPost BufWritePre BufWritePost
BufEnter InsertEnter InsertLeave CursorHold VimEnter VimLeave`), `:autocmd [Event]` lists
them and `:autocmd! [Event]` removes them.

`:saveimage file` writes the editor as it is now as a new program: its own code and
everything `init.lisp`, `:lisp` and `:source` have defined or loaded since it started
(commands, motions, options and their values, hooks, mappings, abbreviations, libraries).
The program starts as lvi does with all of that in place, and reads `init.lisp` again only
if it has changed since, so a long `init.lisp` costs nothing at startup. Buffers and
registers are not part of it. The editor goes on running while a copy of it writes the
file, which takes a few seconds and about 50 MB. It cannot be done while connected to a
Lisp or running a Swank server.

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
| `src/hex/struct.lisp`, `formats.lisp` | `:struct` templates; those for ELF, Mach-O, PE, PNG, BMP, RIFF, ZIP, gzip, tar, SQLite and Java classes, and how `:struct auto` recognises them |
| `src/remote.lisp` | `call-in-editor` queue for other threads |
| `src/bindings.lisp` | Keymaps, `def*` macros, command parser, `motion->region` rules |
| `src/motions.lisp`, `textobjects.lisp`, `operators.lisp`, `commands.lisp` | Normal mode |
| `src/insert.lisp`, `visual.lisp`, `block.lisp`, `cmdline.lisp` | Other modes |
| `src/reformat.lisp` | `=` (Lisp and bracket indenters) and `gq` |
| `src/sexp.lisp` | S-expression motions and text objects |
| `src/paredit.lisp` | Slurp, barf, raise, splice, wrap, moving elements |
| `src/sform.lisp` | `:sgrep` and `:sreplace`: Lisp forms matched and rewritten by shape |
| `src/preview.lisp` | What `:s`, `:g`, `/` and `?` will do, shown while they are typed |
| `src/theme.lisp` | Faces, colour themes, `:colorscheme` and `:highlight` |
| `src/cmdcomplete.lisp` | Tab on the `:` line: command names and their arguments |
| `src/args.lisp` | The command line options (`defarg`), `--help` |
| `src/histfile.lisp` | The history of command lines, kept between sessions |
| `src/exmode.lisp` | Ex mode: `Q`, `:visual`, `lvi -e`, `:append` `:insert` `:change` |
| `src/mouse.lisp` | Pasted text (`<Paste>`) and the mouse (`<Mouse>`) in each mode |
| `src/whence.lisp` | `:whence`: from a key or command to the Lisp that defines it |
| `src/tutor.lisp`, `doc/tutor.txt` | `:tutor` and its lessons |
| `src/regex.lisp`, `search.lisp` | vi patterns translated to cl-ppcre, line-wise search |
| `src/ex-parse.lisp`, `ex-commands.lisp` | Ex language |
| `src/hooks.lisp` | `defhook`, `:autocmd`, `:execute` |
| `src/swap.lisp` | Swap files and recovery |
| `src/undofile.lisp` | Undo history kept across sessions |
| `src/undotree.lisp` | `g- g+ :earlier :later :undolist :undodiff` over every text the buffer has held |
| `src/view.lisp` | A window of text the editor made (a diff, the inspector, a filter) |
| `src/logview.lisp` | `:follow` a growing file; `:filter`, a window of some of a file's lines |
| `src/interrupt.lisp` | Stopping a long command with `^C` |
| `src/repl.lisp` | Swank server, Swank client, REPL buffer, `:eval :load :describe K` |
| `src/slime.lisp` | Completion, argument lists, `:compile` notes, `:inspect`, `:macroexpand` |
| `src/image.lisp` | `:saveimage` |
| `src/tags.lisp` | `^] ^T :tag :tselect`, tags files, `:xref`, the list buffer |
| `src/quickfix.lisp` | `:grep`, `:make` and the `:c...` commands over the same list |
| `src/help.lisp` | `:help`, built from the command, key and option tables |
| `src/terminal.lisp` | Raw mode via sb-posix, key decoding, SIGWINCH (the porting surface) |
| `src/display.lisp` | Render to a cell grid, diff to escape sequences |
| `t/` | fiveam suites: rope model tests, key-driven behaviour, ex, files, display, syntax and tags, help, windows and buffers, binary round trips, swap, a live Swank round trip |

## Differences from the design document

- Patterns are translated to cl-ppcre regex strings rather than parse trees.
- Swank (SLIME) instead of Slynk, and lvi is also a Swank client with its own REPL.
- Not implemented: scroll-region output optimization (the cell diff already sends only
  changed cells).
- `:normal` accepts `<Esc>`-style key notation.
