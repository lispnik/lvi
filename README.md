# lvi

A vi clone in Common Lisp. POSIX vi/ex behaviour is the baseline, with the
vim conveniences that fit the vi model (multi-level undo, visual mode, text
objects), and Common Lisp as the extension language. One SBCL executable,
no curses or terminfo.

## Building

Requirements: SBCL (2.2 or newer), ocicl, a UTF-8 xterm-compatible terminal.

```sh
ocicl install cl-ppcre fiveam   # once; records versions in ocicl.csv
make                            # builds ./lvi
make test                       # fiveam suite
make install                    # copies lvi to ~/.local/bin
```

`make` and `make test` rely on the ocicl runtime that `ocicl setup` puts in
`~/.sbclrc`; any other ASDF source registry that provides `cl-ppcre` and
`fiveam` works too. From a REPL: `(asdf:load-system :lvi)` and
`(asdf:test-system :lvi)`.

## Running

```
lvi [+N | + | +/pattern] [-c cmd] [-R] [-u exrc|NONE] [file ...]
```

Startup reads `$EXINIT` or `~/.exrc` (ex commands), then
`~/.config/lvi/init.lisp` (Lisp, in package `lvi-user`).

## What is implemented

Normal mode
- Motions: `h j k l w W b B e E ge gE 0 ^ $ | f F t T ; , % G gg H M L { } ( ) [[ ]] + - _ <CR>`,
  `/ ? n N * #` (with `/pat/e+1`-style offsets), `' `` ` and `''`.
- Operators: `d c y < > ! g~ gu gU`, with counts on both sides (`2d3w`), doubled forms (`dd`, `>>`, `guu`).
- Text objects: `iw aw iW aW i( a( ib i[ i{ iB i< i" i' i` ip ap` and their `a` forms.
- Commands: `i a I A o O R x X D C s S Y p P r J gJ ~ u ^R . m q @ @@ @: & ZZ ZQ`,
  `^A ^X ^G ^L ^E ^Y ^D ^U ^F ^B zt zz zb ^^ ^Z`, registers `"a`–`"z` (`"A` appends),
  `"0`–`"9`, `"-`, `"_`, `".`, `":`, `"/`, `"%`, `"+` (OSC 52 clipboard).
- vi's operator rules: `cw` acts as `ce`, `dw` stops at end of line, exclusive motions
  ending in column 0 become inclusive or linewise, a failing motion cancels the operator.

Insert/replace mode: `^H ^W ^U ^V ^R{reg} ^T ^D`, arrows, autoindent, counts
(`3ihey<Esc>`), dot-repeat.

Visual mode: `v`, `V`; motions, text objects, `o`, and `d x y c s r J < > ~ u U p : !`.

Ex: addresses `N . $ 'x /re/ ?re? \/ +N -N` with `,` `;` `%`; commands
`w wq x q qa e r f n prev rew args cd pwd d y pu m co t j > < k mark u redo p nu # l =`,
`s & ~ g v normal set map noremap imap inoremap nnoremap unmap ! sh so noh registers marks
suspend version lisp`. `:s` supports `& \0-\9 \u \l \U \L \E \r ~` and flags `g c i I n e &`
with a count; `:g` uses two passes with line marks, so `:g/x/m0` and `:g/x/d` are correct,
and undoes in one step.

Options: `tabstop shiftwidth autoindent expandtab ignorecase smartcase wrapscan magic
number list wrap showmode ruler scrolloff hlsearch fixeol report undolevels timeoutlen
shell readonly` (with vi abbreviations, `no`, `inv`, `!`, `?`, `&`, `+=`, `-=`).

Files: UTF-8 with invalid bytes reported as `[converted]`, CRLF files kept CRLF, missing
final newline reported as `[noeol]` (restored on write unless `nofixeol`), atomic writes
that keep file modes and write through symlinks and hard links in place, mtime check before
overwriting.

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
(defoption textwidth :type (integer 0) :default 0 :abbrev "tw")
```

`defoperator`, `defcommand`, `deftextobject` and `defvisual` work the same way.

## Layout

| File | Contents |
| --- | --- |
| `src/rope.lisp` | Persistent AVL rope with cached char/newline counts |
| `src/buffer.lisp` | Buffer, line/offset mapping, marks, Fenwick-tree tracker sets for `:g` |
| `src/files.lisp` | Encoding, CRLF, atomic writes |
| `src/editor.lisp` | Editor state, key sources (terminal, macros, mappings), change groups, undo |
| `src/bindings.lisp` | Keymaps, `def*` macros, command parser, `motion->region` rules |
| `src/motions.lisp`, `textobjects.lisp`, `operators.lisp`, `commands.lisp` | Normal mode |
| `src/insert.lisp`, `visual.lisp`, `cmdline.lisp` | Other modes |
| `src/regex.lisp`, `search.lisp` | vi patterns translated to cl-ppcre, line-wise search |
| `src/ex-parse.lisp`, `ex-commands.lisp` | Ex language |
| `src/terminal.lisp` | Raw mode via sb-posix, key decoding, SIGWINCH (the porting surface) |
| `src/display.lisp` | Render to a cell grid, diff to escape sequences |
| `t/` | fiveam suites: rope model tests, key-driven behaviour, ex, files, display |

## Differences from the design document

- Patterns are translated to cl-ppcre regex strings rather than parse trees.
- Not yet implemented: blockwise visual (`^V`), `U`, abbreviations, swap/recovery files,
  the Slynk server, scroll-region output optimization, `=` and `gq`.
- Macros store characters only, so special keys (arrows) are not recorded in registers.
- `:normal` accepts `<Esc>`-style key notation.
