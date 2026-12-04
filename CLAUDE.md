# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working with code in this repository.

## What this is

LISPF4 is an InterLisp interpreter written by Mats Nordstrom (Uppsala, 1980-83) in FORTRAN IV, converted to C by Blake McBride via F2C and then hand-modified. It is a dynamically scoped Lisp with LAMBDA/NLAMBDA/FUNARG, a structure editor, property lists, arrays, and binary image save/load. No GUI. The regression suite lives in `tests/`; run it with `make test`.

**`KnowledgeBase.md` in the repo root is the deep technical reference** — memory layout, atom representation, eval/apply labels, GC, ROLLIN/ROLLOUT format, COMMON block contents, and a function-to-file:line index. Read it before doing anything nontrivial in the C code. Keep it current when you change interpreter internals.

## Build

```bash
make                   # Linux/Mac: lispf4, then bare.img, then basic.img
nmake -f Makefile.win  # Windows/MSVC
make clean             # *.o, *~, core, *.bak
make realclean         # also lispf4 and *.img
make test              # regression suite (tests/)
```

The build is a three-stage bootstrap, and each stage depends on the previous:

1. `lispf41.c` + `lispf42.c` + `auxillary.c` → `lispf4`
2. `./lispf4 -x <script.1` reads `SYSATOMS`, does a ROLLOUT → `bare.img`
3. `./lispf4 bare.img <script.2` loads the `.lisp` packages, does a SYSOUT → `basic.img`

`basic.img` depends on `bare.img`, `script.2` and every `.lisp` file `script.2` loads
(`LISPSRC` in the Makefiles), so editing a `.lisp` file rebuilds the image. Adding a file
to `script.2` means adding it to `LISPSRC` too.

Memory defaults are compile-time (`PARMS` in the Makefiles): `CELLS=200000` (cons cells), `ATOMS=6000`, `STACK=3000`, `ARRAY=12000` (print names/strings/reals/arrays). `LAST_UPDATE_{YEAR,MONTH,DAY}` in the Makefiles feed the `-DYEAR/-DMONTH/-DDAY` startup banner — bump them when releasing.

## Running and testing

```bash
./lispf4 basic.img                    # normal interactive use; (EXIT) to quit
./lispf4 -x                           # bare system from SYSATOMS (system generation only)
./lispf4 -c400000 -a8000 -p16000 basic.img   # override cells/atoms/stack/pnames at runtime
```

Flags: `-c` cells, `-a` atoms, `-s` stack, `-p` print names, `-x` no image, `-h` usage. The number may be attached (`-c200000`) or separated (`-c 200000`). Options must precede the image file name; a trailing option, an unknown option, and `-x` together with an image file are all errors with a non-zero exit. `main()` also rejects a degenerate configuration, and says which rule failed: `-a` at least 100, `-p` at least `-a` + 100 (so raising `-a` past 11900 means raising `-p` too), `-c` at least `-a` + 1000 — and `-s` has a floor of **500**, because the interpreter reserves a fixed 150-slot margin at the top of the parameter stack and tests it on every `EVAL`; below that it reports overflow on programs that fit, and at 150 or less it never gets started at all.

`make test` runs the regression suite in `tests/` — see `tests/README.md` for the case
format and for what each case detects. `make testdebug` runs it against the ASan/UBSan
build. Add a case for anything you fix, and check that it *fails* on the pre-fix binary
(`Linux/lispf4` + `Linux/basic.img` is the last shipped one) so it is a real detector.

For a quick one-off, pipe expressions to a fresh interpreter:

```bash
printf '(PLUS 2 3)\n(EXIT)\n' | ./lispf4 basic.img
printf '(GETD (QUOTE EDITS))\n(EXIT)\n' | ./lispf4 basic.img
```

Changing `-c`/`-a`/`-s`/`-p` when loading an existing image works — `move_()` relocates
every stored value on ROLLIN: cons cells, floats, small integers, and the pointer part of
arrays, which lives in `PNAME` rather than in a cell. The float shift needs `NATOM` as it
was at SYSOUT time, which the header does not carry, so `ROLLOUT` appends a two-word
trailer (`ROLLMAGIC`, `NATOM`); images written before that still load, and older
interpreters ignore it. The one thing that cannot survive is a small integer larger than
the new system's `ISMALL` — a bigger `-c` or `-a` means a smaller small-integer range, so
such a value saturates. And an image holding more floats than the new `-a` can address
(`-a` − 3, whatever `-p` is) is refused rather than loaded wrong. (`Documentation/README.txt` warns against mixing parameters; that
predates these fixes. `tests/cases/d8-arrayimg.sh`, `e3-floatimg.sh`, `e3-negimg.sh` and
`e3-oldimg.sh` cover the round trips.)

`basic.img` loads an upshift option, so input is case-insensitive there. The raw system (`-x` / `bare.img`) is case-sensitive and all builtins are uppercase.

## Hard constraints

- **Never regenerate the `.c` files from the `.f` files.** `Lispf41.f`, `Lispf42.f`, `F4COM.FOR`, and `lispf4.orig` are reference-only originals. The C has been hand-modified (F2C runtime removed, dynamic allocation added, portability and correctness fixes); re-running F2C destroys all of it. Both Makefiles cancel the inference: the explicit rules are commented out, the suffix rule is gone, and `%.c : %.f` has an empty recipe. That last one matters on macOS and Windows, where the filesystem is case-insensitive and `stat("lispf41.f")` finds `Lispf41.f`.
- `Documentation/` holds the original manuals and PDFs — treat as read-only historical material.
- `Linux/`, `Mac/`, `Windows/` hold **committed** prebuilt `lispf4` + `basic.img` for distribution. They are updated by hand at release time (see commits "Add Mac executables", "Linux and Windows exe update"), not by the build.
- Root-level `lispf4`, `*.o`, `bare.img`, `basic.img` are gitignored build artifacts.

## C source layout

| File | Role |
|---|---|
| `lispf41.c` | `lispf4_()` — the eval/apply loop. Computed GOTOs translated from FORTRAN assigned GOTOs. |
| `lispf42.c` | `main()`, `init1_`/`init2_` (bootstrap), `rollin_`/`rollou_`/`move_` (images), `garb_` (GC), reader, printer, arithmetic, atoms, arrays, strings. |
| `auxillary.c` | Hand-written C replacing the F2C runtime: `getch_`/`putch_` byte packing, `f4_open`/`f4_read`/`f4_write`/`f4_close` logical-unit file I/O, time/date. |
| `f2c.h` | `integer`/`real`/`logical` typedefs. Adjust here for unusual word sizes. |

F2C-derived idioms you must preserve when editing:

- Every FORTRAN-origin function name ends in `_` (`init1_`, `garb_`, `shift_`).
- Arrays are 1-based in the algorithm and 0-based in C — accesses read `[i__ - 1]`.
- COMMON blocks are global structs aliased as `a_1`, `b_1`, `carcdr_1`, `chars_1`, `jaan_1`; `#define` macros reproduce FORTRAN `EQUIVALENCE` (e.g. `#define args ((integer *)&b_1.arg)`).
- `*SETC*` comments mark where `CALL SETCAR/SETCDR` became direct `carcdr_1.car[i-1] = v` assignment.
- The loop shape `for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__)` is deliberate: FORTRAN DO loops run at least once. Don't "fix" it.

## Lisp layer

`script.2` determines what lands in `basic.img`, in this order: `basic1.lisp` (via IOTAB redirect), then READFILE of `basic2 io1 func1 debug1 debug2 edit makef ilisp`, then LOAD of `history.lisp`, then `(CURFILE CUR)` and `(SYSOUT "basic.img")`. Order matters — later files redefine earlier ones (`history.lisp` redefines LISPX, whose top-level read goes through LISPXREAD).

Not in `basic.img`, loadable on demand: `match.lisp`, `ifdo.lisp` (IF/DO WHILE/FOR),
`struct.lisp`, `astruct.lisp`, `prolog.lisp`, `prolog2.lisp`, `quote.lisp`, `static.lisp`,
`printa.lisp`, `schum.lisp`. Five of them need another package, and each now loads what it
needs itself, in a line placed **before** its own `FILEHEADER` — `FILEHEADER` calls
`CURFILE`, so a load after it would file the package's own functions under the
prerequisite's name:

| package | needs | why |
|---|---|---|
| `ifdo.lisp` | `match.lisp` | the pattern compiler calls `MATCH` |
| `struct.lisp` | `match.lisp` | key lookup calls `MATCH`/`LMATCH` |
| `astruct.lisp` | `match.lisp` | key lookup calls `MATCH`/`LMATCH` |
| `prolog.lisp` | `ifdo.lisp` → `match.lisp` | written with `DO` |
| `printa.lisp` | `ifdo.lisp` → `match.lisp` | `PRINTA1` is written with `DO` |

`MAKEFILE` does not write those lines, so regenerating one of these packages drops its
dependency — put it back by hand. `prolog2.lisp`, `match.lisp`, `quote.lisp`,
`static.lisp` and `schum.lisp` are self-contained.

`READFILE` (`basic1.lisp`), `LOAD` and `MAKEFILE` (`makef.lisp`) all ask `OPEN0` for a
free unit rather than taking a fixed one. They have to: `f4_open` silently closes and
reuses a unit that is already open, so a fixed unit does not merely fail, it pulls the
outer file out from under the reader. `READFILE` used to take 15 and `LOAD`/`MAKEFILE`
both took 20, so a `LOAD` inside a `LOAD` — or a `MAKEFILE` inside a `LOAD` — loaded the
inner file and then silently dropped everything after that line in the outer one. All
three now nest. `SYSIN`/`SYSOUT` still take unit 30; nothing nests them. A reset inside
`READFILE`, `LOAD` or `MAKEFILE` is cleaned up too: each pushes a cleanup form on
`*RESETLST`, and `LISPX`, which the interpreter re-enters after every reset, runs whatever
is still pending. `*RESETLST` is the general unwind list: `ERRORSET` (on an error) and the
break loop (on `!` from an inner break) also run what was pushed inside them, through
`RESET-DRAIN mark`; `TRACE-PRINT`, `BREAK-BT` and `EDITPR` use it, via `PRINTLEVEL-PUSH`, to
put `PRINTLEVEL` back. Push an entry, keep the old list, and drain to it on a normal return.

Three test assumptions used to pin the size of `basic.img`, and were loosened when `ilisp.lisp` went in: the cases that squeeze list space run with `-c40000` (the image uses about 27,400 cells), `n5-printfail-nchars` accepts a 3- or 4-digit atom index, and `i6-corruptimg` sweeps a window for the print-name table instead of poking one byte offset. If the image outgrows 40,000 cells or 9,999 atoms, those are the places to look. The defaults were doubled on 2026-12-04 (they were 100000/3000/1500/5000). A test that depends on how much room there is pins the old sizes itself: `-c100000 -a3000 -s1500 -p5000` on its command line, or in a `NAME.opts` file beside a `.lsp` case.

A `(-*- comment)` in a `.lisp` file that `script.2` loads is not free: every new word in it
becomes an atom in `basic.img` and takes print-name space. `tests/cases/n1-array-gc.sh` and
`n4-prin1-ip.sh` are tuned to the free print-name space, so adding functions, strings or
comments to the image moves them — `tests/README.md`, "U-series", says how to re-tune. Put
explanations in `KnowledgeBase.md` instead. And a library function written with a `PROG`
that evaluates caller code (`RPT`, `RPTQ`, the map functions, `ERRORSET`) must pass a
`RETURN` through — see P8 in `KnowledgeBase.md`.

`SYSATOMS` defines the builtin function tables read by `init2_()` during bare startup: seven SUBR groups (SUBR0, SUBR1, SUBR11, SUBR2, SUBR3, SUBRN, FSUBR), then individual atoms, then the numbered system messages. Atoms are created in file order, and the eval loop dispatches builtins by comparing an atom's index against the group boundary registers — so **adding or reordering entries shifts every subsequent builtin's dispatch group**. `SYSATOMS` is read only during `-x` startup; existing images carry their own atom table and will not pick up the change. Regenerate from the bottom: `make realclean && make`. `init2_()` now checks every read: a
`SYSATOMS` that runs out mid-table, or whose message section is short of `MAXMES` lines,
prints a diagnostic and exits 1 instead of quietly building an image with a shifted
message table. Keep the file LF-terminated (`.gitattributes` says so); CRLF used to be
exactly that failure.

Super-parenthesis is `]` (closes back to the matching `[`), changed from the original `<>` to match InterLisp.

## InterLisp development model

Development normally happens *inside the image*, not in text files: load an image, edit with `(EDITF FUNC)` (the function must already be defined), `(SYSOUT "file.img")`. Text is the export format, not the source of truth — see `Documentation/DevelopmentProcess.txt`.

The "package" system is grouping only, no namespaces or visibility: `(CURFILE PKG)` sets the current group and all subsequently defined functions join it; `(MAKEFILE 'PKG "file.lisp" T)` writes the group out; `(LOAD "file.lisp")` reads it back. Per-package variables are `pkgFNS`, `pkgVARS`, `pkgCOMS`, `pkgGENNR`; `CURLIBS` lists loaded packages. Every `.lisp` file in this repo follows that format — a `FILEHEADER`, `DEFINEQ` blocks, and an `RPAQQ pkgFNS` list that must stay in sync with the definitions.

Files can also be used by name (`INFILE`, `OUTFILE`, `INPUT`, `OUTPUT`, `CLOSEF`, `OPENP`; the table is `*OPENFILES`), and `PRIN1`/`PRIN2`/`PRINT`/`TERPRI`/`SPACES`/`READ`/`RATOM`/`READC` take a file argument (`T`, a unit, or an open name) — all Lisp wrappers in `io1.lisp` and `makef.lisp` over the units. Each output unit has its own pending line (`f4_prbuf_*` in `auxillary.c`, switched at `IOTAB 5`). Underneath, I/O uses FORTRAN logical unit numbers throughout: 5 = stdin, 6 = stdout, 4 = SYSATOMS during init, 10-30 for user files. `(XCALL 1 '(unit "file" OLD|NEW FORMATTED|UNFORMATTED))` opens, `(XCALL 2 unit)` closes (and answers `NIL`, with the unit closed, if anything written to it was lost), `(IOTAB 1 unit)` redirects input. `(XCALL 3 unit)` makes that unit's end-of-file end a `READ` (as `STOP` between data, an error inside a form) instead of switching to the terminal; `LOAD` and `READFILE` set it around their loops. `(XCALL 4 '(from to))` renames a file, `(XCALL 5 name)` deletes one and `(XCALL 6 n)` is the millisecond clock behind `(CLOCK n)` and `(XCALL 7 '(m n))` is `pow` for `EXPT`; `(XCALL 8 '(op x y))` is the mathematical library, `(XCALL 9 '(op a b))` the bitwise operations and `(XCALL 10 x)` character code to atom and back (all three documented in `KnowledgeBase.md`, "Fifteenth pass"); `MAKEFILE` writes `<file>.tmp` and renames it into place only when it succeeds.

## Further documentation

`Documentation/README.txt` (build/run/function list), `UsersGuide.txt`, `ImplementationGuide.txt`, `DevelopmentProcess.txt`, plus the original Interlisp and Haraldson PDFs.
