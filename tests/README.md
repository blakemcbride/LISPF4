# LISPF4 regression suite

Built as Phase 0 of `Plan1.md`, and extended with every later finding. Every bug that can
be observed from outside the interpreter has a case here. Each one was verified to **fail
before** its fix and pass after, so the suite is a real detector rather than a description
of current behaviour.

## Running

```sh
make test          # builds if needed, then runs everything
./tests/run-tests.sh               # run directly
./tests/run-tests.sh b1 b3         # only cases whose name contains b1 or b3
```

Against the debug/sanitizer build:

```sh
sudo dnf install libasan libubsan     # Fedora: the runtimes ship separately from gcc
make testdebug
```

The `.so` files under `/usr/lib/gcc/.../` are only linker scripts pointing at
`/usr/lib64/libasan.so.8.0.0`; without the `libasan`/`libubsan` packages the debug build
fails to link. Recommended settings when triaging, since UBSan only warns by default:

```sh
export UBSAN_OPTIONS=halt_on_error=1:print_stacktrace=1
export ASAN_OPTIONS=detect_leaks=1
```

Environment overrides: `LISPF4` (interpreter, default `../lispf4`), `LISPF4_IMG` (image,
default `../basic.img`), `TIMEOUT` (seconds per case, default 300).

Scratch output lands in `tests/.work/` (gitignored) — `NAME.out` is the raw session,
`NAME.norm` the normalised form, `NAME.diff` the mismatch.

## Expected result today

```
passed: 214   failed: 0   known failures: 0   unexpected passes: 0
```

Everything found so far is fixed, so there are no `.bug` markers left. The driver exits 0
and fails on any new breakage.

## Case types

| File | Meaning |
|---|---|
| `cases/NAME.lsp` | fed to the interpreter on stdin; always checked for a clean exit (no signal, no timeout) |
| `cases/NAME.exp` | optional; the normalised output must match exactly |
| `cases/NAME.sh`  | shell case, run in a scratch dir with `$LISPF4`, `$LISPF4_IMG`, `$ROOT` exported; exit 0 = pass |
| `cases/NAME.bug` | marks a known failure; contains the bug id from `Bugs-01.md` |

A `.lsp` case with no `.exp` is a crash-only test: it asserts the interpreter survives.

## The `.bug` workflow

A case with a `.bug` file is reported as `known` and does **not** fail the run. When a phase
of `Plan1.md` lands, delete the corresponding `.bug` files. If a case marked `.bug` starts
passing and the marker is still there, the driver reports `XPASS` and exits non-zero — so
the markers cannot silently rot.

| Phase | Delete these markers |
|---|---|
| 1 (B3) | `b3-specat.bug` |
| 2 (B1, B2) | `b1-arrays.bug`, `b1-arrays-gc.bug`, `b2-floatgc.bug` |
| 3 (B4, B5, B6) | `b4-xcall-lun.bug`, `b5-rewind.bug`, `b5-iotab-out.bug`, `b6-longname.bug` |
| 4 (B8, B9) | `b8-truncimg.bug`, `b8-textimg.bug`, `b9-args.bug` |

All of these have been removed -- every phase has landed. The table is kept as a record of
which case covers which bug.

## Output normalisation

Interpreter output varies between runs and builds, so before comparing, the driver removes:

- the startup banner up to and including the first `--- Reset` (it carries the build date
  and the free-cell/atom counts);
- everything from `Exit from Lisp F4` onwards (GC statistics);
- leading `_` and `:` prompt characters — note these accumulate, so a 10-line definition
  echoes as `__________NAME`;
- trailing blanks and blank lines.

Later `--- Reset` lines, which indicate an error caused a restart, are preserved: they are
significant.

Because of this, avoid writing cases whose output includes an atom index (an array prints as
`#780`, and that number shifts whenever the image changes). Wrap such expressions, e.g.
`(PROGN (SETQ A (ARRAY 15 5 5)) (QUOTE READY))`. Suppress GC chatter with
`(SYSFLAG 1 NIL)` when a case is expected to collect.

## Coverage notes

- `b7-margin` asserts the *guard*, not the overflow. The Phase 5 fix caps the print margin
  at `iobuff-20`, so `(IOTAB 8 160)` is now rejected outright and the out-of-bounds write in
  `priint_` is unreachable by that route. The case therefore checks that 140 is accepted and
  160 refused, which fails on the pre-fix binary and needs no sanitizer. (An earlier version
  simply printed wide output and passed trivially — it proved nothing.)
- `b6-longname` builds a 2560-character filename with `CONCAT` and crashes on both the `-O3`
  and `-O0` builds, so it is a genuine detector without a sanitizer. An earlier version used
  a 90-character atom, which faulted at `-O3` but not at `-O0` — how far the overrun has to
  reach before it hits an unmapped page depends on the static layout, so overshoot generously
  when writing a buffer-overflow case.
- `rollin-reject` checks both image-load failure modes: a cleanly rejected image leaves the
  system usable (`ROLLIN` returns NIL and the session continues), while a truncated one stops
  the interpreter rather than running on a partly overwritten heap.
- The `f`- and `g`-series cover `Bugs-03.md` (F1-F12) and `Bugs-04.md` (G1-G7).  Every one of
  the seventeen was verified to fail against `Linux/lispf4` + `Linux/basic.img` -- the last
  shipped build -- and to pass after the fix.  Point `LISPF4`/`LISPF4_IMG` at that pair to
  re-check:  `LISPF4=./Linux/lispf4 LISPF4_IMG=./Linux/basic.img ./tests/run-tests.sh f1- g1-`.
  Note that F5-F9 are `.lisp`-layer defects, so they need the *old image* as well as the old
  interpreter; running them against a freshly built `basic.img` would pass trivially.
- `g1-deepgc` asserts that `--- Non-recursive GBC called` appears in the transcript as well
  as that the session survives.  That message is `MARKL` announcing itself, and `MARKL` is
  the routine the case exists to exercise; without the check, raising the default `-s` would
  quietly turn the case into a no-op.
- `g2-arraybreak` needs the *error* to be one that leaves `IBREAK` set -- an array subscript
  does, an ordinary type error like `(CAR 5)` does not -- and needs enough iterations for a
  collection to land inside the four `CONS` calls of the error entry.  40 000 is comfortably
  more than enough at the default `-c`.
- `b9-bigger` and `sanity-image` are guards, not bug reproductions: raising `-c` above the
  image's build-time value must keep working, and the `SYSOUT`/`SYSIN` round-trip must
  survive the Phase 2 layout work.
- B10–B16 have no cases. They are latent or portability issues with no observable behaviour
  on this platform; Phase 6 was validated by inspection, a `-Wall -Wextra` build, and the
  manual Ctrl-C check described in `Plan1.md` §6.3.
- `b17-nonewline` covers the last-line-without-a-newline bug found while verifying Phase 6.
  It exercises `READFILE`, whose loop terminates on the atom `STOP`; if a file's final line
  is dropped the `STOP` is never seen and `READFILE` carries on reading standard input. Note
  that a `READFILE` test file **must** end with `STOP` or the case will appear to fail for
  an unrelated reason.
- The `k`-series covers `Bugs-07.md` (K1-K9). All nine were verified to fail against
  `Linux/lispf4` + `Linux/basic.img` -- the last shipped build -- and to pass after the fix:
  `LISPF4=./Linux/lispf4 LISPF4_IMG=./Linux/basic.img ./tests/run-tests.sh k1- k2-` and so
  on. K2, K3 and K7 are `.lisp`-layer defects, so they need the old *image* as well as the
  old interpreter.
- `k4-circint` extends `i4-circint`'s harness to `NCONC`, `NCONC1`, `MAP`, `MAPC` and to a
  **circular property list** for `GETPROP`/`GETD`/`PUTPROP`. A ring is easy to build there
  because `RPLACD` on a literal atom is the plist setter. `MAP`/`MAPC` need the mapped
  function to be a *SUBR* (`'NULL`, not a LAMBDA): they drive their loop through `APPLY`,
  and with a LAMBDA the body goes through `EVAL`, whose poll was always there.
- `k5-deepread` splits its 600-level datum over 60-column lines so that K1 plays no part,
  and asserts three things -- `--- Stack overflow` in the transcript, `(ERRORN)` = 12, and
  no *second* `--- Reset` (the first is the startup banner's). Without the last one the
  case would pass on a build that reset silently.
- `k6-repeatoflo` fires both escalations: five recursions for the parameter stack
  (`HILLW`, fatal on the third before the fix) and six `(COPY circ)` for the A-stack
  (`MIDDL`, five incidents). It needs *no* `--- Reset` and *no* `Fatal` line, which the
  `.exp` comparison enforces by way of the normaliser keeping later `--- Reset` lines.
- `k7-loadfail`'s real detector is the form *after* the failing one: `(NLSETQ P2)` must
  answer `NIL`, not `(2)`. `(2)` means the top level read the rest of the file itself,
  which is what the abandoned `LOAD` used to leave the reader doing.
- `h3-stralloc` changed with K8: `PROMPTTEXT` answers with a literal atom, and the case's
  two comparisons were written against strings. They passed only because `EQUAL` compared
  print names with no type test.
- The `m`-series covers `Bugs-08.md` (M1-M10). M1 and M2 are **regressions from the eighth
  pass**, so their detectors fail against the *current* pre-fix `lispf4` + `basic.img`, not
  the shipped `Linux/` pair: `m1-readc`, `m1-rstring`, `m2-makefile-deep` and
  `m2-makefile-circ`. M3, M4, M5, M6 and M8 are pre-existing and fail against
  `Linux/lispf4` + `Linux/basic.img` (M5/M6 are `.lisp`-layer, so they need the old image
  too). `m7-getstatic` cannot be shown against any shipped artifact -- `static.lisp` is an
  optional package that is *not* in `basic.img`, so the case copies the current, fixed
  file; it was verified by hand against a `GET-STATIC` reverted to a `LAMBDA` (answers
  `NIL` through `NLSETQ` instead of the static list). This is the F5-F9 situation one step
  further out.
- `m2-makefile-deep` pins `-s1500` in its own invocation, and `k2-makefile-big` now does
  too (M10): the effective print level is `(JP-IP)/5-1`, so both depend on `-s`, and a
  change to the default stack would otherwise turn them into different tests. At the pinned
  stack the 600-level nest is past the ~288-level A-stack clamp and must be reported
  `ABANDONED` (M2 makes read-back truncation an error), while a 5-level nest round-trips and
  reports `COMPLETE`. The two structures use different package names (ZZ, YY) so their
  MAKEFILE messages can be told apart.
- `m3-rstring-chtab` and `m4-reset-outunit` both turn on the failure and then require a
  *later* form to behave: `(LIST 1 2 3)` must still read (M3 -- `(` was left a letter), and
  `42` must appear on the terminal and not in the capture file (M4 -- output was left
  redirected). Without the later form neither would prove the recovery.

## Sanitizer status

Last run 2026-08-27, ASan + UBSan + `float-cast-overflow`, strict options. (GCC keeps
`float-cast-overflow` out of the default `-fsanitize=undefined` set and it is what catches
E16, so it is now in `DBGFLAGS`.) **No reports** from any of the following:

- the full 98-case suite;
- a sweep of every SUBR against 16 structurally malformed arguments and 8 malformed second
  arguments -- 12 528 forms. The same sweep finds 64 segfaults on the pre-fix binary;
- 6 000 randomly generated nested forms over the builtin table, including dotted tails at
  every level;
- every E-series reproduction from `Bugs-02.md`, run individually;
- every D-series reproduction, run individually: the nine dotted FSUBR forms,
  `(PROG 5 ...)`, `(EVALA 'X 5)`, `(OBLIST 5)`, `(EVSTK 'X -5)`, `(STRALLOC -5 "AB")`,
  `(IOTAB 3 160)`, `(APPLY 'LIST <3000 args>)`, a 2999-variable `PROG`, `EVALA` against a
  600-pair a-list under `-s400`, and `PACK`/`UNPACK`/`NTHCHAR` at 50, 160, 300, 400 and
  2500 characters;
- 40 rounds of `UNPACK` on a 250-character string with an atom-compacting `(RECLAIM 3)`
  after each, which is the case the new print-name walk in `UNPACK` has to survive;
- the complete two-stage image bootstrap (`lispf4 -x <script.1`, then
  `lispf4 bare.img <script.2`, loading all eight packages) — which also produced a
  `basic.img` byte-identical to the `-O3` build;
- all four garbage collectors under load: cell, cell-compacting, bignum-compacting, and
  atom-compacting, including a live array relocated by `arrutl_` inside `garb_` STEP 4
  (confirmed under gdb — that is the hardest of the Phase 2 code paths and the suite alone
  does not reach it);
- deep recursion to parameter-stack overflow, the structure editor (`EDITF`), and roughly
  ten error/break paths;
- loading all nine on-demand packages (`match struct astruct quote static printa schum
  prolog prolog2`), a `MAKEFILE`/`LOAD` round trip, and an `EDITF` session.

Worth re-running after any change to the GC, the array code, or the I/O layer.

## C- and L-series cases

These predate the current `Bugs-02.md`; the report they came from has since been replaced by
the E-series analysis, so they are named for their case prefixes rather than for a file.

`c1-array-bounds`, `l2-union`, `l3-define` and `l5-savedef` cover those findings;
`l1-ifdo` covers `ifdo.lisp` loading, `ITP` infix evaluation and `prolog.lisp`'s `POP`/`PUSH`.

Note that the `L*` fixes are in `.lisp` sources, not the interpreter, so running the suite
against the old `Linux/lispf4` binary does **not** show them failing — the shell case copies
the current `.lisp` files. To confirm those cases really detect their bug, point them at the
pre-fix source instead, e.g. `git show HEAD:ifdo.lisp`.

`l5-savedef` is a guard, not a detector: removing a duplicate definition is behaviour-neutral
by design. Likewise `l3-define`'s first three cases — only the fourth (`NLAMDA` spelling)
distinguishes fixed from unfixed.

## D-series cases (second bug-fix pass, 2026-08-27)

Seven cases, one per family of defect. Each was checked against the shipped pre-fix
`Linux/lispf4` + `Linux/basic.img` and fails there, so each is a detector and not a
description. `KnowledgeBase.md` -> *Second bug-fix pass (2026-08-27)* explains the fixes.

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `d1-packunpack` | `PACK`/`UNPACK`/`NTHCHAR` past the print margin | `UNPACK` of an 80-character string returns 2 characters; `NTHCHAR` past the margin returns NIL |
| `d2-pdlfull` | parameter-stack bound in the spreading loops | `(APPLY 'LIST <3000 args>)` and a 2999-variable `PROG` both segfault |
| `d3-evala` | `EVALA`/`APPLYA` with a nearly full stack | both spin forever under `-s400`; the case times out |
| `d4-wildptr` | missing upper-bound tests on Lisp pointers | the nine dotted FSUBR forms segfault; so do `(PROG 5 ...)`, `(EVALA 'X 5)` and `(OBLIST 5)`. Also covers `EVSTK` with a negative frame, `(STRALLOC -5 ...)` and `(IOTAB 3 160)` |
| `d8-arrayimg` | `move_` relocating array pointer parts on ROLLIN | reloading an image with `-c200000` returns the free list where a cons was stored |
| `d9-arith` | integer and float overflow, float zero, `ADD1`/`SUB1` | `(TIMES 1.0E30 1.0E30)` hangs the printer; integer overflow wraps; float zero prints as `0`; `(ADD1 1.5)` is refused |
| `d20-io` | `OPEN0` and `EJECT` | `OPEN0` always answers NIL; `(EJECT)` writes a blank |

Two defects from that pass have no in-interpreter symptom, both in the makefiles. Check
them by hand: `make -n lispf4` after `touch Lispf41.f` must not run F2C, and `make -n`
after `touch basic2.lisp` must rebuild `basic.img`. The partial bound checks in
`apop2_`/`apop3_`/`fpop_` and the never-assigned local in `priflo_` are latent; they were
cleared by inspection and by the `-Wall -Wextra` build.

`d1-packunpack` is worth understanding before touching `PACK` again: `UNPACK` and
`NTHCHAR` now have no length limit, but `PACK` returns a *string* rather than a literal
atom past 160 characters, because `ratom_` collects a literal atom in `ABUFF` and that is
how big `ABUFF` is. The case pins both sides of that boundary.

## E-series cases (third bug-fix pass, 2026-08-27)

Twenty cases covering `Bugs-02.md` E1-E19. Every one was checked against the shipped pre-fix
`Linux/lispf4` + `Linux/basic.img`: seventeen fail there, which makes them detectors rather
than descriptions. `KnowledgeBase.md` -> *Third bug-fix pass (2026-08-27)* explains the
fixes.

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `e1-quotes` | `PRINAT`'s unbounded quote loop | 800 nested quotes segfault; so do 400 built by `LIST` rather than typed |
| `e2-putprop` | `PUT` storing through a malformed plist | `(RPLACD 'FOO (CONS 'BAR 5))` then `(PUTPROP 'FOO 'BAR 1)` segfaults -- an out-of-bounds write at a caller-chosen offset with a caller-chosen value |
| `e3-floatimg` | `ROLLIN` relocating floats by the cell offset | reloading under `-a4000` prints `0.` for `3.25`; under `-a2500` the floats come back as integers |
| `e3-negimg` | `ROLLIN` starting the small-integer pass in the wrong place | reloading under `-c200000` prints a list of NILs for `-1073650000` |
| `e3-oldimg` | image-format compatibility, both directions | guard, not a detector: it passes on both, and must keep doing so |
| `e4-getprop` | `get_` on a malformed property list | two shapes, both segfault |
| `e5-fncell` | EAPPLY's two hand-inlined copies of `get_` | `(RPLACD 'ZZ 5)(ZZ)` segfaults; so does a form that rewrites itself while its arguments are being evaluated |
| `e6-assoc` | `ASSOC`/`SASSOC` walking into a non-pair element | `(ASSOC 'A '(1 2 3))` segfaults; the sweep hit both from 36 argument shapes |
| `e7-evstk` | `EVSTK`/`APPLYSTK` handing an unvalidated value to `GETNUM` | `(EVSTK 'X NIL)` reads `PNAME` ~400 KB below the allocation |
| `e8-lambda` | LAMBDA binding over a dotted argument list | `((LAMBDA (X) X) . 5)` segfaults |
| `e9-progvar` | `(PROG ((X . 5)) ...)` | segfaults |
| `e10-selectq` | `SELECTQ`'s interior clause walk | a dotted tail anywhere in the clause list segfaults |
| `e11-compare` | `GREATERP`/`LESSP`/`ALPHORDER` in single precision | `(GREATERP 16777217 16777216)` answers NIL; `MIN` picks the larger |
| `e12-equal` | `EQUAL` on circular structure | the CAR-circular form never returns and ignores SIGINT |
| `e13-funarg` | `FUNARG` block decoding | two hand-built blocks, both segfault |
| `e14-ppprog` | the `PROG`-label outdent writing at `PRBUFF[-3]` | no crash at `-O3`: the label is written into `RDBUFF` and simply vanishes from the output, which is what the `.exp` catches |
| `e15-crlf` | a CRLF or truncated `SYSATOMS` | the CRLF build produces a different `bare.img` and still exits 0 |
| `e16-exponent` | `(integer)` conversion of a 20-digit exponent | `1E99999999999999999999` prints as `0.` instead of saturating |
| `e17-listspace` | `GARB`'s recursive call to `LISPF4` | 1500 list-space exhaustions under a 1 MB stack segfault after about 1100 |
| `e18-args` | command-line handling | an unknown option exits 0; an option after the image name is dropped |

`e14-ppprog` is the one to understand before touching the pretty-printer: it is an
exact-output case because the defect is a silent write outside the buffer, not a fault.
`e17-listspace` needs `ulimit -s 1024` to show anything -- the leak is only visible against
a bound -- and takes about a second.

`e12-equal` covers what E12 fixed, not everything that was wrong: the CDR-circular half of
the case asserts only that SIGINT gets you out and the interpreter recovers. `EQUAL` still
has no cycle *detection*, but the walk is now bounded -- see `j2-eqcycle`.

## H-series cases (fifth bug-fix pass, 2026-08-27)

Six cases covering `Bugs-05.md` H1-H5. Four are detectors and two are guards; the
distinction matters, so it is spelled out per case. `KnowledgeBase.md` -> *Fifth bug-fix
pass (2026-08-27)* explains the fixes.

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `h1-circprint` | the printer's total-output budget | `(TCONC X X)` never terminates; the case times out. Also prints a CDR-circular and a CAR-circular structure, which were already bounded and must stay so |
| `h1-circlimits` | that `PRINTLEVEL`/`PRINTLENGTH` still mean what they meant | **guard** -- passes both sides. 3/3 on a doubly circular pair must still give exactly 27 leaves, so the new budget cannot be seen at small limits |
| `h2-margin` | `(IOTAB 7 N)` surviving an error | the margin is 1 after `(NLSETQ (CAR 5))` and after `(ERSETQ (CAR 5))` |
| `h3-stralloc` | `STRALLOC`/`PROMPTTEXT` across an atom-compacting collection | **guard** -- passes both sides. The offset really did go stale on every call, but `GARB` STEP 4 compacts downward and leaves the vacated bytes intact, so no wrong answer was ever produced. The case exists so that a later collector change that reuses or clears that region fails here instead of corrupting strings |
| `h4-arity` | the nine operator wrappers in `basic2.lisp` | `(< 1 3 2)` and `(= 1 1 2)` are `T`, `(/ 100 5 2)` is 20, `(- 10 3 2)` is 7 |
| `h5-packages` | the four packages that call another package's functions | `LOAD`ing or `READFILE`ing `struct`, `astruct`, `prolog` or `printa` alone gives "Undefined function" at first use |

`h3-stralloc` asserts that the run actually collected -- the GBC tally's fourth number
must not be 0. Without that check the case would pass trivially at a roomier `-a`/`-p`
and prove nothing; it currently drives about a dozen atom-compacting collections at
`-a2500 -p3000`.

`h5-packages` is like the `L*` cases: the fix is partly in `.lisp` sources, which the
shell case copies from `$ROOT`. Pointing it at the old interpreter alone shows only the
`READFILE` half (a `READFILE` inside a `READFILE` used to take unit 15 out from under the
outer read). To see the missing-dependency half fail, point `ROOT` at a pre-fix checkout
as well:

```sh
git archive HEAD~1 | tar -x -C /tmp/prefix && (cd /tmp/prefix && make)
LISPF4=/tmp/prefix/lispf4 LISPF4_IMG=/tmp/prefix/basic.img ROOT=/tmp/prefix \
	sh tests/cases/h5-packages.sh
```

`h1-circprint` writes to a file rather than a pipe on purpose: against a pipe whose
reader never fills, a runaway print looks like a hang instead of a size, and `wc -c`
reports whatever the pipe happened to carry.

## I-series cases (sixth bug-fix pass, 2026-08-27)

Eight cases covering `Bugs-06.md` I1-I8. Every one was checked against the shipped pre-fix
`Linux/lispf4` + `Linux/basic.img` and fails there, so all eight are detectors.
`KnowledgeBase.md` -> *Sixth bug-fix pass (2026-08-27)* explains the fixes. (I9 is two
stale function names in `Documentation/UsersGuide.txt` and has nothing to run.)

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `i1-fakearray` | a forged type tag, and the bounds `ARRUTL` hands back | `(SETQ ZQ 'LISPF4-ARRAY)` then `(SYSOUT "x.img")` segfaults and leaves the target file **0 bytes long** |
| `i2-longname` | `MAKEFILE`/`LOAD` and `PRINT` on a datum wider than a line | a 100-character atom comes back as two atoms; a 100-character string comes back 172 characters long |
| `i3-exhaust` | the register file cleared at the reset label | `(REVERSE circ)` at `-c20000` never stops -- 549 248 resets, 40 MB of output, immune to SIGINT |
| `i4-circint` | the interrupt poll in nine list-walking builtins | each of `LENGTH LAST MEMB MEMBER ASSOC SASSOC TAILP ADDLIST SUBPAIR` on a circular list ignores SIGINT and has to be killed |
| `i5-copyoflo` | `SUBPR` giving back the A-stack it consumed | `(COPY <900 elements>)` aborts with a bare `--- Reset`, no message, and `NLSETQ` cannot catch it |
| `i6-corruptimg` | `ROLLIN` validating the tables, not just the header | one flipped byte at offset 7850 segfaults; 5 of 317 single-byte corruptions do |
| `i7-lowercase` | a lowercase exponent in a float literal | `1.5e3` reads as a literal atom, and the diagnostic then names `1.5E3` -- a number the system prints itself |
| `i8-atomfull` | the message number for a nearly full atom table | reports `--- Array index out of bounds`, which is `ARRUTL`'s message |

`i4-circint` sleeps three seconds before each SIGINT rather than waiting for a marker in
the transcript: output to a file is block buffered, so polling for the marker waits for the
buffer rather than for the loop and made the case eight times slower for no extra
certainty. It runs nine interpreters and takes about 35 seconds.

`REVERSE`, `APPEND`, `PACK` and `COPY` are in the same family as the nine builtins
`i4-circint` drives but are not in its list, because each of them ends on its own before a
SIGINT can land: `REVERSE` and `APPEND` exhaust list space (that is `i3-exhaust`), `PACK`
fills the print-name area, and `COPY` overflows the A-stack (that is `i5-copyoflo`). Their
polls were checked by hand.

`i6-corruptimg` sweeps the whole image at a 313-byte stride and asserts only that no
corruption produces a *signal* -- loading and being refused are both acceptable outcomes.
The fix moves the count from 311 loads / 1 refusal / 5 crashes to 236 loads / 81 refusals /
0 crashes: the extra refusals are corruptions that used to load into a quietly broken
state.

`i2-longname` also asserts that plain `PRINT` emits a 100-character atom on one line. The
fix is "do not split", so a name too wide for the line now overruns the right margin
rather than being broken across two. The remaining ceiling is the print buffer
(`IOBUFF-4`, 156 columns), which is above the 150-column read margin, so anything the
reader can take in one line round-trips.

## J-series cases (seventh bug-fix pass, 2026-08-27)

Three cases, plus a second half added to `i8-atomfull`. These are not from a new analysis:
they are the leftovers that six passes had recorded as known and unfixed. All three fail
on the shipped pre-fix `Linux/lispf4` + `Linux/basic.img`. `KnowledgeBase.md` ->
*Seventh bug-fix pass (2026-08-27)* explains the fixes, and lists what was deliberately
left alone and why.

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `j1-nestload` | `LOAD` and `MAKEFILE` asking `OPEN0` for a free unit | a `LOAD` inside a `LOAD` loads the inner file and then silently drops the rest of the outer one; same for a `MAKEFILE` inside a `LOAD` |
| `j2-eqcycle` | `EQUAL`'s per-call node budget, and the three builtins that call it in a loop | `(EQUAL circ1 circ2)` never returns; the case times out |
| `j3-negzero` | the sign of a float zero surviving `PRINT`/`READ` | `-0.0` reads as a float and prints as `0.`, so the sign is lost on the way out |

`j2-eqcycle` is deliberately capped at **four** budget-exhausting calls. `L25090` halves
`MIDDL` on every stack-overflow report and `MIDDL` is only restored at the reset label, so
the fifth report in one session resets it -- 150, 75, 37, 18, 9, reset. That ladder is by
design (it is what lets a report get out when the A-stack really is full, see `i5-copyoflo`)
and predates this pass, but it does mean a case that provokes stack overflows has to count
them.

`j3-negzero` also checks that `(ZEROP -0.0)` is `T` and `(MINUSP -0.0)` is `NIL`; the fix
changes the printed form, not the arithmetic. `f3-floatzero.exp` was updated in the same
pass for the same reason -- its first line now reads `(0. -0. 0. 0. NIL)`. That case still
fails hard on the pre-fix binary, where every float zero came back as the integer 0.

`xcall_`'s four spine tests were made to agree (two used `NATOMP` where the boundary is
`NATOM`) with no case: the looser form admitted an unused atom slot, which is in bounds, so
there is no observable behaviour to detect.

## M-series cases (ninth bug-fix pass, 2026-08-27)

Ten findings from `Bugs-08.md`; ten cases (`m9` and `m10` are covered inside `m2-makefile-*`
and the `-s` pins rather than as standalone cases). Three are regressions from the eighth
pass -- see the coverage note above for which pre-fix build each fails against.

| Case | What it pins down |
|---|---|
| `m1-readc` | `(LIST (READC) (READC) (READC) (READC))` alone on a line answers four blanks and the next line still evaluates -- `READC` reads the card, not the line (M1) |
| `m1-rstring` | `(SETQ S (RSTRING))` on a short line returns and the session survives, rather than eating standard input (M1) |
| `m2-makefile-deep` | a 600-level nest through `MAKEFILE` at `-s1500` is `ABANDONED`, not written truncated and reported `COMPLETE`; a 5-level nest round-trips (M2) |
| `m2-makefile-circ` | a circular package variable is `ABANDONED` and does not produce a runaway file that resets on `LOAD` (M2) |
| `m3-rstring-chtab` | an error inside `RSTRING` restores `CHTAB`, so `(LIST 1 2 3)` still reads -- at the top-level prompt since Bugs-09 N13 (M3) |
| `m4-reset-outunit` | `(RESET)` restores `LUNUT`, so a post-reset answer lands on the terminal and not in a redirected file (M4) |
| `m5-alias` | `(BREAK F)`/`(UNBREAK F)` do not clobber a global `ALIAS` (M5) |
| `m6-edits-exittype` | `(EDITS ...)` does not clobber a global `EXIT-TYPE` (M6) |
| `m7-getstatic` | `(GET-STATIC F1)` with `F1` unbound answers the static list rather than raising (M7) |
| `m8-substring` | `SUBSTRING`'s start index refuses `0` the way the end index does -- `(SUBSTRING "abcdef" 0 6)` is `NIL`, not `""` (M8) |

## N-series cases (tenth bug-fix pass, 2026-12-03)

From `.blake/Bugs-09.md`.  `KnowledgeBase.md` -> *Tenth bug-fix pass* explains the fixes,
and the GC section's "Roots are relocated by range" note gives the rule most of them break.

| Case | What it pins down | How it fails pre-fix |
|---|---|---|
| `n1-array-gc` | `ARRAY`'s part sizes survive a collection inside its own `MATOM` -- a cell-range size (`(ARRAY 3001 0 0)` three times) and an atom-range one (after freed gensyms) | SIGSEGV on the first half; `(900 0 0)` for `(ARRAY 1000 0 0)` on the second |
| `n2-readfile-locals` | a file that sets `TEMP`, `LFN`, `FILE` and `&&X` through `READFILE` sets the globals, and `READFILE` returns; a failing file is still `ABANDONED` | endless `IOTAB - 42` error loop (regression from K7 -- fails against the current pre-fix build; the shipped one breaks once instead) |
| `n3-evala-env` | `EVALA`, `APPLYA`, `EVSTK` and `APPLYSTK` each return to the right frame across a `(RECLAIM 3)` that moves atoms | `(IN 50 X300)`: `N` read from a frame 50 levels up (the shipped build says `Unbound variable N`) |
| `n4-prin1-ip` | at `-s5000`, a `CONCAT` at the bottom of a 500-deep recursion that collects inside its own `MATOM` returns, and the 500-deep list is intact | `PRIN1` restores `IP` 100 slots short; `SETUP` returns `NIL` and walking it overflows the stack |
| `n5-printfail-nchars` | with `SYSFLAG 6` off, `NCHARS`/`UNPACK`/`CONCAT`/`PACK` of an array (and `NCHARS` past `PRINTLEVEL`) return their display-rule values with no error, and the flag is left as set | each `ERRORSET` succeeds with a wrong value and the error fires at the next form (regression from M2 -- fails against the ninth-pass build) |
| `n6-makefile-ecom` | an `E` command's terminal output is printed in the user's print state -- a traced function runs, an array prints -- a failing `E` form and a bad prettycom are reported, and `MAKEFILE` restores the print state | the traced function never runs, `(PRINT ARR)` prints nothing, the failure is silent (regression from M2 -- fails against the ninth-pass build) |
| `n6-printlevel-unwind` | an error inside a trace print (argument too deep with `SYSFLAG 6` off) leaves `PRINTLEVEL` at 1000 when caught by `ERRORSET`, after `!` to top level, and after `!` to an outer break (7, as set there); normal tracing and editing leave `*RESETLST` empty | `(P1 3)` |
| `n7-makefile-acyclic` | `MAKEFILE` writes 600 references to one 200-element list and a 15 000-element list, and they reload `EQUAL`; a ring is refused as `CIRCULAR`, a 2^30-leaf DAG as `(NODES 10000000)` | `PRIN0 - (PRINTLENGTH 100000)` / `(PRINTLENGTH 10000)`, `ABANDONED` |
| `n8-makefile-margin` | after `MAKEFILE` abandons a function with a circular constant, `(IOTAB 7)` is 1 and the prompt is back at column 1 | margin left at 3, prompts gone |
| `n9-readpos-eol` | after `(READPOS 1)` rewinds a line, its end still separates its last token from the next line's first | `BCDEFGHI` read as one atom (regression from K1 -- fails against the ninth-pass build, not the shipped one) |
| `n10-substring-gc` | 5000 `(SUBSTRING S 3501 3510)` calls on a 3600-character string, with collections landing inside, all return `"0123456789"` | `Bad substring. NIL printed` (the shipped build prints NUL bytes read from the wrong place) |
| `n11-eltr-gc` | 4000 `(ELTR A 1)` calls across a `PNAME` compaction all return `3.25`, and a string filled with byte `0xFF` is untouched | `(BAD 1.9288173E31 2708)` -- another string's bytes -- and, with `0xFF`, characters 2143-2144 of `FILL` overwritten by `FLT_MAX` (same in the shipped build) |
| `n12-float-edge` | floats printed at right margin 140 after a 140-character atom read back `EQUAL`; a float at column 155 prints whole on a fresh line | `-` / `1.000000070040877542254520449205301702022552490234375E20`; under UBSan, an index-160 write past `PRBUFF` |
| `n13-rstring-rest` | `RSTRING` consumes the line it read: a failing call returns to the top level, text past column N is not evaluated, a call on the same line as its text terminates | `Unbound variable D` and a break; the same-line call loops forever |
| `n14-makefile-abandon` | after a good `MAKEFILE`, an `ABANDONED` one (array value) leaves the old file intact and no `.tmp`; a later good one replaces it | the abandoned run truncates `ab.lisp`, and `LOAD` of it no longer sets `ABV` |
| `n15-load-nostop` | `LOAD`/`READFILE` of a file without `STOP` end at its end; cut off inside a form or string, they are abandoned (`--- End of file inside a form`); a `NIL` datum does not end a load; nested loads, `READ` past the end (`STOP`), no final newline | the typed forms are evaluated as the rest of the file; an open string reads standard input to its end |
| `n16-digitless` | `-E`, `+E5`, `.E`, `+.`, `-.`, `1E`, `1E+`, `1E+-2` read as literal atoms; real numbers still read; `%-E` etc. survive `MAKEFILE`/`LOAD` | all read as numbers; after `LOAD`, `-E`, `.E`, `+.`, `-.` are numbers |
| `n17-makefile-star` | `(VARS * ZLIST)` writes the variables named in `ZLIST` and they reload | `(RPAQQ * NIL)` written; `ZA`, `ZB` omitted |
| `n18-edit-delete` | `(n)` on a one-element sublist turns that sublist into `NIL` in place: `(A (B) C)` → `(A NIL C)` | the parent's last element is deleted: `(A (B))` |
| `n19-trace-return` | `(TRACE NOSUCHFN)` at top level and inside a `PROG` leaves the caller alone; tracing a defined function still works | `--- LISPX drop-thru` and a break; the caller's `PROG` returns `NIL` early |
| `n20-subset` | `SUBSET` returns the elements the predicate accepts, in order, and steps `L` forward with `F2` | `(T T)` for `(GREATERP X 2)`; `(2 4)` for a `CDDR` step |
| `n21-ifdo-arith` | `ITP` groups `- / \` left to right, `^` is right-associative and binds tighter than unary minus and juxtaposition; `EXPT`; `DO ... RET LIST` in order | `10 - 3 - 2` = 9, `2 * 3 / 6` = 0, `Undefined function ^`, `(3 2 1)` |
| `n22-prolog2-vars` | a user variable `?V` works; `LISP`/`IS` forms see the caller's `D` and a local of the function that called `PQ`, not the solver's locals | `(?V 5) = (5)`, `?W = ?W`, `NO` for `(LISP (EQUAL D 10))` |
| `n23-func1-reload` | `(LOAD "func1.lisp")` in a running image keeps `DEBUG2`'s `PUTD`, files new functions under `FUNC1` and leaves `CURFNS` alone | `(AFTER FUNC1 CURFNS NIL)`; `UNBREAK` restores the old `FOO` |
| `n24-reset-cleanup` | a `(RESET)` inside `MAKEFILE`, `READFILE`, a nested `LOAD` and 95 `LOAD`s: settings restored, `.tmp` gone, every unit closed | `(AFTER NIL 1000000 10000 T)`, `rs.lisp.tmp` left, `CAN NOT OPEN` |
| `n24-lispx-vars` | a top-level `E` and a function reading it free keep their value across a reset (`LISPX` binds nothing) | `(AFTER NIL NIL)` |
| `n25-empty-or` | `(OR)` is `NIL`, at top level, through `EVAL` and in a function body; `AND`/`OR` otherwise unchanged | `Illegal argument (fsubr)  OR - NIL` |
| `n26-rewind-reserved` | `(REWIND 4/5/6)` are refused, standard input is read once, and a user-opened unit still rewinds | the session replayed thousands of times until the timeout |
| `n27-longline-concat` | `CONCAT`, `PACK`, `UNPACK` and `NCHARS` of a list in the middle of a 100-character pending line leave the line intact | 78 `A`s, then blanks or the packed `B`s |
| `n28-float-warning` | filling float space under `(ERRORSET '(PLUS 0.5 N) T)`: the warning says `Bignum/atom space almost exhausted` and that `ERRORSET` catches it | `Argument not an array`, then `(SETQ BROKEN)` in the caller |
| `n29-close-outunit` | after `(OUTUNIT 12)`, `(XCALL 2 12)` puts the pending partial line in the file and later values on the terminal | `(VISIBLE 1)` never printed |
| `n30-chtab-substring` | `CHTAB` reads and sets the substring's own first character; `CHTAB`/`STRALLOC` refuse an empty string and an array | `(A 10 2 10 10)`; `(C 10 ("   ") ("   "))` |
| `n31-history-read` | with `(HIST ON)`, a program's `(READ)` and a `LOAD`ed file's forms are not history; `(REDO 99)`/`(HFIX 7)` say `(INVALID PARAMETER)` | `(SOME DATA)` and `STOP` listed by `??`; `Undefined function INVALID` |
| `n32-hist-reset` | after four entries, `(HIST RESET 2)` keeps the last two and `(HIST RESET 0)` empties the history, which then records afresh | `(K2 ('A2 'A3 'A4))`, `(K0 (('A4) 'A4))` |
| `n33-in-alias` | `UNTRACE`/`TRACE` again, `UNADVISE`/`READVISE`, `UNBREAK`/`REBREAK` and `UNBREAK` of an advised `(F IN G)` all reach `G`'s calls | `(T1 T ...)`; `READVISE`/`REBREAK` leave `G` calling plain `F` |
| `n34-advise-break` | `BREAK` then `ADVISE` (or `TRACE`) leaves the function broken; `UNBREAK` then keeps the advice and `UNADVISE` restores the definition | `(B1 PROG NIL)`, `(B3 PROG)` |
| `n35-free-vars` | predicates for `EVERY`, `SOME`, `NOTANY`, `NOTEVERY`, `DSORT` and `MERGE` see the caller's global `X`/`A`/`B` and a calling function's locals | `LESSP - (1 2 3)` |
| `n36-editor-doc` | `(XTR (PRINT L))`, `(XTR PRINT)`, `(XTR 3 2)`, `(XTR F PRINT)` extract; a failing command list ends the edit unchanged without reading input; `-4` on three elements says `LIST EMPTY` | `ILLEGAL COMMAND` repeated until `EOF read from standard input` |
| `n37-match-empty` | trailing min-0 `?` and `??` segments (one or two) match nothing and set their variable to `NIL`; min-1 still needs an element | `NIL` and `Unbound variable V` |
| `n38-history-reload` | after `MAKEFILE` and `LOAD` of `HISTORY` with history on, later entries are recorded and the `TCONC` tail is shared | `(H ('OLD1 (MAKEFILE ...)) NIL)` |
| `n39-config-reason` | `-c200000 -a5000` exits 1 naming the `-p >= -a + 100` rule, `-s100 -a50` names both rules, the usage text no longer says "no space", and `-p6000` runs | the bare `Invalid memory configuration (...)` line |
| `n40-printfail-msg` | an array in `MAKEFILE` and `(PRIN0 array)` with `SYSFLAG 6` off say `Cannot print for read-back` (`ERRORN` 42) and leak no `(RPAQQ ABV ` to the terminal | `Illegal argument (subr3)`, `(RPAQQ ABV )PRIN0 - #818` |
| `n41-escape-eol` | `AB%` at a line end followed by `CD` reads as `ABCD` (4 characters); escaped blanks, strings across lines and a `(` starting the next line are unchanged | `(A AB X)`, `(F 2)` |
| `n42-load-package` | `LOAD` of a library while `MYPKG` is current says `CURRENT PACKAGE NOW QUOTE - WAS MYPKG` (once), and still makes it current | no notice at all |
| `n43-compile-quote` | after `COMPILE`, `'(IF A THEN B)` in the function is still that list; the `IF` in code and in a quoted `LAMBDA` became `COND` | `'(COND (A B))` |
| `n43-makefile-unbound` | `MAKEFILE` of a package with an unbound variable writes no `RPAQQ` for it and warns; `X` and `V` get their own values | `(RPAQQ ZZB NIL)`, no warning |
| `n43-open-args` | `(OPEN 'FOO 'I 20)` and `(CLOSE 'FOO)` -- the documented forms -- are illegal-argument errors (`ERRORN` 10 and 7); a missing `OLD` file still gives `NIL` | both quietly `NIL` |
| `n43-help-units` | a bad `DEFINE` in a loaded file: `HELP` reads `(SETQ TYPED 2)` and `OK` from the terminal, then the file's next form runs (`(R 1 2)`) | `HELP` reads the file, then prompts `:` forever |
| `n43-printa-array` | `PRINTA`'s output, fed to a fresh interpreter, rebuilds a `(5 2 1)` array with its integer, real and pointer elements | no `ARRAY` call; reloading stops at `AR` unbound |
| `n44-rplstring-overflow` | `(RPLSTRING "abc" 3.0E9 "x")` and a start of 4 return `"abc"`; starts 1 and 3 replace as before; no UBSan report | under UBSan, `signed integer overflow` in `RPLSTRING` (same values otherwise) |
| `n45-substring-name` | `OPEN0`, `XCALL 4` and `XCALL 5` take `(SUBSTRING "xsub45.txt" 2)` as a file name: the file is written, renamed and deleted | `(U NIL)`: every one refused |
| `n45-rollout-input` | `ROLLOUT` to a unit opened for input is error 7 and leaves the file alone; to an output unit it still writes a loadable image; `SYSOUT "/dev/full"` fails (where `/dev/full` exists) | `ROLLOUT` returns 20 having written nothing; `/dev/full SAVED` |
| `n45-float-range` | `(FIX 3.0E9)` is `3.E9`; `(IQUOREM 3.0E9 7)` is `(428571428 . 4)`; `(SETI AR 1 3.0E9)` is error 9 and stores nothing; no UBSan report | `2.1474836E9`, `(306783378 . 1)`, `SETI` stores 2147483647 |
| `n45-iotab-sysflag` | `(IOTAB 8 78.9)` is an error and leaves 78; `77.0` is taken; `PRINTLEVEL` takes `2.E9` back; `(SYSFLAG 6 'READ)` is an error | `(IOTAB 8 78.9)` accepted as 78; `SYSFLAG 6` set to `READ` |
| `n46-readvise-stale` | after `UNTRACE`/`TRACE` then `UNADVISE`/`READVISE`, `F1` is traced once and holds 3 pieces of advice; replaced advice is not replayed; two pieces given together both come back | trace printed twice, `(N 6)`, `ADV-A` replayed |
| `usage-image-required` | `lispf4 -h` shows `FILE.IMG` without brackets, with a separate `-x` form; no image and no `-x` exits non-zero saying an image is required | the usage line `[-h] [-ZN]... [-x] [FILE.IMG]`, which showed the image as optional |
| `p1-read-gc` | a 1500-float list read from a file after 2400 garbage floats is 1500 long and ends in `6500.5`; 600 forms of 20 new atoms, and of 20 new strings, at `-c20000 -a1100 -p2500` all come back 20 long | the float list was 588 long (`LOAD` still said `LOADED`); every atom collection inside a form cut the list being read |
| `p19-longtoken` | on one line: a 300- and a 700-character string read back whole, a 160-character atom is an atom, a 161- and a 3000-character one come back as strings of that length, a `%`-continued 210-character token likewise; the session and the exit banner survive | SIGSEGV on the 3000-character atom; the 300-character string mangled and followed by `Unbound variable`; under UBSan `index 160 out of bounds` at `shift_` |
| `p3-funarg-apply` | a `FUNARG` block applied with `APPLY`, `APPLY*`, `MAPCAR` and through a function cell gets its arguments as given (`(A . 7)`, `((CAR (QUOTE (Q))) . 7)`); called directly it still evaluates them once; a counter closure counts 1, 2 | `Unbound variable A` -- the arguments were evaluated a second time |
| `p4-iquorem-gc` | `(IQUOREM 1.0E19 3.0E9)` made with 0 to 24 garbage floats short of a float collection, then looked at again after float space has refilled, is still `(3.3333332E9 . 2.5064479E9)` | at offset 13 the quotient had become `1.5` |
| `p21-pp-number` | `(PP BAR)` where `BAR` calls `FOO` and `FOOF`, whose definitions are `5` and `2.5`, in forms too long for one line: printed in full, session survives | SIGSEGV (rc 139) in `prin1_`, also in the shipped build |
| `p5-sysout-in-load` | an image saved by `SYSOUT` from inside a `LOAD`ed file, a `READFILE`d file and a `MAKEFILE` `E` command starts with an empty `*RESETLST` and no `ABANDONED` line, and leaves a `mk.lisp.tmp` in the directory alone; the saving session carries on with its own cleanup intact | `so.lisp - ABANDONED` at every start of the image; the `MAKEFILE` one deleted `mk.lisp.tmp` |
| `p2-concat-gc` | `(CONCAT (MK 60))` 600 times, `UNPACK` and `PACK` of a 280-character string 600 times and `(CONCAT S3 S3)` 3000 times all equal the first result, with atom collections in between and no error; filling print-name space with kept results is still an error `ERRORSET` catches, and `CONCAT` works again afterwards | the 18th `CONCAT` returned 13510 characters for 831 and `Bignum/atom space almost exhausted` (`Atom space empty` in the shipped build) |
| `p20-dotquote` | `(CONS (QUOTE (QUOTE A)) (QUOTE B))` prints `('A . B)`; a tail after one or two quoted elements, a string tail and the `---` mark carry no quote; quoted elements still do | `('A . 'B)`, `(A ''B . ''7)`, `('A 'B '---)` |
| `p22-floatimg-small-a` | an image with 4000 live floats saved at `-a6000 -p20000` reloads intact at `-a6000`, `-a5000` and with a bigger `-c`/`-p`, and is refused (non-zero exit, nothing loaded) at `-a1500`, `-a3000` and `-a4000` | at `-a1500` it loaded with bignums = `-2504` and `(CAR FL)` a piece of a function body |
| `p24-long-fraction` | pi to 50 places reads as `3.1415927`; 40-, 43- and 46-digit fractions keep their value; `2.` + 320 nines is `3.`; 44 leading zeros then `1E46` is `10.` | `3.`, `1.`, `0.`, `-2.`, `3.4028235E38` -- the fraction divided away |
| `p26-quote-paren` | `(A ')` reads as `(A 'NIL)` and the list closes, nested and inside `[ ]` too; `(A '])`, `'B` and `'(B)` as before; the forms after it are evaluated | the list never closed: every following form was swallowed and the session ended at `EOF read from standard input` |
| `p11-mapcar-nonlist` | `MAPCAR`/`MAPLIST` of an atom, a number, a string or `NIL` is `NIL`; of `(1 2 . 3)` is a proper two-element list; ordinary and stepped calls, `MAP` and `MAPC` unchanged | `FOO`, `5`, `"abc"`, `(2 3 . 3)` -- the argument or its tail came back as the value |
| `p9-read-exhaust` | a 4000-float list typed at the top level is `Bignum space empty. 0 returned` / `READ - NIL`; in a `LOAD`ed file the same message precedes `ABANDONED`; `LOAD` of a file ending inside a form says `End of file inside a form`; the session carries on each time | `Bignum/atom space almost exhausted` blaming `SETQ - (AND (LISTP X) ...` (a line of `LISPX`); `LOAD` printed only `ABANDONED` in both file cases |
| `p23-makefile-full` | under a 4-block file-size limit `MAKEFILE` says `CAN NOT WRITE` and `ABANDONED`, the previous `ed.lisp` is byte-for-byte intact and no `.tmp` is left; closing a unit on `/dev/full` answers `NIL`, a good one its unit | `MAKEFILE EDIT COMPLETE.` with `ed.lisp` replaced by a 2048-byte fragment |
| `p6-trace-builtins` | `(TRACE CONS)` and one `CONS` print one entry and one exit line; a function stays traced after an error inside a traced call; `(TRACE CAR)`, `CDR` and `LIST` end with the right value in under 20 KB | `Parameter stack owerflow` and a reset for `CONS`; 303 KB and 135 KB for `CAR` and `CDR` |
| `p8-return-through` | a `RETURN` inside `NLSETQ`, `ERSETQ`, or the function given to `SOME`, `EVERY`, `SUBSET`, `MAPCONC`, `MAP2C`, `MAP2CAR` leaves the calling function's `PROG` (`EARLY`, `FOUND3`, `OUT`); ordinary values of all of them, nested `NLSETQ` and caught errors unchanged | `CONTINUED` / `LATE` -- the `RETURN` left only the wrapper's own `PROG` |
| `p7-break-locals` | a broken `(F COM AL)` called with 1 and 2: `COM` typed at the break is `1`, `OK` returns `(1 2)`; a broken function reading globals `COM`/`AL` sees them, and `(SETQ AL ...)` at the break sets the global; `EVAL`, `!VALUE`, `BT`, `RETURN` as before | `COM` typed gave `COM`, `OK` returned `(OK 25)` -- the break loop's own command and environment |
| `p10-concat-layout` | `NCHARS`, `CONCAT`, `PACK` and `UNPACK` of a 20-atom list give the same 107 characters at right margins 78 and 40, with one blank between elements; nested and dotted lists at margin 30 likewise | 114 characters at one margin and 111 at another, with `XI        OMICRON` inside the string |
| `p12-editf-save` | `(EDITF F (3 Y) SAVE)` then `(EDITF F (3 Z) SAVE)`: `F` is still `(LAMBDA (X) X)` and the saved edit is `(LAMBDA (X) Z)`; `OK` then installs the edit and clears the save | the second `SAVE` installed `(LAMBDA (X) Y)`, an edit never accepted |
| `p13-editor-checks` | `(R NIL T)` and `(R (B C) Z)` replace elements only; `LO`/`BO`/`RO`/`RI` on an atom element are `ILLEGAL COMMAND` and leave the atom's property list alone, on a list element work as before; `(BI 3 2)` is illegal, `(BI 2 5)` is `LIST EMPTY`; `NX` past the last element is `LIST EMPTY` | `(A T B (C T . T) . T)`, `(A . Z)`; `ZIP`'s property list became `(COLOR RED B C B C)`; `(BI 3 2)` deleted `C`; `(BI 2 5)` broke in `RPLACD` |
| `p14-editor-e` | the editor's `E (PRINT (LIST X L S))` shows the user's globals, and inside a function its parameters; `E (SETQ L ...)` sets the user's `L` and `E (SETQ CL 5)` a global, not the editor's cursor; the same through `EDITF` | `(E E (A B))` -- the editor's own `X`, `L` and `S` |
| `p15-in-redefine` | after `G` is redefined, `(TRACE (F IN G))` traces both calls in the new `G`, `UNTRACE` restores it, and a `(BREAK (F IN G))` dropped by a redefinition leaves `BROKENFNS` empty | `(TRACE (F IN G))` answered `(NIL)` and traced nothing; `BROKENFNS` kept `F-IN-G` |
| `p16-do-labels` | in a `DO` body `(GO LBL)` to a label skips forward, a label can end the body, labels work with `RET LIST`; `WHILE`, `UNTIL`, `RET LAST`, `RET expr`, `(GO AFTER)`, `(GO END)` and `RETURN` as before | `Undefined label GO - LBL`, `Unbound variable NXT` |
| `p17-prolog-query-cut` | `(PQ (P ?X) ! (P ?Y))` gives the three solutions with `?X = 1`; a cut at the end gives one, at the start all three; a cut inside a clause still works and the next query is unaffected | `NO` for every query containing `!` |
| `p25-image-area` | fourteen single-byte changes to `basic.img` -- three header words (a sign bit, the saved `NUMADD`) and eleven in the register area (a register, system atoms, `IOBUFF`, units, margins, a flag) -- each either load harmlessly or end with a non-zero exit, no signal, no hang, no sanitizer report | SIGSEGV at byte 1893; hangs and wild reads at the others |
| `p28-tiny-margin` | printing a nested list, a pretty-printed `PROG` and a `CONCAT` at right margins 1 to 5 exits 0, and the next form is read correctly; no sanitizer report | under UBSan `index -3 out of bounds for type 'integer [160]'` in `prin1_` at margins 1 and 3 (silent in the release build: the write lands in `RDBUFF`) |
| `p27-gbc-blank-line` | 3000 lines printed to a file selected with `OUTUNIT`, with cell collections on the way (`-c20000`): the file has exactly 3000 lines and none is blank | 3061 lines -- one empty line per collection |
| `p18-lisp-items` | `MAKEFILE` of a package listing an undefined function warns `IS UNDEFINED - NOT WRITTEN`, completes, and writes no `(NOSUCHFN NIL)`; `(NOT NIL)` is `T`; `HFIX` on an atom entry says `(NOT EDITABLE)` and the history gains no `NIL` | the file defined `NOSUCHFN` as `NIL`; `Undefined function NOT`; a `NIL` history entry |
| `p18-builtin-items` | `(ARRAY 5)` and `(ARRAY 5 2)` have sizes `(5 0 0)` and `(5 2 0)`; `(IOTAB 5 5)`, `(IOTAB 1 6)` and either with unit 4 are errors, and the proper units still select | `Illegal argument ARRAY - NIL`; `(IOTAB 5 5)` accepted and output lost |

## U-series cases (Interlisp-manual conformance, 2026-12-04)

These cover the 32 Priority 1 items of `.blake/UnmatchedFunctionality.md` -- places where
LISPF4 had a function the Interlisp manual describes and gave a wrong value, damaged a
structure or ignored a form. Each case fails on the pre-fix build. `u1`-`u6` need the old
*image* as well as the old interpreter (most of the fixes are in the `.lisp` layer), and
`u7` needs the old `ifdo.lisp`, which it copies from `$ROOT`.

| Case | Asserts | Before the fix |
|---|---|---|
| `u1-editor` | `MBD` on a tail wraps the tail's first element; `(MBD SETQ X)` without `*` is `(MBD (SETQ X *))`; `(:)` deletes a last element, and the current expression is then the tail before it; `(RI n m)` with m < 1, `(n THRU m)`, `(n TO m)` and `(BI n atom)` are `ILLEGAL COMMAND`; `(XTR atom)` extracts the atom, and a search that leaves the current expression is `NOT FOUND` | a circular structure; `(T SETQ X)`; `ILLEGAL COMMAND`; shared or circular cells; `(T TO 3 3)`; `(PROG NIL (Y) ...)`, `(PROG NIL (RETURN Z) (RETURN Z))` |
| `u2-lists-arith` | `RPTQ` runs all its forms and `RPTN` counts down in `RPT` and `RPTQ`; a `RETURN` or `GO` in the repeated form still reaches the caller's `PROG`; `DEFINEQ` takes `(name args . body)` and returns the names; `SUBST` leaves tails alone unless `old` is a non-NIL atom, and copies `new`; `ASSOC`/`SASSOC` answer NIL for a dotted end; `REMPROP` removes every occurrence; `LISTPUT`/`LISTPUT1` on a non-list are an argument error; `(ATTACH x NIL)` is `(x)`, `(RPLACD NIL NIL)` is allowed, `ATTACH` on an atom is an error; `REMAINDER` of floats; `RPLSTRING` converts, takes a negative start and refuses what does not fit | `11` and 1; `Unbound variable RPTN`; `Undefined function APPLY - (X Y)`; `(A D . A)`; `B`; `(B 2 A 3)`; `Undefined function APPLY - "LST is not a list."`; a corrupted atom; `0.`; `"AXYDLO"` |
| `u3-error-return` | `RETURN x` in the break after a SUBR argument error gives `x` as that call's value -- `(LIST 5 (CAR 5))` / `RETURN 7` is `(5 7)` -- from `EVAL`, from `APPLY`/`MAPCAR`, and twice in one form; `ERRORSET`/`NLSETQ` and `!` unchanged; `(RETURN 5)` at top level, and from a function with no `PROG` above it, is `RETURN outside PROG`, and the session goes on. The last lines pin what is *not* changed: a `RETURN` in a function called from a `PROG` still leaves that `PROG` | the same error again and a second break; `--- LISPX drop-thru` |
| `u4-break-trace` | `(BREAK FOO (FIE (GREATERP N 5) (GO)))` breaks `FIE` only when N > 5; `(BREAK 'FOO)`; `BREAK0` on a broken function replaces the condition, and `REBREAK` brings the new one back; `BREAK0` over a list and over `((f1 f2) IN (g1 g2))`; `(TRACE (G Y))`, `(TRACE (G))`, `(TRACE (G (PLUS X Y) X))`; `(REDO 1)` in a break runs the event | `(FOO NIL)` and no break; `(NIL)`; the old condition; `NIL`; `(NIL)` and no trace; the form printed twice and not run |
| `u5-advise` | `AROUND` advice wraps the body and nests; `FIRST`/`TOP` put advice first, also after `READVISE`; a `RETURN` in BEFORE advice still runs the AFTER advice, which can change `!VALUE`; `ADVISE` over a list of functions; `(ADVISE 'FOO 'BEFORE '(...))` with quoted arguments; an undefined function is an error; `QUOTE` is not advised by accident | `Unbound variable *`; `ONE` before `ZERO`; `BYPASS` with nothing printed; `NIL` and nothing advised |
| `u6-file-package` | `(MAKEFILE 'FOO)` and `(SYSOUT)` with no file name say so, answer NIL and leave no `NIL.tmp` or `NIL`; `(VARS (var form))`, `PROPS`, `ADDVARS`, `COMS` and `(* text)` are written and load back; `(PROP p a1 a2)` warns about an atom without the property and does not give it one; `(PRETTYPRINT '(* FL) T)` at top level; `FILECREATED` with a NIL `PRETTYHEADER` prints nothing | `CAN NOT RENAME NIL.tmp TO NIL`; a file called `NIL`; `BAD PRETTYCOM` and `COMPLETE`; `G2` got `(COLOR NIL)`; `Unbound variable AL` and a reset; `NIL4-DEC-78` |
| `u7-if-keywords` | `(IF ZEROP N THEN 1 ELSE 2)` is 2 for N = 5; a clause with no `THEN` returns its predicate; a trailing `ELSEIF x`; an empty `ELSE`; the README forms unchanged; a second `THEN` is an error; `COMPILE` of such an `IF` | 1, 3, 5 and 1 -- tokens silently dropped |

`u8`-`u12` cover the Priority 2 items of the same report that could be given the manual's
behaviour without taking LISPF4's own away (the report lists which, and which were left):

| Case | Asserts |
|---|---|
| `u8-functions` | `APPEND`/`NCONC` with any number of arguments; `ARG`/`SETARG`; `EVERY`/`SOME` pass the tail and stop at a non-list; `SUBSTRING` of an atom, list or number; `ERRORMESS '(n x)`; `PRINTLEVEL` with two arguments or a dotted pair |
| `u9-editor2` | `F` with `&` and `--`; `NIL` as a no-op; `^`; `MARK`, `_`, `__`, `\`, `\P`; negative positions in `BI`/`LO`/`RI`; `(R x y)` with nothing to replace is `NOT FOUND` and copies `y`; a command list is copied; `(S var . loc)`; `EDITF` on a SUBR |
| `u10-debug-history` | `UNBREAK` removes a trace; `(UNBREAK T)`, `(REBREAK T)`, `(UNADVISE T)`, `(READVISE T)`; `(LISPX form)`; `(REDO -2)`, `(REDO 'TIMES)`, bare `REDO` and `??`; a list typed in a break is recorded; `HELP` is a break (`RETURN x` works) |
| `u11-clock-time` | `(CLOCK n)` in milliseconds for n = 0-3 and NIL otherwise, `(CLOCK)` and `(TIME)` unchanged, `(TIME form n)` runs the form n times, prints the time and returns its value. Shell case: the figures vary from run to run |
| `u12-files-by-name` | the file argument of `PRIN1`/`PRIN2`/`PRINT`/`TERPRI`/`SPACES`/`READ`/`RATOM`; a line sent to `T` from inside a redirected section reaches the terminal and leaves the file's own unfinished line whole; `INFILE`/`OUTFILE`/`INPUT`/`OUTPUT`/`CLOSEF`/`CLOSEALL`/`OPENP`/`RENAMEFILE`/`DELFILE`; `PRETTYPRINT` and `PP`; `MAKEFILE` from a `fileCOMS` command list; `DECLARE`, `DECLARE:`, `PRETTYCOMPRINT`, and a file in the manual's layout loading |

`u13-ilisp-a1` covers `ilisp.lisp` -- the "A1" group of
`.blake/MissingFunctionality.md` -- with the manual's own examples: the `IPLUS` family and
`EQP`; `FNTYP`/`ARGTYPE`/`NARGS`/`ARGLIST`/`EXPRP`/`SUBRP` on exprs, fexprs, spread and
nospread, SUBRs and FSUBRs; `MOVD`; `SORT`; `LDIFF`; `MKLIST`; the four-deep `C....R`;
`STRPOS` with `start`, `skip`, `anchor` and `tail`; `TAB`; `LINELENGTH`;
`RESETVAR`/`RESETFORM`/`RESETLST`/`RESETSAVE` restoring on a normal exit and on an error;
`ERROR` (message formats, silent under `NLSETQ`, a break otherwise, `RETURN` from it) and
`ERROR!`. Its expected output is in the script.

Putting `ilisp.lisp` in the image made it larger than three cases assumed, and they were
loosened: `e17-listspace`, `i3-exhaust`, `unpack-gc`, `p1-read-gc`, `p27-gbc-blank-line`,
`b8-truncimg` and `rollin-reject` run with `-c40000` (first `-c20000`, then `-c30000`);
`n5-printfail-nchars` accepts a 4-digit atom index; `i6-corruptimg` sweeps bytes 6000-16000
for the print-name table instead of aiming at byte 7850. The last could not be re-checked
against the binary that had the original crash.

`u14-edge-cases` covers the Priority 3 items that were fixed (the report's table says
which): `APPEND` of one dotted list, `NTH` past a dotted end, `LISTPUT1`'s value, the
argument errors of `PUTASSOC`/`GETTOPVAL`/`SETTOPVAL`/`GETPROPLIST`/`SETPROPLIST`/`PUTD`,
`MERGE` with T, `SAVEDEF`/`UNSAVEDEF` values, `EXPT` with a fractional exponent, the error
labels of `MINUS`/`ABS`/`FIX`/`REMAINDER`, `SPACES`, `PRINTDEF` with a left margin,
`DFNFLG`, `XTR` leaving the extracted list current, `(n e)` past the end, `EDITP`'s value,
`(E x T)`, `MBD` copying, the failure values of `BREAK`/`UNBREAK`/`REBREAK`/`TRACE`,
`BRKCOMS` values not printed, `UB`, and `DEFINE` unbreaking. `u6` gained `(LOAD file 'PROP)`
and `u7` the two `DO FOR` points. `p21-pp-number` plants its numeric "definition" with
`PUTPROP` now that `PUTD` refuses one; `u2`, `u4`, `u5` and `f1-substring` changed lines.

`u15-ilisp-b` covers the group B functions added to `ilisp.lisp`: the list and definition
helpers (`COUNT`, `LDIFFERENCE`, `EQMEMB`, `PUTDQ?`, `MOVD?`, `RESETVARS`, `DSUBLIS`, the
`F` aliases, `ERRORX`), floating and bitwise arithmetic, the mathematical functions and
their domain errors, `RAND`/`RANDSET` (a fixed seed gives a fixed sequence), and the
character functions (`CHCON`, `CHARACTER`, `PACKC`, `L-CASE`, `U-CASE`). With it `n1` and
`n4` were re-tuned again and `p1-read-gc` went from `-a1100 -p2500` to `-a1300 -p2700`.

`u16-io-files` covers `INFILEP`, `WRITEFILE`, `LOADFNS`/`LOADVARS`/`LOADFROM`/`LOAD?`,
`ENDFILE`, `OPENFILE`, `POSITION`, `PRINTNUM`, `PEEKC`, `READLINE`, `WHEREIS` and the
separator/break-set functions; it writes `w.tmp` and `e.tmp` in the work directory.
`u17-history-apply` covers the `fn(args)` top-level format, `LISPXMACROS`, `IT`,
`VALUEOF`, `USE`, line-typed `REDO`, and the `ARGS` and `BREAKMACROS` break commands.
`u18-for-records` covers `FOR`/`WHILE`, `PUSH`/`POP`/`ADD` and records. `n1`, `n4` and
`p1-read-gc` (`-a1500 -p2900`) moved once more.

`u19-editor3` covers the editor commands of groups A4 and B6: `BK`, `DELETE`, `UNDO`,
`!UNDO`, `BF`, the location commands (`INSERT`, `REPLACE`, `CHANGE`, `DELETE`, `MOVE`,
`EXTRACT`, `EMBED`, `LC`), `I`, `COMS`, `LP`, `ORR`, `IF`, `M`, `NTH`, `SW`, `(P n)`,
`(_ pat)`, `$` patterns, the `F` variants and print-order search, `!NX`, `TTY:`, `(A e)`
after the last element, and `EDITV`/`EDITE`/`EDITFNS`/`EDIT4E`/`EDITFINDP`/`ESUBST`.

`u21-undo` covers `UNDO` (bare, by number, by pattern, `UNDO UNDO`), the `/` functions
through typed input, `UNDONLSETQ`, `RESETUNDO`, `#UNDOSAVES`, `NEW/FN` and `LISPX/`, and
that nothing is saved with history off. `p1-read-gc`'s float half now runs at `-p5200`.

The compiled-in default sizes were doubled on 2026-12-04. A case that depends on how much
room there is pins the old sizes (`-c100000 -a3000 -s1500 -p5000`): on its command line
if it is a `.sh` case, or in a `NAME.opts` file if it is a `.lsp` case (`e11-compare`,
`i5-copyoflo`). `run-tests.sh` passes the contents of `NAME.opts` to the interpreter.

With them, `p13-editor-checks` gained a `NOT FOUND` (an `R` that replaces nothing), `u1`
and `u4` changed a line each (`(RI 2 -1)` is now a position from the end; `BROKENFNS` is
kept most-recent-first), and `f1-substring` -- a cascade of errors raised while printing a
forged substring -- reports the same errors under different labels, because the label is
whatever form `EVAL` reaches next and `PRINT`/`PRIN1` are a line longer.

Three existing cases changed with the Priority 1 fixes, and two were re-tuned:

- `e6-assoc`: `(ASSOC 'A (CONS 1 2))` is now NIL, not the tail `2`.
- `n44-rplstring-overflow`: a start past the end and a replacement that does not fit are
  errors now; the float start that N44 is about still goes to the SUBR unchanged.
- `n6-makefile-ecom`: a bad file command abandons the `MAKEFILE`, so it has a run of its own.
- `i5-copyoflo`, `j2-eqcycle`, `m5-alias`: `DEFINEQ` prints the names it defined.
- `p7-break-locals`: the backtrace shows one more `*FORM *PROG`, the one `LISPX` now gives
  each top-level form so that a stray `RETURN` cannot end the top level.
- `n1-array-gc`, `n4-prin1-ip`: their filler-string sizes are tuned to the free print-name
  space in `basic.img`, and the new functions (Priority 1 and 2 together) use 616 characters
  of it, 1236 with `ilisp.lisp` and the Priority 3 fixes. Both sizes went down by 1236 (9432 to 8196, 13259 to 12023). **Any change that adds names or strings to the image
  moves these two**: measure the shift (largest `P` for which `n1`'s `MK` still answers
  `(1000 0 0)`, before and after) and subtract it. A `(-*- comment)` in an image-loaded
  `.lisp` file costs an atom per new word, which is why the new code carries none.

## Variance cases

`v-standard` covers the five conformance fixes from `Variance.md` (`LAST`, `TAILP`, `RPT`/
`RPTQ`, `KWOTE`, `NTHCHAR`) together with their callers (`TCONC`, `LCONC`) and a few
manual-derived examples (`SUBPAIR`, `LSUBST`, `NTH` at 0, negative `SUBSTRING`). It fails on
the shipped pre-fix binary.

The editor is *not* covered by an automated case even though `TAILP` drives its `UP`/`NX`
navigation — driving `EDITF` needs an interactive command stream. It was checked by hand
against a captured baseline; redo that if `TAILP` is ever touched again.

## Adding a case

1. Write `cases/NAME.lsp`; keep every line under 150 characters (the reader's right margin
   truncates beyond that and silently splits tokens).
2. Run `./tests/run-tests.sh NAME`, then look at `tests/.work/NAME.out`.
3. Write `cases/NAME.exp` with the output the *fixed* interpreter should produce.
4. If it reproduces a known bug, add `cases/NAME.bug` naming it.
