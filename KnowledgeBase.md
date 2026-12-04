# LISPF4 Knowledge Base

## Overview

LISPF4 is an InterLisp interpreter originally written in FORTRAN IV by Mats Nordstrom at Uppsala University, Sweden, in the early 1980s.  It was subsequently converted to C by Blake McBride using the F2C (FORTRAN-to-C) converter, then hand-modified to remove F2C library dependencies and add dynamic memory allocation.

### Contributors (original FORTRAN)

- **Dr. Mats Nordstrom** - primary author
- **Hans Eriksson, Kristina Johansson** - updates
- **Dr. Tore Risch** - updates (marked "TR" in source)
- **Mats Carlsson** - reader, printer, arrays, floating-point numbers
- **Jaan Koort** - stack-variant of the interpreter

### Conversion to C (Blake McBride)

1. Converted FORTRAN to C via F2C
2. Replaced FORTRAN I/O with custom C routines (auxillary.c)
3. Enabled command-line arguments to control startup options
4. Changed from static COMMON block arrays to dynamic allocation (calloc)
5. Made the code more portable across 32/64-bit platforms

### Bug-fix pass (2026-08-03)

See `Bugs-01.md` and `Plan1.md`. The most important structural correction: the original
FORTRAN declared `JPNAME` as `INTEGER*2` inside `ARRUTL` and `GARB` but as `INTEGER` in
`ROLLIN`/`ROLLOUT`, while `JBYTES = 4`. F2C reproduced that inconsistency, which silently
truncated array pointer slots and the bignum GC's forwarding pointers to 16 bits. `jpname`
is now `(integer *)` everywhere. Likewise the `SPECAT` statement function's `INTEGER*2`
argument became a narrowing cast that misclassified ordinary values as strings/arrays; the
comparison is now done at full width. **Do not reintroduce `shortint` in these paths.**

### GC/printer collision (2026-08-04)

`garb_()` printed its message through `b_1.prbuff` and assigned `b_1.prtpos`, the same
buffer and cursor `UNPACK` uses while consing. A collection landing inside `UNPACK` made
it return wrong characters, which silently misclassified atoms for any caller of
`NTHCHAR`. Fixed by saving and restoring the printer state across `garb_()`. See
**Garbage Collection** below for the details and the constraint it imposes.

### Second bug-fix pass (2026-08-27)

See `Bugs-01.md`, findings D1-D20. The themes worth carrying forward:

- **`PACK`/`UNPACK` no longer go through the line buffer.** Both used to print their
  argument into `PRBUFF` with `nchars_()` and read the characters back out. `PRBUFF` is a
  *line* buffer: `prin1_` calls `terpri_()` as soon as `PRTPOS` passes `MARG`, which
  flushes and clears it, so everything past the print margin was silently dropped -- an
  80-character string unpacked to two characters. They now collect the text in a print
  name the way `CONCAT` does (`IFLG2 = T` makes `terpri_` append each flushed line to
  `PNAME`) and walk that instead. `UNPACK`, and therefore `NTHCHAR`, has no length limit
  at all now; it re-reads the print-name bounds with `getpn_` on every character, because
  the `cons_`/`matom_` in its own loop can collect and move them. `PACK` still hands the
  text to `iread_` through `PRBUFF` so that digits become a number, but only up to
  `IOBUFF` (160) characters -- `ratom_` collects a literal atom in `ABUFF`, which is that
  size. Beyond it `PACK` returns the string it just built rather than a truncation.
- **The parameter stack is bounded everywhere it grows.** `TOPS_FULL()` in `lispf41.c`
  guards every loop that pushes one `JACK`/`JILL` slot per element of user data: SUBR
  argument spreading, LAMBDA binding, extra arguments, `FUNARG` rebuilding, `PROG`
  variables, and the `EVALA`/`APPLYA` a-lists. The EVAL-entry test at L1600 reserves
  `HILLW = HILL-150` slots *per call*, which says nothing about a single call with 3000
  arguments. Each guard discards the half-built frame (`tops = iprev`) before jumping to
  L25095, so `SYSERROR` has room to run and the user gets a recoverable error 15.
- **`EVALA`/`APPLYA` no longer hang.** Both branched back to the label they were already
  at when the stack ran low -- an original FORTRAN typo (`Lispf41.f:1310`) faithfully
  reproduced by F2C. The loop never reached EVAL, so the SIGINT poll never ran either.
- **Missing upper-bound tests.** Nine FSUBRs (`AND OR QUOTE SETQ SELECTQ GO GO* FUNCTION
  PROG`), the `PROG` variable list, the `EVALA`/`APPLYA` a-lists and `OBLIST` tested only
  `<= NATOM` or nothing at all, so a number -- which encodes as roughly `value + NUMADD`
  -- was dereferenced about a gigabyte past `CAR`. The house idiom is
  `if (x <= a_1.natom || x > a_1.nfreet)`; use it on every Lisp pointer before `CAR`/`CDR`.
- **`move_()` relocates arrays.** An array keeps its pointer part in `PNAME`, holding
  ordinary Lisp values. `garb_` STEP 6 always relocated them; `move_`, which does the
  equivalent job on `ROLLIN`, did not, so reloading an image under a different `-c`/`-a`
  silently corrupted every array pointer slot. `move_` now mirrors STEP 6.
- **Arithmetic no longer overflows silently.** `PLUS` and `TIMES` test before accumulating
  and fall into the existing floating path (L16044/L16084) instead of wrapping. `mkreal_`
  clamps a value that is not finite to +-`FLT_MAX`: `priflo_` cannot print an infinity
  (`fmod` of one is a NaN and every comparison against a NaN is false, so its L51 output
  loop never terminates), so `(TIMES 1.0E30 1.0E30)` used to hang the interpreter. That
  one was not in `Bugs-01.md`; it was found while checking the D9 guards.
- **Float zero.** `ZEROP` now looks at the value, not just the small-integer 0 encoding,
  and `priflo_` prints `0.` rather than `0` -- the decimal point is the only thing that
  tells a float from an integer on output, so `PRINT` followed by `READ` used to change
  the type. `ADD1`/`SUB1` accept floats through the same `gtreal_`/`IRFLAG` path
  `DIFFERENCE` uses; the rest of the SUBR11 group still wants an index and still refuses.
- **`OPENF` is implemented.** It was a permanent stub returning 0, so the documented
  `OPEN0` builtin could only ever answer NIL. It now opens the file on the first free
  logical unit at or above 10 and returns that unit.

### Third bug-fix pass (2026-08-27)

See `Bugs-02.md`, findings E1-E19. The themes worth carrying forward:

- **The house bounds test belongs one level in, too.** D4-D7 applied
  `if (x <= a_1.natom || x > a_1.nfreet)` to the values that reach a builtin *directly*.
  Seven more crashes (E4-E10, E13) were the same omission on values reached one level
  in: the element of a list, the tail of a dotted pair, the second half of a
  property-list entry, the argument list a LAMBDA is spread over. When you touch this
  code, check every `car[X - 1]` / `cdr[X - 1]` where `X` is *not* the value that was
  just tested. A useful sweep is every list-taking builtin against a list of numbers, a
  list of dotted pairs, and a list with a numeric tail -- the previous pass varied the
  arguments, which is why it missed these.
- **A property list is writable from Lisp.** `(RPLACD 'FOO 5)` is legal, so every walk
  of an atom's plist has to cope with a malformed one. `get_` now answers NIL for a
  malformed plist, the two hand-inlined copies of it in EAPPLY (`L1671`, `L1786`) fall
  back to `get_` rather than trusting the shape, and `PUT` refuses instead of storing
  through a value cell that is not a pair -- that store was an out-of-bounds write with a
  caller-chosen offset *and* a caller-chosen value (E2).
- **Every write into `PRBUFF` must be bounded.** `PRINAT`'s quote loop emitted one `'`
  per nested `(QUOTE x)` wrapper with no ceiling but the nesting depth of the datum,
  which runs straight off the end of the `/B/` block and through the `PNAME`/`PNP`/
  `HTAB`/`STACK` heap pointers (E1). It now wraps with `terpri_()` like the literal loop
  at `L300`. The `PROG`-label outdent in `LINEBREAK` is clamped at column 1 for the same
  reason (E14).
- **`ROLLIN` relocation is three regions, not two.** See the ROLLIN/ROLLOUT section
  below; this is E3, and it silently changed the value of saved data.
- **The ordering predicates compare integers as integers.** `GREATERP`, `LESSP` and
  `ALPHORDER` converted both operands to `real` -- a 24-bit mantissa -- while small
  integers run to 1073690323, so every pair differing below the 2**24 granule compared
  equal and `EQUAL`, which has always been exact, disagreed with them. They now take the
  integer path when `gtreal_` returns 0.0 for both operands, and promote the mixed case
  to `doublereal` (E11).
- **`EQUAL` notices A-stack overflow and polls the break flag.** `apush2_` signals
  overflow by leaving the marker 16 in the F-stack and restoring `JP`; `subpr_` and
  `prin1_` both test for it and `equal_` did not, so CAR-circular arguments span forever.
  There is still no cycle *detection*, but the work is bounded: a CDR-circular comparison
  does not grow the stack at all, so it ran forever until a per-call node budget was added
  (E12, then the seventh pass -- see below).
- **`GARB` jumps to the reset point instead of calling `LISPF4` again.** The old
  `CALL LISPF4(2)` never returns, so every list-space exhaustion left one
  `cons_ -> garb_ -> lispf4_` chain on the C stack for the rest of the session -- about
  1100 of them exhaust a 1 MB stack. `lispf4_` now arms a `setjmp` (`f4_reset` in
  `lispf4.h`) at entry and `garb_` `longjmp`s to it, falling back to `lspex_()` if
  `LISPF4` has not been entered yet, which it has not when `GARB` runs from `INIT2` (E17).
- **System generation fails loudly.** A CRLF `SYSATOMS` used to build a corrupt image in
  silence: `read1()` treated the CR as end-of-line and left the LF for the next
  `f4_start_read`, so the file read as alternating real and blank lines. `IREAD` skips
  blank lines so the atom groups still parsed, but `MESS`'s `RDA4` reads exactly `MAXMES`
  lines and took on the blanks, shifting every diagnostic the system prints. `read1()`
  now folds CRLF, and `INIT2` refuses a short file rather than reading the rest of the
  atom table off standard input (E15). A `.gitattributes` keeps the checkout LF.

### Fourth bug-fix pass (2026-08-27)

See `Bugs-03.md` (F1-F12) and `Bugs-04.md` (G1-G7), which were fixed together. The themes
worth carrying forward:

- **Size and depth are an input dimension of their own.** Every earlier pass varied the
  *shape* of arguments -- dotted, malformed, wrong type -- and none varied their size. A
  list nested deeper than the A-stack is the first input that makes `GARB` take its
  fallback marking path, and `MARKL`, that fallback, had never once run to completion:
  it had no NIL guard, so it walked into cell 1, wrote `CDR(NIL) = -I`, and then indexed
  `CAR`/`CDR` with that negative value. Any collection over a structure of ~1500 cells
  crashed, `SYSOUT` included (G1). `MARKL` now applies the same `s <= T` leaf test the
  inline marker at `GARB`'s label 30 has always had, on both the CAR and the CDR side.
  This one was inherited from the FORTRAN (`Lispf42.f:2153`, `2178`), not introduced by
  the conversion.
- **A collection can run with `IBREAK` already set.** The error entry `L2400` allocates
  four cells *before* it clears `IBREAK`, and `ARRUTL` refused to store anything while a
  break was pending -- so a collection triggered from there got no array bounds back,
  left `GARB`'s `static` `IND1`/`LEN` at their stale values, and never marked the array's
  contents, which were then swept while the array still pointed at them (G2). `ARRUTL`
  now refuses only actions 1 and 2 (the ones that read and write an element on Lisp's
  behalf); actions 3 and 4 are bookkeeping and their only callers are `GARB` and `MOVE`,
  which have already established that the argument is an array. `GARB` also zeroes
  `IND1`/`LEN`/`INDS`/`LENS` before each call, the way `MOVE` already did. Anything else
  that keeps state in a `static` across an `ARRUTL` call needs the same care. Note which
  errors leave `IBREAK` set: an array subscript (21, 28), a keyboard interrupt (26), the
  user break character (27), the space warnings in `MATOM`/`MKREAL` (21, 25, 33, 37),
  `GARB0` (34) and the printer's bad-substring path (29). An ordinary type error does
  not, which is why `(CAR 5)` never reproduced it and `(ELT A 99999)` did.
- **A substring's descriptor is ordinary cons cells, and `(CDR s)` hands them to Lisp.**
  `RPLACA`/`RPLACD` refuse the substring *atom* but not its descriptor, so any program
  could choose the byte offset and length that `GETPN` -- the single decoder every string
  operation goes through -- hands out. That was an out-of-bounds read through nine
  builtins and an out-of-bounds *write* through `RPLSTRING` (F1). `GETPN` now requires
  the offset and length to be genuine small integers (the old test was `> NFREET`, which
  a float passes) and bounds the window by `PNP(MAIN+1) - PNP(MAIN)`, the length of the
  string it is a window onto.
- **32-bit `real` where more than 24 bits of mantissa are needed, again.** E11 fixed the
  ordering predicates; the same mistake was still in three more places. `PRIFLO`
  normalised the mantissa by repeated single-precision multiply or divide by ten -- thirty
  roundings to reach `1.0E-30` -- so almost every float with a decimal exponent printed as
  a decimal naming a *different* float (F2); the value-producing arithmetic converted each
  integer operand with `(real)` before combining, and `PLUS`/`TIMES` accumulated in `real`
  too (F4). Both now work in `doublereal` and narrow once at the end. When touching this
  code, sweep every `(real)` cast and every `10.f`.
- **`GTREAL` returning 0.0 does not mean "integer".** It is the marker for "not a float",
  and a float *zero* returns 0.0 as well, so `(PLUS 0.0 1)` came back as the integer 1.
  The type test is `v > BIGNUM` (small integer) versus `NFREET < v <= BIGNUM` (float);
  that is what the arithmetic uses now. The comparison predicates were left on the old
  test on purpose -- a float zero's integer view is exactly 0, so they still order
  correctly.
- **A `FUNARG` is only unwrapped when it is `CAR` of the form.** `L1776` handles
  `((FUNARG f alist) ...)`; a block reached through an atom's function cell went to
  `L1786`/`L1788` instead, where `CDDR` of the funarg block -- the closure's a-list --
  became the body (G3). `L1788` now hands such a value back to the unwrapping loop, which
  is bounded so a self-referential block cannot spin it. `FUNCTION` with an explicitly
  empty variable list also built the two-element `(FUNARG f)`, which nothing can apply;
  it now builds `(FUNARG f NIL)` (G5).
- **A configuration the validator accepts must be one the interpreter can run in.**
  `-s` was allowed down to 100, and `LISPF4` reserves a fixed 150-slot margin
  (`HILLW = HILL - 150`) tested on every `EVAL` -- so at 150 or less an empty parameter
  stack read as full, the overflow handler escalated to "fatal", reset to `L1`, and `L1`
  put `HILLW` back: an infinite stream of "Parameter stack owerflow" that never read
  standard input and never exited (G4). The minimum is now 500, `HILLW` is clamped
  positive as a backstop, and `usage()` says so. `-c`/`-a`/`-p` did not need this because
  `ROLLIN` rejects a configuration too small for the image; the stack is not in the image.
- **Reserved logical units.** `OPENF` has always skipped 4 (`SYSATOMS`), 5 and 6 (the
  terminal) when picking a free unit; `XCALL`, `ROLLIN` and `ROLLOUT` did not, so
  `(XCALL 2 6)` closed standard output and still exited 0, and `(ROLLOUT 6)` sprayed a
  binary image at the terminal (F10, G6). All three now refuse them, and `ROLLIN`/`ROLLOUT`
  additionally require the unit to be open -- `ROLLOUT` ignores every write error, so a
  closed unit used to run a full compacting collection and then report success.
- **The `.lisp` layer's calling conventions have to agree with each other.** `ADVISE` was
  the only LAMBDA in a family of NLAMBDAs, so `(ADVISE FOO ...)` failed while
  `(UNADVISE FOO)` worked (F8). It is now an NLAMBDA wrapper over a LAMBDA worker
  `ADVISE1`, the pattern `BREAK`/`BREAK0` already used; `TRACE` calls `ADVISE1`. Fixing
  that also fixed `READVISE`, which called `(APPLY 'ADVISED ...)` -- a property name, not
  a function -- and so had never worked. The other `.lisp` defects: `EDITP` called
  `EDITS-INT` with two arguments where it takes three, which ignored its commands and
  installed the command list as the atom's property list (F5); `BOUNDP` was an NLAMBDA
  that looked only at the global value cell, so `(BOUNDP 'X)` was always NIL and a
  `PROG`/`LAMBDA` binding reported unbound (F6); `ERRORN` read `ERRTYPE`, which is a
  parameter of `SYSERROR` and therefore gone by the time `ERRORSET` returns, so the number
  is now recorded in the global `LASTERRORN` with `SETTOPVAL` (F7); and `ADDINNAME` tested
  a free `FN` instead of its own parameter `F` (F9).

### Fifth bug-fix pass (2026-08-27)

See `Bugs-05.md` (H1-H5). The themes worth carrying forward:

- **Two limits that each bound one axis do not bound the area.** `PRIN1` bounds depth
  with `PRINTLEVEL` (at `L2000`, printing `...`) and the length of each level with
  `PRINTLENGTH` (at `L5150`, printing `---`). Each is correct on its own, and a
  structure circular through CAR alone or CDR alone is bounded by one of them. A
  structure circular through *both* runs away in both directions at once and emits on
  the order of `PRINTLENGTH ** PRINTLEVEL` nodes -- 1000 ** 1000 at the defaults -- so
  `(TCONC X X)`, which leaves `P = (B . B)` with `B = (P)`, printed 809 MB in three
  seconds (H1). The same shape comes out of `LCONC`, `RPLNODE`, `EDSMASH`, `PUTPROP`,
  `ADDPROP`, `LISTPUT`, `LISTPUT1` and `PUTASSOC` given the same deep list twice, and
  out of any `RPLACA`/`RPLACD` pair that closes a cycle both ways. `PRIN1` now also
  carries a per-call node budget (`GLNODE` against `GLBUDG`), reset at the main entry,
  counted at `L2000` and tested beside the length limit at `L5150`. The budget is
  `max(PRNODES, PRINTLENGTH, PRINTLEVEL)` with `PRNODES = 100000` -- roughly the default
  cons-cell count, so nothing an acyclic *unshared* structure can hold reaches it, and
  neither limit can be pre-empted by it on the shape it already bounds. Running out
  prints the same `---` and unwinds, which costs O(depth) more nodes. What is *not*
  fixed: there is no cycle detection, so heavily shared acyclic structure (`Xn = (Xn-1
  Xn-1)`) is still truncated rather than printed, and `LASTDEPTH` (`L500`) remains
  O(PRINTLEVEL x PRINTLENGTH) per call, which a structure both deep and long can still
  make slow. Real cycle detection needs a fourth word per `PRIN1` frame -- the frame's
  own node, which `L5110` overwrites with the tail -- and therefore a change to `IDIV`
  and to the `APUSH3`/`APOP3` pair.
- **A register the error path mutates has to be one the error path restores.** `L2400`
  set `LMARG = 1` so the diagnostic started in column 1 and never put it back, so *any*
  error -- including one `NLSETQ` caught and the program never saw -- silently discarded
  the left print margin set with `(IOTAB 7 N)` (H2). The C assignment is gone; the Lisp
  `SYSERROR` now brackets its own printing with `(IOTAB 7 1)` / `(IOTAB 7 old)`, which is
  what `PRIN1` has always done for itself with its `APUSH2`/`APOP2` of `LMARG`. `MAKEFILE`
  never showed the bug because `MAKEF-OUT` saves and restores `(IOTAB 7)` explicitly.
  The other nine `IOTAB` entries and all seven `SYSFLAG` registers already survived an
  error unchanged.
- **A print-name offset or an atom index in a C local does not survive an allocation.**
  `MATOM` can run `GARB(3)`, which compacts print names and moves atoms; a value held in
  a COMMON register is relocated, a copy in a C local is not. `STRALLOC` took its
  `GETPN` before the `MATOM` and read through the offset after it, and `PROMPTTEXT` held
  its argument's atom index in `II` across the same call (H3). Both were provably stale
  on every call and both still produced correct answers, because `GARB` STEP 4 compacts
  *downward* and never erases what it vacates -- correct by accident, not by
  construction. `STRALLOC` now re-fetches after the `MATOM`, as `SUBSTRING` twenty lines
  below it already did, and `PROMPTTEXT` holds the argument in `TEMP1`, which is a GC
  root. This is the same class as the `UNPACK` bug of 2026-08-04.
- **A family of operators added as a set should agree about arity.** `basic2.lisp`
  defines nine spellings; `+` and `*` were `PLUS`/`TIMES` (SUBRN, genuinely n-ary) while
  `-`, `/`, `<`, `>`, `=`, `<=` and `>=` silently dropped everything past the second
  argument, so `(< 1 3 2)` and `(= 1 1 2)` were both `T` (H4). The six comparisons now
  chain -- `(< a b c)` is `(AND (< a b) (< b c))` -- and `-` and `/` fold left over any
  number of arguments, `-` keeping its one-argument negate. Ignoring extra arguments to
  a SUBR is system-wide InterLisp behaviour (`(CONS 1 2 3)` is `(1 . 2)`) and is not a
  defect; these nine were a defect because they read as n-ary and only two were.
- **A package that calls another package's functions has to say so.** `struct.lisp` and
  `astruct.lisp` call `MATCH`/`LMATCH` from `match.lisp`; `prolog.lisp` and `printa.lisp`
  are written with `DO` from `ifdo.lisp`, which itself needs `match.lisp`. Loading any of
  them as documented gave "Undefined function" at first use (H5). Each now pulls what it
  needs with `(OR (GETD 'MATCH) (READFILE "match.lisp") (PRINT "..."))`, placed **before**
  its own `FILEHEADER`: `FILEHEADER` calls `CURFILE`, so a load placed after it would file
  the package's own functions under the prerequisite's name. `MAKEFILE` does not write
  these lines, so they have to be put back by hand if a package is ever regenerated.
  Making that work needed one more fix: `READFILE` opened a fixed unit 15, and `F4_OPEN`
  silently *closes and reuses* a unit that is already open -- so a `READFILE` inside a
  `READFILE` did not fail, it pulled the outer file out from under the reader. `READFILE`
  now asks `OPEN0` for a free unit, which is what `OPENF` has always done. `LOAD` and
  `MAKEFILE` (`makef.lisp`) both still took unit 20 after this pass and were fixed the
  same way in the seventh; `SYSIN`/`SYSOUT` still take 30, and nothing nests them.

### Sixth bug-fix pass (2026-08-27)

See `Bugs-06.md` (I1-I9). The themes worth carrying forward:

- **A value cell that is also a type tag can be forged from Lisp.** A literal atom's CAR
  is its value; an array is "an atom whose CAR is the marker atom `LISPF4-ARRAY`". Those
  two sentences are the whole bug: `(SETQ ZQ 'LISPF4-ARRAY)` makes `ZQ` answer `ARRUTL`'s
  type test, and `ZQ`'s print name -- the letters `Z` and `Q` -- is then decoded as an
  array header (I1). Reads were survivable, because `ARRAYSIZE` merely answered nonsense;
  the collector was not, because `GARB` STEP 6 *writes* through the `IND1`/`LEN` pair
  `ARRUTL` hands back. `SYSOUT` segfaulted every time and left the target image **0 bytes
  long** -- the only defect in six passes that destroys a file on disk -- and a bignum
  collection, which runs by itself once float arithmetic fills the number area, reached it
  with no `SYSOUT` at all. Fixed twice over, either half sufficient: `RPLACA` (which
  `SETQ`, `SET`, `SETTOPVAL` and `RPAQ` all reach) refuses to store `ARRAY`, `STRING` or
  `SUBSTR` into a *literal atom* -- a cons cell's CAR is not a type tag, so the `L12590`
  entry is deliberately left alone -- and `ARRUTL` validates the header it decodes before
  anything subscripts with it. `ARRUTL` action 3 is the single decoder for an array header
  the way `GETPN` is for a print name (F1), so the one test covers `ELT`/`SETA`, `GARB`'s
  mark and compact passes, and `MOVE`'s relocation on ROLLIN. Action 4 is excluded: it
  *builds* the header as it goes, so its later words are legitimately unwritten. `NOBIND`
  was deliberately **not** given the same treatment -- it is a value-cell sentinel, not a
  type tag, forging it costs nothing but a variable that reads as unbound, and refusing it
  would remove the only way to unbind one.
- **The export format has to be a subset of the input format.** `PRINAT` split any printed
  form wider than the right margin across a line break with nothing to mark the join, and
  `MAKEFILE` is how work leaves an image (I2). A 78-character atom came back as two atoms;
  a 77-character string came back **149** characters long, because the reader blank-pads
  every input line out to the read margin and the padding landed inside the string. The
  `+72` is exactly `150 - 78`, the gap between the two margins. The fix is "do not split":
  a name that cannot be made to fit on any line is data, not layout, so it overruns the
  right margin and stays readable. The wrap in the move loop at `L915` now fires at
  `IOBUFF-4` (156) rather than at `MARG` (78) -- one column short of `L300`'s own limit, so
  that when control returns there there is still room to write and the loop makes progress.
  156 is above the 150-column read margin, so anything the reader can take in one line
  round-trips. The alternative, a `%` continuation escape at end of line, was rejected: `%`
  is the reader's escape character, `PRINAT` emits it as an escape immediately before the
  character it escapes, and the move loop can wrap *between* the two -- so a continuation
  marker planted after a dangling escape is read as an escaped `%` and both the marker and
  the join are lost. Getting that right needs the wrap decision to be escape-aware, which
  the move loop, copying bytes, is not.
- **Everything a reset does not clear stays a GC root.** `L1` re-initialised the stacks and
  cleared `FORM`, `ARG` and `ARG2` -- but not `ARG3`, `ALIST`, `TEMP1`, `TEMP2`, `TEMP3`,
  `I1CONS` or `I2CONS`, all of which live in `ARGS(1..NARGS)` and are therefore scanned by
  `GARB` STEP 1 (I3). `REVERSE` accumulates into `TEMP1`, so an exhaustion on a circular
  list left `TEMP1` heading a chain holding every cell in the system; after the reset the
  top loop's first `CONS` collected, got nothing back, reported `List space empty` and
  reset into exactly the same state. 549 248 resets in 45 seconds, a megabyte of output a
  second, immune to SIGINT, `kill -9` the only way out. Seven assignments at `L1` turn it
  into one message and a usable prompt. The same exhaustion from a *bounded* source always
  recovered, which is why it had never been seen. `TEMP3` is aliased as `BRSTK` by `RATOM`
  and `IREAD`, both of which re-initialise it at entry, so clearing it there is safe.
- **A poll in a callee is not a poll in the caller -- it can be worse than none.** E12 gave
  `EQUAL` a break poll; twelve builtins that walk a spine with a bare `GOTO` still had
  none, so a circular argument ran forever and ignored every SIGINT (I4). For `MEMBER` and
  `SASSOC` the callee's poll actively *swallowed* the interrupt: `EQUAL` clears
  `f4_break_pending`, sets `IBREAK` and returns `NIL`, which the caller read as "not this
  element" and carried on -- so the first Ctrl-C was consumed and every later one met a
  flag the previous iteration had already cleared. Eleven poll sites now exist in
  `lispf41.c` (`LAST LENGTH REVERSE/APPEND ADDLIST MEMB MEMBER SASSOC ASSOC TAILP`) and two
  in `lispf42.c` (`NCHARS` for `PACK`, `SUBPR` for `SUBPAIR`), and `MEMBER`, `SASSOC` and
  `SUBPR` test `IBREAK` after each `EQUAL`. Two of those return through a caller rather
  than jumping: `NCHARS` must let `12440` put `PRBUFF` and `PRTPOS` back first, and `SUBPR`
  returns a value. Both test `IBREAK && ERRTYP == 26` rather than `IBREAK` alone --
  `PRIN1` raises `IBREAK` from inside `NCHARS` for a bad substring and `CONS` raises it for
  "space almost exhausted", and both of those have always been left to surface at the
  calling Lisp function. Circular structure is not exotic here: `DOCOLLECT` builds one
  deliberately as its accumulator.
- **A C routine that pushes past `EVAL`'s margin has to give the space back itself.**
  `EVAL` refuses to descend once the A-stack is within `MIDDL` slots of full, and that
  margin is what leaves room for `SYSERROR` to run; `APUSH`/`FPUSH` stop only at 100%.
  `PRIN1` compensates by bounding its own depth and `EQUAL` by restoring `JP` at `L60`;
  `SUBPR` did neither (I5). Control reached `L25090` with the stack still full, `EVAL`
  failed the margin test again, `MIDDL` halved five times and the session reset with **no
  message at all** and nothing for `ERRORSET` to catch -- `(ERRORN)` afterwards was 1, not
  12. `COPY` is `(SUBPAIR NIL NIL X)`, so 744 elements at the default `-s1500` was enough.
  `SUBPR` now saves `IP` and `JP` at entry and restores both at `L90`, re-planting the
  marker (16 or 17) at the entry F-stack top -- which is exactly what `FPUSH` already does
  when the very first push fails, so the handler sees the same shape either way. Pass 3
  listed `SUBPR` as handling A-stack overflow correctly; it does *notice* it, which was the
  half being compared. It just could not report it.
- **A file format's header being valid says nothing about its tables.** `ROLLIN` checked
  the fifteen header words and `F4_READU` caught a short read, so a truncated image and a
  text file were both refused -- and then every pointer in the tables was trusted (I6).
  `REHASH` takes `JB` and `L` straight out of `PNP` and reads `PNAME` there, so one flipped
  byte turned a print-name index into a multi-megabyte offset: 5 of 317 single-byte
  corruptions of `basic.img` produced a SIGSEGV. The seven header pointers (`NATOPO`,
  `NFREPO`, `JBPO`, `NUMBPO`, `NFRETO`, `NUMADO`, `NPNAMO`) are now checked **before**
  anything is written, where `L90` still means "nothing was touched" and a Lisp-level
  `(ROLLIN n)` can carry on; `PNP` (non-decreasing, inside the print-name area) and
  `CAR`/`CDR` (never zero or negative outside a collection) are checked after the tables
  are read, which has to stop the interpreter because there is no consistent state left --
  the same problem and the same answer as the truncation case above it. The sweep goes from
  311 loads / 1 refusal / 5 crashes to 236 / 81 / 0; the extra refusals are corruptions
  that used to load into a quietly broken state. This matters beyond damaged files:
  `ROLLIN` is callable from Lisp on any unit, and a `SYSOUT` onto a full disk leaves
  exactly this kind of half-valid file.
- **A one-character-per-type table cannot express case insensitivity.** `CHTAB` holds one
  character per type and type 25 is `E`, so `1.5e3` was classified as an ordinary letter
  and read as a literal atom; `MATOM` upshifts the token long after `RATOM` has decided it
  is not a number, so the diagnostic even named `1.5E3` -- a form the reader accepts and
  the printer produces (I7). `SHIFT` now lets a lowercase letter take its uppercase
  counterpart's type when the upshift option is on (`DREG(4) = T`). Only the default type
  10 is promoted, so a `CHTAB` entry deliberately set to a lowercase character still means
  what it says. As shipped, `E` is the only entry this can reach: `%`, `~`, `#` and `"`
  have no lowercase form, and `T` is type 10 already.
- **Two adjacent error numbers, one of them wrong since the FORTRAN.** `MATOM` raised
  `ERRTYP 28` -- `--- Array index out of bounds`, which is `ARRUTL`'s message -- when the
  *atom table* came back nearly full from a compacting collection, while the very next line
  already used 37, `--- Bignum/atom space almost exhausted`, for the byte half of the same
  area (I8). Faithfully translated from `Lispf42.f:2311`. One line. `L56`, the hard-failure
  exit, had the mirror-image problem -- it reported 33, `--- Atom space empty. NIL
  returned`, whichever half had filled, so `CONCAT` at `-p9000` sent a user to `-a` when
  the knob that mattered was `-p`; it now splits on `NALEFT`. The re-entry from `L30`,
  which is taken with a 33 already pending and *before* `NALEFT`/`NBLEFT` have been
  computed for this call, keeps its own label so it cannot read the stale counts.
- `Documentation/UsersGuide.txt` documented `(SORT l)` and `(SET a j x)`; the functions are
  `DSORT` (renamed, see the function reference below) and `SETA`. `SET` exists and assigns
  to a variable, so a reader following the guide got a wrong answer rather than an
  undefined-function error (I9). Of the 110 parenthesised names in the guide these two were
  the only ones with no matching definition that are not editor commands, example names or
  keywords.

### Seventh bug-fix pass (2026-08-27)

Not a new analysis: the leftovers that six passes had recorded as known and unfixed.

- **A bounded traversal beats an unbounded one even without cycle detection.** E12 made
  `EQUAL` notice `APUSH2`'s overflow marker, which bounds a CAR-circular comparison
  because that one grows the A-stack. A CDR-circular pair pushes and pops in step, so the
  stack never moves and the walk ran forever -- Ctrl-C got you out and nothing else did.
  `EQUAL` now carries a per-call node budget, which is H1's answer for `PRIN1` applied to
  the comparison, and reports running out **exactly as an A-stack overflow is reported**:
  plant marker 16 in the F-stack and answer `NIL`. Both circular cases therefore give
  `--- Stack overflow`, `ERRORSET` catches them, and no new system message was needed --
  which matters, because `SYSATOMS` holds exactly `MAXMES` = 40 of them and `IMESS` is
  sized for 40, so adding a 41st would change the image format. The budget is
  `max(EQNODES, 100 * NFREET)` computed in `doublereal` and clamped to `MAXINT`, because
  `-c` accepts 200 000 000 and a hundred times that does not fit an integer. At the
  default `-c` it is ten million nodes, which the loop spends in about 20 ms. An
  *unshared* comparison can visit no more nodes than there are cells in the system, so
  only a cycle -- or sharing with a hundredfold blow-up, the same case `PRIN1` truncates
  -- can reach it. `MEMBER`, `SASSOC` and `SUBPR` call `EQUAL` in a loop and now test the
  marker after each call; without that they paid the whole budget once per element before
  `999` got to report it. Inside `SUBPR` the F-stack top is always one of its own markers
  1, 2 or 3, so "greater than 3" is the same test `L20` already makes.
- **One fixed logical unit is one place two callers can collide.** H5 fixed this in
  `READFILE` and stopped there; `LOAD` and `MAKEFILE` both still opened unit 20 by hand,
  and `F4_OPEN` silently closes and reuses a unit that is already open. A file that
  `LOAD`ed another file therefore loaded the inner one and then **silently dropped
  everything after that line** -- no diagnostic, the outer `LOAD` simply stopped. Same for
  a `MAKEFILE` called from inside a `LOAD`ed file. Both now ask `OPEN0` for a free unit.
  `OPEN0` is also the more correct call on Windows, where it appends the `b` that
  `XCALL`'s open only adds under `_WIN32`.
- **A negative zero is not less than zero.** `PRIFLO`'s sign test was `dr < 0.`, which is
  false for `-0.0`, so the minus was dropped and it printed `0.`. `RATOM` reads `-0.0`
  correctly -- the F3 fix negates the zero it builds -- so the sign of zero was the one
  float bit pattern that did not survive `PRINT`/`READ`, and therefore did not survive
  `MAKEFILE`/`LOAD` either. The test is now `dr < 0. || signbit(dr)`, and the minus is
  emitted before the value rejoins the zero path: `L3`'s normalisation loop multiplies by
  ten until the value reaches 1, which a zero never does. `(ZEROP -0.0)` is still `T` and
  `(MINUSP -0.0)` still `NIL`, which is what IEEE says.
- **The atom table and the print-name bytes are two resources, not one.** See the I8 entry
  above: `MATOM`'s hard-failure exit now says which half filled.
- **`XCALL`'s four spine tests now agree.** Two used `NATOMP`, the size of the atom area
  *in use*, where the boundary between an atom and a cons cell is `NATOM`, the size of the
  area. The looser form admitted an unused atom slot, which is in bounds and so was
  harmless -- but a reader comparing the four had no way to tell which was intended.

Deliberately **not** changed, and why -- so a later pass does not re-litigate them:

- **`PRIN1` still has no cycle detection.** Heavily shared acyclic structure
  (`Xn = (Xn-1 Xn-1)`) is truncated rather than printed. Real detection needs a fourth
  word per frame and therefore a change to `IDIV` and the `APUSH3`/`APOP3` pair; see the
  H1 entry.
- **A printed form wider than 156 columns still splits.** That is the print buffer, and it
  is already above the 150-column read margin, so nothing the reader could take in one
  line is affected. See the I2 entry.
- **`IRESOL` stays at 8.** A float32 needs nine significant digits to be read back
  exactly, so `1.0E-5` prints as `9.9999997E-6` -- which *is* the same float32 and does
  round-trip. Raising it to 9 would make `0.1` print as `.100000001`, because the ninth
  digit is where a float32's representation error lives. See the F2 entry.
- **`(EQUAL 0 0.0)` is `T`.** `GTREAL` answers 0.0 for a small integer as its marker for
  "not a float", and a float zero answers 0.0 as well. The arithmetic uses a real type
  test (`v > BIGNUM`); `EQUAL` does not. See the F3 entry.
- **The editor's `S` command stores under the `EDITVALUE` property, not as the atom's
  value**, so `(EDITS x '(S FOO OK))` leaves `FOO` unbound. `US`, the only documented
  consumer, reads the same property, so the pair is consistent.
- **`SYSIN`/`SYSOUT` still take unit 30.** Neither nests inside the other, and neither
  nests inside `LOAD`, which no longer takes a fixed unit.

### Eighth bug-fix pass (2026-08-27)

`Bugs-07.md` -- nine defects, three of which silently corrupt data on its way through a
file.

- **The reader was a card reader, and nothing said so.** `RDA1` filled `RDBUFF` from
  `LMARGR` to `MARGR` and called that a line. A physical line *longer* than the margin was
  simply cut -- the surplus stayed in the stream and the next call picked it up as a fresh
  line, which `SHIFT` reports as an end-of-line, which `RATOM` reads as a token delimiter.
  A 140-character atom sitting across column 150 therefore arrived as **two** atoms, with
  no diagnostic and nothing in the printed form to mark the seam. A line *shorter* than
  the margin was blank padded to it, so a string spanning a newline swallowed the padding:
  `"abc\ndef"` came back 144 characters long. `MAKEFILE` never writes a line over 78
  columns (I2), so the system's own files were safe -- but `LOAD` and `READFILE` are the
  documented way to bring in text written by anything else, and `(IOTAB 4 N)` accepts at
  most 160 because `RDBUFF` is a compile-time 160 words, so there was no setting at which
  a 200-column line read correctly. The information needed was already in `auxillary.c`:
  `READ_STATUS[LUN]` is 2 or 3 exactly when the line really ended and still 1 when the
  buffer filled first, now exposed as `f4_at_line_end`. `RDA1` records both facts
  (`RD_LINEEND`, `RD_LINECUT`) and `SHIFT` acts on them -- a cut line is *continued* rather
  than delimited, and a short one ends where it really ends. **The card refill is now
  lazy**: `L1200` hands over the end-of-line first and reads the next card only when a
  character is actually asked for. That is not cosmetic. `INIT2` finishes the atom table
  with `IREAD` and then has `MESS` read the message table *straight off `SYSATOMS`* with
  `RDA4`; an eager refill swallows one message line and system generation fails.
- **A display limit is not a serialisation limit.** `MAKEFILE` wrote the file with
  `(PRINTLEVEL 150)` and `(PRINTLENGTH 1000)` in force. Past those the printer emits the
  graphic `---` or `...` *instead of* the rest of the structure, and the package goes out
  through that same printer -- so a 1200-element variable was written 1000 long with a
  literal `---` for the tail, `MAKEFILE` reported "COMPLETE.", and the loss surfaced only
  when someone reloaded the text, possibly much later. Both limits are now raised rather
  than lowered. That is safe because `PRIN1`'s node budget is `max(PRNODES, LEVELL,
  LEVELM)`, so raising them raises the circular-structure guard with them, and the
  effective print level is separately clamped to the A-stack that is actually free.
- **The one reader-special character the printer never escaped.** `SYSFLAG 5` escaping
  covered character types 1-8 and 23 but not type 24, the rescue character `~`, in either
  branch -- so neither in an atom nor inside a string. `SHIFT` acts on `~` wherever it
  occurs, string literal included, so any datum containing one printed back as a
  `--- User break` and `MAKEFILE` wrote a file `LOAD` broke on: the definition was lost and
  everything after it in the file skipped. `%~` was always handled correctly on input, so
  escaping type 24 on output closed the round trip.
- **`APPLY` had no break poll; only `EVAL` did.** `MAP` and `MAPC` drive their spine walk
  through `APPLY`, so with a SUBR as the mapped function control never reached `EVAL` and
  a circular list meant `kill -9`. With a LAMBDA the body went through `EVAL` and the
  interrupt worked, which is what made it easy to miss. The poll now sits at `L1500` and so
  covers every `APPLY`-driven loop, present and future. Four more bare spine walks got the
  standard I4 poll: `NCONC`/`NCONC1` (`L12480`), `PUTPROP` (`L15050`) and `GET`'s `L8`.
  A **circular property list** is as easy to build as any other ring, because `RPLACD` on a
  literal atom *is* the plist setter; E4 made `GET` tolerate a malformed plist, not
  terminate on a circular one.
- **`IREAD` was the last routine with I5's defect.** An over-deep datum returned with `IP`
  where `FPUSH` left it and `JP` where `APUSH2` left it, so `L25090` could never report
  anything: `EVAL` failed the margin test again, `MIDDL` halved five times and the session
  reset with `--- Reset` as the entire diagnostic and nothing for `ERRORSET` to catch. It
  now saves and restores both pointers the way `SUBPR` does, raises `ERRTYP` 12, and
  **swallows the rest of the abandoned datum** by calling `RATOM` until `BRLEV` comes back
  to where it started -- otherwise the tail arrives at top level as a stream of stray close
  parentheses, one `NIL` printed each. The threshold is about 490 levels at `-s1500`
  (`IREAD` spends three stack words per level) and scales with `-s`.
- **A borrowed margin has to be given back.** `L25090` and `L25095` spend the margin that
  keeps `SYSERROR` runnable -- `MIDDL` halves, `HILLW` moves up by 65 -- so that an
  overflow can be reported at all. Nothing put them back except `L1`, the reset, so the
  allowance was spent *per session* rather than per incident: the first two caught
  parameter-stack overflows returned cleanly and the third was fatal and reset, throwing
  away any enclosing `PROG`, `ERRORSET`, `LOAD` or `READFILE`. `L999` now restores each one
  as soon as the stack it guards has actually drained, so a program that probes recursion
  depth with `NLSETQ` in a loop keeps working without having to return to top level first.
  Note the directions: `HILLW` is a threshold that the escalation *raises*, `MIDDL` a
  margin that it *halves*.
- **Cleanup that lives in one arm of a `SELECTQ` is not cleanup.** `LOAD`'s `INUNIT` and
  `CLOSE` sat inside the `STOP` arm, so an error in a form left both undone: the load was
  abandoned with no message, **the reader was still pointing at the file** -- the top level
  read and evaluated the rest of it as though the user had typed it -- and the logical unit
  leaked, which over a session of debugging a file that does not load undoes H5/J1's whole
  point. `LOAD` now runs its loop as `(ERRORSET '(LOAD-LOOP) NIL)` and cleans up on every
  exit. `READFILE` is defined in `basic1.lisp`, which is read before `debug1.lisp` defines
  `ERRORSET`, so it catches by hand: its `PROG` carries the label `ERRORSET`, which is
  exactly what `SYSERROR`'s `(GO* ERRORSET)` looks for.  (The tenth pass, N2, moved that
  label into an inner `PROG` of its own: a label must not cover the cleanup it guards.)
- **`EQUAL` compared print names with no type test**, so `(EQUAL "AB" 'AB)` was `T` while
  `EQ` said `NIL`, and `MEMBER`/`SUBST`/`REMOVE` conflated a string with a literal atom.
  `GETPN` already returns the discriminator (0 litatom, 1 string or substring), so one
  comparison closes it. `STREQUAL` requires both arguments to be strings and is unaffected.
- **The `%` escape did not suppress number recognition.** An escaped character is given
  type 10, which is the point of the escape -- except that `+`, `-` and the ten digits kept
  the type that makes `RATOM` treat them as part of a number, so `%5` was the *number* 5 and
  there was no way to write a literal atom that looks like one. `UsersGuide.txt` says the
  escape "works the same as in INTERLISP", where `%5` is the litatom `5`. Dropping the
  exception makes such an atom reachable, so `PRINAT` now has to be able to write one back:
  it escapes the leading character of a literal atom whose print name would read as a
  number -- every character a digit, `.`, `+`, `-` or the exponent marker, the first one of
  the first four, and at least one digit present. That last condition is what keeps the
  everyday atoms `-`, `+` and `.` printing as themselves, and the leading-character
  condition is what keeps `E1` and `1ST` printing as themselves.

Deliberately **not** changed:

- **A cut line is continued, not discarded, even when `MARGR` has been narrowed.** Setting
  `(IOTAB 3 5) (IOTAB 4 30)` looks like a request for a card window with a sequence-number
  field, but the surplus was never discarded before either -- it became the next card, and
  its tokens were read. Continuation is a strict improvement on that, and discarding would
  reintroduce K1 at the default margin of 150.
- **`IRESOL` stays at 8**, again. Measured this pass: 6 of 120 random 32-bit patterns do
  not survive `PRIN0`/`READ`, so two different floats can print identically. A
  shortest-round-trip printer -- print eight digits, re-read, fall back to nine only when
  the result differs -- would get both, and `RATOM` is reachable from `PRIFLO`'s
  translation unit, so it is local work if float exactness ever matters more than readable
  output.
- **`~` is still honoured inside a string literal on input.** The `"` is supposed to make
  its contents literal, and `PRINAT`'s string branch assumes exactly that, but the printer
  fix is what stops files from being written unreadable; changing the reader as well is a
  separate judgement.

---

### Ninth bug-fix pass (2026-08-27)

`Bugs-08.md` -- ten defects.  Three are regressions from the eighth pass, and one of those
made a shipped function fatal.

- **A card reader and a character reader are not the same reader (M1, regression).** K1
  made `SHIFT` stop at the true end of a line for *every* caller.  That is right for the
  token scanner, which is what K1 was about, but `SHIFT` is also the "give me the next
  character" primitive, and there the blank padding `RDA1` pads a short card with is
  load-bearing.  `READC` at the end of a line fell through the refill twice and returned a
  character from the *next* line; `RSTRING`, which rewinds the card with `(READPOS 1)` and
  reads columns 1..N trusting the padding is there, looped forever and took the session
  down with `--- EOF read from standard input`.  `SHIFT` now records its entry code
  (`TOKMOD = I != 2`) and applies the line-end stop only for the token scanner (entries 1,
  3, 4); the card readers (entry 2 -- `READC`, `READP`, `IOTAB 2`, the delimiter skip) get
  the card again.  `RATOM`'s string opener switched from entry 2 to a new entry 4, which is
  entry 1's line behaviour without storing the previous character.  K1's own case
  (`k1-longline`) still passes: the string-across-a-newline path goes through entries 1/3.
- **A display limit moved is not a serialisation limit removed (M2, regression).** K2
  raised `MAKEFILE`'s `PRINTLEVEL`/`PRINTLENGTH` from 150/1000 to a million each rather
  than removing the truncation, so a structure deeper than the free A-stack (`(JP-IP)/5-1`,
  which depends on `-s`) or longer than the node budget still went out with a literal `...`
  or `---` and `MAKEFILE` still said `COMPLETE`; worse, a three-element ring now wrote a
  2.3 MB file that reset the interpreter on `LOAD`.  The fix does not turn on the numbers:
  **printing for read-back that cannot represent the structure is now an error.**  When
  `SYSFLAG 6` is off (as `PRIN0`'s second argument sets it, and as `MAKEFILE` now sets it
  for its whole run), `prin1_` sets `f4_prfail` and raises `ERRTYP 9` where it would have
  drawn the graphic; `PRIN0`'s entry in `lispf4_()` turns that into a `SYSERROR` whose
  `ARG` names the limit and the figure in force -- `(PRINTLEVEL 288)` is the A-stack clamp
  at `-s1500`, and it names the lever (`-s`) that a depth failure needs.  `MAKEFILE` runs
  its writing under `(ERRORSET '(MAKEFILE-BODY) T)` and reports the file `ABANDONED`
  instead of `COMPLETE` on any failure.  An array (`#nnn`, which the reader cannot take
  back) is the same failure (M9), so `MAKEFILE` refuses it rather than writing a variable
  that reloads as a literal atom.  `SYSERROR` forces `SYSFLAG 6` back on around its own
  printing so the report of a deep or circular `ARG` cannot itself fail; the reset restores
  it too (M4).
- **A function that reclassifies `CHTAB` must hand it back on every exit (M3).** `RSTRING`
  turns the seven reader-special characters (`( ) [ ] " ' %`) into ordinary letters so it
  can read a line of free text, and restored them only as the last statement of its `PROG`
  -- the success path.  Any error in between (a non-numeric `N`, a short line since M1, an
  interrupt) left them reclassified, and the session could not be recovered because every
  command that restores them needs a paren to type.  `RSTRING` now runs its body under an
  `ERRORSET` label, restores `CHTAB` on every exit, and re-raises with `ERRORB` on the
  failure path.  Same shape as K7.
- **A reset restores the output unit, not just the input unit (M4).** See the `L1` note
  under Eval/Apply Loop.
- **Four one-line Lisp declaration fixes.**  `REMINNAME` (`debug2.lisp`) assigned to a free
  `ALIAS`, clobbering a user global; its parameter list is now `(FN ALIAS)` and the dead
  `TEMP` is gone (M5, the mirror of F9).  `EDITS` (`edit.lisp`) did not bind the out-
  parameter `EXIT-TYPE` that `EDITS-INT` sets, so it -- and `HFIX` -- clobbered a user
  global; it now wraps the call in `(PROG (EXIT-TYPE) ...)` like `EDITF`/`EDITP` (M6).
  `GET-STATIC` (`static.lisp`) was a `LAMBDA` in a package of `NLAMBDA`s, so `(GET-STATIC
  F1)` evaluated its argument and failed; it is now an `NLAMBDA` (M7, the mirror of F8).
  `SUBSTRING`'s start index treated `0` as "one past the end" while the end index treated
  `0` as "position 0"; the start test is now `< 0` to match, so `0` is refused for both
  (M8).

Deliberately **not** changed:

- **The print margins and print limits are not restored at a reset.**  They are user state,
  and `basic1.lisp` sets the margins at image-build time (`(IOTAB 4 150)`, `(IOTAB 8 78)`),
  so `L1` cannot recover them from `init1_`'s default of 80 without overriding the image's
  choice.  Only `LUNUT` and `SYSFLAG 6` -- the state that makes the *result* of the reset
  unusable -- are restored.
- **`~` inside a string on input, again.**  Unchanged from the eighth pass.
- **`MAKEFILE`'s `PRINTLENGTH` default is 10 000, not a million.**  With truncation now an
  error, a smaller length limit means a ring produces a small file and a loud diagnostic
  rather than a large one; a variable that legitimately needs more can raise it.

### Tenth bug-fix pass (2026-12-03)

`.blake/Bugs-09.md`, in four rounds, one commit per finding: first the Critical and High
findings plus the two Mediums that share the Critical one's root cause (N1-N4, N10, N11),
then the next ten Mediums (N5-N9, N12-N16), then the remaining six Mediums and the first
four Lows (N17-N26), then the remaining Lows and Infos (N27-N45).

- **A root holds pointers; a raw integer in a root is "relocated" too (N1).** See the
  "Roots are relocated by range" note under Garbage Collection.  `ARRAY` decoded its three
  part sizes into `TEMP1`-`TEMP3` and then called `matom_` for the space; a collection
  inside it turned a size of 3500 into 89102 (cell range, forwarding `CDR`) or 1000 into
  900 (atom range, `HTAB`), and `arrutl_` action 4 -- which trusts its length -- wrote
  past the end of `PNAME`.  Three `(SETQ A (ARRAY 3001 0 0))` lines were a SIGSEGV at the
  default parameters.  The sizes now live in a C local (`adim[3]`) across `matom_`.
- **An `ERRORSET` label must not cover its own cleanup (N2, regression from K7).**
  `READFILE` put the label in the same `PROG` as the `IOTAB`/`XCALL` cleanup it guards, so
  an error *in* the cleanup was caught by the same label and the cleanup ran again,
  forever.  It was easy to reach because `READFILE` ran the file's forms with plain `EVAL`
  inside that `PROG`: dynamic scope let a file's `(SETQ TEMP 42)` assign `READFILE`'s
  local `TEMP` -- the saved input unit -- and `(IOTAB 1 42)` then failed on every lap,
  about 40 MB of output a second.  The read loop now runs in an inner `PROG` that holds
  the label and returns `T` or `NIL`; the outer `PROG` restores the unit and closes the
  file exactly once, so an error there propagates instead of looping.  The forms go through
  `(EVALA X NIL)`, as `LOAD`'s do, so a file's assignments reach the user's globals.
  `READFILE` still returns the unit number on success, which the `(OR (GETD ...)
  (READFILE ...) ...)` prerequisite lines rely on.
- **A saved frame index is not a pointer (N3).** `EVALA`, `APPLYA`, `EVSTK` and
  `APPLYSTK` pushed the caller's `ENV` raw on the A-stack and popped it on return.  A
  collection inside the evaluation that moved atoms "relocated" it, and the caller resumed
  in the wrong frame: a deep caller's variables silently took another frame's values, and
  with `-s` larger than `-a` (so `ENV` reaches the cell range) it crashed.  `ENV` is now
  pushed as `ENV + NUMADD` and decoded on the pop; a failed pop leaves `ENV` unchanged, as
  before.  The F-stack would also have been safe (the collector never scans it, and the
  `PROG` machinery already keeps raw `IP`/`JP`/`TOPS` there), but the encoding keeps the
  A-stack layout -- and what a backtrace sees in that slot -- unchanged.
- **The printer can collect, so it must not keep raw integers on the A-stack (N4).**
  `prin1_` saved `IP` and `LMARG` there for its whole run, and `LI` (the element counter),
  `LPRBRK` and `LLMARG` at every list level.  `CONCAT`, `PACK` and `UNPACK` print into a
  growing atom, and when a line fills `terpri_` calls `matom_`, which can collect: with
  `-s5000` a saved `IP` of 1016 came back as 916 and the interpreter unwound 100 F-stack
  slots too far.  All five are now saved as `value + NUMADD`, the way `X2` and the
  `PRINT-C` return code already were.  The only raw integers left on the A-stack inside
  `prin1_` are the depth/length counters of its internal `NCHARS` walk (`L1500`), which
  only counts and never allocates.
- **`SUBSTRING`'s indices (N10).** It converted its start and end into raw integers in
  `ARG2`/`ARG3` and then called `matom_` for the new atom; a collection there changed
  them, and the substring pointed at the wrong bytes -- "Bad substring. NIL printed" in the
  ninth-pass build, a wild read of `PNAME` in the shipped one.  The indices now live in C
  locals (`sbeg`, `send`); `ARG2`/`ARG3` keep the Lisp numbers they were given.
- **`mkreal_` reads its argument after it has made room (N11).** `ELTR` passed it
  `&PNAME[TEMP1-1]`, the array's float slot.  Making room can run `garb_(3)`, which compacts
  `PNAME`, so by the time the value was read the pointer was stale: `ELTR` returned the
  bytes of whatever string had moved there, and when those bytes were not a finite float
  the non-finite clamp wrote `FLT_MAX` back through the pointer, into the middle of an
  unrelated string.  `ELTR` now copies the float into a C local first (and clears the raw
  index out of `TEMP1`).  It was the only caller passing a pointer into `PNAME`; any new one
  must copy too.
- **A rewound line has not had its end delivered (N9, regression from K1).** K1's lazy
  refill records in `RD_EOLSENT` that `L1200` has handed over the current line's
  end-of-line.  `READPOS` (`IOTAB 2`) moves `RDPOS` back into that line and left the flag
  set, so the second time the scanner reached the end it went straight on to the next card
  with no separator: `(PROGN (READ) (READPOS 1) (READC) 'X)` followed by `abcdef` and `GHI`
  read the atom `BCDEFGHI`.  `rdseek_()` (`lispf42.c`) clears the flag and `IOTAB 2` calls
  it before re-priming `CHR`.  `RD_LINECUT` is left alone -- it describes the card, not the
  position in it.
- **The read-back rule is for files, not for text-building builtins (N5, regression from
  M2).** With `SYSFLAG 6` off, `prin1_` records a failure in `f4_prfail` and raises
  `ERRTYP 9`, and only `PRIN0`'s entry turns that into a `SYSERROR`.  `NCHARS`, `PACK`,
  `UNPACK` and `CONCAT` print through `nchars_` and never looked, so the failure stayed
  pending: they returned a wrong value (`(0)`, `(NIL)`, `""`), the `ERRORSET` around them
  reported success, and the error fired at the next `EVAL`, blamed on `SETQ`.  `nchars_`
  now forces `DREG(6)` (`SYSFLAG 6`) on for its own `prin1_` calls and restores it, so these
  four truncate as they did before M2 (`(NCHARS array)` is 4 again, `(PACK (LIST array))`
  is `#nnn`).  Any new caller of `prin1_` other than `PRIN0` must either do the same or
  consume `f4_prfail` itself.
- **`PRETTYPRINT` restores the left margin on every exit (N8).** It indents by moving
  `IOTAB 7` two columns right and moved it back only on a normal return.  Since M2 a
  function body holding a circular or over-deep constant, or an array, makes `MAKEFILE` fail
  inside it, and the margin stayed at 3 for the session -- every value indented, the
  prompts gone (they print at the margin).  It now runs its body in a `PROG` with an
  `ERRORSET` label, restores the margin, and re-raises with `ERRORB` -- M3's shape -- so
  `MAKEFILE` still reports `ABANDONED`.  A keyboard interrupt followed by a reset still
  leaves the margin moved: the reset does not touch the margins (M4), and nothing in Lisp
  runs on that path.
- **`MAKEFILE`'s read-back rule covers the file, not the terminal (N6, regression from
  M2).** `MAKEFILE` turns `SYSFLAG 6` off for its whole run, and an `(E ...)` file command
  evaluates arbitrary forms in the middle of it with output sent back to the terminal --
  so every print there was held to the read-back rule.  `TRACE`'s entry line is truncated
  on purpose (`PRINTLEVEL 3`), so a traced function called from an `E` form failed before it
  ran; `(PRINT array)` failed; and `MAKEF-EVAL` (`ERRFLG NIL`) swallowed both, so
  `MAKEFILE` said `COMPLETE`.  `MAKEF-TTY` now runs the `E` forms and the `BAD PRETTYCOM`
  diagnostic in the user's print state -- `OUTUNIT`, `SYSFLAG 6`, `PRINTLEVEL` and
  `PRINTLENGTH` as they were when `MAKEFILE` was called -- and puts `MAKEFILE`'s back after.
  `MAKEF-E` evaluates each `E` form under `(ERRORSET form T)`, so an error is printed, and
  names the form (`E COMMAND FAILED:`); the forms after it still run, as before.  The
  `(PRINTLEVEL (PRINTLEVEL n) body)` idiom in `TRACE-PRINT`, `BREAK-BT` and `EDITPR` is
  still not unwind-safe (Bugs-09 N6's secondary point, not taken).
- **`RSTRING` consumes the line it read (N13).** It reads a datum to get a line into
  `RDBUFF`, rewinds with `(READPOS 1)`, and collects columns 1..N with `READC` -- and then
  returned with `RDPOS` at column N+1, so the top-level reader carried on from there.  Text
  past column N was evaluated as forms; a call on the same line as its own text re-read
  its own call and looped forever; and on the error path the reader resumed with the
  column-1 character still primed under the reclassified `CHTAB`, so `(NLSETQ (RSTRING
  'BAD))` broke on the atom `%(NLSETQ` even though M3 restores `CHTAB`.  `RSTRING` now does
  `(READPOS (ADD1 (IOTAB 4)))` on every exit, before restoring `CHTAB`: a position past
  `MARGR` makes `IOTAB 2`'s re-prime deliver the end-of-line (which needs N9's
  `rdseek_()`), and the next read starts on a fresh line.  `m3-rstring-chtab` now insists on
  the top-level prompt; it used to accept the break's.
- **A float decides where it goes before its first character (N12).** `priflo_` writes
  the sign, the point and the fraction digits straight into `PRBUFF`; only `priint_`, called
  for the integer part and the exponent, starts a new line when `PRBUFF` is nearly full
  (`PRTPOS + 20 > IOBUFF`).  So with a right margin past about 125 (`IOTAB 8` allows 140) a
  float near the end of the buffer split as `-` / `1.000...E20` -- the atom `-` and a
  positive number when read back -- and `LIMIT`, computed before the wrap, let the fraction
  run to 50 digits (F2's double-precision digit loop made that visible).  With a zero
  integer part `priint_` was never called, so after `(IOTAB 6 155)` the digits went past the
  end of `PRBUFF`.  `priflo_` now calls `terpri_()` on entry unless 34 columns are free
  (11 for the longest float before its exponent, 20 for `priint_`'s scratch area, a little
  slack); nothing inside it can wrap after that.  `IOTAB 6` is not clamped further.
- **A number token needs a digit (N16).** `ratom_`'s scanner kept a token numeric while
  every character was a digit, `.`, `+`, `-` or `E` -- the leading sign or point is
  accumulated as a digit 0 -- with no digit required, so `-E`, `.E`, `+.`, `-.` and `+E5`
  read as zero, `1E`/`1E+` as `1.`, and `1E+-2` as `.01`.  `prinat_`'s escape test
  (`numlik`) does require a digit, so an atom with one of those names printed bare and came
  back from `MAKEFILE`/`LOAD` as a number.  The scanner now counts mantissa digits (`NDIGM`),
  exponent digits (`NDIGE`) and signs after `E` (`NSGN3`): a sign is accepted once and only
  before the exponent's digits, and `L4500` makes the token a literal atom unless there is a
  mantissa digit and, after an `E`, an exponent digit.  The reader now agrees with the
  printer; no printer change.  `PACK` goes through the same scanner.
- **End-of-file on `LOAD`'s and `READFILE`'s unit ends the read (N15).** `shift_`'s L1350
  used to make end-of-file on any unit but the terminal invisible: rewind it, switch `LUNIN`
  to the terminal, carry on.  `LOAD`/`READFILE` stop only at `STOP`, so a file without one
  went on with whatever was typed next -- under `LOAD`'s rules, printing no values -- and a
  file cut off inside a form or string was finished from the keyboard.  The top-level
  redirect `(IOTAB 1 n)` (`script.2` loads `basic1.lisp` that way) depends on that switch, so
  the new rule is opt-in per unit: `(XCALL 3 n)` names the unit whose end-of-file ends a read
  (0 = none) and returns the previous one; `LOAD` and `READFILE` set it around their loops and
  put it back.  On that unit L1350 sets `rd_eofhit`, leaves the unit selected and not
  rewound, and returns `CHT = -1`.  `ratom_` then reads nothing more: between data it
  returns the atom `STOP` (via `cname_`); inside a form (`BRLEV > NUMADD`, which a pending
  quote also raises) it sets `ERRTYP = MAXMES+1` and returns one `)` per call until `iread_`
  has its datum; inside a string (L3000 loop) it ends the string with the same error.
  `iread_` clears the flag on every return, and `READ` (L10100) surfaces `MAXMES+1` at once,
  as it does `ERRTYP 12`, so the truncated datum is never evaluated.  Because the unit stays
  selected, a form that `READ`s past its own file's end gets `STOP` and `LOAD`'s next `READ`
  gets `STOP` again.  A second end-of-file that no `READ` has taken (a `READC` loop) falls
  through to the old switch, so it cannot spin.  `XCALL 2` of the unit, and a reset
  (`rdreset_()` beside `LUNIN = LUNINS` in `lispf4_`), clear the setting.  `LOAD-LOOP`'s key
  is now `STOP` alone; `(NIL STOP)` ended a load at a `NIL` datum (or a stray `)`).
- **Messages past `MAXMES` live in C (N15).** The message table is in the image and holds
  exactly `MAXMES` = 40 lines, so a 41st cannot be added without changing the image format.
  `mess_` and `ERRORMESS` now also accept `MAXMES+1 .. MAXMES+NXMESS`, printed from the
  `xmess[]` table in `lispf42.c`.  The one so far is 41, `--- End of file inside a form`.
- **`MAKEFILE` replaces its file only when it succeeded (N14).** It opened the destination
  for writing -- truncating it -- before it wrote a byte, so an `ABANDONED` run (an array
  value, a circular constant, any error in `MAKEFILE-BODY`) had already destroyed the previous
  good copy and left a file cut off where the failure happened, with no `STOP`.  It now
  writes `(CONCAT XFILE ".tmp")` beside the destination and, after closing it, renames it over
  `XFILE` with `(XCALL 4 (LIST TMP XFILE))` when the body succeeded, or deletes it with
  `(XCALL 5 TMP)` when it did not.  Both are new: `XCALL 4` is `rename()` (on Windows the
  target is `remove()`d first, because its `rename` will not replace a file) and returns the
  new name; `XCALL 5` is `remove()` and returns the name; `NIL` means failure.  A failed
  rename prints `CAN NOT RENAME <tmp> TO <file>` and keeps the complete temporary file.
- **Printing for read-back looks for a cycle instead of bounding size (N7).** M2's
  read-back failures were decided by display limits: `MAKEFILE`'s `PRINTLENGTH` 10 000
  refused a 15 000-element list, and the 100 000-node budget refused 600 references to one
  200-element list (800 cells, 120 600 printed nodes) and called it `(PRINTLENGTH 100000)`.
  With `SYSFLAG 6` off, `prin1_` now first runs `prcyc_()` on the structure: an iterative
  depth-first walk over `CAR` and `CDR`, two bits of colour per cell in a C-heap bitmap sized
  to `NFREET` (0 unseen, 1 on the current path, 2 done), an explicit stack and a visited
  list on the C heap, all colours cleared before it returns.  It allocates no Lisp storage,
  so no collection can move a cell under it.  A cycle fails at once, before a character is
  written, as `f4_prfail` 4 (`PRIN0 - CIRCULAR`).  An acyclic structure is printed with no
  length limit (`acyc` skips `LEVELL` at L5150) and a node budget raised to `PRACYC`
  (10 000 000): sharing can still unfold exponentially (`(LIST D D)` thirty times is 2^30
  leaves), and reaching the budget is now reported under its own name, `f4_prfail` 5,
  `PRIN0 - (NODES n)`, in either mode.  The depth limit stays (it is the A-stack).  If the
  walk cannot get memory, the old limits apply.  A 2^20-leaf DAG (6 MB) prints and reads
  back `EQUAL` in about 0.3 s.  `MAKEFILE` still sets `PRINTLENGTH` 10 000; it now matters
  only in that fallback.
- **`MAKEFILE`'s `*` file command works again (N17).** `(VARS * ZLIST)` means "the variables
  named in the value of `ZLIST`" (`lispf4.orig`, InterLisp), handled by the `SELECTQ` in
  `MAKEF-MAPC*`.  When the comment marker was renamed from `*` to `-*-` (comments are lists
  headed by an atom whose definition is `(FSUBR . QUOTE)`; `-*-` is one, `*` is `TIMES`), the
  rename caught this key too, so the clause was dead and the command was taken literally:
  `(RPAQQ * NIL)` was written, `ZA`/`ZB` were not, and `MAKEFILE` said `COMPLETE.`  The key is
  `*` again.  The pretty-printer does not treat `(* ...)` as a comment, so it survives a
  `MAKEFILE` of `MAKEF`.
- **The editor's `(n)` on a one-element list replaces the right element (N18).** Deleting
  the only element of the current expression cannot be done in place (a cons cannot become
  `NIL`), so `EDITE` queues `0` (up) and then a command on the parent.  It computed the
  position as `(LENGTH (CADR CTLS))` -- the parent's length -- and queued `(pos)`, a
  deletion, except for position 1, where it queued `(1 NIL)`.  So `(EDITS '(A (B) C)
  '(2 (1)))` deleted `C` and gave `(A (B))`.  The position is now the current expression's
  own, found by `MEMB` (`EQ`) in the parent, and the command is always `(pos NIL)`: the
  emptied list becomes `NIL` where it stood, `(A NIL C)`.  If the current expression is not
  an element of the parent (the top level), it is an illegal command, as it was before.
- **`TRACE` no longer returns from its caller's `PROG` (N19).** `TRACE` maps a lambda over
  its arguments, and that lambda gave up on a function `ADVISE1` declined (an undefined one)
  with `(OR (ADVISE1 ...) (RETURN))`.  The lambda has no `PROG`, and `RETURN` is dynamic, so
  it left whatever `PROG` was innermost: at top level `LISPX`'s (`--- LISPX drop-thru`,
  a break), inside a user `PROG` the rest of the caller.  The test is a `COND` clause now.
  Any `RETURN` written outside a `PROG` of its own -- in a `MAPCAR`/`MAPC` lambda above all
  -- has this shape; the other `RETURN`s in `debug2.lisp` are inside `PROG`s.
- **`SUBSET` returns the elements, in order (N20).** It collected `TMP`, the predicate's
  value, instead of `(CAR A)`, and stepped `F2` along `(REVERSE L)`, so a step of `CDDR`
  visited the wrong half.  `Bugs-05.md` had passed it with `NUMBERP`, which returns its
  argument.  It now walks `L` forward while it is a list, conses the elements the predicate
  accepts and `DREVERSE`s at the end.  `F1` and `F2` still run in the caller's environment
  (`APPLYSTK ... (BINDENV L)`), so a predicate's free variables are the caller's.
- **`ITP`'s arithmetic groups left to right, and `^` works (N21).** `ITP-C` split an infix
  list with `MATCH` patterns `((? (1 T NIL L T)) op (? (1 T NIL R T)))`.  `MATCH`'s segments
  are minimal, so that splits at the *first* operator and groups right to left: `10 - 3 - 2`
  was 9, `8 / 4 / 2` was 4, `2 * 3 / 6` was 0.  `^` could not work: the implicit-
  multiplication rule (one element not in `(- ^)`, then the rest) took `(2 ^ 3)` as
  `2 * (^ 3)`, and the `EXPT` the `^` rule emitted was defined nowhere.  The logical and
  comparison rules are unchanged; below them, `ITP-B` finds the *last* binary operator of a
  level (one that is not first and does not follow another operator, so a unary minus is not
  taken for a binary one) and the additive level (`+ -`) and then the multiplicative level
  (`* / \`) split there.  What is left is a run of factors for `ITP-PT`/`ITP-PF`: an optional
  unary `-`, a primary, an optional right-associative `^ factor`, then juxtaposition as
  `TIMES`.  So `- 2 ^ 2` is -4, `2 X ^ 2` is `2*(X^2)`, `2 ^ 3 ^ 2` is 512.  `EXPT` (integer
  exponents by squaring; a negative one gives a float reciprocal; anything else is
  `SYSERROR 8`) is in `basic2.lisp`, so compiled `ITP` code runs without `ifdo`.  `ITP-S` is
  gone.  Separately, `DOWHILE`'s `RET LIST` consed its results and returned them reversed;
  both returns now `DREVERSE`.
- **`prolog2`: a user variable `?V`, and Lisp escapes that see the caller (N22).**
  `PRENAME1` renames a clause variable `X` to `(marker . X)`, and `PVARP` takes any list
  whose `CAR` is the marker for a renamed variable.  The marker was the atom `?V`, which is
  also a legal user variable, so every list *tail* starting with `?V` looked like a renamed
  variable: `(PQ (= ?V 5))` printed `(?V 5) = (5)`, and a clause using `?V` never bound it.
  The marker is now `*PVMARK*`, a cons made at load time (`(LIST '?V)`); no datum the user
  types can be `EQ` to it, and `ASSOC`/`MEMB` here are `EQ`.  The `LISP` and `IS` builtins
  `EVAL`ed their forms inside the solver, so a free `D`, `B`, `G`, `R`, `S` ... saw a solver
  local.  `PQ` now passes `(BINDENV GOALS)` -- the frame it was called from, a small integer
  -- to `PQUERY`, which binds it as `*PENV*`, and `PEVAL` evaluates with `(EVSTK F *PENV*)`:
  the forms see the caller's variables (a local of the function that called `PQ`) and
  nothing of the solver's.  `PQUERY` called directly uses its own caller's frame; with no
  `*PENV*` at all (`PSOLVE` called by hand) `PEVAL` falls back to `EVAL`.
- **Reloading `FUNC1` leaves `PUTD` and the current package alone (N23).** `FUNC1VARS`'s `P`
  command is bootstrap scaffolding: while `basic.img` is built, `FILEHEADER` is `basic1`'s
  print-only stub and `CURFILE` does not exist until `makef.lisp`, so `func1.lisp` installs a
  minimal `PUTD` (save, say `REDEFINED`, record in `CURFILEFNS`) and points `CURFILEFNS` at
  `CURFNS`; `debug2.lisp` later replaces that `PUTD` with the full one (which also clears
  `TRACED`, `VIRGINFN`, `ADVISED`, `BROKEN`).  But `(LOAD "func1.lisp")` in a running image
  ran the command again: the weak `PUTD` came back (so `UNBREAK` restored a stale definition),
  `CURFILEFNS` was pointed at `CURFNS` while `CURFILE` said `FUNC1`, and `CURFNS` was wiped.
  The three lines now sit in `(COND ((NULL ((SUBR . GETD) 'CURFILE)) ...))` -- the SUBR
  directly, because `FUNC1`'s own `GETD` answers `NIL` under `LDFLG`.  The bootstrap is
  unchanged (same `REDEFINED` messages); a reload skips them.
- **A reset inside `LOAD`, `READFILE` or `MAKEFILE` is cleaned up (N24).** K7 made an
  *error* inside them clean up, but a reset (list space exhausted, fatal stack overflow,
  `(RESET)` in a loaded file) unwinds straight to `L1`, which restores `LUNIN`, `LUNUT`,
  `SYSFLAG 6` and (via `rdreset_`) the `XCALL 3` end-of-file unit, but closes nothing.  So the
  `OPEN0` unit leaked -- after about 88 resets every `LOAD` said `CAN NOT OPEN` -- and
  `MAKEFILE` left GC messages off, its print limits (1000000/10000) in force and its `.tmp`
  file behind, silently.  Now each of the three, once its file is open, pushes a cleanup
  form on the global `*RESETLST` -- a `((LAMBDA ...) args...)` application with the unit,
  file name and saved settings as literal arguments -- and restores `*RESETLST` to its saved
  value when it returns (its `ERRORSET` guarantees that on an error).  `L1` re-enters `LISPX`
  after every reset (and once at startup), and `history.lisp`'s `LISPX` first calls
  `LISPX-RESET`, which runs what is still pending, newest first, each popped before it
  runs and each under `ERRORSET`, so a reset inside a cleanup cannot loop.  The cleanups
  close the unit and say `ABANDONED`; `MAKEFILE`'s also restores `SYSFLAG 1`/`6` and the
  print limits and deletes the `.tmp`.  `*RESETLST` is bound in `basic1.lisp`;
  `LISPX-RESET` reads it through `ERRORSET`, so an image without the binding cannot fall
  into an unbound-variable loop at the top level.  A consequence: calling `(LISPX)` by
  hand inside a `LOAD` abandons that `LOAD` -- a nested `LISPX` never returns to it anyway.
  **`LISPX` must bind no variable.** Every top-level form is evaluated inside its frame, so
  a `PROG` local there shadows the user's global of the same name: the first version of
  this fix kept the loop in `LISPX` with a local `E`, and a top-level `(SETQ E 5)` landed
  in that binding and was `NIL` again after the next reset (`n24-lispx-vars`).
- **`(OR)` is `NIL` (N25).** `AND` special-cases an empty argument list (`L18070`: `NIL`
  gives `T`), but `OR` (`L18140`) went straight to the "FSUBR arglist must be a list" check,
  so `(OR)` raised `Illegal argument (fsubr)  OR - NIL`.  It now returns at once when `ARG`
  is `NIL`; `ARG` is `IRES`, so the `NIL` is already the result.  Generated code -- `(CONS
  'OR clauses)` with no clauses -- is what hits it.
- **`REWIND` refuses the reserved units (N26).** G6 and F10 made the other I/O builtins
  refuse units 4 (`LUNSYS`, SYSATOMS), 5 (`LUNINS`) and 6 (`LUNUTS`), but `REWIND`
  (`L11080`) was missed.  With standard input from a file, `(REWIND 5)` went back to its
  start and replayed the whole session without end (thousands of times a second), and
  `(REWIND 6)` overwrote redirected output from the top.  It now sends those three to the
  `Illegal argument (subr1)` error before calling `rew_`; a unit the user opened still
  rewinds (`MAKEFILE` rewinds its own).
- **`CONCAT`/`PACK`/`UNPACK` keep a long pending line (N27).** `nchars_` builds its text in
  `PRBUFF`, so it copies the buffer to `BUFF` first and `L12440` copies it back -- but only
  `1..MARG`.  Since I2 a pending line can run to column 156, so after `PRIN1` of 100
  characters a `CONCAT` left the line's tail blank and a `PACK` left the packed text in it.
  Both loops now cover the whole 160-character buffer (`sizeof b_1.prbuff`).  `BUFF` is used
  elsewhere only by `TIME`/`DATE` as scratch, so the wider copy is safe.
- **The low-float-space warning names the right space, and `ERRORSET` catches it (N28).**
  `mkreal_` raised `ERRTYP 21`, `--- Argument not an array` -- I8's sibling, from the
  FORTRAN -- when float space ran low.  Floats live in the bignum end of the print-name
  area, so it is now 37, `--- Bignum/atom space almost exhausted`, as `MATOM` uses, and like
  `ARRUTL`'s exits since G2 it no longer replaces an error already pending.  Every warning
  raised inside a SUBR (34, 37) only sets `IBREAK`; it surfaces at the next `EVAL` (`L1600`).
  `ERRORSET`'s body was the single statement `(RETURN (LIST (EVAL ERRFORM)))`, so when the
  form's last act was the allocating SUBR, the next `EVAL` came after `ERRORSET` returned and
  the warning broke its caller.  `ERRORSET` (`debug1.lisp`) now stores the value in
  `ERRFORM` and returns it as a second statement, whose evaluation polls while the
  `ERRORSET` label is still on the stack; no new variable is bound, so the user's form sees
  nothing new.
- **Closing the selected output unit gives output back to the terminal (N29).** `XCALL 2`
  refused units 4, 5 and 6 (F10) but not the current `LUNUT`, so after `(OUTUNIT U)` and
  `(XCALL 2 U)` every value printed went to a closed unit and was lost until `(OUTUNIT T)`.
  When the unit being closed is `LUNUT` (and open), `XCALL 2` now writes a pending partial
  line into it with `terpri_` -- only when `PRTPOS > LMARG` and neither `IFLG1` nor `IFLG2`
  is set -- and then sets `LUNUT = LUNUTS`.  The input side already fell back: `rda1_`
  switches to the terminal when the selected input unit is gone.
- **`CHTAB` and `STRALLOC` use the substring's own first character (N30).** `CHTAB`
  (`L12720`) read the byte at the atom's own `PNP`: for a substring that is the first
  character of the whole string, not of the window (`(CHTAB (SUBSTRING "a(c" 2 2))` was 10,
  not 2, and setting a type through a substring changed the wrong character), and for an
  empty string or an array it is a neighbouring byte.  It now decodes with `getpn_`, like
  every other string operation, and refuses an array (`CAR` = `ARRAY`) or a zero-length
  name with `Illegal argument (subr2)`.  `STRALLOC` (`L12690`) already decoded with
  `getpn_`, but filled from the byte at `JB` even when the window was empty or `C` was an
  array, so `(STRALLOC 3 "")` gave whatever followed; that is now refused too (a length of
  0 still accepts any `C`).
- **History records only the top level (N31).** `history.lisp` redefined `READ` itself
  to append every datum to `*HLIST`, so with `(HIST ON)` data a program read, each form and
  the `STOP` of a `LOAD`ed file, and editor and break commands all became history: `(SETQ
  D (READ))` + `(SOME DATA)`, then `(REDO)`, re-ran `(SOME DATA)`.  The wrapper is now
  `LISPXREAD`, called only by `LISPX`'s loop; `READ` is the SUBR again (a Lisp `READ` is a
  `FNCELL` property, so an image built before this keeps its own until it is removed with
  `(REMPROP 'READ 'FNCELL)`).  `REDO`/`HFIX` typed at the top level are still intercepted
  there, so they re-run the form; typed in a break or the editor they are now ordinary
  calls.  And `REDO`/`HFIX` with no such entry returned `(INVALID PARAMETER)` as the form to
  run -- `Undefined function INVALID`; they return `'(INVALID PARAMETER)`, a form whose
  value is the message.
- **`(HIST RESET n)` keeps n entries (N32).** It kept the tail from position
  `LN - n`, one too early: `(HIST RESET 2)` after four entries kept three, and
  `(HIST RESET 0)` kept one.  The tail now starts at `LN - n + 1`; `n = 0` sets `*HLIST` to
  `NIL` rather than `RPLACA`ing the `TCONC` header to `NIL`, which would leave its tail
  pointer at the old last cell for the next `TCONC` to append to.
- **`(F IN G)` breaks, traces and advice can be undone and redone (N33).** `ADDINNAME`
  puts such a break or advice on an alias `F-IN-G`, substituted into `G`'s definition and
  recorded as `ALIAS` = `(G . F)` on the alias and `F` in `G`'s `NAMESCHANGED`;
  `REMINNAME` takes the substitution out again.  Three gaps: `UNTRACE` cleared `TRACED` on
  the list `(F IN G)` rather than on the alias (`THEINNAME` was missing), so a second
  `TRACE` returned `(NIL)`; `READVISE` and `REBREAK` reach the alias by name, and
  `ADDINNAME` returned an atom unchanged, so the advice or break went back on the alias
  while `G` still called plain `F`; and `UNBREAK1` ran `REMINNAME` even when the alias was
  still advised, so unbreaking dropped the advice from `G`'s calls.  `ADDINNAME` now
  re-establishes the substitution when handed an alias whose `F` is no longer in `G`'s
  `NAMESCHANGED` (and returns the alias unchanged if `G` no longer calls `F`), and
  `UNBREAK1` keeps the substitution while `(CAR (GETPROP FN 'ADVISED))` is set.
- **`ADVISE` keeps a break (N34).** `ADVISE1` binds `BR` to `(UNBREAK1 FN)` so that it
  advises the real definition rather than the `BREAK1` wrapper, but never broke the
  function again, so `(BREAK FOO)` then `(ADVISE FOO ...)` -- or `(TRACE FOO)`, which is
  three `ADVISE1` calls -- silently left `FOO` unbroken.  `UNADVISE1` already re-breaks with
  `REBREAK1`; `ADVISE1` now does the same on its normal exit and on the no-advice exit.  The
  break then wraps the advised definition, so `UNBREAK` leaves the advice in force.
- **`EVERY`, `SOME`, `MERGE` and `DSORT` apply the user's function outside their own
  frame (N35).** With dynamic scope, every variable a library function binds is visible to
  a function it calls.  These bound `X`/`FN1`/`FN2`, `A`/`B`/`COMPAREFN`/`MERGEROOT` and
  `DATA`/`SORTTMP1`/`SORTTMP2` around the call to the user's predicate or comparison, so
  one that used a free `X`, `A` or `B` saw the internal value: with `(SETQ X 5)`, `(EVERY
  '(1 2 3) '(LAMBDA (Y) (LESSP Y X)))` was `LESSP - (1 2 3)`.  Like `SUBSET` and `MAPCONC`,
  they now take `(BINDENV <first parameter>)` -- the frame they were called from -- and
  call the user's function with `APPLYSTK` there.  `EVERY` and `SOME` take it as an
  optional fourth argument `ENV`, so `NOTANY`/`NOTEVERY` pass their own caller's frame
  through; `MERGE---` takes it as a fifth (`MERGE` and `DSORT` supply it; without one it
  falls back to `APPLY*`).  The rule for any new library function that calls a
  user-supplied function: do it with `APPLYSTK` in the caller's `BINDENV`.
- **The editor follows `UsersGuide.txt` on `XTR`, command lists and `-n` (N36).** `(XTR
  (PRINT L))` and `(XTR PRINT)` are documented and answered `ILLEGAL COMMAND`: `XTR`
  splices its arguments in as edit commands.  They are a location, so `EDLOC` now rewrites
  them first: an element that is not an edit command (a number; `P PP OK STOP SAVE UP ! NX ?
  ??` or an atom with `DEEDITA`; a list headed by a number, one of `EDITS-INT`'s list
  commands or an atom with `DEEDITL`) becomes `F element`, and `E`/`F`/`S` keep their
  operand.  After a failing command, `EDMSG` cleared `EDCOM` and went on reading commands
  from the current input -- right at the terminal, but with a command list given to
  `EDITS`/`EDITF` it ate the rest of the script or `LOAD`ed file (at the terminal, to
  `EOF`).  `EDITS-INT` now sets `EDBATCH` when it was given commands, and `EDMSG` then ends
  the edit as `STOP` -- the original comes back, `EDITF` leaves the function unchanged --
  with `RETURN`, which (dynamic, like its `GO NEXT`) leaves `EDITS-INT`'s `PROG`.  And `-n`
  past the start of the list computed position `<= 0`, for which `NTH` returns a tail
  headed by `NIL`, so the current expression became `NIL`; it now says `LIST EMPTY`.
  `XTR` still cannot replace the top-level expression itself: it ends in `:`, which goes
  `UP` first.
- **A `match` segment with minimum 0 matches nothing at the end of the data (N37).**
  `MATCH`'s branch for an exhausted (atomic) datum only handled a pattern that is itself
  `(? ...)`/`(?? ...)` -- an atom datum taken as a one-element segment -- so a trailing
  segment *element* was never tried empty: `(MATCH '(A (? (0 T NIL V T))) '(A))` was `NIL`
  and left `V` unbound, while the same segment before a `B` matched `(A B)`.  When the
  datum is `NIL` and the pattern's first element is a segment, it now calls
  `MATCHA`/`MATCHP` with the rest of the pattern and no data.  And `MATCHA1`/`MATCHP1`
  accepted an exhausted datum only when no pattern followed (`(NULL M-P-)`), so two
  trailing min-0 segments failed; they now require `(MATCH M-P- NIL)`.  `*` and `**` still
  need at least one element.
- **Reloading `HISTORY` keeps `*HLIST` whole (N38).** `*HLIST` is a `TCONC` pair whose
  `CDR` must be the last cell of its `CAR`.  It was in `HISTORYVARS`, so `MAKEFILE` wrote it
  as an `RPAQQ` of two independent lists and `LOAD` rebuilt them unshared: afterwards each
  new entry was `TCONC`ed onto a detached cell and `??` never showed it.  `HISTORYVARS` is
  now `(*HIST (P (OR (BOUNDP '*HLIST) (RPAQ *HLIST))))`: the session's history is not
  written to the file, and loading the package sets `*HLIST` only when it is unbound, so a
  reload leaves the live history (and its shared tail) alone.  The general point: an
  `RPAQQ` cannot carry shared structure, so a variable that holds any must be initialised
  by a `P` command instead.
- **A rejected memory configuration says why (N39).** `main()` refuses `-a` below 100, `-s`
  below 500, `-p` below `-a` + 100 (`DPNP = NPNAME - NATOM` maps atom indices into `PNAME`),
  `-c` below `-a` + 1000, and `-c` + `-a` above 10^9 -- but said only `Invalid memory
  configuration (cells=... atoms=... stack=... pnames=...)`, and the `-p` rule was written
  down nowhere but in a source comment, so `CLAUDE.md`'s own example `-c200000 -a5000` (with
  the default `-p5000`) failed with no explanation.  The message now lists each rule that
  failed, the usage text states the rules, and its line about the number (it may be
  attached or the next argument, and the parser has long accepted both) is corrected.
  `CLAUDE.md`'s example is now `-c200000 -a5000 -p6000`.
- **The read-back print failure has its own message, and no half line leaks (N40).** M2
  made `PRIN1`, with `SYSFLAG 6` off, give up rather than print what will not read back,
  and raised `ERRTYP 9`, `--- Illegal argument (subr3)`, next to an argument such as
  `(PRINTLENGTH 10000)`.  Every `f4_prfail` site now raises `MAXMES+2`, `--- Cannot
  print for read-back`, the second entry of `xmess` (`NXMESS` = 2; `ERRORMESS` accepts
  `MAXMES+2`), so `(ERRORN)` is 42.  And when `prinat_` gave up on an array (M9) at the top
  level, `L2040` went to `L20`, which does not flush, so the half line before it --
  `MAKEFILE`'s `(RPAQQ ABV ` -- stayed in `PRBUFF` and came out on the terminal in front of
  the message.  After `prinat_`, an array failure now goes through `L18` (`terpri_` into
  the file being written), as the depth and length failures do; the cycle failure (N7)
  does the same, though nothing is pending there in practice.  The third point of the
  report, `Documentation/UsersGuide.txt:430` calling `SYSFLAG 6` "unused", is left as it
  is: `Documentation/` is read-only historical material.  `SYSFLAG 6` is the truncation
  flag: `T` (the default) prints `---`/`...` graphics, `NIL` makes truncation this error.
- **A `%` at the end of a line continues the token (N41).** `SHIFT` reads the character
  after a `%` (`CHT` 23) and makes it type 10.  When the line ended right after the `%`,
  `L1200` delivered the end-of-line separator (`CHT` = 0) over the pending escape, so
  `(QUOTE AB%` / `CD)` read as `AB`: the escape silently gone, the line end still ending the
  token.  (Before K1 the escape applied to the card's padding blank and gave `"AB "`.)  No
  atom can hold a line end, and a string spanning one already drops it (`"abc` / `def"` is
  `"abcdef"`), so in the token scanner (`TOKMOD`) the escape is now spent on the line end:
  `L1200` marks it sent without delivering it, clears the pending escape and reads on, so
  `AB%` / `CD` is `ABCD`.  The next line's first character is read normally -- a `(` there
  still opens a list.
- **`LOAD` says when it changes the current package (N42).** `FILEHEADER` calls
  `CURFILE`, so `LOAD` leaves the loaded file's package current.  That is documented
  (`DevelopmentProcess.txt`) and the workflow depends on it -- load a package, go on
  defining into it, `MAKEFILE` it -- so it stays: restoring the old package would only move
  the silent omission to the other side.  But it was silent: after `(CURFILE MYPKG)` and
  `(LOAD "quote.lisp")`, new `DEFINEQ`s went into `QUOTEFNS` and a later `MAKEFILE` of
  `MYPKG` left them out without a word.  `LOAD` now notes `CURFILE` on entry (through
  `ERRORSET`: it is unbound early in the bootstrap) and, after a successful load that
  changed it, prints `CURRENT PACKAGE NOW QUOTE - WAS MYPKG`.
- **`COMPILE` (ifdo.lisp) leaves quoted data alone (N43).** `COMP2` walked the whole
  definition and rewrote every `(IF ...)`, `(DO ...)` and `(ITP ...)` it met, so
  `'(IF A THEN B)` in a compiled function became `'(COND (A B))`.  An element of the form
  `(QUOTE x)` is now copied as it is, unless `x` is a `LAMBDA` or `NLAMBDA` expression --
  code passed as data, as in `(MAPCAR L '(LAMBDA (Y) (IF ...)))` -- which is still compiled.
  An uncompiled `IF` still runs (it is an `NLAMBDA`), so the exception only keeps the speed.
- **`MAKEFILE` leaves an unbound variable out (N43).** `MAKEF-VARSX` took a variable's
  value through `MAKEF-EVAL`, whose `ERRORSET` turns "unbound" into `NIL`, so an unbound
  package variable was written as `(RPAQQ X NIL)` -- loading the file bound a variable that
  had no value -- and `MAKEFILE` said `COMPLETE.`.  It now calls the `ERRORSET` itself
  (through `APPLYSTK` in `AL`, as before, so the lambda's own `X` and `V` are not what it
  sees), writes nothing for an unbound variable and prints `X IS UNBOUND - NOT WRITTEN` on
  the terminal.  The variable stays in `pkgVARS`, so the file still lists it.
- **`OPEN` and `CLOSE` reject a unit that is not a number (N43).** `UsersGuide.txt`
  (530-543) documents `(OPEN file io no)` and `(CLOSE file)`, the association of a symbolic
  name with a logical unit on systems without symbolic file names.  This build has no such
  association; the functions (`makef.lisp`) are `(OPEN unit file OLD|NEW
  FORMATTED|UNFORMATTED)` and `(CLOSE unit)`, and called as documented they returned `NIL`
  -- `XCALL 1`/`2` refuse a non-number unit without a word.  `Documentation/` is read-only,
  so the functions say it instead: a non-number unit is now `SYSERROR` 10 (`OPEN`) or 7
  (`CLOSE`), naming the argument.  A file that cannot be opened still gives `NIL`, which
  `SYSIN`/`SYSOUT` test for.
- **`HELP` talks to the terminal and can be left (N43).** `HELP` (`debug1.lisp`, called by
  `DEFINE` on a bad defining form) had no exit but `(RESET)`, and its `(PRINT x T)`,
  `(PRIN1 x T)` and `(READ T)` lost the `T` -- `PRIN1` and `READ` take no unit -- so it used
  the current units.  Called during a `LOAD` it took the loaded file's forms as its commands
  and, at the file's end, prompted forever.  It now saves and switches both units with
  `(OUTUNIT T)` / `(INUNIT T)`, reads and evaluates on the terminal under `NLSETQ`, and on
  `OK` restores the units and returns `NIL`, so the `LOAD` resumes where it was.
- **`PRINTA` writes the `ARRAY` call (N43).** `PRINTA` (`printa.lisp`) printed the
  `SETI`/`SETR`/`SETA` calls that fill an array but not the call that creates it, so its
  output reloaded only where the variable already held an array of the same shape.  It now
  prints `(SETQ var (ARRAY s si sf))` first, from a copy of `ARRAYSIZE`'s list -- the
  function goes on to `RPLACA` that list into the pointer count.  `SETQ` rather than `RPAQ`,
  so the variable is found the same way the `SETA` lines after it find it.
- **`EDITF`'s value is the function's name, on purpose (N43).** `UsersGuide.txt:652` says
  `(EDITF fn edcom)` has the value `NIL`; `EDITF` (`edit.lisp`) ends with `(RETURN FN)`,
  which is what InterLisp's `EDITF` returns too, and it confirms at the terminal which
  function was edited.  The code is left as it is and `Documentation/` (read-only) keeps its
  old wording: this note is the record of which one is right.  `EDITS` returns the edited
  expression and `EDITP` the property list, as documented.
- **`RPLSTRING` tests the start before it moves (N44).** `RPLSTRING` (`L15130`) added the
  start position to the byte offset `JB` and only then tested what was left of the length.
  A float start of `3.0E9` comes back from `getnum_` as 2**31-1, so `JB + I - 1` overflowed
  a signed int -- harmless (the next test went home) but undefined behaviour, reported by
  UBSan.  `I - 1 >= IPL` is now tested first; every start past the end returns the string
  unchanged, as before.  A float start is still truncated (`2.5` is 2), as `getnum_` does
  for every builtin.  The case only fails on the pre-fix code under `make testdebug`.
- **A substring is a file name too (N45).** A substring's own print name is empty: its
  characters are in the string it is a substring of.  `mkcha_`, which turns a name into C
  characters for `OPEN0` (`openf_`) and `XCALL` 1, 4 and 5, read `PNP` directly, so
  `(OPEN0 (SUBSTRING "xfile" 2) ...)`, a rename and a delete all refused a substring name.
  It now decodes the atom through `getpn_`, as every string operation does (the dead
  `FORTRAN_LIB` branch still reads `PNP`).
- **`ROLLOUT` fails when its writes do (N45).** `f4_write` ignores `putc`'s result, and
  `rollou_`'s closing `rew_` (`rewind`) clears the stream's error flag, so `ROLLOUT` to a
  unit opened for input -- or onto a full disk -- wrote nothing and returned the unit as
  though the image were saved; `SYSOUT` then printed `SAVED`.  `rollou_` now clears the
  flag before the first write (`f4_clrerr`), and before the rewind asks `f4_wrerr` --
  `ferror`, then `fflush` and `ferror` again so a failure still in the buffer counts -- and
  returns nonzero.  `ROLLOUT` makes that error 7, as G6 does for a unit that is not open.
- **`FIX`, `IQUOREM` and `SETI` no longer saturate a large float (N45).** `getnum_` (through
  `gtreal_`) turns a float beyond the integer range into +/-2**31-1, and these three used it
  silently: `(FIX 3.0E9)` was `2.1474836E9`, `(IQUOREM 3.0E9 7)` divided 2147483647, `SETI`
  stored 2147483647.  `IQUOREM` (`L12205`) -- and `FIX`, which is `(CAR (IQUOREM N 1))` in
  `basic2.lisp` -- now notices an argument with `|x| >= BIGMAX`, truncates both, divides in
  double with `fmod`, and makes each part with `mknum_` if it fits and `mkreal_` if not: an
  integer that large is a float in this system anyway (`(FIX 2.0E9)` was already `2.E9`).
  A divisor that truncates to 0 is still error 8.  `SETI` (`L15144`), whose slot cannot
  hold the value, makes it error 9.  Other users of `getnum_` (indices, unit numbers)
  keep the saturation: their range checks reject the saturated value anyway.
- **`IOTAB` refuses a fractional value; `SYSFLAG` takes only `NIL` or `T` (N45).** `IOTAB`
  (`L12730`) took its value through `getnum_`, which truncates, so `(IOTAB 8 78.9)` set the
  right margin to 78 without a word.  A float value must now be a whole number
  (`gtreal_`'s value equal to `getnum_`'s); a whole one stays legal because an integer past
  the small range is a float, and `(PRINTLEVEL old)` must take one back.  `SYSFLAG`
  (`L16070`) refused only atoms *after* `T` (`TEMP1 > T`), so every builtin's name, which
  comes before `T` in `SYSATOMS`, was a legal flag value -- and the C tests the flags two
  ways, `DREG(4) == T` for upshift and `== NIL` / `!= NIL` for the rest, so such a value was
  on for some and off for others.  It now takes `NIL` or `T` only, and the two tests agree.
  Both functions' first argument already refused a float.
- **The `MAP` functions test the A-stack before they write it (N45, defensive).** `MAP` and
  `MAPC` (`L12230`) take four A-stack slots and `MAPCAR` and `MAPLIST` (`L12320`) six, and
  write them before the first `fpush_` compares `IP` with `JP`.  Not reproduced, and
  probably unreachable: a `MAP` function is reached through `EVAL`, which keeps a 150-slot
  margin, or through a chain of `APPLY`s, which overflows the `JILL` stack first (`Fatal
  parameterstack overflow` at depth 353 with the default `-s`, ASan-clean at every depth),
  and a `MAP` function cannot call itself without an `EVAL`, since it hands its function
  one argument.  Both entries now test the room first and, short of it, go to `L25090` --
  the `Stack overflow` that `fpush_`'s label 16 leads to.  There is no regression case:
  nothing found can reach the test.
- **Advice given after `UNADVISE` starts a fresh list (N46).** `ADVISED` is `(original .
  advice-list)`; `UNADVISE1` (and `UNTRACE`) restores the definition and sets the `CAR` to
  `NIL`, keeping the list for `READVISE`.  `ADVISE1` appended to whatever list it found, so
  on a function no longer advised it `RPLACA`d the new original into the stale list and
  `NCONC1`d the new advice after the old.  The function carried only the new advice, so
  nothing showed until `UNADVISE` + `READVISE` replayed everything: `UNTRACE`, `TRACE`,
  `UNADVISE`, `READVISE` traced every call twice, and advice that had been replaced came
  back.  When it finds the `CAR` `NIL`, `ADVISE1` now also `RPLACD`s the list to `NIL`.
  `TRACE`'s second and third `ADVISE1` calls find the `CAR` set and append, and
  `READVISE` removes the property before replaying, so neither is affected.
- **`*RESETLST` is unwound by `ERRORSET` and the break loop too (N6, secondary).**
  `TRACE-PRINT`, `BREAK-BT` and `EDITPR` printed under `(PRINTLEVEL (PRINTLEVEL n) body)`,
  which puts the user's `PRINTLEVEL` back only if *body* returns; an error or Ctrl-C
  inside left it at 3 (or the editor's depth) for the rest of the session.  `*RESETLST`
  already held cleanup forms, but only a reset ran them (`LISPX-RESET`).  Now:
  `RESET-DRAIN mark` (`debug1.lisp`) pops and runs, each under `ERRORSET`, the entries
  pushed since `mark` -- and does nothing if `mark` is not a tail of `*RESETLST`, so it can
  never run an outer cleanup.  `ERRORSET` remembers `*RESETLST` on entry (`ERRMARK`) and
  drains to it at its `ERRORSET` label; `BREAK11` does the same at `BREAK11LOOP` (`BRKRS`),
  which `!` in an inner break reaches by `GO*`; `LISPX-RESET` is `(RESET-DRAIN NIL)`.
  `PRINTLEVEL-PUSH n` sets the level and pushes `(PRINTLEVEL old)`, returning the mark the
  caller drains to when it finishes normally.  `LOAD`, `READFILE` and `MAKEFILE` push
  their entry *before* their own `ERRORSET`, so that `ERRORSET` never runs it; they restore
  `*RESETLST` themselves, as before.  The rule for new code: push on `*RESETLST`, keep the
  old value, and on a normal return drain to it (or restore it, having cleaned up).
- **Audit: raw integers in roots across an allocation (N1 follow-up).**  Every assignment
  to `ARG`..`I2CONS` (including `TEMP1`-`TEMP3`) and every store on the A-stack in
  `lispf41.c` and `lispf42.c` was checked against the rule under Garbage Collection.  The
  F-stack (the `IP` side: return labels, saved `IP`/`JP`/`TOPS`) is not a root and was left
  out.  One instance was changed: `nchars_` pushed the caller's `PRTPOS` raw, and in
  `CONCAT`/`PACK` mode `prin1_` reaches `matom_` through `terpri_`; it is now pushed as
  `PRTPOS + NUMADD` and decoded at `L12440` (a failed pop leaves `PRTPOS` as it is).  It had
  come back unchanged only because a value of 1..160 is the index of a permanent builtin
  atom (the first 173 atoms are `SYSATOMS`' function table).  Left as they are, with the
  reason: the `MAP` functions' mode code 1-4 on the A-stack (atoms `NIL`..`DATE`, which no
  collection moves); `PACK`'s length in `ARG2` and the frame index `EVALA`/`APPLYA` decode
  into `TEMP1` (never read after the allocation that may follow -- the "relocated" garbage
  value is dead); `PRIN0`'s failure report (the raw `LEVELM` goes straight through
  `mknum_`); and `RPTQ`'s counter, `PUTPROP`'s and the `AND`/`OR` walkers' cell pointers,
  which are pointers.  No other builtin holds a raw number in a root across an allocation.
  Nothing found can reach the `nchars_` case, so it has no regression case.

---

### Eleventh bug-fix pass (2026-12-04)

`.blake/Bugs-10.md`, one commit per finding: the two Criticals (P1, P19), then the two
Highs and three Mediums (P2, P3, P4, P5, P21), then the other six Mediums and four Lows
(P6-P8, P20, P22, P23; P9, P11, P24, P26), then the rest (P10, P12-P18, P25, P27).

- **`READ` lost the rest of a list when a collection ran inside it (P1).** See "The other
  half" under Garbage Collection.  `iread_`'s `sn` was a C `static` across `ratom_`;
  `matom_` and `mkreal_` compact list space.  A file of three float lists loaded as
  `LOADED` with the third list 587 long instead of 1500.  `sn` is pushed on the A-stack
  across the call; if the A-stack is full the push does not happen, and `iread_` leaves by
  K5's overflow exit rather than pop a slot it did not push.
- **A token longer than `ABUFF` overflowed it (P19).** `shift_`'s `L1001` stored each
  character with `++abup1; abuff[abup1-1] = chr` and no bound; `ABUFF` is `IOBUFF` = 160
  words.  A token used to end at the card edge, so it could not get there; K1 (a cut card
  continues the token) and N41 (a `%` at a line end continues it) removed that limit, and
  a string is flushed to `PNAME` only at a line end.  161 characters on one line ran on
  through `RDBUFF`, `PRBUFF`, `BUFF`, the message table and the `pname` pointer.  A full
  buffer is now moved to `PNAME` before the store: inside a string (`rd_instr`) it is
  appended to the string, exactly as entry 3 does at a line end; in any other token it
  starts a string (`rd_longtok`) that later full buffers are appended to and that
  `ratom_` returns at `L5100`.  So **a name of more than 160 characters reads as a
  string**, not a literal atom -- the same answer `PACK` gives for one -- upshifted if
  `SYSFLAG 4` is on, as the atom would have been.  A numeric token that long is still a
  number (the scanner does not use `ABUFF`), and the string started for it is garbage.
  Both flags are cleared by `rdreset_()`.  `tests/cases/p19-longtoken.sh`.
- **A `FUNARG` applied through `APPLY` had its arguments evaluated twice (P3).** The
  `FUNARG` entry (`L1818`) cleared `aplyfl` before re-entering `L1671`, so the function
  inside the block evaluated an argument list that `APPLY` had marked as values already.
  `(APPLY closure (QUOTE (A)))` and `(MAPCAR list closure)` only worked for
  self-evaluating arguments.  The assignment is gone: from `EVAL` the flag is already
  false, from `APPLY` it has to stay true.  `tests/cases/p3-funarg-apply.lsp`.
- **`IQUOREM` left its quotient dangling (P4, a regression of N45).** The large-operand
  path made the quotient, held it in a C local, and made the remainder; the second
  `mkreal_` can run `garb_(2)`, which left the first float unmarked in free space with the
  result pointing at it.  Both now wait in `TEMP1`/`TEMP2`.  An instance of "The other
  half" under Garbage Collection.  `tests/cases/p4-iquorem-gc.sh`.
- **Pretty-printing a call of a function defined as a number crashed (P21).** `prin1_`'s
  line-break entry (`L3000`) asks whether the head of a sublist is a comment function --
  `get_(head, FNCELL)` with `CDR == QUOTE`, i.e. `(FSUBR . QUOTE)` -- and took the `CDR`
  of whatever `get_` returned.  After `(PUTD (QUOTE FOO) 5)` that is a number.  It now
  skips the test for anything above `NFREET`.  `tests/cases/p21-pp-number.lsp`.
- **An image saved inside `LOAD` replayed the cleanup at every start (P5, a regression of
  N24).** `SYSOUT` rolled out with the enclosing `LOAD`/`READFILE`/`MAKEFILE` cleanup
  entry still on `*RESETLST`, and an image begins with a reset, which drains the list:
  `file - ABANDONED` every time, or for `MAKEFILE` an `(XCALL 5 "<file>.tmp")` and that
  run's print settings.  `SYSOUT` (`makef.lisp`) now sets `*RESETLST` to `NIL` around
  `ROLLOUT` and puts it back; the `ROLLOUT` runs under `ERRORSET` so the list is restored
  when the write fails too, and the failure is passed on with `ERRORB`.  **A saved image
  has no file operation in progress** -- anything new that keeps unwind state in a global
  has to be emptied the same way.  `tests/cases/p5-sysout-in-load.sh`.
- **`CONCAT`/`PACK`/`UNPACK` were corrupted by a collection in mid-print (P2).** In that
  mode `terpri_` adds each finished line to the string with `matom_`, which can run
  `garb_(3)` -- inside `prin1_`, whose list cursor (`x`, `x2`) and `prinat_`'s `PNAME`
  offset (`jb`) are C statics.  A text wider than one line came back with wrong characters,
  or the printer followed its stale cursor down the free list until print-name space was
  gone.  **The printer now never collects.**  `ccprint_()` (`lispf42.c`, after `nchars_`)
  does the printing for all three: while `cc_defer` is set, `terpri_` applies `matom_`'s
  own space tests first and, if `matom_` would collect, drops the text and sets `cc_short`;
  `ccprint_` then undoes what `nchars_` did, runs `garb_(3)` with the argument in `ARG3`
  and the cursor in the caller's register, and prints again from the start.  A second pass
  that still does not fit is the real shortage and raises 33 or 37 as `matom_` would;
  `matom_` skips its "almost exhausted" collection while `cc_defer` is set.  `UNPACK`'s
  one-element list, which used to be known only to a C local, is in `TEMP2`.  Anything new
  that prints in `IFLG2` mode must go through `ccprint_`.  `tests/cases/p2-concat-gc.sh`.
- **A dotted tail was printed with the previous element's quote marks (P20).** `glnkw`, the
  quotes owed to the next element, is set by UNKWOTE per element and only read by
  `prinat_`; the tail and the `---` mark reach `prinat_` at `L5160` without UNKWOTE.  It is
  zeroed there.  `tests/cases/p20-dotquote.lsp`.
- **`ROLLIN` accepted more floats than the new `-a` can address (P22).** Float pointers are
  `(NFREET, NFREET+NATOM]`, so a system holds at most `NATOM-3` floats whatever `-p` is.
  `rollin_` now refuses an image whose float slots in use (`npnamo - numbpo + 1`) exceed
  that; before, the excess was relocated into the cons-cell range.  `ROLLOUT` does not
  compact floats, so the count can include garbage -- `(RECLAIM 2)` before `SYSOUT` if an
  image must reload under a much smaller `-a`.  `tests/cases/p22-floatimg-small-a.sh`.
- **A long fraction was lost (P24).** `ratom_` scales the fraction by `div2`, which was a
  `real`: +Inf after 39 digits, so the fraction became 0, and Inf/Inf past 308.  It is a
  `doublereal`, and once the fraction holds 30 significant digits further ones are read
  but not accumulated.  `tests/cases/p24-long-fraction.lsp`.
- **A quote directly before `)` ate the parenthesis (P26).** `iread_`'s `L230` puts `BRLEV`
  back when the quote's argument turns out to be a close, because the `)` belongs to the
  list -- but for a plain `)` nothing gave it to the list (for `]`, `BRFLG` makes `ratom_`
  deliver virtual closes).  `L230` now sets `rd_reclose`, and `ratom_` delivers one more
  `)` at its next call.  `(A ')` is `(A (QUOTE NIL))`.  `tests/cases/p26-quote-paren.lsp`.
- **`MAPCAR` and `MAPLIST` returned their argument when it was not a list (P11).** `L12300`
  ended the result with `SETCDR(tail, ARG)`, and `ARG` is whatever stopped the walk: the
  non-list argument itself, or a dotted tail.  It stores `NIL`.
  `tests/cases/p11-mapcar-nonlist.lsp`.
- **Space exhaustion inside `READ` blamed something else (P9).** `mkreal_` returns 0 and
  `matom_` `NIL` when their space is empty and leave `IBREAK` pending; `READ` (`L10100`)
  surfaced only 12 and `MAXMES+1`, so 25/33 fired at the next `EVAL`.  It raises them
  itself now (not the warning 37 -- the datum is good then).  And `LOAD-LOOP`
  (`makef.lisp`) binds `ERRFLG` to `T`: it runs under `(ERRORSET ... NIL)`, which silenced
  every error raised by its own `READ` -- including N15's end-of-file-inside-a-form -- so
  `LOAD` said `ABANDONED` and nothing else.  Errors in the file's forms were always
  printed (they run under `EVALA`, outside that binding).
  `tests/cases/p9-read-exhaust.sh`.
- **No file write was checked (P23).** `auxillary.c` keeps a per-unit `wr_failed` flag:
  set when a `putc` fails or when the flush that `f4_rewind` and `f4_close` perform fails
  (the flag has to be separate from the stream's, because `rewind` clears that and
  `MAKEFILE` rewinds before it closes); cleared by `f4_open`.  `f4_close` closes the unit
  regardless and returns 2 if anything was lost, `(XCALL 2 n)` then answers `NIL`, and
  `MAKEFILE` checks its `CLOSE`: `CAN NOT WRITE <file>.tmp`, `ABANDONED`, the temporary
  deleted and the previous file untouched -- which is what N14's write-then-rename was
  for.  Other output written with `OUTUNIT` is as safe as its caller's check of `CLOSE`.
  `tests/cases/p23-makefile-full.sh`.
- **`(TRACE CONS)` traced the trace printer (P6, a regression of N6's secondary fix).**
  `TRACE-PRINT` calls `PRINTLEVEL-PUSH` and `RESET-DRAIN`, ordinary Lisp built on `CONS`,
  `CAR`, `CDR` and `LIST`.  It now binds `*TRACING` (a `PROG` variable, so the binding is
  dynamic and an error unwinds it) and returns at once when entered with it set: nothing
  the printer calls is traced.  Tracing `SETQ`, `COND` or `PROG` still loops, as it does
  in the shipped build -- the guard itself is written with them.
  `tests/cases/p6-trace-builtins.sh`.
- **`RETURN` was swallowed by a wrapper's own `PROG` (P8).** `RETURN` is dynamic: it leaves
  the nearest `PROG` on the stack.  `ERRORSET` (so `NLSETQ`, `ERSETQ`) and `MAP2C`,
  `MAP2CAR`, `MAPCON`, `MAPCONC`, `SOME`, `EVERY`, `SUBSET` are written with a `PROG`, so a
  `RETURN` in the protected form or the functional argument ended only that.  Each now
  sets a flag (`ERRDONE`, `MAPDONE`) on every exit of its own and, when its `PROG` comes
  back without it, re-issues `(RETURN value)` from outside the `PROG` -- which reaches the
  caller's.  **A library function written with `PROG` that evaluates caller code needs
  this**; `MAPC` and `MAPCAR` are C and never had the problem (`RPT` was C then; it is
  Lisp since the twelfth pass and follows this rule).
  `tests/cases/p8-return-through.lsp`.
- **A broken function saw the break loop's `COM` and `AL` (P7).** `BREAK11` evaluates the
  function body and whatever is typed at the break inside its own `PROG`, so its locals
  shadow the function's parameters and the globals of the same name.  The two with
  ordinary names are now `*BRKCOM` and `*BRKAL`.  The rest (`BRKEXP`, `BRKWHEN`, `BRKFN`,
  `BRKCOMS`, `*BRKEVAL`, `BRKRS`, `!VALUE`) keep their names and stay visible: `!VALUE` is
  documented as readable at the break, which is why the body is not simply evaluated
  with `EVSTK` in the caller's environment.  `tests/cases/p7-break-locals.lsp`.
- **Text built by `CONCAT`/`PACK`/`UNPACK`/`NCHARS` carried the terminal layout (P10).** In
  `IFLG1`/`IFLG2` mode there are now no lines: `prin1_`'s LINEBREAK entry (`L3000`) only
  hands the buffer over when it is within 20 columns of the margin and continues with one
  blank; `terpri_`'s `CONCAT` branch and `prinat_`'s `L915` restart at column 1 instead of at
  `LMARG`.  The result no longer depends on `(IOTAB 7)`/`(IOTAB 8)`.
  `tests/cases/p10-concat-layout.lsp`; `p2-concat-gc`'s reference length went from 831 to
  772 with it.
- **`EDITF`'s second `SAVE` installed the pending edit (P12).** `SAVE` restores the
  definition with `(PUTD FN FN-COPY)`, right when the definition itself was edited in
  place; when an `EDIT-SAVE` existed, that was what was edited and `FN-COPY` was a copy of
  it.  `SAVE` now leaves the definition alone in that case.
  `tests/cases/p12-editf-save.lsp`.
- **Editor commands that did not check their operands (P13).** `(R x y)` was `DSUBST`,
  which also replaces a matching *tail*; it is now `EDSUBST` (new, in `edit.lisp`), which
  replaces elements only.  `LO`, `BO`, `RO` and `RI` refuse an element that is not a list
  -- they used to take an atom's value and property list as "the list", and `BO`/`RO`
  `NCONC`ed onto the property list.  `BI` refuses m < n and a second index past the end.
  `NX` says `LIST EMPTY` instead of making `NIL` the current expression.  Not changed:
  `NX` and `UP` find the current element with `MEMB`, so with the *same atom twice* in a
  list they find the first one; the editor's chain records elements, not positions.
  `tests/cases/p13-editor-checks.lsp`.
- **The editor's `E` evaluated inside the editor (P14).** `EDITS`, `EDITF` and `EDITP` now
  bind `EDENV` to `(BINDENV <their first parameter>)`, the environment they were called
  from, and `EDITS-INT` evaluates an `E` form with `(EVSTK form EDENV)`.  `EDENV` has a
  global value of 0 (the top level) for a direct call of `EDITS-INT`; `edit.lisp` gained
  an `EDITVARS` list for it.  `tests/cases/p14-editor-e.lsp`.
- **`(F IN G)` went dead when `G` was redefined (P15).** `PUTD` (`debug2.lisp`) cleared
  `G`'s own state but left `G`'s `NAMESCHANGED` list and the `F-IN-G` alias atoms' `ALIAS`,
  `TRACED`, `ADVISED`, `BROKEN` properties, so `ADDINNAME` believed the substitution was
  still in the (new) definition.  `PUTD` now clears each alias named in `NAMESCHANGED`,
  takes it off `ADVISEDFNS`/`BROKENFNS`, and removes the list.
  `tests/cases/p15-in-redefine.lsp`.
- **Labels in a `DO` body (P16).** `DOWHILE` (`ifdo.lisp`) generates
  `(PROG vars LOOP (COND ((NULL test) (RETURN ret))) body... AFTER after (GO LOOP) END
  (RETURN ret))`, the body at `PROG` level, where it used to sit inside a `COND` clause or
  a `PROGN`.  For `RET LAST`/`RET LIST` the last body form supplies the value.  (`APPEND`
  takes two arguments here -- a third is silently dropped.)
  `tests/cases/p16-do-labels.sh`.
- **`prolog2`: a cut in a query (P17).** `PQUERY` maps a top-level `!` goal to `(CUT 0)`
  -- tags are handed out from 1, so no clause owns 0 and the cut prunes every goal to its
  left in the query -- and clears `*PCUT*` when the solver returns.
  `tests/cases/p17-prolog-query-cut.sh`.
- **`ROLLIN` trusted the register area and the saved `NUMADD` (P25).** After reading the
  82-word area (`ARG` .. `DREG(7)`) `rollin_` now requires: `NARGS` 10, `NIL` 1, `IOBUFF`
  160, `MAXLUN` 99, the three reserved units 4/5/6, `MAXPAR` 3, `ITABWG` 8 (the values
  `init1_` sets; at start-up `rollin_` runs before `init1_`, so they are compared with
  constants); every system atom `A000`..`FSUBR` inside `1..NATOMP` and the dispatch
  boundaries in order; the units, margins and positions inside their ranges; each `DREG`
  `NIL` or `T`.  The ten registers are set to `NIL` (the image starts with a reset, which
  clears them anyway, and until then they are GC roots).  A failure is `Image file is
  corrupt (bad register area)` and exit 1, like a bad table.  In the header, the sign
  tests now come before the size tests that subtract those words, and the saved `NUMADD`
  is bounded on both sides from `NFREET`, `NATOMP` and the 200 000 000 ceiling.  Not
  detectable: a system atom changed to *another valid atom* -- the image is then a
  different Lisp, and can loop.  `tests/cases/p25-image-area.sh`.
- **A right margin of 3 or less sent the left margin negative (P28, found while fixing
  P25).** `prin1_`'s `L5040` caps a sublist's left margin at `MARG - 3`; `(IOTAB 8 1)` is
  legal, and the next line then began at `PRBUFF(-2)`.  Clamped to 1, as E14 clamped the
  `PROG`-label outdent.  `tests/cases/p28-tiny-margin.sh`.
- **A cell collection wrote an empty line into redirected output (P27).** `garb_`'s
  epilogue switched to `LUNUTS` for its message only after the `terpri_()` in front of
  it.  It switches first.  `tests/cases/p27-gbc-blank-line.sh`.
- **P18, the small items.** Fixed, one commit each: `MAKEFILE` leaves a function with no
  definition out of the `DEFINEQ` and warns (`MAKEF-FNSX`); `HFIX` answers
  `(NOT EDITABLE)` for an atom entry instead of recording `NIL`; `NOT` is defined in
  `BASIC2`; `IOTAB 1`/`5` refuse the terminal units the wrong way round and the `SYSATOMS`
  unit; `ARRAY` takes a `NIL` second or third size as 0; `PROG` sets its second A-stack
  slot to `NIL` at once.  Deliberately left: `(LOAD file T)` making `GETD` answer `NIL`
  is how `LDFLG` suppresses the redefinition bookkeeping; the prerequisite `READFILE`
  lines are relative to the current directory because nothing here knows a file's
  directory; a batch `EDITS` edits in place by contract (`EDITF` depends on it);
  `SATTACH` and `static`'s `PROGS` behave as their (thin) documentation allows; the
  `ARGS` of a traced FSUBR's wrapper and `ADD1VAR`'s own parameter are one name each; the
  raw `SYSERROR` SUBR cannot raise an error about its own argument without recursing,
  and `mess_` clamps.

### Twelfth pass: Interlisp-manual conformance (2026-12-04)

`.blake/UnmatchedFunctionality.md` compares LISPF4 with the October 1978 Interlisp manual.
Its 32 Priority 1 items -- wrong values, damaged structures, forms silently ignored -- are
fixed here; the `u`-series cases in `tests/` cover them.  Two are in C, the rest in Lisp.

- **`RETURN x` after a SUBR argument error supplies the value (U1.17).** `L1712`/`L1713`
  build a block on the `JACK`/`JILL` stack for every SUBR call, and only the normal exit at
  `L998` drops it.  A SUBR that rejected an argument went to `L25000`-`L25040` and on to
  `L2400` with that block still on top; `SYSERROR` ran above it and returned to the SUBR's
  caller with the dead block in place.  The caller -- `R-8`, storing an evaluated argument
  -- took it for its own, found "all arguments evaluated" and dispatched the failed SUBR
  again, so the break's `RETURN 7` raised the same error instead of supplying 7.  `L25045`
  now pushes return channel 19 (= `L998`) before `L2400` when the top block has the shape
  the SUBR call left (`JACK(TOPS) = 0`, form slot `SFORM` from `EVAL` or the SUBR atom from
  `APPLY`).  A non-local exit (`GO* ERRORSET`, `!`) unwinds `IP` itself.  Errors that reach
  `L2400` by another route (array subscripts 21/28, the keyboard interrupt 26, environment
  errors 18) are unchanged.
- **`ASSOC`/`SASSOC` answer NIL when the list ends in a non-list (U1.11)** (`L12659`,
  `L12719`); they returned the tail the walk stopped on.  **`(RPLACD NIL NIL)` is allowed
  (U1.14)**, as the manual says; anything else into NIL is still an error.
- **The top level catches a stray `RETURN` (U1.9).** `RETURN` is dynamic: it leaves the
  innermost `PROG` on the stack, whoever wrote it, and `ERRORSET`, `EDMSG` and others are
  built on that.  At top level the innermost `PROG` was `LISPX`'s own, so `(RETURN 5)`
  ended the top level (`--- LISPX drop-thru`).  `LISPX` now evaluates each form inside a
  `PROG` of its own with a done-flag, and reports error 6 (`RETURN outside PROG`) when the
  form left it early.  A `RETURN` in a function called from somebody's `PROG` still leaves
  that `PROG` -- that is the design, not a defect.  `LISPX` clears its value variable before
  each read; holding the last value there kept a dead array alive across a collection
  (`n1-array-gc`).
- **`RPT`, `RPTQ` are Lisp now (U1.7).** The SUBR could not bind `RPTN`.  `RPT` is
  `(LAMBDA (RPTN RPTX ...) ...)` and `RPTQ` a nospread NLAMBDA that runs all its forms;
  both evaluate in the caller's dynamic environment, so only `RPTN`, `RPTX`, `RPTV`,
  `RPTL`, `RPTF`, `RPTD` shadow anything.  Being written with a `PROG` that evaluates
  caller code, both follow P8's rule: a done-flag (`RPTD`) is set on their own exits, and a
  `PROG` that comes back without it re-issues the `RETURN` to the caller's.  Their labels
  are `RPTLP`/`RPTL2` so that a `(GO LP)` in the repeated form reaches the caller's label.
  The SUBR is still reachable as `((SUBR . RPT) n form)`.
- **`SUBST` is Lisp now (U1.10).** `(SUBPAIR (CONS Y) (CONS X) S)` substituted for tails
  equal to a list and for NIL tails.  The new one walks the spine in a loop (no stack per
  element), substitutes for a tail only when `old` is a non-NIL atom, and copies `new` at
  each substitution.  `ADVISE-BODY` and the editor's `US` and `MBD` go through it.
- **`DEFINEQ` (U1.8)** takes `(name args . body)` as well as `(name definition)` and
  returns the list of names (it returned NIL), so a session or a `LOAD` with `PRINTFLG`
  shows them.
- **`REMPROP` removes every occurrence (U1.12); `REMAINDER` truncates the quotient for
  floats (U1.15); `LISTPUT`/`LISTPUT1` raise error 9 on a non-list (U1.13)** -- they had the
  message string in function position; **`ATTACH` (U1.14)** conses for NIL and raises
  error 8 for any other atom instead of rewriting its value cell and property list.
- **`RPLSTRING` has a Lisp front end (U1.16)** that converts non-strings with `MKSTRING`,
  counts a negative start from the end, and raises error 9 when the replacement does not
  fit (the SUBR truncates silently).  Anything it cannot measure -- a float start, a forged
  substring -- goes to the SUBR as it came, so the SUBR's own checks (N44) still decide.
- **Editor (U1.1-U1.6).** `EDTAILP` answers "is the current expression a proper tail",
  the test `MBD`, the last-element delete and `XTR` all needed.  `MBD` substitutes the
  tail's first element (it substituted the tail into itself: a circular list after any
  `F atom`), and with no `*` wraps `(e1 ... em *)`.  `(1)` on the last cell of a list cuts
  it off its predecessor (`EDPREV`) and makes that tail current.  `XTR` records what it
  found with the internal command `(LISPF4-XS mark)`, which takes the element rather than
  the tail and answers `NOT FOUND` if the search left the marked expression (the edit
  chain no longer has the mark's chain as a tail).  `(RI n m)` with m < 1, `(n THRU m)`,
  `(n TO m)` and `(BI n atom)` are `ILLEGAL COMMAND`.
- **`BREAK`, `BREAK0`, `TRACE` (U1.18-U1.20).** `BREAK` applies `BREAK0` to a list that
  is not `(f IN g)`.  `BREAK0` maps over a list of functions and over
  `((f1 f2) IN (g1 g2))` (`DEBUG-INLIST` expands it), and on a broken function replaces
  the break, storing the new `when`/`coms` for `REBREAK`.  `TRACE` takes `(fn v1 ...)` and
  `(fn)`: `TRACE-PRINT`'s flag is `T` or `(ONLY . forms)`.  `BREAK`, `TRACE` and `ADVISE`
  unwrap `(QUOTE x)` -- without that, the new list forms would read `'FOO` as the two
  functions `QUOTE` and `FOO`.
- **`ADVISE` (U1.22-U1.25).** The advised body is now
  `(PROG (!VALUE . binds) (SETQ !VALUE (PROG NIL (PROGN . before) (RETURN body))) (PROGN . after) (RETURN !VALUE))`,
  the manual's shape, so a `RETURN` in BEFORE advice sets `!VALUE` and the AFTER advice
  still runs.  `AROUND` substitutes the body for `*` in the advice.  `where` is honoured
  for `FIRST`/`TOP` (anything else appends; editor locations are not supported).  A list
  of functions, and `((f1 f2) IN (g1 g2))`, are mapped; a single undefined function is
  error 2.  `ADVISE1` still answers NIL for one, which `TRACE` relies on (N19).
- **`(REDO n)` and `(HFIX n)` typed in a break are executed (U1.21).** They return the
  event, and only `LISPXREAD` evaluated it; `BREAK11` does the same for those two.
- **File package (U1.26-U1.30).** `MAKEFILE` and `SYSOUT` refuse a NIL file name.  The
  command dispatch is a function, `MAKEF-COM`, so `COMS` can recurse; it writes
  `(VARS (var form))` as `(RPAQ var form)`, `PROPS`, `ADDVARS` (as `ADDTOVAR`, which
  `makef.lisp` now defines) and skips `(* text)`.  An unknown command prints
  `BAD PRETTYCOM` and abandons the `MAKEFILE` through `ERRORB`.  `(PROP p a1 a2)` writes an
  atom only if it has the property (`PROPNAMES`), and says so otherwise.  `PRETTYPRINT`
  binds `AL` when `MAKEFILE` has not.  `FILECREATED` prints nothing for a NIL header.
- **`IF` (U1.31, `ifdo.lisp`).** The keyword form is parsed left to right by `IF-K`.
  The old right-to-left state machine dropped whatever it did not expect.
- **Print-name space.** The new functions (this pass, the next and `ilisp.lisp`) take 1236 characters of it, and `n1-array-gc`
  and `n4-prin1-ip` are tuned to what is free; see `tests/README.md` before adding names,
  strings or `(* ...)` comments to an image-loaded file.

### Thirteenth pass: Interlisp-manual conformance, Priority 2 (2026-12-04)

The Priority 2 items of `.blake/UnmatchedFunctionality.md` are functions that share a
name with Interlisp but not a contract.  The rule followed: give the function the manual's
behaviour **where that can sit beside LISPF4's own**, and leave it where the two conflict
(`*` is `TIMES`, `READFILE` evaluates, `RSTRING`, the nospread convention, the integer
range, ...).  The report lists both groups.  Cases `u8`-`u12`.

- **One pending output line per unit (U2.12, C).** `PRBUFF` was the only print line, so
  text printed to one unit and not yet ended went to whichever unit was selected at the
  next `TERPRI`.  That made a per-call file argument impossible -- `(PRIN1 X T)` inside a
  redirected section landed in the file -- and it also meant a warning sent to the terminal
  in the middle of a file line took the file's text with it.  `IOTAB 5` (`L12730`) now
  parks the line of the unit it leaves (`f4_prbuf_save`) and brings back the line of the
  unit it selects (`f4_prbuf_load`, else a blank line at `LMARG`).  `f4_close` forgets a
  closed unit's line and the reset at `L1` forgets them all.  Only the `IOTAB` route does
  this; C code that assigns `LUNUT` directly (the reset, `MESS`) behaves as before.
- **File arguments are Lisp wrappers (U2.12).** `PRIN1`, `PRIN2`, `PRINT`, `SPACES` were
  already Lisp (`io1.lisp`); `TERPRI`, `READ`, `RATOM`, `READC` are now Lisp over
  `((SUBR . name))`.  `FILE-UNIT` turns `T`, a unit number or an open file name into a
  unit and raises error 7 for anything else.  **So an extra argument to these functions is
  no longer ignored** -- `BREAK11`'s `GO` command used `(PRINT v (PRIN2 fn) (PRIN1 " = "))`
  for its evaluation order and was rewritten.  The print wrappers keep `(PRIN0 X ...)` as a
  direct body form: an error `PRIN0` leaves pending (`IBREAK`) is labelled by the next form
  `EVAL` reaches, and `f1-substring` shows those labels.  `FILE-IN` names its unit with
  `(XCALL 3 u)` for the read, so a per-call read at end of file answers `STOP` instead of
  reading the terminal.
- **Files by name (U2.13)** are a table, `*OPENFILES`, of `(name-string . unit)` in
  `makef.lisp`: `INFILE`, `OUTFILE`, `INPUT`, `OUTPUT`, `CLOSEF`, `CLOSEALL`, `OPENP`,
  `RENAMEFILE`, `DELFILE`, over `OPEN0`/`INUNIT`/`OUTUNIT`/`XCALL`.  The table is not
  cleared by `SYSIN`; an image saved with files open would carry stale entries.
- **`CLOCK n` and `TIME form` (U2.47, U2.48).** `(XCALL 6 n)` is new: `f4_clock_ms` in
  `auxillary.c` gives milliseconds of time of day (0), its value at start (1), processor
  time (2) and time inside `garb_` (3, summed there with `clock()`).  `CLOCK` is a Lisp
  wrapper -- no argument is still the SUBR (whole seconds) -- and `TIME` an NLAMBDA that
  is the SUBR with no argument and the manual's timer with one.  No cons count: there is
  no counter.
- **`APPEND`, `NCONC` (U2.1)** are nospread Lisp functions over the two-argument SUBRs,
  so every call now costs a lambda entry.  `SUBSTRING` (U2.8), `GENSYM` (U2.10),
  `RECLAIM`, `GCGAG` (U2.11) and `ERRORMESS` (U2.26) are wrappers of the same kind.
  `RECLAIM` maps only NIL and non-numbers to 0; a number out of range is still an error
  (F11).  `ARG`/`SETARG` (U2.2) index the argument *list*; the count convention is not
  changed.  `EVERY`/`SOME` (U2.4) pass `(element tail)` and stop at a non-list.
- **`PRETTYPRINT` (U2.17)** is now the user-level function (always pretty, atom = variable,
  value or `NOT PRINTABLE` for a non-function); the old body is `PRETTYPRINT1 (L OPT)`,
  which `MAKEFILE` and `PP` call.  `PP` prints on the terminal.
- **`MAKEFILE` and `fileCOMS` (U2.21).** `fileCOMS` is a description in LISPF4 and a
  command list in Interlisp.  It is taken as commands (`COMSC`) only when it has at least
  one list element and every element is an atom or a list headed by a known command; then
  the commands are run through `MAKEF-COM`, `fileVARS` is not consulted, and the automatic
  `DEFINEQ` of `fileFNS` is skipped if the commands have an `FNS` of their own.
- **`BROKENFNS` and `ADVISEDFNS` are most-recent-first (U2.29)**: `BREAK0` and `ADVISE1`
  move the function to the front (with `DREMOVE`/`ADDLIST`, which do not call `CONS` --
  `(TRACE CONS)` runs `ADVISE1` three times with `CONS` already advised).  `DEBUG-LAST`
  picks the first one in the wanted state for the `T` forms.  "Most recently unbroken" is
  therefore "most recently broken among those now unbroken".
- **`HELP` is a break (U2.30)**: it prints on the terminal and calls `BREAK11`, which does
  its own unit switching; `OK` returns NIL as the old private loop did.
- **History (U2.31-U2.33).** `HIST-EVENT` resolves NIL, a positive or negative number, or a
  pattern (most recent event equal to it, headed by it, or containing it).  `LISPXREAD`
  turns the bare atoms `REDO`, `??`, `FIX` into calls unless they are bound.  `BREAK11`
  records lists typed at its prompt (`BREAK-RECORD`), not atoms -- recording `OK` would make
  the next `(REDO)` evaluate `OK`.  `(LISPX form)` evaluates and returns; with no argument
  it is the top-level loop the interpreter enters.
- **Editor (U2.34-U2.46).** `EDMATCH` replaces `EQUAL` in the two finders: `&` is any
  element, `--` any run of elements.  Three new `PROG` variables in `EDITS-INT`:
  `EDMARKS` (the `MARK` stack), `EDUNFIND` (chain before the last `F`, `^`, `_`, `(\ a)`;
  `\` swaps), `EDLASTP` (chain at the last print; `\P`).  Saved chains share cells with the
  live one, and `NX` on a tail and the last-element delete `RPLACA` the chain, as named
  marks always could.  `(S var . loc)` is built like `XTR`: mark, the location commands,
  `(LISPF4-SV var)` which `SETQ`s in `EDENV`, back to the mark.  `EDSUBST` counts into
  `EDRN` and copies; no replacement is `NOT FOUND`, which in a command list abandons the
  edit (N36).  Negative positions are converted at `CONT`.
- **Not done, and why**: see the table at the head of Priority 2 in the report.  Two were
  tried and withdrawn: `LOAD` stopping at a `NIL` datum (the manual says so; N15 removed
  exactly that as a defect), and `RECLAIM` accepting any number (F11).

### `ilisp.lisp` (2026-12-04)

Group A1 of `.blake/MissingFunctionality.md`, loaded into `basic.img` by `script.2` after
`makef.lisp`.  It takes the image from about 18,500 to 20,150 cells in use and from 982 to
1,030 atoms, and that first broke six cases for reasons that had nothing to do with the
new code.  They were loosened rather than the image kept small: the cases that squeeze
list space now start with `-c30000` (it was 20000, which could no longer hold the image);
`n5-printfail-nchars` accepts `#nnn` or `#nnnn` for a new array; and `i6-corruptimg`, which
flipped the byte at offset 7850 because that was inside the print-name index table, now
walks a window (6000-16000) and requires that nothing there kills the interpreter and that
something is refused.

- **`SUBRARGS`** is the package's table of SUBR argument counts, `((0 ...) (2 ...) (3 ...)
  (N ...))`, anything not listed taking one argument.  It is a copy of the SUBR groups of
  `SYSATOMS` and has to follow them.  `FNTYP`, `NARGS` and `ARGLIST` use it; all FSUBRs
  are reported as `FSUBR*`.  They look at `(GETD fn)`, so a builtin that has a Lisp wrapper
  (`APPEND`, `PRINT`, `CLOCK` ...) is reported as the expr it is.
- **`ERROR`** follows `SYSERROR`'s protocol: set `LASTERRORN` (17), print on the terminal
  if `ERRFLG`, `(GO* ERRORSET)`, and only then break through `BREAK11` (or `RESET` when
  `nobreak`).  LISPF4's message 17 is not "ERROR".
- **`RESETLST`** marks `*RESETLST`, runs its forms under `ERRORSET`, drains to the mark and
  re-raises with `ERRORB` if there was an error.  `RESETSAVE` pushes the restoring form:
  `(SETTOPVAL 'var 'old)`, `(fn 'old-state)`, or the caller's own second argument.  The
  entries are ordinary `*RESETLST` forms, so `LISPX`'s drain after a reset runs them too.
  A `RETURN` or `GO` out of the forms skips the drain until the next reset.
- **`SORT`** is `DSORT` with `comparefn` = T mapped to `ALPHORDER` on the CARs.
- **`TAB`** takes the print position as `(PRINTPOS)` - 1, so column counts match the manual.

### Fourteenth pass: Interlisp-manual conformance, Priority 3 (2026-12-04)

Edge cases from `.blake/UnmatchedFunctionality.md`; its table says which of the 47 were
fixed and why the others were not.  Case `u14-edge-cases`.

- **`NTH` (C, `L12516`)** answers NIL when the list runs out before the count does; it
  returned whatever the walk stopped on, so `(NTH '(A . B) 3)` was `B`.
- **`(XCALL 7 (m n))`** is `pow(m, n)` as a real, NIL if either is not a number or the
  result is not one.  `EXPT` uses it for a non-integer exponent only.
- **`PUTD` is two functions.** `PUTD` checks its arguments and applies `DFNFLG` (`PROP`:
  store under `EXPR` if the function is defined; `ALLPROP`: always); `PUTD1` is the old
  body (save, `REDEFINED`, drop break/advice/trace records) and skips the save and the
  message when `DFNFLG` is T.  **`PUTD1` must come before `PUTD` in `debug2.lisp`**: the
  file is loaded through `PUTD`, and the new `PUTD` is in force from the moment it is
  defined.  `DFNFLG` is given its NIL in `basic1.lisp` for the same reason.  `LOAD` binds
  `DFNFLG` to its `ldflg` beside LISPF4's own `LDFLG`.
- **`BREAK11` knows whether a command was typed** (`*BRKTY`, set before each read): values
  of commands taken from `BRKCOMS` are not printed, and `UB` prints the function's name
  only when typed -- `!EVAL` pushes `UB` onto `BRKCOMS`.
- **`VIRGINFN fn T`** unbreaks and unadvises (it ignored the flag).  `DEFINE` passes T, so
  redefining a broken function through `DEFINE` now restores it first.
- **User-level failure values** are produced in the mapping lambdas of `BREAK`, `UNBREAK`,
  `REBREAK` and `TRACE`.  `BREAK0`, `UNBREAK1`, `REBREAK1` and `ADVISE1` still answer NIL,
  which `ADVISE1`, `UNADVISE1` and `TRACE` test.
- **Withdrawn:** `SUBSTRING` answering NIL for an empty result -- `m8-substring` and
  `n30-chtab-substring` rely on the empty string, which Bugs-08 M8 chose to keep.

### Fifteenth pass: missing functions, groups B1-B3 (2026-12-04)

`.blake/MissingFunctionality.md`, the language-core, arithmetic and atom/string tables,
plus the character-code functions of A2.  All in `ilisp.lisp`; case `u15-ilisp-b`.

- **`(XCALL 8 (op x y))`** is the mathematical library, value a real: op 1 `sqrt`, 2 `log`,
  3 `exp`, 4-6 `sin` `cos` `tan`, 7-9 `asin` `acos` `atan`, 10 `atan2(x, y)`.  Add 20 to
  the op and the angle is in degrees; the conversion is done in double precision in C,
  because doing it in Lisp reals made `(COS 60)` .49999997.  NIL for a non-number, an
  unknown op, or a result that is not a number.  `MATHFN` turns that NIL into error 7
  naming the caller.
- **`(XCALL 9 (op a b))`** is integer work, value an integer: 1 and, 2 or, 3 xor, 4
  arithmetic shift (negative count = right), 5 logical shift on 32 bits, 6 the next state
  of `RAND`'s generator (a 29-bit linear congruential step).  `LOGOP` folds a list through
  it.  The state is 29 bits, not 31, on purpose: an integer above `ISMALL` is stored as a
  single-precision real (`mknum_`), which would drop the low bits of the state.  The same
  limit applies to every result here; a value past `ISMALL` comes back rounded.
- **`(XCALL 10 x)`**: a number is a character code and the value is that one-character
  atom, made with the upshift flag (`DREG(4)`, `SYSFLAG 4`) off for the call; an atom or
  string gives the code of its first character.  `CHCON` walks `SUBSTRING`s through it.
  `PACK` goes through `matom_`, which upshifts when the flag is on, so `PACKC` turns
  `SYSFLAG 4` off around its `PACK`; `L-CASE` relies on that.
- **`CHARACTER`** answers the number for codes 48-57, as `PACK` would.
- **The `F` names and `GETATOMVAL`/`SETATOMVAL`/`FCHARACTER`/`DCHCON`** are copies made by
  a `MOVD` loop at the end of `ilisp.lisp` (and as a `P` entry in `ILISPVARS`, so
  `MAKEFILE` writes it back).  They are not in `ILISPFNS`.
- **`RESETVARS`** builds `(RESETLST (RESETSAVE var form) ... (PROG NIL . body))`.
- Tests moved by the larger image: `n1`/`n4` re-tuned, and `p1-read-gc` runs its atom
  half at `-a1300 -p2700` (was `-a1100 -p2500`; the image now holds about 1,120 atoms).
- Not done from these tables: `RETFROM`/`RETEVAL`, the `MACRO` property, hash arrays,
  octal input and `RADIX`, `GNC`/`GLC`, `MAKEBITTABLE`.

### Sixteenth pass: missing functions, groups B4-B9 (2026-12-04)

Cases `u16-io-files`, `u17-history-apply`, `u18-for-records`.

- **`PEEKC`** is `READC` followed by `(READPOS (SUB1 (READPOS)))`: `IOTAB 2` is the read
  position in the line buffer, so stepping it back un-reads.  **`READLINE`** loops on
  `(READP)`, which is true while the current line has something unread.
- **The top-level apply format** is in `LISPXREAD`: after reading a non-NIL atom,
  `LISPX-PAREN` skips blanks (while `READP`) and looks at the next character's `CHTAB`
  type; 2 or 4 (`(` or `[`) means an argument list follows on the line.  The arguments
  are quoted unless `ARGTYPE` says the function takes them unevaluated.  `REDO`, `??`,
  `FIX` and `USE` take the rest of the line through `READLINE` the same way.
- **Event values** are kept only with `(HIST ON)`, in `*HVALS`, an a-list from the
  `TCONC` cell of the event in `*HLIST` to its value; `LISPX` notices a new event by
  `(CDR *HLIST)` changing across the read.  Not kept otherwise, because holding the last
  value keeps garbage alive (it broke `n1-array-gc` once).  `HIST RESET` clears them.
- **`CHTAB x 1` also makes x the character the printer uses for a space**, so `CHTSET`
  (behind `SETSEPR`/`SETBRK`) ends by setting the space back to type 1.  Removing a
  character from a set gives it type 10; a bracket removed and added again comes back as
  a user break (8), not as a bracket.
- **`LOADFNS`** is `LOAD`'s scaffolding with `LOADFNS-LOOP`, which evaluates a `DEFINEQ`
  one definition at a time and only the wanted ones.  `LOAD` now records the file name in
  `FILELST` (a string), which is all `LOAD?` looks at.
- **`FOR`** (`FOR-RUN`) scans keywords into an a-list and builds one `PROG` with the
  variables `$$LST` `$$END` `$$VAL` and the labels `$$LP` `$$ITER` `$$OUT`, then `EVAL`s
  it.  A `RETURN` in the body therefore leaves the loop, as in Interlisp.  Nested loops
  rebind the same names, which is safe because each list and limit is evaluated once,
  before the loop starts.
- **Records** keep, on each field name, the property `RECFIELD`: the path to the field as
  a list of `A`/`D`.  `RECORD` and `TYPERECORD` store the template under `RECORD`;
  `TYPERECORD` also sets `RECTYPE` and starts every path with `D`.
- **`BREAKMACROS`** is looked up in `BREAK11`'s default clause: a match pushes its
  commands on `BRKCOMS`, so, like any `BRKCOMS` command, their values are not printed.
- The image is now about 25,300 cells and 1,220 atoms: the `-c30000` cases still fit;
  `p1-read-gc` runs at `-a1500 -p2900`.
- Not done: `IOFILE`, `OUTFILEP`, `LASTC`, read tables and read macros, `DRIBBLE`,
  `MAKEFILES`/`FILES?`/`CLEANUP`, `ADDTOFILE`, the editor table B6, the `=` and `?= x`
  break commands, `BREAKIN`, `UNDO` and the `/` functions, `LISPXUSERFN`, the other
  record types and `ACCESSFNS`.

### Seventeenth pass: the editor, groups A4 and B6 (2026-12-04)

All in `edit.lisp`; case `u19-editor3`.

- **Undo is by snapshot.** `EDITS-INT` keeps `EDSNAP`, a copy of the whole expression; at
  `NEXT`, before each command, it compares (`EQUAL`) and, if the last command changed
  something, pushes the old snapshot on `EDUNDOL`.  `UNDO` smashes the top cell of `S` with
  the popped copy (callers hold `S`) and goes to the top.  That is one `EQUAL` per command
  and one `COPY` per change, which is fine for an interactive editor.  A command that
  expands into several steps is undone step by step only if more than one step changes
  the structure; `MOVE` is the one that does (delete, then insert).
- **Catchable editor errors.** `EDMSG` used to be only a non-local `GO NEXT`.  It now looks
  at `EDTRY`, a stack of `(type continuation chain data)`: `LP` pushes an entry and re-queues
  its body followed by a `(LISPF4-LP . body)` marker that counts the round and saves the
  chain; `ORR` pushes its other alternatives and a `(LISPF4-TRX)` marker that pops the
  entry on success.  On an error the top entry is popped, the chain and the command queue
  are restored, and `LP` ends quietly while `ORR` tries the next list (or passes the error
  on).  `EDMSG` must not contain a `PROG`: its `GO NEXT` and `RETURN` are meant for
  `EDITS-INT`.
- **`F` is in print order.** `EDFIND1ST` no longer tries `(MEMB A (CDR S))` first, which
  made a later top-level match win over an earlier nested one.  `EDFIND1ST2` returns, for an
  atom match, the chain with the *tail* at that atom (the old `MEMB` shortcut did that; the
  `UP` that `F` queued for the other path found the first `EQ` atom in the list instead, so
  a repeated `F` could not get past a duplicate).
- **First element = the list.** A tail that starts at a list's first element is the list
  itself, and the chain does not record the difference.  `XTR PRINT`, `(S V COND)` and the
  documented examples depend on it, so the location commands inherit it: `(INSERT X
  BEFORE COND)` inserts before the `COND` form.  An attempt to give `UP` Interlisp's
  duplicated chain entry broke those and was withdrawn.
- **`(A e)` after the last element** was broken by the fourteenth pass's bounds check on
  `(-n e)`; `A` is now `UP` and `(LISPF4-A e ...)`, an `RPLACD`, and does not go through
  `-2`.
- The location commands are macros over `EDAT`: `(MARK LISPF4-AT)`, the location through
  `EDLOC`, the command, `(\ LISPF4-AT)`.  `EDLOC`'s lists of command names must know every
  command, or it takes the name for something to search for.
- Not done: `(@1 THRU @2)` segments, `BELOW`, `NEX`, `##`, `UNBLOCK`, `TEST`, `USERMACROS`
  as a variable, `EDITFPAT`.
- The image is about 27,400 cells and 1,280 atoms; the `-c30000` cases still pass but have
  under 3,000 cells to spare.

### Default sizes doubled (2026-12-04)

`PARMS` in both Makefiles is now `CELLS=200000 ATOMS=6000 STACK=3000 ARRAY=12000` (it was
100000/3000/1500/5000).  `basic.img` with every optional package loaded uses about 39,000
cells and 1,600 atoms, so the old sizes already held it; the point is headroom for user
programs on top.  A larger `-c`/`-a` shrinks the small-integer range slightly (the
banner's second number).  Images written at the old sizes still load.

Tests that depend on how much room there is now say so instead of assuming the defaults:
`k5-deepread`, `n28-float-warning`, `p9-read-exhaust` and the float half of `p1-read-gc`
pass `-c100000 -a3000 -s1500 -p5000`; `e11-compare` and `i5-copyoflo` carry the same in a
`NAME.opts` file, which `run-tests.sh` now reads for `.lsp` cases; `n39-config-reason` gives
`-p5000` explicitly; and the cases that squeeze list space went from `-c30000` to
`-c40000`.

### `*` is the comment function again (2026-12-04)

`basic2.lisp` defines `*` as `(FSUBR . QUOTE)`, which is what the Interlisp manual says
(14.44: "equivalent to quote") and what the pretty-printer looks for to put a form in the
comment column.  It had been `(SUBR . TIMES)` since the comment marker was renamed to
`-*-`; `-*-` still works.  Statements elsewhere in this file that "`*` is `TIMES`" describe
the state before this date.  Nothing in the shipped `.lisp` files multiplied with `*`
(`ifdo.lisp`'s infix `*` maps to `TIMES` by name).  `h4-arity` now multiplies with `TIMES`,
`p21-pp-number` shows its comment in the comment column, and `u20-star-comment` is the
new case.  Blake's decision.

The comments in `basic2.lisp` and `ifdo.lisp` were then changed from `(-*- ...)` to
`(* ...)`.  `-*-` stays defined (`io1.lisp`) for old files, and the atom `-*-` in `SYSATOMS`
is something else: the interpreter's name for surplus arguments.  Leave both.

### Undo of top-level events and the `/` functions (2026-12-04)

All of it is Lisp, in `history.lisp` (manual 22.6, 22.38-43).  It is active only with
`(HIST ON)`: with history off `LISPXHIST` is `NIL`, nothing is saved and typed input is
not rewritten.  That is deliberate -- an undo record keeps the old value alive, so with
undo always on `(SETQ BIG NIL)` typed at the terminal would no longer free `BIG`
(`p2-concat-gc` and `p1-read-gc` caught exactly that).

- **Event record:** `(input hcell state count forms)`.  `hcell` is the event's cell in
  `*HLIST` (what `UNDO n` looks up), `state` is `NIL`, `T` (undone) or `NOSAVE`, `forms`
  the undo forms, newest first; each is `(fn . args)` and is undone by `APPLY`.  Records
  are on `*UNDOLST`, newest first, at most 30.  A record is made lazily: `LISPX-EVENT`
  only sets `LISPXHIST` to `T` and remembers the input (`*UNDOEV`, `*UNDOHC`); the first
  `UNDOSAVE` of the event builds the record.  So an event with no side effect allocates
  nothing.
- **`UNDOSAVE form`** adds to the current record.  At `#UNDOSAVES` saves (default -50) the
  event's forms are dropped and it is marked `NOSAVE`; a positive value also prints
  `(n UNDOSAVES NOT SAVING)`.  Interlisp asks the user here; LISPF4 takes the manual's
  default answer.  A count of -1 (the temporary records below) is never limited.
- **`LISPX/`** rewrites a typed form before `EVAL`: function names on `LISPXFNS` become
  their `/` versions, `SETQ`/`SETQQ`/`SET` become `SAVESETQ`/`SAVESETQQ`/`SAVESET`.  It
  knows `QUOTE`, `GO`, `LAMBDA`, `PROG`, `COND`, `SELECTQ`; does not go into the arguments
  of an NLAMBDA unless it is on `LISPX/EVALS`; rewrites a quoted function name or lambda
  only in the functional positions listed on `LISPX/MAPS`; leaves `(FUNCTION ...)` alone
  elsewhere (it is data being stored); and leaves a `SETQ` of a variable bound by an
  enclosing typed `PROG`/`LAMBDA` alone.  It returns its argument itself when nothing
  changes, and `LISPX/L` is a loop, not a recursion over the list -- both because
  `p6-trace-builtins` requires that typing a form does not call `CONS`.  The history
  keeps the form as typed.
- **The `/` functions.**  Written by hand: `/RPLACA` `/RPLACD` (also on a literal atom:
  value cell and property list) `/RPLNODE` `/NCONC` `/NCONC1` `/PUTPROP` `/REMPROP`
  `/PUTD` `/SETTOPVAL` `/SETA`, `SAVESET`.  Generated at load time by `SUBLIS` of
  `(CDDDR LISPXFNS)` over the ordinary definition: `/ATTACH` `/ADDPROP` `/MOVD` `/PUTDQ`
  `/DEFINEQ` `/DE` `/DREMOVE` `/DREVERSE` `/DSUBST` `/LCONC` `/TCONC` `/MAPCONC` `/MAPCON`
  `/PUTASSOC` `/RPLNODE2`; so a change to one of those functions needs the image rebuilt,
  nothing else.  The generating form rebinds `HISTORYFNS` so the generated names do not
  join the package list.  `DF` is not on `LISPXFNS`: a test defines its own `DF`, and a
  typed call of it went to `/DF`.  The same hazard exists for any name on the list.
- **`UNDO`** is line-typed like `REDO`; it is recorded in the history and is itself an
  event, so `UNDO UNDO` works (marking an event undone is a `/RPLACA`).  No argument: the
  newest event that saved something, is not undone and is not an `UNDO`.  A number is an
  event number (negative counts back from the event before this one); anything else is
  matched against the saved inputs, skipping `UNDO` events unless the pattern is `UNDO`.
  The value is `(fn UNDONE)`, `(NOTHING SAVED)` or `(ALREADY UNDONE)`.
- **`UNDONLSETQ`** and **`RESETUNDO`** bind or set `LISPXHIST` to a temporary record, so
  they work with history off.
- **Not done:** `TESTMODE`, `UNSET` and the `(var RESET)` message of `SAVESET`,
  `UNDO ... : x`, event ranges, undo of forms typed in a break, undo of `EDITF`.

`u21-undo` is the case.  `p1-read-gc`'s float half went from `-p5000` to `-p5200`: the
image's print names grew, and at 5000 the shortage was of print-name space, so the
collection that lands in the list was no longer the float one.

## File Structure

### C Source Files (the working code)

| File | Lines | Description |
|------|-------|-------------|
| `lispf41.c` | ~3940 | Main eval/apply loop (`lispf4_()`) - the heart of the interpreter |
| `lispf42.c` | ~5423 | Auxiliary routines: `main()`, `init1_()`, `init2_()`, `rollin_()`, `rollou_()`, `move_()`, `garb_()` (GC), reader, printer, arithmetic, atoms, arrays, strings |
| `auxillary.c` | ~190 | Custom C replacements for F2C library: `getch_()`, `putch_()`, file I/O (`f4_open`, `f4_close`, `f4_read`, `f4_write`, etc.), `mslft_()`, `mtime_()`, `mdate_()` |
| `f2c.h` | ~230 | Type definitions: `integer`=`int4`=`int`, `real`=`float4`=`float`, `logical`=`int4`=`int` |
| `lispf4.h` | ~55 | Single set of prototypes for the auxillary.c routines and the SIGINT flag |

### FORTRAN Source Files (reference only - do not re-convert)

| File | Description |
|------|-------------|
| `Lispf41.f` | Original FORTRAN for the eval/apply loop |
| `Lispf42.f` | Original FORTRAN for auxiliary routines |
| `F4COM.FOR` | COMMON block declarations (the original static array sizes) |
| `lispf4.orig` | The entire, untouched, original FORTRAN system |

### Lisp Source Files

| File | Description |
|------|-------------|
| `basic1.lisp` | Basic package 1 (essential - loaded first via IOTAB) |
| `basic2.lisp` | Basic package 2 |
| `io1.lisp` | I/O functions |
| `func1.lisp` | Function definition forms: DE, DF, DEFINEQ, etc. |
| `debug1.lisp` | Debugging: BREAK, ADVISE, TRACE |
| `debug2.lisp` | Debugging: BREAK1, error handling |
| `edit.lisp` | Structure editor (EDITF) |
| `makef.lisp` | MAKEFILE package (save/load groups of functions as text) |
| `history.lisp` | History/redo functions (redefines LISPX; records through LISPXREAD) |
| `ifdo.lisp` | IF/DO WHILE/DO FOR package |
| `match.lisp` | Pattern matching package (required by ifdo.lisp, struct.lisp) |
| `struct.lisp` | Named data structures package |
| `astruct.lisp` | Association-list structure package - `A*` functions paralleling struct's `S*`. Despite the name it uses no arrays; `AMAKE` builds nested `CONS` pairs |
| `quote.lisp` | Macro-quote / skeleton building (`MQUOTE`, `MQ`, `COMBINE-SKELS`, `ISCONST`) |
| `ilisp.lisp` | Basic Interlisp functions LISPF4 lacked (group A1 of `.blake/MissingFunctionality.md`): the `IPLUS` family, `EQP`, `ERROR`/`ERROR!`, `FNTYP`/`ARGLIST`/`NARGS`/`ARGTYPE`/`EXPRP`/`SUBRP`, `MOVD`, `SORT`, `LDIFF`, `MKLIST`, four-deep `C....R`, `RESETVAR`/`RESETFORM`/`RESETLST`/`RESETSAVE`, `STRPOS`, `TAB`, `LINELENGTH`. In `basic.img` |
| `static.lisp` | Static (persistent) variables: `CREATE-STATIC`, `ADD-STATIC`, `GET-STATIC`, `SAVE-STATIC`, `DELETE-STATIC` |
| `printa.lisp` | Array printing |
| `schum.lisp` | "SCHUM programming system" - an explicit-control evaluator for a Scheme-like language: `SEVAL`/`SCHAPPLY` driven by a `**PC**` register, with closures, environments and frames |
| `prolog2.lisp` | **Prolog interpreter.** Self-contained, works. See *PROLOG2 package* below and `Documentation/prolog2.txt`. |
| `prolog.lisp` | **Experimental / incomplete - superseded by `prolog2.lisp`.** `SEEK`'s compound-goal `COND` clause is truncated in the source (in the initial commit and every commit since), and there is no clause database and no way to assert a clause, so no query can succeed. Mechanical defects (undefined `MEMQ`/`FUNCALL`, non-mutating `POP`/`PUSH`/`TRANSFER`) were fixed 2026-08-04; the missing logic was not invented, because it is not recoverable from git history and no upstream copy was found. Its primitives (`MAKHUNK`, `MAKRECORD`, `ALLOCATE`, `IMM`, `SETIMM`) do work, though `SETIMM` at index 0 is a no-op since `NTH[x;0]` returns `cons[NIL;x]`. |

### Build Files

| File | Description |
|------|-------------|
| `Makefile` | Build for Linux/Mac — the default, so plain `make` works |
| `Makefile.win` | Build for Windows/MSVC (`nmake -f Makefile.win`) |
| `SYSATOMS` | System atom definitions read at init (7 groups + 22 atoms + messages) |
| `script.1` | Builds `bare.img` from SYSATOMS (runs `./lispf4 -x <script.1`) |
| `script.2` | Builds `basic.img` from bare.img + all .lisp files |

### Image Files (binary, generated)

| File | Description |
|------|-------------|
| `bare.img` | Minimal image with just SYSATOMS loaded |
| `basic.img` | Full image with all standard Lisp packages loaded |

---

## Build Process

```
make           # builds lispf4, bare.img, basic.img
make lispf4    # just the executable
make bare.img  # bare image (needs lispf4 + SYSATOMS)
make basic.img # full image (needs bare.img + .lisp files)
```

Default compile-time parameters (set in Makefile):
```
CELLS=200000    # CAR/CDR array size (cons cells + atoms)
ATOMS=6000      # number of atoms
STACK=3000      # stack + parameter stack size
ARRAY=12000     # print names / strings / reals / arrays
```

Build chain:
1. Compile `lispf41.c`, `lispf42.c`, `auxillary.c` -> link to `lispf4`
2. `./lispf4 -x <script.1` -> reads SYSATOMS, does ROLLOUT -> `bare.img`
3. `./lispf4 bare.img <script.2` -> loads all .lisp files, does SYSOUT -> `basic.img`

---

## Command-Line Options

```
lispf4 [-c N] [-a N] [-s N] [-p N] FILE.IMG
lispf4 [-c N] [-a N] [-s N] [-p N] -x
lispf4 -h

-c N   CAR/CDR cells (default 200000)
-a N   Atoms (default 6000)
-s N   Stack space (default 3000, minimum 500)
-p N   Print names/strings/reals/arrays (default 12000)
-x     No image file (reads SYSATOMS for system generation)
```

The numeric argument can be attached (`-c200000`) or separated by a space (`-c 200000`).

Options must come **before** the image file name; a trailing one used to be dropped in
silence and is now an error. An unrecognised option exits non-zero (`-h`, `-?` and
`--help` are the successful requests for the usage text), and `-x` together with an image
file is refused rather than ignored.

`main()` rejects a degenerate configuration before allocating: `-a` below 100, `-s` below
500, `-p` at or below `-a`+100, `-c` at or below `-a`+1000, or a `-c`+`-a` beyond 1e9.
The `-s` floor is 500 because `LISPF4` reserves a fixed 150-slot margin below the top of
the parameter stack and tests it on every `EVAL`: below about 300 that produces spurious
overflows, and at 150 or less it is an infinite error loop (G4).  `-c`/`-a`/`-p` are
additionally checked against the image by `ROLLIN`, which reports
"does not fit the current memory configuration" and exits 1; the stack is not part of an
image, so nothing but this floor guards it.

Reloading an image under different `-c`/`-a`/`-s`/`-p` works: `move_()` relocates every
stored value, floats and array pointer slots included (see ROLLIN/ROLLOUT below). The one
thing that cannot survive is a small integer larger than the new system's `ISMALL`, which
saturates -- a bigger `-c` or `-a` means a smaller small-integer range.
`Documentation/README.txt` warns against mixing parameters; that warning predates the
relocation fixes.

The `LAST_UPDATE_YEAR`, `LAST_UPDATE_MONTH`, and `LAST_UPDATE_DAY` variables in the Makefiles control the date shown in the startup message "Lisp F4, latest update = ..." They are passed to the compiler as `-DYEAR=`, `-DMONTH=`, `-DDAY=`.

---

## Architecture

### Memory Layout (Address Space)

```
1                                                              MAXINT
|---------|------------|------------|----------------|-------------|
NIL    atoms/strings   cons cells   real numbers    small integers
1      ...NATOM        NATOM+1...   (via PNAME)     (encoded via
                       NFREET                        NUMADD offset)
```

- **NIL** = 1 (the value of nil)
- **T** = a regular atom (pointer value stored in `b_1.t`)
- **Atoms**: indices 1 through NATOM (actual count tracked by NATOMP)
- **Cons cells**: indices NATOM+1 through NFREET
- **Big numbers**: start at `BIGNUM = NFREET + NATOM`
- **Small integers**: encoded as `value + NUMADD` where `NUMADD = MAXINT - ISMALL`

### Data Structures

**COMMON blocks** (FORTRAN) / **global structs** (C):

| Struct | FORTRAN | Contents |
|--------|---------|----------|
| `a_` | `/A/` | System parameters: NFREET, NATOM, NSTACK, NUMADD, BIGNUM, ISMALL, etc. |
| `b_` | `/B/` | Interpreter state: ARG, ALIST, FORM, NIL, special atoms (LAMBDA, QUOTE, EVAL, etc.), I/O buffers, PNAME, PNP, HTAB, STACK |
| `carcdr_` | `/CARCDR/` | CAR[], CDR[] arrays (dynamically allocated), CHTAB[256] (character type table) |
| `chars_` | `/CHARS/` | Character constants: SPACE, LPAR, RPAR, DOT, digits, etc. |
| `jaan_` | `/JAAN/` | Parameter stack: JILL[], JACK[], ENV, TOPS, HILL |
| `prompt_` | | Prompt text |

**Dynamically allocated arrays** (in `main()`):

```c
carcdr_1.car  = calloc(NFREET, sizeof(integer));    // CAR cells
carcdr_1.cdr  = calloc(NFREET, sizeof(integer));    // CDR cells
b_1.pnp       = calloc(NATOM+1, sizeof(integer));   // print name pointers
b_1.htab      = calloc(NHTAB, sizeof(integer));      // hash table (1.5*NATOM)
b_1.stack     = calloc(NSTACK, sizeof(integer));     // eval stack
jaan_1.jill   = calloc(HILL, sizeof(integer));       // parameter stack
jaan_1.jack   = calloc(HILL, sizeof(integer));       // parameter stack
b_1.pname     = calloc(NPNAME+2, sizeof(real));      // print names/strings/reals
```

**Key differences from FORTRAN**:
- FORTRAN used 1-based indexing; C uses 0-based (all accesses use `[i__ - 1]`)
- FORTRAN had fixed-size arrays in COMMON blocks; C uses calloc with runtime sizes
- FORTRAN's `CALL SETCAR(I, val)` / `CALL SETCDR(I, val)` became `carcdr_1.car[i-1] = val` / `carcdr_1.cdr[i-1] = val` (marked with `*SETC*` comments)

### Atom Representation

```
         CAR                CDR
   |----------------|----------------|
   | global value   | property list  |-->...
   |----------------|----------------|
```

- Global value stored in `CAR(atom)`; if unbound, points to NOBIND atom
- Property list stored in `CDR(atom)`
- Print names stored separately in PNAME array, indexed via PNP array
- Function definitions stored as LAMBDA/NLAMBDA expressions under the FNCELL property
- Strings: `CAR(string)` points to STRING atom; substrings: `CAR(substr)` = SUBSTR, `CDR(substr)` = `(sourcestring start . length)`
- Arrays: `CAR(array)` = the ARRAY atom, and the print-name area holds a three-part header
  (pointers, integers, reals) which `arrutl_` decodes

The last two lines make an atom's CAR both its value cell **and** its type tag, so
`RPLACA` -- which `SETQ`, `SET`, `SETTOPVAL` and `RPAQ` all reach -- refuses to store
`ARRAY`, `STRING` or `SUBSTR` into a literal atom. Without that, `(SETQ ZQ 'LISPF4-ARRAY)`
made `ZQ` *be* an array whose header was the letters of its own print name, and the
collector wrote through it (I1). A cons cell's CAR is not a type tag, so `(RPLACA (LIST 1 2)
'LISPF4-ARRAY)` is still allowed. `arrutl_` validates the decoded header independently,
which is what also makes a corrupt image survivable.

### Character Handling

- Print names are densely packed byte arrays; JBYTES=4 is the *word* size used for
  array and bignum indexing, not a per-character stride
- A single character is held in the low 8 bits of an `integer`, blank padded above
  (`' '<<8 | ' '<<16 | ' '<<24`). `getcht_`/`setcht_` recover it with `ic % 256`.
- `getch_(vec, ch, i)` - read byte `i` of `vec` and build the padded character in `*ch`
- `putch_(vec, ch, i)` - store the low byte of `*ch` into byte `i` of `vec`
- `f4_read_char` / `f4_write_char` do the same for A1 file I/O
- All four build the value arithmetically, so byte order does not matter.  `f4_read` /
  `f4_write` move four bytes verbatim and are for A4 packed text and raw image words only
- Character type table `CHTAB[256]` maps ASCII values to token types
- Types set by `setcht_()`, queried by `getcht_()`

### Eval/Apply Loop (`lispf4_()` in lispf41.c)

The interpreter uses a stack-based evaluation loop with computed GOTOs (translated from FORTRAN's assigned GOTOs). Key labels:

- **L1010-L1020**: Read-eval-print loop (top level)
- **L1671**: Function lookup - checks FNCELL property, then SUBR boundaries
- **L1500-L1900**: EVAL dispatch
- **L2000-L2600**: APPLY dispatch
- **L3000+**: Built-in function implementations (SUBR0 through FSUBR)

Return point codes (stored on stack, used for dispatch after evaluation):
- Small integers encoding which point in the eval/apply loop to return to

**L1** is the reset label, and what it clears is load-bearing. It re-initialises `IP`/`JP`,
`HILLW`, `MIDDL`, `ENV`/`TOPS` and the flag registers, and it must also clear the whole
register file -- `ARG`, `ARG2`, `ARG3`, `ALIST`, `FORM`, `TEMP1`, `TEMP2`, `TEMP3`,
`I1CONS`, `I2CONS`. Those live in `ARGS(1..NARGS)` and are GC roots (`garb_` STEP 1), so
anything left set after a reset keeps its structure alive. `REVERSE` accumulates into
`TEMP1`, and before I3 that turned a single list-space exhaustion on a circular list into
an unbreakable collect / "List space empty" / reset loop: every reset arrived back at the
same rooted heap. It restores the reader -- `LUNIN`, `RDPOS`, `CHT`, the prompt -- and,
since M4, the **output** unit `LUNUT` and `SYSFLAG 6` beside it: output redirected into a
file by `(OUTUNIT u)` (or by `MAKEFILE`, which resets when it runs out of list space) used
to stay redirected across a reset, so the terminal went silent and the answers ran on into
the file. The print margins, the print limits and `CHTAB` are left as the program set them
-- they are user state, and `basic1.lisp` sets the margins at image-build time so `L1`
cannot recover them from `init1_`'s defaults.

**L2400** is `SYSERROR`: it conses `(ERRTYP L ARG FORM)` and applies the Lisp-level
`SYSERROR` to it, so any C-level detour to it has to have `L` (the failing function) and
`ARG` (the offending value) set, and has to have given back whatever stack it consumed --
`EVAL` re-checks its `MIDDL` margin on the way in and will bounce straight to `L25090` if
the A-stack is still full (I5).

### SYSATOMS File Format

Read by `init2_()` during bare system startup. Contains 7 groups of built-in functions plus individual atoms and messages:

1. **SUBR0** (no args): CLOCK, DATE, EXIT, GENSYM, READ, RESET, TERPRI, TIME, etc.
2. **SUBR1** (1 arg): ADD1, ERRORMESS, RECLAIM, ROLLIN, ROLLOUT, SUB1, REWIND
3. **SUBR11** (1 arg, alternate): ATOM, CAR, CDR, EVAL, LENGTH, NULL, REVERSE, ZEROP, etc.
4. **SUBR2** (2 args): CONS, EQ, RPLACA, RPLACD, GETPROP, ASSOC, APPEND, APPLY, etc.
5. **SUBR3** (3 args): ARRAY, MAP, MAPC, MAPCAR, PUTPROP, SUBSTRING, etc.
6. **SUBRN** (n args): CONCAT, LIST, PLUS, TIMES, SYSFLAG
7. **FSUBR** (special forms): AND, COND, GO, OR, PROG, PROGN, QUOTE, SELECTQ, SETQ, etc.

Then 22 individual atoms (A000, APPLY, EVAL, FNCELL, LAMBDA, NLAMBDA, NOBIND, T, etc.) and 40 error/status messages. Key messages by number:

| # | Message |
|---|---------|
| 1 | --- Unbound variable |
| 3 | --- Compacting GBC. Free cells = |
| 4 | Exit from Lisp F4 |
| 17 | --- Reset |
| 20 | Lisp F4 , latest update = |
| 26 | --- Keyboard interrupt |
| 27 | --- User break |
| 30 | Bye |
| 32 | --- EOF read from standard input |
| 35 | --- GBC. Free cells = |
| 39 | GBC:s (cell compacting num num/atom) = |

### Image Files (ROLLIN/ROLLOUT)

- **ROLLOUT** (`rollou_()`) serializes interpreter state to a binary file
- **ROLLIN** (`rollin_()`) deserializes state from a binary file
- Image contains: configuration info (15 words -- the first 15 words of `/A/`), messages,
  interpreter registers (area), print names, PNP, CAR/CDR arrays, character constants,
  character type table, and a two-word trailer
- The trailer is `ROLLMAGIC` (`0x4C463441`, "LF4A") followed by `NATOM`. It is optional
  on input: an image written before it existed simply ends after the character table, and
  `ROLLIN`'s probe for it is deliberately kept out of the `ierr` chain. Older
  interpreters ignore the two extra words, so images stay readable in both directions --
  `tests/cases/e3-oldimg.sh` guards that against the shipped `Linux/basic.img`.

**Relocation.** There are three regions above the atom indices, each with its own shift:

| region | old range | shift |
|---|---|---|
| cons cells | `(NFREPO, NFRETO]` | `IDIFF1 = NFREET - NFRETO` |
| floats ("bignums") | `(NFRETO, BIGOLD]` | `IDIFF3 = BIGNUM - BIGOLD` |
| small integers | `(BIGOLD, MAXINT]` | decode with `NUMADO`, re-encode with `NUMADD` |

`move_()` makes **one** pass and classifies each value before touching it, so nothing can
be relocated twice whatever the shifts are. It covers `CAR`/`CDR`, the `ARGS` block, and
the pointer part of every array, which lives in `PNAME` rather than in a cell.

`BIGNUM = NFREET + NATOM`, so the float shift is `IDIFF1 + (NATOM_new - NATOM_old)` --
which is why the trailer exists. The header carries `NUMADO` but not `NATOM`, and

```
NUMADD = MAXINT - (MAXINT - BIGNUM - 1)/2
```

inverts only to `2*NUMADO - MAXINT - 1 = BIGNUM_old + (BIGNUM_old mod 2)`: exact as the
*boundary* between floats and small integers (the extra index, when there is one, encodes
nothing), but one too high as a *shift* when `BIGNUM_old` was odd. Without a trailer,
`ROLLIN` assumes `NATOM` is unchanged, which settles the parity bit for every reload that
does not pass a different `-a`.

Before this was fixed (E3) the code made two passes, both with ranges derived from the
*new* `BIGNUM`, and shifted the floats by the cell offset. Reloading under a different
`-a` therefore aimed every float at the wrong `PNAME` slot -- it read back as whatever
four bytes of packed print-name text lived there -- and a different `-c` left the most
negative small integers below the start of the small-integer pass, where they came back
as cons cells. Nothing crashed; the data was just wrong.

A small integer that no longer fits the smaller `ISMALL` of a larger system saturates.
That value genuinely has no encoding in the new configuration; saturating is the honest
answer and it is what `tests/cases/e3-negimg.sh` expects.

**Validation.** `ROLLIN` rejects an image in two places, and the difference matters:

- **Before anything is written**, it compares the first eight header words against the
  running configuration, checks the three size comparisons (atom space, print names,
  free storage), and checks that the seven header *pointers* are positive, ordered and
  inside their areas. All of these take `L90`, which returns `NIL` with nothing touched,
  so a Lisp-level `(ROLLIN n)` can carry on and `main()` turns it into "not a valid Lisp
  F4 image" and a clean exit 1.
- **After the tables are read**, it checks `PNP` (non-decreasing, `>= 1`, no entry past
  `JBP`) and `CAR`/`CDR` (never zero or negative outside a collection). By then the
  atoms, cells and print names have been partly overwritten, so there is no consistent
  state to return to: this path prints a diagnostic and stops the interpreter, the same
  way a short read does. The header pointers are checked in the first group precisely
  because they are used as subscripts *while* the tables are being read.

Before I6 the tables were trusted entirely, and `REHASH` took `JB` and `L` straight out
of `PNP` -- so one flipped byte was enough for a SIGSEGV. `tests/cases/i6-corruptimg.sh`
sweeps the whole image and asserts that no single-byte corruption produces a signal.

### Garbage Collection (`garb_()`)

Mark-and-sweep with compaction:
- Marks all reachable cells starting from atoms, stack, and registers
- Sweeps unmarked cells back to free list
- Compacting GC moves cells to eliminate fragmentation
- Separate GC for big numbers and atoms (shared space)
- GC statistics tracked in `a_1.garbs` (cell), `a_1.cgarbs` (compacting), `a_1.ngarbs` (bignum), `a_1.agarbs` (atom)

**Roots for the mark phase (STEP 1), in order:** `jaan_1.jack[]`/`jaan_1.jill[]`
up to `tops`; the registers `args[1..nargs]` (`ARG`..`I2CONS` — `#define args
((integer *)&b_1.arg)`, and note `#define ires` aliases the same slot); the
A-stack `b_1.stack[jp..nstack]`; every atom's car and cdr up to `natomp`; then
arrays. A value held only in a C local across an allocation is *not* a root —
`cons_()` protects just its own two arguments, by copying them into
`i1cons`/`i2cons` in `garb0_()`.

**`garb_()` must not disturb the printer.** It can be entered from any
allocation, including one made from inside `UNPACK` (lispf41.c, `L12750`),
which walks the shared print buffer `b_1.prbuff` backwards using `b_1.prtpos`
as its cursor and conses a character atom at each step. The collector prints
`--- GBC. Free cells =` through that same buffer and assigns `b_1.prtpos = 12`.
Before the fix this destroyed `UNPACK`'s cursor and buffer whenever a
collection landed inside it: `UNPACK` returned the wrong characters, and the
atom's own print name was flushed into the middle of the collector's message.
`garb_()` now saves `prtpos` and `prbuff` on entry, restores them at its single
return, and blanks the buffer before printing rather than flushing it. Any new
message added to `garb_()` inherits this protection; anything else that keeps
state in `prbuff`/`prtpos` across an allocation needs the same care.
Regression tests: `tests/cases/unpack-gc.sh` (direct) and
`tests/cases/prolog2-gc.sh` (via `PVARP`, which classifies terms with
`NTHCHAR`).

**Roots are relocated by range, so a root must never hold a raw integer across an
allocation.** STEP 6 rewrites every root -- `JACK`/`JILL` where `JACK > 0`,
`args[1..nargs]` (`ARG`..`I2CONS`, which includes `TEMP1`-`TEMP3`), and the A-stack
`stack[jp..nstack]` -- purely by the numeric range of the value: `[NIL, NATOM]` goes
through `HTAB` (GBCTYP 3), `(NFREET, NUMOVE)` through the float forwarding table (2, 3),
and `[NFREEB, NFREEP]` through the cell forwarding `CDR` (1, 2, 3; the types are
cumulative, so every compacting collection moves cells).  Nothing marks a slot as "not a
pointer".  A size, an index, a counter or a saved `IP`/`ENV` left in one of those places
while something allocates comes back changed whenever its value happens to fall in a
range that moved -- and low atom indices do move, because gensyms fill holes left in
`basic.img`'s atom table.  `matom_`, `mkreal_`, `mknum_` (for a big number), `cons_` and
`terpri_` in `CONCAT`/`PACK` mode (which calls `matom_`) can all collect.  Safe places for a
raw integer: a C local; the A-stack encoded as a small integer (`value + NUMADD`, which is
above every relocated range -- the printer already does this with `iret + NUMADD`); or a
value `<= 0` (left alone by every range test, which is why `JACK` marks frames with
`-ENV`).  Found by `Bugs-09.md` N1; `tests/cases/n1-array-gc.sh`.

**The other half: a C variable must never hold a pointer across a compacting collection.**
`cons_` runs only `garb_(0)`, which moves nothing and frees nothing reachable, so a cell
index in a C local or `static` survives it.  `matom_` runs `garb_(3)`, and `mkreal_` (so
also `mknum_` for a value beyond `ISMALL`) runs `garb_(2)` or `(3)`; those move every cons
cell and every float, and type 3 moves atoms and print names as well.  A cell, float or
atom index, or a `PNAME` byte offset, held in a C variable across one of those calls is
stale afterwards -- and a cell that was reachable *only* from the C variable is gone.
Keep it in an `ARGS` register or on the A-stack, or re-fetch it after the call.  `iread_`
held `sn`, the last cell of the list it was building, in a `static` across `ratom_`: every
atom or float collection inside `READ` cut the list off at that point, silently
(`Bugs-10.md` P1; `tests/cases/p1-read-gc.sh`).  `sn` is now pushed around the `ratom_`
call at `L300`.  The printer in `CONCAT`/`PACK`/`UNPACK` mode (P2, `ccprint_`) and `IQUOREM`'s two-float
result (P4) were the other two instances.

**Marking is depth-bounded, and the fallback matters.** STEP 1 marks
recursively using the A-stack between `IP` and `JP`; when that runs out
(`b_1.ip >= b_1.jp - 1`) it hands the rest to `markl_()`, the non-recursive
Schorr-Waite router, and prints `--- Non-recursive GBC called` the first time
per collection. With the default `-s 1500` a structure of roughly 1500 cells
crosses that line. `markl_()` must apply the same leaf test the inline marker
opens with — `if (s <= b_1.t) goto L50` — on both the CAR and the CDR it is
about to descend into. It did not, so it walked into `NIL` (whose CAR and CDR
are both `NIL`), wrote `CDR(NIL) = -I`, and on the next turn indexed
`carcdr_1.cdr[]` with that negative value: a SIGSEGV on every collection over a
deep structure, `SYSOUT` included. `tests/cases/g1-deepgc.sh` checks both that
the session survives and that `markl_()` was actually reached.

**`garb_()` must not be run out of `ARRUTL`.** An array's pointer part lives in
`PNAME`, so STEP 1, STEP 4 and STEP 6 all have to ask `arrutl_()` where it is.
`arrutl_()` refuses to store anything while `IBREAK` is set — and `IBREAK` *is*
set across the four `cons_()` calls in the error entry `L2400`, which clears it
only afterwards. `garb_()` keeps `ind1`/`len`/`inds`/`lens` in `static` locals,
so a refused query left stale values behind and the array's contents went
unmarked (and, in STEP 6, relocated pointers were written through a stale
index). `arrutl_()` now refuses only actions 1 and 2, which act on Lisp's
behalf; actions 3 and 4 are bookkeeping and always answer. `garb_()` zeroes the
indices before each call as a backstop, the way `move_()` already did. See
`tests/cases/g2-arraybreak.lsp`.

---

## InterLisp Features

- **Dynamic scoping** (not lexical)
- **LAMBDA** - evaluates arguments before binding
- **NLAMBDA** - does not evaluate arguments (like FEXPR)
- **FUNARG** - closure mechanism for limited lexical scoping
- **Super-parentheses**: `]` closes all open parens back to matching `[`
- **Case sensitivity**: raw system is case-sensitive (uppercase); basic.img loads upshift option
- **Structure editor**: `(EDITF funcname)` - edit function definitions interactively
- **Package system**: group functions via CURFILE, save/load with MAKEFILE/LOAD
- **Image save/load**: `(SYSOUT "file.img")` / `(SYSIN "file.img")`

---

## PROLOG2 package (`prolog2.lisp`)

A self-contained Prolog interpreter, added 2026-08-04. New code, not a repair of
`prolog.lisp` — the two share no code and no names and can both be loaded at once.
Needs nothing but the base system: `(READFILE "prolog2.lisp")`. User-facing
documentation is `Documentation/prolog2.txt`; this section covers the internals.

### Representation

| Thing | Encoding |
|---|---|
| Term | An ordinary S-expression, so a Prolog list *is* a Lisp list and `(?H . ?T)` is the head/tail pattern |
| Source variable | An atom whose print name starts with `?` — `?X`, `?ANSWER` |
| Renamed variable | A **fresh cons** `(?V . ?X)`, unique by `EQ`, `CDR` = the original name |
| Clause | `(head . body)`; a fact has an empty body |
| Database | The `PCLAUSES` property of the predicate atom, so predicate names never collide with Lisp functions — a predicate may be called `=` |
| Bindings | An association list of `(variable . term)`. `NIL` is the *empty* binding, so failure must be distinct: the atom **`PFAIL`** |

`ASSOC` compares with `EQ` (verified: `(ASSOC '(A) (LIST (CONS '(A) 1)))` → `NIL`),
which is what makes the fresh-cons variable work.

**Renaming allocates conses rather than interning `PACK`ed atoms.** The first version
built `?X-17` with `PACK`; that consumes one atom per variable per resolution step and
exhausts atom space. `PRENAME` binds `*PMAP*` and maps each distinct source variable of
one clause to one fresh cons, so all its occurrences stay `EQ`.

### Solver

`PSOLVE`/`PSOLVE1` are depth-first and return a **list of binding lists**, one per
solution — not a continuation or coroutine, since LISPF4 has no lexical closures to
build one from. `PSOLVE1` resolves a goal against each clause of its predicate,
replacing the goal by that clause's body ahead of the remaining goals.

**Cut** is real, not clause-local. `PRENAME` rewrites `!` in the body into `(CUT tag)`,
where `tag` identifies the `PSOLVE1` invocation. Executing `(CUT tag)` solves the *rest*
first and sets `*PCUT*` on the way back out — so it prunes on backtracking, not on the
way in. Each `PSOLVE1` stops its clause loop whenever `*PCUT*` is set, and clears it
only if the tag is its own. That is the standard cut barrier: it discards both the
remaining clauses of its own predicate and the alternatives of goals to its left.

Built-ins are dispatched in `PBUILTIN` before any clause lookup; the reserved names are
in `*PBUILTINS*` = `(CUT TRUE FAIL = NOT IS LISP)`, and `PASSERT` refuses a clause whose
head names one. `IS`/`LISP` instantiate first and fail rather than `EVAL` an unbound
variable.

### Globals

| Variable | Purpose |
|---|---|
| `*PDEPTH*` | Resolution steps allowed on one branch (default 40) |
| `*PMAX*` | Solutions collected before stopping (default 100) |
| `*PDEEP*` | Set when a depth limit stopped a search — **must not be `PROG`-bound in `PQUERY`** or the flag is lost on return |
| `*PCUT*` | Pending cut tag |
| `*PGEN*` | Cut-tag counter, `PROG`-bound per query |
| `*PCOUNT*` | Solutions so far, `PROG`-bound per query |
| `*PMAP*` | Per-clause rename map, `PROG`-bound in `PRENAME` |
| `*PPREDS*` | Predicates that currently have clauses |

**`*PDEPTH*` defaults to 40 because each resolution step is a level of Lisp recursion**
and the default parameter stack overflows near 60 (measured). `lispf4 -s 40000` raises
the ceiling in proportion — depth 500 runs fine there. Raising `*PDEPTH*` without also
raising the stack overflows it.

### History: this package found a GC bug

`PVARP` classifies a term by its first character, via `NTHCHAR` → `UNPACK`. No other
package calls `UNPACK` in a tight loop over every term node, which is why prolog2
exposed the collector/print-buffer collision described under **Garbage Collection** —
a variable was occasionally judged not to be one, so no binding was made and it came
back unbound, about once in 150–300 queries. Fixed in `garb_`.

### Tests

`tests/cases/prolog2.sh` covers unification, recursion, `APP` in both directions, cut,
negation, arithmetic and the runaway guard. It is mutation-tested: disabling the cut
rewrite, removing `NOT` from `*PBUILTINS*`, or removing the depth limit each makes it
fail. `tests/cases/prolog2-gc.sh` runs one query 301 times under collection pressure.

---

## Key Function Reference

| Function | File:Line | Description |
|----------|-----------|-------------|
| `main()` | lispf42.c:208 | Entry point, command-line parsing, memory allocation, startup. Rejects a degenerate configuration -- note the `-s` floor of 500 (G4) |
| `init1_()` | lispf42.c:1397 | Machine-dependent initialization (JBYTES, MAXBIG, NUMADD, FUZZ, etc.) |
| `init2_()` | lispf42.c:1490 | Reads SYSATOMS, initializes atoms/hash table/free lists |
| `lispf4_()` | lispf41.c | Main eval/apply loop |
| `rollin_()` | lispf42.c:1734 | Load binary image file. Validates the header pointers before writing anything (`L90`, recoverable) and the `PNP`/`CAR`/`CDR` tables after reading them (`L95`, stops the interpreter) -- see *Validation* under Image Files (I6) |
| `rollou_()` | lispf42.c:1987 | Save binary image file. Ignores write errors, so its callers must check the unit is open first |
| `move_()` | lispf42.c:2094 | Relocate stored values on ROLLIN: CAR/CDR, the ARGS block, **and the pointer part of every array** (mirrors `garb_` STEP 6). One pass; `reloc_` (lispf42.c:2064) classifies each value into cells / floats / small integers first, so nothing is relocated twice |
| `equal_()` | lispf42.c:778 | Structural equality. No cycle detection, but bounded: it tests `apush2_`'s overflow marker (which stops a CAR-circular walk), polls the break flag, and carries a per-call node budget of `max(EQNODES, 100 * NFREET)` (which stops a CDR-circular one). Running out of either plants marker 16 and answers NIL, so both report `--- Stack overflow`. A float and an integer of the same value are **not** equal -- except at zero, where `gtreal_` answers 0.0 for both |
| `subpr_()` | lispf42.c:645 | `SUBPAIR`, and therefore `COPY`. Saves `IP`/`JP` at entry and restores both at `L90`, so the A-stack it consumed is available again for `SYSERROR` to report the overflow (I5); polls the break flag in its MEMB walk (I4) |
| `nchars_()` | lispf42.c:5306 | Renders a form into `PRBUFF`/`PNAME` and counts the characters; the shared exit for `NCHARS`, `PACK`, `UNPACK` and `CONCAT` is `12440` in lispf41.c, which restores `PRBUFF`/`PRTPOS` and only then acts on an interrupt |
| `get_()` | lispf42.c:904 | Property lookup. Answers NIL for a malformed property list -- `RPLACD` on an atom can produce one, and EAPPLY's two hand-inlined copies fall back here |
| `getpn_()` | lispf42.c:948 | **The single decoder for every string operation**: returns the byte offset and length of a litatom/string/substring. A substring's descriptor is three ordinary cons cells that `(CDR s)` hands to Lisp, so this is where the offset and length are validated -- genuine small integers, and inside the string they are a window onto (F1). Answers -1 for anything else |
| `arrutl_()` | lispf42.c:1106 | **The single decoder for an array header**, the way `getpn_` is for a print name: it validates the two header words and the three part bounds before anything subscripts with them, which is what stops a forged type tag (I1) and a corrupt image (I6) from reaching `PNAME`. Actions 1 and 2 (get/set an element) refuse to act while `IBREAK` is set; actions 3 and 4 (bounds, make) must not, because `garb_` and `move_` call them and a refusal leaves their indices stale (G2). Action 4 is exempt from the bounds test -- it *builds* the header as it goes |
| `prinat_()` | lispf42.c:2714 | Print one atom, plus the leading `'` for each nested `(QUOTE x)`. Every write into `PRBUFF` is bounded, but by `IOBUFF-4` rather than by `MARG`: a name too wide for a line overruns the right margin instead of being split, so what `MAKEFILE` writes is what `LOAD` reads back (I2) |
| `priflo_()` | lispf42.c:2921 | Print a float. Asks `signbit`, not `dr < 0.`, so a negative zero keeps its sign and every float bit pattern round-trips through `PRINT`/`READ`. Normalises and extracts digits in `doublereal`; `FUZZ` turns the truncating digit loop into round-to-nearest and must stay half a unit in the last *printed* place, which is `NDIG` significant digits in E format but fewer in F format when leading zeros eat the budget. L51 assumes a finite value; `mkreal_` guarantees one |
| `ratom_()` | lispf42.c:3461 | Token reader. A literal worth zero is an integer only when it held no `.` and no `E` (F3) |
| `garb_()` | lispf42.c:3968 | Garbage collector (mark-and-sweep with compaction) |
| `markl_()` | lispf42.c:4731 | Non-recursive (Schorr-Waite) marker, used when STEP 1 exhausts the A-stack. Needs the same `s <= T` leaf test the inline marker has, on both CAR and CDR (G1) |
| `shift_()` | lispf42.c:3816 | Character input reader / tokenizer (EOF handling at L1300). Classifies with `getcht_` at L1150, folding a lowercase letter to its uppercase type when the upshift option is on -- which is what makes `1.5e3` a number (I7) |
| `lspex_()` | lispf42.c:5365 | Clean exit routine (prints GC stats, calls `exit(0)`) |
| `mess_()` | lispf42.c:5411 | Print system message by number (messages defined in SYSATOMS; `MAXMES+1..` from `xmess[]` in C, N15). Clamps the number, so a Lisp-supplied one cannot index outside `IMESS` |
| `rda1_()` | lispf42.c:5724 | Low-level line reader; sets `ieof=2` on end-of-file |
| `matom_()` | lispf42.c:4939 | Atom creation. `k > 0` interns a literal atom from the `k` bytes in `ABUFF`; `k <= 0` makes an unhashed string of length `-k`. **`ABUFF` is 160 bytes, so that is the hard ceiling on a literal atom.** |
| `openf_()` | lispf42.c:5955 | `OPEN0`: open a file on the first free logical unit >= 10, skipping the reserved 4/5/6 |
| `getcht_()` | lispf42.c:5262 | Query character type table |
| `setcht_()` | lispf42.c:5283 | Set character type table entry |
| `getch_()` | auxillary.c | Read byte -> blank-padded character in an integer |
| `putch_()` | auxillary.c | Store a character's low byte into a byte array |
| `f4_fp()` | auxillary.c | Validated lookup of a logical unit's `FILE*` (NULL if bad/closed) |
| `f4_open()` | auxillary.c:72 | Open file on logical unit |
| `f4_read()` | auxillary.c:184 | Read formatted (text) data |
| `f4_readu()` | auxillary.c:213 | Read unformatted (binary) data |

---

## Lisp Package Evolution (lispf4.orig vs current .lisp files)

The current .lisp files have been significantly enhanced from the originals in lispf4.orig. All current files are internally consistent (every function in RPAQQ pkgFNS has a matching DEFINEQ definition). Key changes:

| Package | Renames | Added Functions | Removed Functions |
|---------|---------|-----------------|-------------------|
| basic2 | `SORT` -> `DSORT` | 64 functions (arithmetic ops, property lists, etc.) | `ARRAY` (was built-in SUBR listed in error) |
| io1 | `*` -> `-*-` | — | — |
| func1 | — | `DEFINE`, `DEFUN`, `DM` | — |
| debug1 | — | `ERSETQ`, `HELP`, `NLSETQ` | — |
| debug2 | `ADVICE-BODY` -> `ADVISE-BODY` | — | — |
| edit | `EDITS` -> `EDITS-INT` (refactored) | `EDITF` rewritten with save/stop/ok, `EDITP`, `EDITS` wrapper added back | Original `EDITF`/`EDITP` replaced |
| makef | `FILELST` -> `CURLIBS` | `FILECREATED`, `SYSIN`, `SYSOUT` | `OPENF`, `SOPENF`, `LOPENF`, `CLOSE-1`, `ROLLIN`, `ROLLOUT` (replaced by XCALL-based approach) |
| history | — | Entirely new package (LISPX, LISPX-RESET, LISPXREAD, REDO, ??, HIST, HFIX) | — |

The file `editv.lisp` is an experimental file and should be ignored.

### Git History for edit.lisp

```
f6e7533  Renamed .l file to .lisp
0281992  Enhanced EDITOR to allow saving and aborting edits
1b290ce  Changes super-parenthesis from <> to the InterLisp standard []
d1405fa  Initial commit
```

---

## I/O Architecture

### Logical Units

The interpreter uses FORTRAN-style logical unit numbers for I/O:

| Unit | Purpose | C mapping |
|------|---------|-----------|
| 5 (`LUNIN`/`LUNINS`) | Standard input | `stdin` |
| 6 (`LUNUT`/`LUNUTS`) | Standard output | `stdout` |
| 4 (`LUNSYS`) | SYSATOMS file (only during init) | opened/closed by `init2_()` |
| 10-30 | User files | opened via `(XCALL 1 ...)` / `(OPEN ...)`; `(XCALL 3 n)` makes unit n's end-of-file end a `READ` (N15); `(XCALL 4 (from to))` renames and `(XCALL 5 name)` deletes a file (N14) |

`Logical_units[100]` array in auxillary.c maps unit numbers to `FILE*` pointers. Units 5 and 6 are
set up by `setup()`. All access goes through `f4_fp()`, which range-checks the unit number and
returns NULL for a closed unit, so every `f4_*` entry point reports failure instead of faulting.
`b_1.maxlun` (99) is enforced by ROLLIN, ROLLOUT, REWIND, IOTAB **and** XCALL.

### Read Path

1. `shift_()` is the character-level reader/tokenizer
2. It calls `rda1_()` at label L1200 to read a new line from `LUNIN`
3. `rda1_()` calls `f4_read()` in auxillary.c for each character
4. `f4_read()` calls `read1()` which calls `getc()` on the FILE* for the logical unit
5. `read1()` tracks `read_status[lun]` (per unit): 1=reading, 2=at EOL, 3=at EOF
6. On EOF, `rda1_()` sets `ieof=2`, which `shift_()` detects at L1300

`rda1_()` still blank-**pads** its card out to `MARGR`, but since K1 it also records what
it really saw, and `shift_()` reads the line or the card **depending on which caller asked**
(M1):

- The entry code says which. `shift_(2)` is the card-level "give me the next character"
  primitive -- `READC`, `READP`, `IOTAB 2`, `RATOM`'s delimiter skip -- and it reads the
  *card*, stopping at `MARGR`, because those callers want the blank padding: `RSTRING`
  rewinds the card with `(READPOS 1)` and collects columns 1..N trusting it is there.
  `shift_(1)`, `(3)` and `(4)` are the token scanner -- `RATOM`'s atom, pname and string
  loops -- and they read the *line*, stopping at `rd_lineend`, because there the padding is
  not input. `shift_()` records `tokmod = (i != 2)` at entry and `L1100` tests
  `rdpos > margr || (tokmod && rdpos > rd_lineend)`. K1 stopped *every* entry at
  `rd_lineend`, so `READC` at the end of a line fell through `L1200` twice and returned a
  character from the *next* line, and `RSTRING`'s loop -- guarded by `(READPOS)`, which the
  refill resets to 1 -- never terminated and took the session down with `--- EOF read from
  standard input` (M1).
- `rd_lineend` is the column of the last character actually on the line. The token scanner
  stops there, so the padding is never delivered as a token character. Before K1 a string
  spanning a newline swallowed all of it (`"abc\ndef"` came back 144 characters long), and
  a `%` at the physical end of a line escaped a *blank* rather than acting as a delimiter.
- `rd_linecut` says the card filled before the newline arrived. `shift_()` then refills and
  **continues the same line** instead of delivering an end-of-line, so a token crossing
  column `MARGR` is one token. Before K1 it silently became two atoms; a 170-column line
  holding a 140-character atom loaded as a three-element list.
- The refill is **lazy**: `L1200` hands over the end-of-line first and reads the next card
  only when a character is actually asked for. An eager refill would swallow a line that
  something else is about to take -- `MESS` reads the message table straight off `SYSATOMS`
  with `rda4_()` the moment `IREAD` has finished the atom table, so system generation
  breaks.
- `rdpend_()` (lispf42.c, beside `rda1_`) answers "is an unread character of the current
  line still in `RDBUFF`". `READP` asks; testing `RDPOS > MARGR` instead would call
  `shift_()` for padding that is not there and block on a fresh read.

Note that a *narrowed* right margin does not discard the surplus of a long line either --
it is continued, not treated as a card sequence-number field. The surplus was never
discarded before this change; it simply became the next card.

`shift_()` classifies each character with `getcht_()` at L1150. `CHTAB` holds one character
per type, so when the upshift option is on (`DREG(4) = T`) a lowercase letter is re-looked-up
under its uppercase form -- but only if it came back as the default type 10, so a `CHTAB`
entry deliberately set to a lowercase character still means what it says. As shipped this
reaches exactly one entry, `E` (type 25, the float exponent marker); before I7, `1.5e3` read
as a literal atom while `1.5E3` read as a number.

### IOTAB

`(IOTAB entry value)` reads and sets the I/O table, which is the `/B/` block from `LUNIN`
onwards (`#define iotab ((integer *)&b_1.lunin)`). It returns the old value.

| Entry | Field | Meaning |
|---|---|---|
| 1 | `LUNIN` | input logical unit (`T` = back to `LUNINS`) |
| 2 | `RDPOS` | read cursor |
| 3 | `LMARGR` | left read margin |
| 4 | `MARGR` | right read margin |
| 5 | `LUNUT` | output logical unit (`T` = back to `LUNUTS`) |
| 6 | `PRTPOS` | print cursor |
| 7 | `LMARG` | left print margin |
| 8 | `MARG` | right print margin |
| 9 | `LEVELL` | print length |
| 10 | `LEVELP` | print level |

This is how `script.2` reads Lisp files: open a file on a unit, then redirect input to it
with `(IOTAB 1 unit)`.

Each entry is clamped: the read margins against `IOBUFF`, the print margins against
`IOBUFF-20` (so `priint_`'s 19-digit scratch area stays inside `PRBUFF`), the unit numbers
against `MAXLUN` -- and a unit that is not open is refused. A left margin may not pass its
right margin: `LMARGR > MARGR` made `shift_` read and discard a whole input line per call
and never yield a character, which swallowed the rest of the session.

`MAKEFILE` sets entries 9 and 10 high around its own writing and restores them afterwards.
K2 raised them from 1000/150 to 1 000 000 each, which moved the truncation cliff but did
not close it: the effective *depth* limit is `min(PRINTLEVEL, (JP-IP)/IDIV - 1)`, so with
`PRINTLEVEL` at a million the binding term is the free A-stack and depends on `-s`, and the
effective *length* limit is the node budget `max(PRNODES, PRINTLENGTH)`, a million once
`PRINTLENGTH` is raised -- so a ring wrote a 2.3 MB file that reset the interpreter on
`LOAD`. M2's fix does not rely on the numbers: **truncation while printing for read-back
is now an error**. `PRIN0`'s second argument sets `SYSFLAG 6` (`DREG(5)`); when it is off
and `prin1_` would emit `---` or `...` (or `#nnn` for an array, M9), it instead sets
`f4_prfail`, raises `ERRTYP 9` and unwinds like a keyboard interrupt. `PRIN0`'s entry in
`lispf4_()` turns that into a `SYSERROR` whose `ARG` names the limit and the figure in
force (`(PRINTLEVEL 288)` at `-s1500` -- the A-stack clamp, which `PRINTLEVEL` itself
cannot raise), so `MAKEFILE`'s `ERRORSET` catches it and reports the file `ABANDONED`
rather than `COMPLETE`. `MAKEFILE` now also turns `SYSFLAG 6` off for its whole run
(restoring it after), keeps `PRINTLENGTH` at a smaller default (10 000, not a million) so a
ring produces a bounded file and a loud diagnostic rather than a large one, and runs its
writing under `(ERRORSET '(MAKEFILE-BODY) T)` so any failure -- printer or otherwise --
lands on the report/cleanup path. `SYSERROR` itself forces `SYSFLAG 6` back on around its
own printing (and `L1`, the reset, restores it), so the error report can never itself fail
to print a deep or circular `ARG`.

`basic.img` sets `MARGR` to 150 and `MARG` to 78. `MARG` is a *layout* limit, not a hard
one: a single atom or string whose printed form is wider than a line overruns it rather
than being split, because splitting it would make the output unreadable (I2). The real
ceiling is `IOBUFF-4` = 156 columns, which is above the read margin, so anything the reader
can take in one line round-trips through `MAKEFILE`/`LOAD`.

---

## Coding Conventions

- All FORTRAN-origin names end with underscore: `init1_()`, `garb_()`, `rollin_()`
- Array accesses use `[i__ - 1]` for 1-to-0 based index conversion
- `*SETC*` comments mark where FORTRAN `CALL SETCAR(I,V)` / `CALL SETCDR(I,V)` was translated to direct array assignment
- FORTRAN loop pattern `for (i__ = i__1; i__ <= i__2 || i__ == i__1; ++i__)` ensures the loop body runs at least once (FORTRAN DO loop semantics)
- Common block struct aliases: `a_1` = `a_`, `b_1` = `b_`, `carcdr_1` = `carcdr_`, etc.
- `#define` macros alias struct members to match FORTRAN EQUIVALENCE statements (e.g., `#define args ((integer *)&b_1.arg)`)
