# U1.26-U1.30 (.blake/UnmatchedFunctionality.md), the file package:
#   - (MAKEFILE 'FOO) with no file name failed in the rename and left NIL.tmp;
#     (SYSOUT) wrote an image to a file called NIL.
#   - (PROP p a1 a2) gave a2 the property with value NIL when it had none.
#   - ADDVARS, COMS, (* text), PROPS and (VARS (var form)) were "BAD PRETTYCOM"
#     and the file was written without them, MAKEFILE saying COMPLETE.
#   - (PRETTYPRINT '(* FL) T) at top level was "Unbound variable AL" and a reset.
#   - FILECREATED printed "NIL" for a NIL PRETTYHEADER.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DE FOO1 (X) X)
(RPAQQ FOOFNS (FOO1))
(RPAQQ FOOCOMS "TEST")
(RPAQQ FIE 5)
(PUTPROP (QUOTE G1) (QUOTE COLOR) (QUOTE RED))
(PUTPROP (QUOTE G1) (QUOTE SIZE) 3)
(RPAQQ ZL (A))
(RPAQQ FOOVARS (FIE (VARS (GV3 (LIST 1 2))) (PROP COLOR G1 G2) (PROPS (G1 SIZE))
  (ADDVARS (ZL B C) (ZNEW Q)) (COMS (P (PRINT (QUOTE HELLO))) (* A COMMENT)) (* ANOTHER)))
(LIST (QUOTE NONAME) (MAKEFILE (QUOTE FOO)))
(LIST (QUOTE NAMED) (MAKEFILE (QUOTE FOO) "foo.out"))
(LIST (QUOTE SYSOUT) (SYSOUT))
(RPAQQ FL (FOO1))
(PROGN (PRETTYPRINT (QUOTE (* FL)) T) (QUOTE PRETTY-DONE))
(PROGN (SETQ PRETTYHEADER NIL) (PRIN1 "<") (FILECREATED "4-DEC-78") (PRIN1 ">") (TERPRI) (SETQ PRETTYHEADER "FILE CREATED ") (QUOTE HDR))
(FILECREATED "4-DEC-78")
(PROGN (SETQ ZL (QUOTE (A))) (REMPROP (QUOTE G1) (QUOTE SIZE)) (REMPROP (QUOTE G1) (QUOTE COLOR)) (QUOTE CLEARED))
(LOAD "foo.out")
(LIST (QUOTE ZL) ZL (QUOTE ZNEW) ZNEW (QUOTE GV3) GV3)
(LIST (QUOTE G2) (GETPROPLIST (QUOTE G2)))
(LIST (QUOTE G1) (GETPROP (QUOTE G1) (QUOTE SIZE)) (GETPROP (QUOTE G1) (QUOTE COLOR)))
(DE FOO1 (X) (LIST X))
(LOAD "foo.out" (QUOTE PROP))
(LIST (QUOTE P) (FOO1 1) (GETPROP (QUOTE FOO1) (QUOTE EXPR)))
(PLUS 400 26)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
rc=0
grep -q '(NONAME NIL)' out.txt || { echo "MAKEFILE with no file name did not answer NIL"; rc=1; }
grep -q 'NO FILE NAME GIVEN' out.txt || { echo "MAKEFILE/SYSOUT with no file name gave no message"; rc=1; }
[ -e NIL.tmp ] && { echo "MAKEFILE with no file name left NIL.tmp"; rc=1; }
[ -e NIL ] && { echo "(SYSOUT) wrote a file called NIL"; rc=1; }
grep -q '(SYSOUT NIL)' out.txt || { echo "(SYSOUT) did not answer NIL"; rc=1; }
grep -q '(NAMED FOO)' out.txt || { echo "MAKEFILE did not complete"; rc=1; }
grep -q 'BAD PRETTYCOM' out.txt && { echo "a supported file command was rejected:"; grep 'BAD PRETTYCOM' out.txt; rc=1; }
grep -q 'NO COLOR PROPERTY FOR G2' out.txt || { echo "no warning for the atom without the property"; rc=1; }
grep -q 'Unbound variable' out.txt && { echo "PRETTYPRINT of (* FL) hit an unbound variable"; rc=1; }
grep -q 'PRETTY-DONE' out.txt || { echo "PRETTYPRINT of (* FL) did not return"; rc=1; }
grep -q '^_*<>$' out.txt || { echo "FILECREATED printed something for a NIL PRETTYHEADER"; rc=1; }
grep -q 'FILE CREATED 4-DEC-78' out.txt || { echo "FILECREATED lost its normal header"; rc=1; }
grep -q '(ZL (A B C) ZNEW (Q) GV3 (1 2))' out.txt || { echo "ADDVARS / (VARS (var form)) did not round-trip:"; grep '(ZL ' out.txt; rc=1; }
grep -q '^_*HELLO$' out.txt || { echo "the P command inside COMS did not round-trip"; rc=1; }
grep -q '(G2 NIL)' out.txt || { echo "loading the file gave G2 a property it never had:"; grep '(G2 ' out.txt; rc=1; }
grep -q '(G1 3 RED)' out.txt || { echo "PROP / PROPS did not round-trip:"; grep '(G1 ' out.txt; rc=1; }
tr '\n' ' ' < out.txt | tr -s ' ' | grep -q '(P (1) (LAMBDA (X) X))' || { echo "(LOAD file 'PROP) did not put the definition on EXPR and keep the current one (U3.12):"; grep '(P ' out.txt; rc=1; }
grep -q '426' out.txt || { echo "session did not survive"; rc=1; }
[ $rc -ne 0 ] && tail -30 out.txt
exit $rc
