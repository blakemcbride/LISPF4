# N16: the reader kept a token numeric while every character was a digit,
# `.', `+', `-' or `E', with no digit required, so -E, .E, +., -. and +E5
# read as zero, 1E and 1E+ as 1., and 1E+-2 as .01.  The printer's escape
# test does require a digit, so an atom with one of those names (made with
# %, since K9) printed bare and came back from MAKEFILE/LOAD as a number.
# A number now needs a mantissa digit, an E needs a digit after it, and an E
# takes at most one sign; anything else is a literal atom, as in InterLisp.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE LIT) (MAPCAR (QUOTE (-E +E5 .E .E5 -E3 +. -. 1E 1E+ 1E+-2 1E-+2)) (QUOTE LITATOM)))
(LIST (QUOTE NUM) (MAPCAR (QUOTE (1E5 -1.5E-3 +5 .5 5. -0.0 1.E20 0E5 +.5 -.5E2 1E+2 1E-2)) (QUOTE (LAMBDA (X) (AND (NUMBERP X) T)))))
(LIST (QUOTE VAL) 1E+2 1E-2 -.5E2 +5)
(CURFILE DG)
(SETQ DGVARS (QUOTE (ATS)))
(SETQ DGCOMS (QUOTE (DG)))
(SETQ ATS (QUOTE (%-E %+E5 %.E %+. %-. %1E %1.2.3)))
(MAKEFILE (QUOTE DG) "dg.lisp")
(SETQ ATS NIL)
(LOAD "dg.lisp")
(LIST (QUOTE RELOADED) (MAPCAR ATS (QUOTE LITATOM)))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
rc=0
grep -q '(LIT (T T T T T T T T T T T))' out.txt || { echo "a digitless token was read as a number:"; grep 'LIT' out.txt; rc=1; }
grep -q '(NUM (T T T T T T T T T T T T))' out.txt || { echo "a real number stopped reading as one:"; grep 'NUM' out.txt; rc=1; }
grep -q '(VAL 100\. \.01 -50\. 5)' out.txt || { echo "number values changed:"; grep 'VAL' out.txt; rc=1; }
grep -q 'MAKEFILE DG COMPLETE' out.txt || { echo "MAKEFILE did not complete"; rc=1; }
grep -q '(RELOADED (T T T T T T T))' out.txt || { echo "atoms came back from MAKEFILE/LOAD as numbers:"; grep 'RELOADED' out.txt; rc=1; }
[ $rc -ne 0 ] && tail -12 out.txt
exit $rc
