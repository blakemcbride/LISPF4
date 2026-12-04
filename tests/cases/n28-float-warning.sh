# N28: when float space ran low, MKREAL raised ERRTYP 21, whose message is
# "--- Argument not an array" (I8's sibling, from the FORTRAN); floats live
# in the bignum end of the print-name area, so it is now 37, "Bignum/atom
# space almost exhausted", as MATOM uses.  And the warning, like every
# warning raised inside a SUBR, surfaces at the next EVAL -- which, when the
# SUBR was the last thing ERRORSET's form did, was after ERRORSET had
# returned: the warning escaped it and broke the caller.  ERRORSET now
# evaluates one more statement inside its PROG, so the warning is caught.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(SETQ L NIL)
(DEFINEQ (FILL (LAMBDA (N) (PROG (R) LP (COND ((ZEROP N) (RETURN (LENGTH L)))) (SETQ R (ERRORSET (QUOTE (PLUS 0.5 N)) T)) (OR R (RETURN (LIST (QUOTE CAUGHT) N))) (SETQ L (CONS (CAR R) L)) (SETQ N (SUB1 N)) (GO LP)))))
(FILL 3000)
(LIST (QUOTE OK) (ERRORSET (QUOTE (PLUS 1 2)) T) (ERRORSET (QUOTE (CAR 5)) NIL))
(EXIT)
EOF

"$LISPF4" -c100000 -a3000 -s1500 -p5000 "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'Argument not an array' out.txt && { echo "low float space said \"Argument not an array\""; rc=1; }
grep -q 'Bignum/atom space almost exhausted' out.txt || { echo "no low-space warning"; rc=1; }
grep -q '(CAUGHT [0-9]' out.txt || { echo "the warning escaped the ERRORSET around the form"; rc=1; }
grep -q 'BROKEN' out.txt && { echo "the warning broke the caller"; rc=1; }
grep -q '(OK (3) NIL)' out.txt || { echo "ERRORSET's ordinary results changed"; rc=1; }
exit $rc
