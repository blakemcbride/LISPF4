# N43 (first item): COMPILE in ifdo.lisp rewrote every (IF ...), (DO ...)
# and (ITP ...) it found in a definition, quoted data included, so
# '(IF A THEN B) inside a compiled function became '(COND (A B)).  COMP2
# now leaves a quoted form alone -- except a quoted LAMBDA or NLAMBDA, which
# is code (the MAPC L '(LAMBDA ...) idiom) and is still compiled.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/ifdo.lisp" "$ROOT/match.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(LOAD "ifdo.lisp")
(DEFINEQ (FOO (LAMBDA (X) (LIST (QUOTE (IF A THEN B)) (IF X THEN 1 ELSE 2) (MAPCAR (QUOTE (1 2)) (QUOTE (LAMBDA (Y) (IF (EQ Y 1) THEN (QUOTE ONE) ELSE (QUOTE TWO)))))))))
(COMPILE (QUOTE (FOO)))
(LIST (QUOTE R) (FOO NIL))
(LIST (QUOTE D) (CADR (CADDR (GETD (QUOTE FOO)))))
(LIST (QUOTE C) (CAR (CADDR (CADDR (GETD (QUOTE FOO))))))
(LIST (QUOTE L) (CAR (CADDR (CADR (CADDR (CAR (CDDDR (CADDR (GETD (QUOTE FOO))))))))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q "(R ((IF A THEN B) 2 (ONE TWO)))" out.txt || { echo "quoted data was rewritten:"; grep '(R ' out.txt; rc=1; }
grep -q "(D '(IF A THEN B))" out.txt || { echo "the quoted form in the definition changed:"; grep '(D ' out.txt; rc=1; }
grep -q '(C COND)' out.txt || { echo "the IF in code was not compiled:"; grep '(C ' out.txt; rc=1; }
grep -q '(L COND)' out.txt || { echo "the IF in a quoted LAMBDA was not compiled:"; grep '(L ' out.txt; rc=1; }
grep -q BROKEN out.txt && { echo "an error broke into the debugger"; rc=1; }
exit $rc
