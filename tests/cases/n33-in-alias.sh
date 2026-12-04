# N33: breaks, traces and advice on (F IN G) -- which go on an alias F-IN-G
# substituted into G's definition -- could not be undone or redone.
# UNTRACE cleared TRACED on the list (F IN G) instead of on the alias, so a
# second TRACE did nothing; READVISE and REBREAK put the advice or break back
# on the alias but left G calling plain F, because UNADVISE/UNBREAK had
# removed the substitution.  ADDINNAME now re-establishes the substitution
# when handed an alias whose substitution is gone, and UNBREAK leaves it in
# place while the alias is still advised.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (FOO (LAMBDA (X) (LIST (QUOTE FOO) X))) (BAR (LAMBDA (Y) (FOO Y))))
(TRACE (FOO IN BAR))
(UNTRACE (FOO IN BAR))
(LIST (QUOTE T1) (GETPROP (QUOTE FOO-IN-BAR) (QUOTE TRACED)) (GETD (QUOTE BAR)))
(TRACE (FOO IN BAR))
(BAR 3)
(UNTRACE (FOO IN BAR))
(DEFINEQ (FOO2 (LAMBDA (X) (LIST (QUOTE FOO2) X))) (BAR2 (LAMBDA (Y) (FOO2 Y))))
(ADVISE (FOO2 IN BAR2) BEFORE (PRINT (QUOTE ADVICE-ON)))
(UNADVISE (FOO2 IN BAR2))
(BAR2 5)
(READVISE (FOO2 IN BAR2))
(BAR2 6)
(DEFINEQ (FOO3 (LAMBDA (X) (LIST (QUOTE FOO3) X))) (BAR3 (LAMBDA (Y) (FOO3 Y))))
(BREAK (FOO3 IN BAR3))
(UNBREAK (FOO3 IN BAR3))
(REBREAK)
(LIST (QUOTE RB) (GETD (QUOTE BAR3)) (CAR (CADDR (GETD (QUOTE FOO3-IN-BAR3)))))
(UNBREAK)
(LIST (QUOTE UB) (GETD (QUOTE BAR3)))
(ADVISE (FOO3 IN BAR3) BEFORE (PRINT (QUOTE ADV3)))
(BREAK (FOO3 IN BAR3))
(UNBREAK (FOO3 IN BAR3))
(BAR3 7)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(T1 NIL (LAMBDA (Y) (FOO Y)))' out.txt || { echo "UNTRACE of (F IN G) left the alias TRACED:"; grep '(T1' out.txt; rc=1; }
grep -q -- '--] FOO-IN-BAR (3)' out.txt || { echo "a second TRACE of (F IN G) did nothing"; rc=1; }
[ "$(grep -c '^_*ADVICE-ON' out.txt)" -eq 1 ] || { echo "READVISE of (F IN G) did not reach G's calls"; rc=1; }
grep -q '(RB (LAMBDA (Y) (FOO3-IN-BAR3 Y)) BREAK1)' out.txt || { echo "REBREAK of (F IN G) left G calling plain F:"; grep '(RB' out.txt; rc=1; }
grep -q '(UB (LAMBDA (Y) (FOO3 Y)))' out.txt || { echo "UNBREAK did not restore G:"; grep '(UB' out.txt; rc=1; }
grep -q '^_*ADV3' out.txt || { echo "UNBREAK of an advised (F IN G) dropped the advice"; rc=1; }
exit $rc
