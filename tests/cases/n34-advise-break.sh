# N34: ADVISE1 unbroke the function (BR (UNBREAK1 FN)) so it could advise
# the real definition, and never broke it again -- so (BREAK FOO) then
# (ADVISE FOO ...) or (TRACE FOO) silently left FOO unbroken.  UNADVISE1
# already re-breaks; ADVISE1 now does too, on every exit after the unbreak.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (FOO (LAMBDA (X) (LIST (QUOTE FOO) X))))
(BREAK FOO)
(ADVISE FOO BEFORE (PRINT (QUOTE ADV)))
(LIST (QUOTE B1) (CAR (CADDR (GETD (QUOTE FOO)))) (AND (CAR (GETPROP (QUOTE FOO) (QUOTE BROKEN))) T))
(UNBREAK FOO)
(FOO 1)
(UNADVISE FOO)
(LIST (QUOTE B2) (FOO 2) (GETD (QUOTE FOO)))
(DEFINEQ (FOO2 (LAMBDA (X) X)))
(BREAK FOO2)
(TRACE FOO2)
(LIST (QUOTE B3) (CAR (CADDR (GETD (QUOTE FOO2)))))
(UNBREAK FOO2)
(UNTRACE FOO2)
(LIST (QUOTE B4) (GETD (QUOTE FOO2)))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(B1 BREAK1 T)' out.txt || { echo "ADVISE removed the break:"; grep '(B1' out.txt; rc=1; }
grep -q '^_*ADV$' out.txt || { echo "after UNBREAK the advice was gone"; rc=1; }
grep -q "(B2 (FOO 2) (LAMBDA (X) (LIST 'FOO X)))" out.txt || { echo "UNADVISE did not restore the definition:"; grep '(B2' out.txt; rc=1; }
grep -q '(B3 BREAK1)' out.txt || { echo "TRACE removed the break:"; grep '(B3' out.txt; rc=1; }
grep -q '(B4 (LAMBDA (X) X))' out.txt || { echo "UNBREAK then UNTRACE did not restore the definition:"; grep '(B4' out.txt; rc=1; }
exit $rc
