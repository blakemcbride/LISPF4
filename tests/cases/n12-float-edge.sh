# N12: PRIFLO writes a float's sign, point and fraction digits straight into
# PRBUFF, and only PRIINT -- called for the integer part and the exponent --
# starts a new line when PRBUFF is nearly full.  With a right margin past
# about 125 (IOTAB 8 allows 140), a float near the end of the buffer was
# split: "-" ended one line and the digits began the next, which reads back
# as the atom - and a positive number; and LIMIT, computed before the wrap,
# let the fraction run on (1.000000070040877542254520449205301702022552490234375E20).
# With a zero integer part PRIINT was never called, so after (IOTAB 6 155)
# the digits were written past the end of PRBUFF (UBSan: index 160 out of
# bounds).  PRIFLO now starts a new line before its first character unless
# the whole float fits.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

A=AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
cat > drv.lsp <<EOF
(SETQ L (LIST (QUOTE $A) -1E20 0.5 -2.25 1.5E-30))
(PROGN (SETQ U (OPEN0 "fl.txt" NIL NIL)) (OUTUNIT U) (IOTAB 8 140) (PRIN0 L T) (TERPRI) (OUTUNIT T) (XCALL 2 U) (IOTAB 8 78) (QUOTE WRITTEN))
(PROGN (SETQ U (OPEN0 "fl.txt" T NIL)) (SETQ U0 (INUNIT U)) (SETQ M (READ)) (INUNIT U0) (XCALL 2 U) (QUOTE READ-BACK))
(LIST (QUOTE SAME) (EQUAL L M))
(PROGN (IOTAB 6 155) (PRIN1 0.123456) (TERPRI) (QUOTE EDGE1))
(PROGN (IOTAB 6 155) (PRIN1 -123456.7) (TERPRI) (QUOTE EDGE2))
(PLUS 400 12)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
rc=0
grep -q '(SAME T)' out.txt || { echo "a list printed at margin 140 did not read back EQUAL:"; cat fl.txt; rc=1; }
grep -q '[0-9]\{20\}' fl.txt && { echo "a float was printed with a runaway fraction"; rc=1; }
grep -q '^\.123456$' out.txt || { echo "a float at column 155 was not printed whole on a fresh line"; rc=1; }
grep -q '^-123456\.7$' out.txt || { echo "a negative float at column 155 was not printed whole on a fresh line"; rc=1; }
grep -q '^_*412$' out.txt || { echo "session did not survive"; rc=1; }
[ $rc -ne 0 ] && tail -12 out.txt
exit $rc
