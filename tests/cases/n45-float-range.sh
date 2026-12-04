# N45 (third item): GETNUM saturates a float beyond the integer range to
# 2**31-1, and FIX, IQUOREM and SETI used it without a word: (FIX 3.0E9)
# was 2.1474836E9, (IQUOREM 3.0E9 7) divided 2147483647, and SETI stored
# 2147483647 for 3.0E9.  IQUOREM -- and so FIX, which is (CAR (IQUOREM N
# 1)) -- now divides such a value in double and hands back a float where
# the result does not fit, as an integer that large is a float here anyway;
# SETI, whose slot cannot hold it, makes it an illegal argument.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE F) (FIX 3.0E9) (FIX -3.0E9) (FIX 7.9) (FIX -7.9))
(LIST (QUOTE Q) (IQUOREM 3.0E9 7) (IQUOREM -3.0E9 7) (IQUOREM 7 3.0E9) (IQUOREM -3 2))
(LIST (QUOTE Z) (ERRORSET (QUOTE (IQUOREM 3.0E9 0.5)) NIL) (ERRORN))
(SETQ AR (ARRAY 2 2 0))
(LIST (QUOTE S) (ERRORSET (QUOTE (SETI AR 1 3.0E9)) NIL) (ERRORN) (ELTI AR 1))
(EXIT)
EOF

UBSAN_OPTIONS=print_stacktrace=0 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'runtime error' out.txt && { echo "undefined behaviour:"; grep 'runtime error' out.txt; rc=1; }
grep -q '(F 3.E9 -3.E9 7 -7)' out.txt || { echo "FIX of a large float went wrong:"; grep '(F ' out.txt; rc=1; }
grep -q '(Q (428571428 . 4) (-428571428 . -4) (0 . 7) (-1 . -1))' out.txt || { echo "IQUOREM of a large float went wrong:"; grep '(Q ' out.txt; rc=1; }
grep -q '(Z NIL 8)' out.txt || { echo "a divisor truncated to 0 is no longer an error"; rc=1; }
grep -q '(S NIL 9 0)' out.txt || { echo "SETI stored an out-of-range float:"; grep '(S ' out.txt; rc=1; }
exit $rc
