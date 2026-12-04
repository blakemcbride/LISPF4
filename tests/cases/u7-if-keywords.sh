# U1.31 (.blake/UnmatchedFunctionality.md): IF in ifdo.lisp parsed its
# keyword form right to left and silently dropped what it did not expect.
#   (IF ZEROP N THEN 1 ELSE 2)   ZEROP vanished: (COND (N 1) (T 2))
#   (IF X ELSEIF N THEN 3)       the first predicate vanished
#   (IF T THEN 1 ELSEIF X)       the last predicate joined the THEN clause
#   (IF NIL THEN 1 ELSE)         became (COND (1))
# It is read left to right now; several items before THEN are one call, a
# clause without THEN returns its predicate, and a misplaced keyword is an
# error.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }
cp "$ROOT/match.lisp" "$ROOT/ifdo.lisp" . || exit 1

cat > drv.lsp <<'EOF'
(LOAD "ifdo.lisp")
(SETQ N 5)
(SETQ X 5)
(LIST (QUOTE A) (IF ZEROP N THEN 1 ELSE 2))
(LIST (QUOTE B) (IF X ELSEIF N THEN 3))
(LIST (QUOTE C) (IF T THEN 1 ELSEIF X))
(LIST (QUOTE D) (IF NIL THEN 1 ELSE))
(LIST (QUOTE E) (IF X THEN ELSEIF N THEN 3))
(LIST (QUOTE F) (IF (ZEROP N) THEN 1 ELSEIF (EQ N 5) THEN (QUOTE A) (QUOTE FIVE) ELSE 3))
(LIST (QUOTE G) (IF NIL THENRET ELSEIF N THENRET ELSE 9))
(LIST (QUOTE H) (IF (ZEROP N) 1 2) (IF N 1))
(LIST (QUOTE I) (IF-C (QUOTE (A THEN B C ELSEIF D THENRET ELSE G))))
(LIST (QUOTE J) (ERRORSET (QUOTE (IF A THEN 1 THEN 2)) NIL))
(DE CF (N) (IF ZEROP N THEN 1 ELSE (TIMES N (CF (SUB1 N)))))
(COMPILE (QUOTE (CF)))
(LIST (QUOTE L) (DO FOR VAR I BEG 10 END 7 INC -1 RET LIST DO I))
(PROGN (SETQ CNT 0) (DO FOR VAR I BEG 1 END (PROGN (SETQ CNT (ADD1 CNT)) 3) DO I) (LIST (QUOTE M) CNT))
(LIST (QUOTE K) (CF 4) (EQUAL (GETD (QUOTE CF)) (QUOTE (LAMBDA (N) (COND ((ZEROP N) 1) (T (TIMES N (CF (SUB1 N)))))))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
rc=0
chk() { grep -q -F "$1" out.txt || { echo "$2: wanted $1"; grep "^_*(${1%% *} " out.txt; rc=1; }; }
chk '(A 2)' "a predicate written without its parentheses"
chk '(B 5)' "a clause with no THEN before ELSEIF"
chk '(C 1)' "a trailing ELSEIF with no THEN"
chk '(D NIL)' "an empty ELSE"
chk '(E 5)' "THEN with nothing after it"
chk '(F FIVE)' "ELSEIF with two consequents"
chk '(G 5)' "THENRET"
chk '(H 2 1)' "the keyword-less form"
chk '(I (COND (A B C) (D) (T G)))' "the README example"
chk '(J NIL)' "a misplaced THEN is an error"
chk '(K 24 T)' "COMPILE of an IF"
chk '(L (10 9 8 7))' "DO FOR with a negative INC counts down (U3.24)"
chk '(M 1)' "DO FOR evaluates END once (U3.24)"
[ $rc -ne 0 ] && tail -30 out.txt
exit $rc
