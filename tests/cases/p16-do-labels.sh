# P16: README.txt says of DO: "label = any label (atom) other than LOOP,
# AFTER, END, or NIL" and "(GO label) = branch to label".  DOWHILE spliced the
# body into a COND clause -- or, for RET LAST and RET LIST, into a PROGN --
# so a label in the body was an unbound variable and a GO to it an undefined
# label.  The body is now generated at PROG level, with the exit test in front
# of it; for RET LAST/LIST the last body form is the value.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }
cp "$ROOT/match.lisp" "$ROOT/ifdo.lisp" . || exit 1

cat > in.lsp <<'EOF2'
(PROGN (SYSFLAG 1 NIL) (LOAD "ifdo.lisp") (QUOTE READY))
(DO FOR VAR K END 3 DO (GO LBL) (PRIN1 (QUOTE SKIPPED)) LBL (PRIN1 K))
(DO FOR VAR K END 6 DO (IF (MEMB K (QUOTE (2 4 6))) THEN (GO NXT)) (PRIN1 K) NXT)
(DO FOR VAR K END 4 RET LIST DO (IF (EQ K 2) THEN (GO SQ)) (SETQ V K) (GO OUT) SQ (SETQ V (QUOTE TWO)) OUT V)
(DO FOR VAR K END 3 RET LAST DO (TIMES K 10))
(DO FOR VAR K END 3 RET LIST DO (TIMES K 10))
(PROGN (SETQ N 0) (DO WHILE (LESSP N 3) DO (SETQ N (ADD1 N))) N)
(PROGN (SETQ N 0) (DO UNTIL (EQ N 4) DO (SETQ N (ADD1 N)) (IF (EQ N 2) THEN (GO AFTER)) (PRIN1 N)) N)
(DO FOR VAR K END 5 DO (IF (EQ K 3) THEN (GO END)) (PRIN1 K))
(DO FOR VAR K END 5 DO (IF (EQ K 3) THEN (RETURN (QUOTE EARLY))))
(DO FOR VAR K END 3 RET (QUOTE DONE) DO (PRIN1 K))
(DO FOR VAR K END 0 RET LIST DO K)
(EXIT)
EOF2
if command -v timeout > /dev/null 2>&1; then
	timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -6 out.txt; exit 1; }
grep -q 'BROKEN' out.txt && { echo "a break occurred:"; grep -B2 'BROKEN' out.txt | head -8; exit 1; }
got=`sed -e '1,/READY/d' -e '/^Exit from Lisp F4/,$d' out.txt | sed -e 's/^[_:]*//' -e 's/[ 	]*$//' | sed -e '/^$/d' | tr '\n' '|'`
want='123NIL|135NIL|(1 TWO 3 4)|30|(10 20 30)|3|1344|12NIL|EARLY|123DONE|NIL|'
[ "$got" = "$want" ] || { echo "wrong results:"; echo "  got:  $got"; echo "  want: $want"; exit 1; }
exit 0
