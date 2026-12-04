# P17: PQUERY handed the query goals to the solver as typed.  A ! in a clause
# body is turned into (CUT tag) by PRENAME1, but a ! in a query never was, so
# it was looked up as a predicate with no clauses and the query failed: NO.
# PQUERY now maps a top-level ! to (CUT 0) -- a tag no clause has, so it cuts
# everything to its left in the query -- and clears the cut when it is done.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }
cp "$ROOT/prolog2.lisp" . || exit 1

cat > in.lsp <<'EOF2'
(PROGN (SYSFLAG 1 NIL) (LOAD "prolog2.lisp") (QUOTE READY))
(<- (P 1))
(<- (P 2))
(<- (P 3))
(PQ (P ?X) ! (P ?Y))
(PQ (P ?X) (P ?Y) !)
(PQ ! (P ?X))
(PQ (P ?X))
(<- (FIRST ?X) (P ?X) !)
(PQ (FIRST ?X) (P ?Y))
(PQ (P ?X) ! (P ?Y) !)
(PQ (P ?X))
(EXIT)
EOF2
if command -v timeout > /dev/null 2>&1; then
	timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -6 out.txt; exit 1; }
got=`sed -e '1,/READY/d' -e '/^Exit from Lisp F4/,$d' out.txt | sed -e 's/^[_:]*//' -e 's/[ 	]*$//' | sed -e '/^$/d' | tr '\n' '|'`
want='P|P|P|?X = 1|?Y = 1|?X = 1|?Y = 2|?X = 1|?Y = 3|3|?X = 1|?Y = 1|1|?X = 1|?X = 2|?X = 3|3|?X = 1|?X = 2|?X = 3|3|FIRST|?X = 1|?Y = 1|?X = 1|?Y = 2|?X = 1|?Y = 3|3|?X = 1|?Y = 1|1|?X = 1|?X = 2|?X = 3|3|'
[ "$got" = "$want" ] || { echo "wrong results:"; echo "  got:  $got"; echo "  want: $want"; exit 1; }
exit 0
