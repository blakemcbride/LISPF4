# P6: 679bed8 made TRACE-PRINT call PRINTLEVEL-PUSH and RESET-DRAIN, which
# are ordinary Lisp written with CONS, CAR, CDR and LIST.  Tracing one of
# those then traced the trace printer: (TRACE CONS) and one CONS overflowed
# the parameter stack and reset, (TRACE CDR) printed 135 KB and (TRACE CAR)
# 303 KB.  TRACE-PRINT now binds *TRACING while it prints and does nothing
# when entered with it set, so whatever the printer calls is not traced.  The
# binding is dynamic, so an error inside a traced function unwinds it.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

run() {
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp 2>&1 | head -c 400000 > out.txt
	else
		"$LISPF4" "$LISPF4_IMG" < in.lsp 2>&1 | head -c 400000 > out.txt
	fi
}

cat > in.lsp <<'EOF2'
(TRACE CONS)
(CONS (QUOTE (1 2)) (QUOTE (3)))
(UNTRACE CONS)
(DE G (X) (CAR X))
(TRACE G)
(ERRORSET (QUOTE (G 5)) NIL)
(G (QUOTE (A)))
(UNTRACE)
(LIST (QUOTE AFTER) *TRACING (CONS 1 2))
(EXIT)
EOF2
run
grep -q 'owerflow\|overflow' out.txt && { echo "(TRACE CONS) overflowed the stack"; grep -m2 'verflow' out.txt; exit 1; }
[ `grep -c '^--- Reset' out.txt` -eq 1 ] || { echo "the session reset"; exit 1; }
grep -qF -- '--] CONS ((1 2) (3))' out.txt || { echo "no entry trace for CONS"; head -12 out.txt; exit 1; }
grep -qF -- '[-- CONS ((1 2) 3)' out.txt || { echo "no exit trace for CONS"; head -12 out.txt; exit 1; }
[ `grep -c -- '--] CONS' out.txt` -eq 1 ] || { echo "CONS was traced `grep -c -- '--] CONS' out.txt` times for one call"; exit 1; }
#  an error inside a traced function must not leave tracing switched off
grep -qF -- '--] G ((A))' out.txt || { echo "G is no longer traced after an error inside a traced call"; grep ' G ' out.txt; exit 1; }
grep -qF -- '[-- G A' out.txt || { echo "no exit trace for G"; exit 1; }
grep -qF '(AFTER NIL (1 . 2))' out.txt || { echo "session did not end cleanly"; tail -5 out.txt; exit 1; }

#  CAR and CDR are used by everything, so tracing them is noisy -- but it
#  must end, with the right value, in a modest amount of output
for f in CAR CDR LIST; do
	printf '(PROGN (TRACE %s) (SETQ R (%s (QUOTE (A B)))) (UNTRACE) (QUOTE DONE))\n(LIST (QUOTE R) R)\n(EXIT)\n' $f $f > in.lsp
	run
	n=`wc -c < out.txt`
	[ "$n" -gt 20000 ] && { echo "(TRACE $f): $n bytes of output"; exit 1; }
	grep -q 'verflow' out.txt && { echo "(TRACE $f) overflowed the stack"; exit 1; }
	case $f in
		CAR) want='(R A)' ;; CDR) want='(R (B))' ;; LIST) want='(R ((A B)))' ;;
	esac
	grep -qF "$want" out.txt || { echo "(TRACE $f): wrong value or no end"; tail -4 out.txt; exit 1; }
done
exit 0
