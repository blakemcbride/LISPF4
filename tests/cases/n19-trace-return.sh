# N19: TRACE's per-function lambda gave up with (RETURN) when ADVISE1
# declined (an undefined function), but the lambda runs under MAPCAR with no
# PROG of its own, so the RETURN left whatever PROG was dynamically
# innermost: the caller's.  At top level it broke LISPX ("--- LISPX
# drop-thru"); inside a PROG it skipped the rest of the caller.  The test is
# now a COND clause.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(TRACE NOSUCHFN)
(QUOTE AFTER-TOP)
(PROG NIL (TRACE NOSUCHFN2) (PRINT (QUOTE AFTER)) (RETURN (QUOTE END)))
(DEFINEQ (FOO (LAMBDA (X) (PLUS X 1))))
(TRACE FOO)
(LIST (QUOTE CALL) (FOO 2))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'LISPX drop-thru\|BROKEN' out.txt && { echo "TRACE of an undefined function broke the top level"; rc=1; }
grep -q '^_*AFTER-TOP$' out.txt || { echo "the form after (TRACE NOSUCHFN) did not run at the top level"; rc=1; }
grep -q '^_*AFTER$' out.txt || { echo "TRACE returned from the caller's PROG"; rc=1; }
grep -q '^END$' out.txt || { echo "the caller's PROG did not return END"; rc=1; }
grep -q '^\[-- FOO 3' out.txt || { echo "tracing a defined function no longer works"; rc=1; }
grep -q '(CALL 3)' out.txt || { echo "the traced function returned the wrong value"; rc=1; }
[ $rc -ne 0 ] && tail -14 out.txt
exit $rc
