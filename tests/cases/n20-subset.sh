# N20: SUBSET collected the predicate's VALUES, not the elements, and walked
# the REVERSED list with the step function -- so (SUBSET '(1 2 3 4)
# '(LAMBDA (X) (GREATERP X 2))) gave (T T), and with CDDR as the step it
# visited 4 and 2 instead of 1 and 3.  A test predicate that returns its
# argument (NUMBERP) hid the first half.  It now walks L forward and
# collects the elements, in order.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE S1) (SUBSET (QUOTE (1 2 3 4)) (QUOTE (LAMBDA (X) (GREATERP X 2)))))
(LIST (QUOTE S2) (SUBSET (QUOTE (1 2 3 4)) (QUOTE NUMBERP) (QUOTE CDDR)))
(LIST (QUOTE S3) (SUBSET (QUOTE (1 A 2 B)) (QUOTE NUMBERP)))
(LIST (QUOTE S4) (SUBSET NIL (QUOTE NUMBERP)))
(LIST (QUOTE S5) (PROG ((Y 2)) (RETURN (SUBSET (QUOTE (1 2 3)) (QUOTE (LAMBDA (X) (GREATERP X Y)))))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
for want in '(S1 (3 4))' '(S2 (1 3))' '(S3 (1 2))' '(S4 NIL)' '(S5 (3))'; do
	grep -q -F "$want" out.txt || { echo "expected $want"; rc=1; }
done
[ $rc -ne 0 ] && grep '(S[0-9]' out.txt
exit $rc
