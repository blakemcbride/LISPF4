# N25: AND special-cased an empty argument list ((AND) is T) but OR did
# not: (OR) went straight to the "FSUBR arglist must be a list" check and
# raised "Illegal argument (fsubr)  OR - NIL" instead of returning NIL.
# That bites generated code, which builds (CONS 'OR clauses) with no clauses.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE R) (OR) (AND) (OR NIL) (OR NIL 3) (OR 4 (CAR 5)) (EVAL (CONS (QUOTE OR) NIL)))
(DEFINEQ (G (LAMBDA (X) (PROG NIL (OR) (RETURN (LIST X (OR)))))))
(G 7)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'Illegal argument' out.txt && { echo "(OR) raised an error"; rc=1; }
grep -q '(R NIL T NIL 3 4 NIL)' out.txt || { echo "(OR) is not NIL, or OR/AND broke"; rc=1; }
grep -q '(7 NIL)' out.txt || { echo "(OR) inside a function body went wrong"; rc=1; }
exit $rc
