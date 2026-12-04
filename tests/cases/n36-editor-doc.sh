# N36: three departures from UsersGuide.txt in the editor.  (XTR (PRINT L))
# and (XTR PRINT) are documented and answered ILLEGAL COMMAND -- XTR's
# arguments are a location, and an element that is not an edit command is
# now searched for, as F does.  After a failing command in a command list
# given to EDITS/EDITF, EDMSG cleared the list and went on reading commands
# from the current input, eating the rest of a script or LOADed file; such
# an edit now ends as STOP (the original comes back) and nothing is read.
# And -n past the start of the list made the current expression NIL
# instead of saying LIST EMPTY.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE X1) (EDITS (QUOTE (LAMBDA (L) (COND ((NULL L) NIL) (T (PRINT L))))) (QUOTE (3 (XTR (PRINT L))))))
(LIST (QUOTE X2) (EDITS (QUOTE (LAMBDA (L) (COND ((NULL L) NIL) (T (PRINT L))))) (QUOTE (3 (XTR PRINT)))))
(LIST (QUOTE X3) (EDITS (QUOTE (LAMBDA (L) (COND ((NULL L) NIL) (T (PRINT L))))) (QUOTE (3 (XTR 3 2)))))
(LIST (QUOTE X4) (EDITS (QUOTE (LAMBDA (L) (COND ((NULL L) NIL) (T (PRINT L))))) (QUOTE (3 (XTR F PRINT)))))
(LIST (QUOTE B1) (EDITS (QUOTE (A (PRINT L) C)) (QUOTE ((XTR (GO X))))))
(LIST (QUOTE AFTER-B1) 1)
(LIST (QUOTE N1) (EDITS (QUOTE ((A) (B) (C))) (QUOTE (-4 (1 Z)))))
(LIST (QUOTE N2) (EDITS (QUOTE ((A) (B) (C))) (QUOTE (-3 (1 Z)))))
(LIST (QUOTE OK1) (EDITS (QUOTE (A B C)) (QUOTE ((2 Q) (N D)))))
(LIST (QUOTE END) 2)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
for x in X1 X2 X3 X4; do
	grep -q "($x (LAMBDA (L) (PRINT L)))" out.txt || { echo "$x: XTR did not extract (PRINT L)"; rc=1; }
done
grep -q 'ILLEGAL COMMAND' out.txt && { echo "a documented XTR form was refused"; rc=1; }
grep -q '(B1 (A (PRINT L) C))' out.txt || { echo "a failing command list did not end the edit unchanged"; rc=1; }
grep -q '(AFTER-B1 1)' out.txt || { echo "a failing command list ate the following input"; rc=1; }
grep -q 'EOF read from standard input' out.txt && { echo "the editor read to the end of the input"; rc=1; }
grep -q '(N1 ((A) (B) (C)))' out.txt || { echo "-n past the start did not say LIST EMPTY"; rc=1; }
grep -q '(N2 ((Z) (B) (C)))' out.txt || { echo "-n within the list broke"; rc=1; }
grep -q '(OK1 (A Q C D))' out.txt || { echo "an ordinary command list broke"; rc=1; }
grep -q '(END 2)' out.txt || { echo "the session did not reach the end"; rc=1; }
exit $rc
