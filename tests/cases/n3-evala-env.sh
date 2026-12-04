# N3: EVALA, APPLYA, EVSTK and APPLYSTK saved the caller's ENV -- a frame
# index, not a pointer -- raw on the A-stack.  The A-stack is a GC root and
# GARB's STEP 6 relocates it by numeric range, so a collection inside the
# evaluation that moved atoms turned the saved ENV into a different number,
# and the caller came back to the wrong frame: here N, which is 0 at the
# bottom of the recursion, was read from a frame 50 levels up.  (With -s
# larger than -a the same thing crashed.)  ENV is now saved as a small integer.
#
# The setup frees 200 gensyms that sit in holes low in basic.img's atom table,
# so that RECLAIM 3 moves atoms whose indices the saved ENV falls among.  It
# is tuned to basic.img; if the image changes the case may stop reaching the
# bug, but it cannot fail spuriously.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rc=0
for form in \
	"(EVALA '(PROGN (RECLAIM 3) X) '((X . IN)))" \
	"(APPLYA '(LAMBDA NIL (RECLAIM 3) X) NIL '((X . IN)))" \
	"(EVSTK '(PROGN (RECLAIM 3) 'IN) 0)" \
	"(APPLYSTK '(LAMBDA NIL (RECLAIM 3) 'IN) NIL 0)"
do
	cat > drv.lsp <<EOF
(PROGN (SETQ GS NIL) (RPT 1500 '(SETQ GS (CONS (GENSYM) GS))) (LENGTH GS))
(DE DEEP (N M) (COND ((ZEROP N) (LIST $form N M)) (T (DEEP (SUB1 N) M))))
(PROGN (RPLACD (NTH GS 1300) NIL) (LENGTH GS))
(DEEP 300 'X300)
(PLUS 400 24)
(EXIT)
EOF
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
	else
		"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
	fi
	st=$?
	if [ "$st" -ne 0 ]; then
		echo "$form: exit status $st"; rc=1; continue
	fi
	if ! grep -q '(IN 0 X300)' out.txt; then
		echo "$form: wrong frame after the collection --"
		grep 'X300\|Unbound\|---' out.txt | head -4
		rc=1; continue
	fi
	grep -q '424' out.txt || { echo "$form: session did not survive"; rc=1; }
done
exit $rc
