# N10: SUBSTRING converted its start and end indices into raw integers in
# ARG2/ARG3 and then called MATOM for the new atom.  ARG2/ARG3 are GC roots,
# and GARB's STEP 6 relocates a root by numeric range, so when MATOM
# collected, an index of 3501 came back as some other number: the current
# build built a substring the printer refused ("Bad substring. NIL printed"),
# and the shipped one read about 150 bytes from the wrong place in PNAME.
# The indices now live in C locals.  The loop runs SUBSTRING until a
# collection lands inside it, and checks every result.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(PROGN (SETQ S (CONCAT (STRALLOC 3500 "a") "0123456789" (STRALLOC 90 "b"))) (SETQ E (SUBSTRING S 3501 3510)) (NCHARS S))
E
(PROG (V N) (SETQ N 0) LOOP (SETQ V (SUBSTRING S 3501 3510)) (COND ((NULL (EQUAL V E)) (RETURN (LIST 'BAD N)))) (SETQ N (ADD1 N)) (COND ((GREATERP N 5000) (RETURN (LIST 'NOBAD N)))) (GO LOOP))
(PLUS 400 26)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 120 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt | tr -d '\000'; exit 1; }
grep -q '"0123456789"' out.txt || { echo "the first SUBSTRING is wrong"; exit 1; }
grep -q '(NOBAD 5001)' out.txt || {
	echo "a SUBSTRING across a collection came back wrong"
	tr -d '\000' < out.txt | grep -a 'BAD\|Bad' | head -3
	exit 1
}
grep -q '426' out.txt || { echo "session did not survive"; exit 1; }
exit 0
