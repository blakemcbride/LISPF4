# P1: IREAD kept SN, the last cell of the list it is building, in a C static.
# X and S1 are TEMP1/TEMP2, which the collector relocates; SN was on the
# A-stack only while READ-L recursed.  RATOM makes atoms and floats, MATOM
# runs GARB(3) and MKREAL GARB(2)/(3), and both compact list space -- so a
# collection inside a token left SN naming a free cell, the rest of the list
# was hung on that, and READ returned the list cut off at the element before
# the collection.  No error: LOAD said LOADED.  SN is now pushed across RATOM.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

run() {
	if command -v timeout > /dev/null 2>&1; then
		timeout 120 "$LISPF4" "$@" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	else
		"$LISPF4" "$@" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	fi
}

#  $1 = name, $2 = first, $3 = last: (SETQ name (QUOTE (first.5 ... last.5)))
#  ten floats to a line.
floats() {
	awk -v name="$1" -v a="$2" -v b="$3" 'BEGIN {
		printf "(SETQ %s (QUOTE (\n", name
		for (i = a; i <= b; i++) printf "%d.5%s", i, ((i - a) % 10 == 9) ? "\n" : " "
		printf ")))\n" }'
}

#  A data file, default parameters.  The first two lists are garbage by the
#  time the third is read, so one float collection lands inside it.
{ floats J 1 1200; floats J 2001 3200; floats D 5001 6500; echo STOP; } > data.lisp
cat > in.lsp <<'EOF2'
(LOAD "data.lisp")
(LIST 'LEN (LENGTH D) (CAR (LAST D)))
(EXIT)
EOF2
#  -p5200, not 5000: the image's print names have grown, and at 5000 the
#  shortage is of print-name space, so the collection is the other kind.
run -c100000 -a3000 -s1500 -p5200
st=$?
[ "$st" -ne 0 ] && { echo "float file: exit status $st"; tail -8 out.txt; exit 1; }
grep -q 'Big number GBC' out.txt || { echo "float file: no float collection happened -- the case no longer tests anything"; exit 1; }
grep -q '(LEN 1500 6500.5)' out.txt || { echo "float file: the list read is not 1500 long ending in 6500.5"; grep 'LEN' out.txt; exit 1; }

#  New atoms and new strings: 600 forms of 20 each, at a small atom table so
#  that many atom collections land inside a form.
for kind in atom string; do
	awk -v kind="$kind" 'BEGIN {
		for (i = 0; i < 600; i++) {
			printf "(SETQ V (QUOTE (\n"
			for (k = 0; k < 20; k++) {
				if (kind == "atom") printf "A%dQ%d", i, k; else printf "\"s%d-%d\"", i, k
				printf "%s", (k % 10 == 9) ? "\n" : " "
			}
			printf ")))\n(COND ((NEQ (LENGTH V) 20) (PRINT (LIST (QUOTE LOST) %d (LENGTH V)))))\n", i
		}
		print "(PLUS 400 21)"; print "(EXIT)" }' > in.lsp
	run -c40000 -a1500 -p2900
	st=$?
	[ "$st" -ne 0 ] && { echo "$kind forms: exit status $st"; tail -8 out.txt; exit 1; }
	grep -q 'Bignum/atom GBC' out.txt || { echo "$kind forms: no atom collection happened -- the case no longer tests anything"; exit 1; }
	if grep -q 'LOST' out.txt; then
		echo "$kind forms: `grep -c '^(LOST' out.txt` lists came back short"; grep '^(LOST' out.txt | head -3; exit 1
	fi
	grep -q '421' out.txt || { echo "$kind forms: session did not survive"; exit 1; }
done
exit 0
