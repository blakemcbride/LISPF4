# P9: when float space (or atom space) runs out inside READ, MKREAL returns 0
# (MATOM returns NIL) for every token it cannot make and leaves the error
# pending.  READ surfaced only the stack overflow and the end-of-file errors,
# so this one fired at the next EVAL and blamed that -- a line of LISPX's own
# -- and inside LOAD, whose loop runs with ERRFLG off, the file was simply
# "ABANDONED" with no reason.  READ now raises 25 and 33 itself, before the
# damaged datum can be used, and LOAD's loop prints the reader's errors.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

run() {
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" -c100000 -a3000 -s1500 -p5000 "$LISPF4_IMG" < "$1" > "$2" 2>&1
	else
		"$LISPF4" -c100000 -a3000 -s1500 -p5000 "$LISPF4_IMG" < "$1" > "$2" 2>&1
	fi
}

#  one list of 4000 floats: more than float space holds
awk 'BEGIN { printf "(SETQ D (QUOTE (\n"
	for (i = 1; i <= 4000; i++) printf "%d.5%s", i, (i % 10 == 0) ? "\n" : " "
	printf ")))\n" }' > big.lsp

#  at the top level
{ cat big.lsp; echo "(LIST 'AFTER (PLUS 400 21))"; echo "(EXIT)"; } > in.lsp
run in.lsp out.txt
st=$?
[ "$st" -ne 0 ] && { echo "top level: exit status $st"; tail -6 out.txt; exit 1; }
grep -q 'Bignum space empty' out.txt || { echo "top level: no 'Bignum space empty' message"; grep -v 'GBC\|^ *[0-9]*$' out.txt | tail -8; exit 1; }
grep -q '^READ - ' out.txt || { echo "top level: the error is not READ's:"; grep -A1 'space' out.txt | grep -v GBC | head -4; exit 1; }
grep -q 'LISTP X' out.txt && { echo "top level: the error blames LISPX's own code"; exit 1; }
grep -q '(AFTER 421)' out.txt || { echo "top level: session did not survive"; tail -6 out.txt; exit 1; }

#  in a LOADed file
{ cat big.lsp; echo "(SETQ AFTER 1)"; echo STOP; } > data.lisp
printf '(LOAD "data.lisp")\n(LIST (QUOTE AFTER) (PLUS 400 21))\n(EXIT)\n' > in.lsp
run in.lsp out.txt
grep -q 'Bignum space empty' out.txt || { echo "LOAD: abandoned with no reason given"; grep -v 'GBC\|^ *[0-9]*$' out.txt | tail -6; exit 1; }
grep -q 'data.lisp - ABANDONED' out.txt || { echo "LOAD: not abandoned"; tail -6 out.txt; exit 1; }
grep -q '(AFTER 421)' out.txt || { echo "LOAD: session did not survive"; tail -6 out.txt; exit 1; }

#  a file that ends inside a form: LOAD says why, as READFILE already did
printf '(SETQ A (QUOTE (1 2\n' > trunc.lisp
printf '(LOAD "trunc.lisp")\n(LIST (QUOTE AFTER) (PLUS 400 21))\n(EXIT)\n' > in.lsp
run in.lsp out.txt
grep -q 'End of file inside a form' out.txt || { echo "LOAD of a truncated file gave no diagnostic"; tail -6 out.txt; exit 1; }
grep -q '(AFTER 421)' out.txt || { echo "truncated: session did not survive"; tail -6 out.txt; exit 1; }
exit 0
