# P4: N45 gave IQUOREM a double-precision path for operands beyond the
# integer range.  It made the quotient, kept it in a C local, and made the
# remainder; both can be floats, and the second MKREAL can run GARB(2).  The
# quotient, unmarked, was left in free float space with the result pointing at
# it: correct until float space filled down to that slot again, and then it was
# whatever had been allocated there.  The quotient now waits in TEMP1.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

#  The collection has to land between the two allocations, so try every
#  offset from 0 to 24 of garbage floats before the call (13 is the one that
#  hits with the image this was written against), then refill float space
#  and look at the result again.
k=0
while [ $k -le 24 ]; do
	cat > in.lsp <<EOF2
(SETQ A 1.0E19)
(SETQ B 3.0E9)
(SETQ REF (IQUOREM A B))
(SETQ F (RECLAIM 2))
(RPT (DIFFERENCE F $k) '(PLUS 0.5 1.0))
(SETQ R (IQUOREM A B))
(RPT 3200 '(PLUS 0.5 1.0))
(LIST 'RES (EQUAL R REF) R)
(EXIT)
EOF2
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	else
		"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	fi
	st=$?
	[ "$st" -ne 0 ] && { echo "offset $k: exit status $st"; tail -6 out.txt; exit 1; }
	grep -q '(RES T (3.3333332E9 . 2.5064479E9))' out.txt || { echo "offset $k: wrong result"; grep 'RES' out.txt; exit 1; }
	k=`expr $k + 1`
done
exit 0
