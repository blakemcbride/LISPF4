# N32: (HIST RESET n) kept n+1 entries -- after A1..A4, (HIST RESET 2) kept
# A2 A3 A4 and said "LAST 2 ELEMENTS SAVED", and (HIST RESET 0) kept one.
# Off by one in the NTH; n = 0 now empties the list (a TCONC pointer to an
# emptied list would leave its tail cell behind).  History is switched off
# around each check so that the check itself is not recorded.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(HIST ON)
(QUOTE A1)
(QUOTE A2)
(QUOTE A3)
(QUOTE A4)
(HIST RESET 2)
(HIST OFF)
(LIST (QUOTE K2) (CAR *HLIST))
(HIST ON)
(HIST RESET 0)
(HIST OFF)
(LIST (QUOTE K0) *HLIST)
(HIST ON)
(QUOTE C1)
(HIST OFF)
(LIST (QUOTE K1) (CAR *HLIST))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q "(K2 ('A3 'A4))" out.txt || { echo "(HIST RESET 2) did not keep the last 2:"; grep '(K2' out.txt; rc=1; }
grep -q '(K0 NIL)' out.txt || { echo "(HIST RESET 0) did not empty the history:"; grep '(K0' out.txt; rc=1; }
grep -q "(K1 ('C1))" out.txt || { echo "recording after (HIST RESET 0) went wrong:"; grep '(K1' out.txt; rc=1; }
exit $rc
