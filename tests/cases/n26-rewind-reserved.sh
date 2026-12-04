# N26: G6 and F10 refused the reserved units (4 = SYSATOMS, 5 = terminal in,
# 6 = terminal out) in the other I/O builtins, but REWIND was missed.  With
# standard input from a file, (REWIND 5) went back to its start and replayed
# the whole session -- forever, thousands of times a second -- and
# (REWIND 6) overwrote redirected output from the top.  REWIND now refuses
# them; a unit the user opened still rewinds.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE HELLO))
(REWIND 5)
(REWIND 6)
(REWIND 4)
(XCALL 1 (QUOTE (11 "w.txt" NEW FORMATTED)))
(LIST (QUOTE MINE) (REWIND 11))
(PRINT (QUOTE DONE))
(EXIT)
EOF

# Head keeps a pre-fix build, which replays the session without end, from
# filling the disk before the timeout stops it.
if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 100000 > out.txt
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 100000 > out.txt
fi
rc=0
n=$(grep -c '(HELLO)' out.txt)
[ "$n" -eq 1 ] || { echo "(REWIND 5) replayed standard input ($n HELLOs)"; rc=1; }
for u in 4 5 6; do
	grep -q "^REWIND - $u *\$" out.txt || { echo "(REWIND $u) was not refused"; rc=1; }
done
grep -q '(MINE 11)' out.txt || { echo "a unit the user opened no longer rewinds"; rc=1; }
grep -q 'Exit from Lisp F4' out.txt || { echo "the session did not reach (EXIT)"; rc=1; }
exit $rc
