# P27: the collector's message goes to the terminal, but the line break it
# prints in front of the message went to the selected output unit -- so each
# cell collection put an empty line into a file selected with OUTUNIT.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > in.lsp <<'EOF2'
(SETQ U (OPEN0 "gb.out" NIL NIL))
(DE W (N) (PROG (K) (SETQ K 0)
 LP (COND ((EQ K N) (RETURN)))
    (SETQ K (ADD1 K))
    (PRINT (LIST K (LENGTH (MAPCAR (QUOTE (1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16 17 18 19 20)) (QUOTE LIST)))))
    (GO LP)))
(PROGN (OUTUNIT U) (W 3000) (OUTUNIT T) (CLOSE U) (QUOTE DONE))
(EXIT)
EOF2
if command -v timeout > /dev/null 2>&1; then
	timeout 120 "$LISPF4" -c30000 "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" -c30000 "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -5 out.txt; exit 1; }
grep -q 'GBC. Free cells' out.txt || { echo "no cell collection happened -- the case no longer tests anything"; exit 1; }
[ `wc -l < gb.out` -eq 3000 ] || { echo "gb.out has `wc -l < gb.out` lines, not 3000"; exit 1; }
n=`grep -c '^ *$' gb.out`
[ "$n" -eq 0 ] || { echo "$n blank lines in the redirected output"; exit 1; }
tail -1 gb.out | grep -q '(3000 20)' || { echo "the file does not end with (3000 20)"; tail -2 gb.out; exit 1; }
exit 0
