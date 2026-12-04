# N29: XCALL 2 refused units 4, 5 and 6 but did not notice that the unit
# being closed was the selected output unit, so LUNUT kept pointing at a
# closed unit and every value printed afterwards was lost until
# (OUTUNIT T).  Closing it now writes a pending partial line into the file
# and hands output back to the terminal.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rm -f o.txt
cat > drv.lsp <<'EOF'
(XCALL 1 (QUOTE (12 "o.txt" NEW FORMATTED)))
(PROGN (OUTUNIT 12) (PRINT (QUOTE INFILE)) (PRIN1 (QUOTE PARTIAL)) (XCALL 2 12))
(LIST (QUOTE VISIBLE) 1)
(XCALL 1 (QUOTE (13 "p.txt" NEW FORMATTED)))
(XCALL 2 13)
(LIST (QUOTE STILL) 2)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(VISIBLE 1)' out.txt || { echo "output after closing the selected output unit was lost"; rc=1; }
grep -q '(STILL 2)' out.txt || { echo "closing another unit lost output"; rc=1; }
grep -q '^INFILE' o.txt || { echo "the file lost its complete line"; rc=1; }
grep -q '^PARTIAL' o.txt || { echo "the pending partial line did not reach the file"; rc=1; }
grep -q 'PARTIAL' out.txt && { echo "the pending partial line leaked to the terminal"; rc=1; }
exit $rc
