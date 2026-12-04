# N27: NCHARS_ -- which CONCAT, PACK, UNPACK and NCHARS of a list use to
# build text in the print buffer -- saved and restored only PRBUFF(1..MARG).
# Since I2 a pending line can run past the margin (to column 156), so a
# CONCAT or PACK in the middle of a long line lost the line's tail: after
# PRIN1 of 100 A's, CONCAT left 78 A's and blanks, and PACK left 78 A's and
# the packed B's.  The whole buffer is now saved and restored.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

A=AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA
B=BBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBBB
cat > drv.lsp <<EOF
(PROGN (PRIN1 (QUOTE $A)) (CONCAT "x" "$B") (TERPRI))
(PROGN (PRIN1 (QUOTE $A)) (PACK (LIST (QUOTE $B))) (TERPRI))
(PROGN (PRIN1 (QUOTE $A)) (UNPACK (QUOTE $B)) (TERPRI))
(PROGN (PRIN1 (QUOTE $A)) (NCHARS (LIST (QUOTE $B))) (TERPRI))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
n=$(grep -c "^_*$A\$" out.txt)
[ "$n" -eq 4 ] || { echo "a long pending line lost its tail ($n of 4 intact):"; grep -n 'AAAA' out.txt | cut -c1-170; rc=1; }
exit $rc
