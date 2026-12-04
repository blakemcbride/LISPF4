# P2: CONCAT, PACK and UNPACK print into a string, and in that mode TERPRI
# adds each finished line to the string with MATOM -- which can run GARB(3),
# moving every cell, atom and print name, in the middle of PRIN1.  PRIN1 keeps
# its list cursor and PRINAT its PNAME offset in C statics, so a text wider
# than one line came back corrupted when print-name space filled during it:
# same length and wrong characters, or the printer ran off down the free list
# until the space was gone (13510 characters for 831, and "Bignum/atom space
# almost exhausted").  The printer no longer collects: when a line would not
# fit, the print is abandoned, the collection is made with everything in a
# register, and the text is printed again from the start.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > in.lsp <<'EOF2'
(DE MK (N) (PROG (L) LP (COND ((ZEROP N) (RETURN L)))
  (SETQ L (CONS (CONS 'ALPHA N) L)) (SETQ N (SUB1 N)) (GO LP)))
(SETQ REF (CONCAT (MK 60)))
(SETQ BAD 0)
(RPT 600 '(COND ((NULL (EQUAL (CONCAT (MK 60)) REF)) (SETQ BAD (ADD1 BAD)))))
(LIST 'LIST BAD (NCHARS REF))
(SETQ A "0123456789012345678901234567890123456789012345678901234567890123456789")
(SETQ S (CONCAT A A A A))
(SETQ BAD 0)
(RPT 600 '(COND ((NEQ (LENGTH (UNPACK S)) 280) (SETQ BAD (ADD1 BAD)))))
(LIST 'UNPACK BAD)
(SETQ REF (PACK (LIST S S)))
(SETQ BAD 0)
(RPT 600 '(COND ((NULL (EQUAL (PACK (LIST S S)) REF)) (SETQ BAD (ADD1 BAD)))))
(LIST 'PACK BAD (NCHARS REF))
(SETQ S3 (CONCAT A A A))
(SETQ REF (CONCAT S3 S3))
(SETQ BAD 0)
(RPT 3000 '(COND ((NULL (EQUAL (CONCAT S3 S3) REF)) (SETQ BAD (ADD1 BAD)))))
(LIST 'STRING BAD (NCHARS REF))
(PLUS 400 21)
(EXIT)
EOF2
if command -v timeout > /dev/null 2>&1; then
	timeout 120 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
grep -q 'Bignum/atom GBC' out.txt || { echo "no atom collection happened -- the case no longer tests anything"; exit 1; }
grep -q 'BROKEN\|exhausted\|empty' out.txt && { echo "an error was raised:"; grep -B2 -A2 'BROKEN\|exhausted\|empty' out.txt | head -12; exit 1; }
for want in '(LIST 0 772)' '(UNPACK 0)' '(PACK 0 560)' '(STRING 0 420)'; do
	grep -qF "$want" out.txt || { echo "missing: $want"; grep -E '^_*\((LIST|UNPACK|PACK|STRING) ' out.txt; exit 1; }
done
grep -q '421' out.txt || { echo "session did not survive"; exit 1; }

#  a genuine shortage is still reported, and caught: keep every result
cat > in.lsp <<'EOF2'
(SETQ A "0123456789012345678901234567890123456789012345678901234567890123456789")
(SETQ S (CONCAT A A A A))
(SETQ L NIL)
(LIST 'FULL (ERRORSET '(RPT 200 '(SETQ L (CONS (CONCAT S S) L))) T) (GREATERP (LENGTH L) 10))
(SETQ L NIL)
(LIST 'AGAIN (NCHARS (CONCAT S S)))
(EXIT)
EOF2
if command -v timeout > /dev/null 2>&1; then
	timeout 120 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "shortage: exit status $st"; tail -8 out.txt; exit 1; }
grep -q '(FULL NIL T)' out.txt || { echo "shortage: filling print-name space was not an error ERRORSET caught"; grep 'FULL' out.txt; exit 1; }
grep -q '(AGAIN 560)' out.txt || { echo "shortage: CONCAT did not work again afterwards"; grep 'AGAIN' out.txt; exit 1; }
exit 0
