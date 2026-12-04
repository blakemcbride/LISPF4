# N4: PRIN1 saved IP -- an F-stack index, not a pointer -- raw on the A-stack
# for its whole run, and its element counter LI at every list level.  The
# A-stack is a GC root and GARB's STEP 6 relocates it by numeric range, and
# PRIN1 can collect: CONCAT, PACK and UNPACK print into a growing atom, and
# TERPRI calls MATOM when a line fills.  With -s5000, IP at the bottom of a
# 500-deep recursion is about 1016, among atom indices that a RECLAIM 3 moves;
# PRIN1 restored it as 916, and the interpreter unwound 100 F-stack slots too
# far -- SETUP returned NIL instead of a 500-deep list.  IP, LMARG, LI, LPRBRK
# and LLMARG are now saved as small integers.
#
# The setup frees 100 gensyms that sit in holes in basic.img's atom table, and
# a big string makes the CONCAT's own MATOM collect.  It is tuned to basic.img
# and -s5000; if either changes the case may stop reaching the bug, but it
# cannot fail spuriously.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(PROGN (SETQ GS NIL) (RPT 300 '(SETQ GS (CONS (GENSYM) GS))) (LENGTH GS))
(DE DEEP2 (N P) (COND ((ZEROP N) (SETQ FILLER (STRALLOC P "f")) (LIST 'BOTTOM (CONCAT "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa" "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb") N)) (T (LIST N (DEEP2 (SUB1 N) P)))))
(DE SETUP (D P) (PROG () (RECLAIM 3) (RPLACD (NTH GS 200) NIL) (RETURN (DEEP2 D P))))
(DE DOWN (L K) (COND ((EQ (CAR L) (QUOTE BOTTOM)) (LIST K (NCHARS (CADR L)) (CADDR L))) (T (DOWN (CADR L) (ADD1 K)))))
(PROGN (SETQ R (SETUP 500 10629)) (QUOTE MADE))
(DOWN R 0)
(PLUS 400 25)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 60 "$LISPF4" -s5000 "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" -s5000 "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
grep -q '(500 121 0)' out.txt || {
	echo "the 500-deep list did not survive the collection inside CONCAT"
	grep -a 'MADE\|^_*(\|---\|BROKEN' out.txt | head -6
	exit 1
}
grep -q '425' out.txt || { echo "session did not survive"; exit 1; }
exit 0
