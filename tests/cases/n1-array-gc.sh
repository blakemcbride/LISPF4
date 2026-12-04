# N1: ARRAY decoded its three part sizes into TEMP1-TEMP3 and then called
# MATOM for the space.  TEMP1-TEMP3 are GC roots, and GARB's STEP 6 relocates a
# root by its numeric range alone, so when MATOM collected, a size in the cell
# range came back through the forwarding CDR (3500 -> 89102) and ARRUTL wrote
# that many NILs past the end of PNAME -- a SIGSEGV from three typed lines.  A
# size in the atom range went through HTAB instead and the array came back
# silently smaller.  The sizes now live in C locals across MATOM.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

run() {
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < "$1" > "$2" 2>&1
	else
		"$LISPF4" "$LISPF4_IMG" < "$1" > "$2" 2>&1
	fi
}

#  A size in the cell range (above -a 3000).  The second ARRAY runs the
#  pname area low while the first is still live, which is a warning break,
#  not an error; the third is made after the collection that frees the first.
cat > cell.lsp <<'EOF'
(SETQ A (ARRAY 3001 0 0))
(SETQ A (ARRAY 3001 0 0))
(SETQ A (ARRAY 3001 0 0))
(ARRAYSIZE A)
(PLUS 400 21)
(EXIT)
EOF
run cell.lsp cell.out
st=$?
[ "$st" -ne 0 ] && { echo "cell-range size: exit status $st"; tail -8 cell.out; exit 1; }
grep -q '(3001 0 0)' cell.out || { echo "cell-range size: ARRAYSIZE is not (3001 0 0)"; tail -8 cell.out; exit 1; }
grep -q '421' cell.out || { echo "cell-range size: session did not survive"; exit 1; }

#  A size in the atom range.  Free 100 gensyms, then make the array while a
#  large string forces an atom collection inside ARRAY's own MATOM.  The
#  string size is tuned to basic.img; if the image changes this half may stop
#  reaching the collection, but it cannot fail spuriously.
cat > atom.lsp <<'EOF'
(PROGN (SETQ GS NIL) (RPT 300 '(SETQ GS (CONS (GENSYM) GS))) (LENGTH GS))
(DE MK (P) (PROG () (RECLAIM 3) (RPLACD (NTH GS 200) NIL) (SETQ FILLER (STRALLOC P "f")) (SETQ AR (ARRAY 1000 0 0)) (RETURN (ARRAYSIZE AR))))
(MK 8275)
(PLUS 400 22)
(EXIT)
EOF
run atom.lsp atom.out
st=$?
[ "$st" -ne 0 ] && { echo "atom-range size: exit status $st"; tail -8 atom.out; exit 1; }
grep -q '(1000 0 0)' atom.out || { echo "atom-range size: ARRAYSIZE is not (1000 0 0)"; grep '^_*(' atom.out; exit 1; }
grep -q '422' atom.out || { echo "atom-range size: session did not survive"; exit 1; }
exit 0
