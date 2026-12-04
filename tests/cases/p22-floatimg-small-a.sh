# P22: a float pointer is NFREET + slot and the float range ends at
# BIGNUM = NFREET + NATOM, so a system holds at most NATOM - 3 floats.  ROLLIN
# never compared the image's float count with the new -a: an image with 4000
# floats saved at -a6000 loaded at -a1500, the banner showed a negative
# bignum count, and the floats beyond the range had become cons cells --
# (CAR FL) was a piece of some function body.  Such an image is now refused.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > mk.lsp <<'EOF2'
(DE MKF (N) (PROG (L) LP (COND ((ZEROP N) (RETURN L)))
  (SETQ L (CONS (PLUS N 0.5) L)) (SETQ N (SUB1 N)) (GO LP)))
(SETQ FL (MKF 4000))
(RECLAIM 2)
(PROGN (SYSOUT "fa.img") (QUOTE SAVED))
(EXIT)
EOF2
cat > chk.lsp <<'EOF2'
(LIST 'FL (LENGTH FL) (CAR FL) (CADR FL) (FLOATP (CAR (LAST FL))) (CAR (LAST FL)))
(EXIT)
EOF2
"$LISPF4" -a6000 -p20000 "$LISPF4_IMG" < mk.lsp > mk.txt 2>&1 || { echo "SYSOUT failed"; tail -5 mk.txt; exit 1; }
[ -s fa.img ] || { echo "no fa.img written"; tail -5 mk.txt; exit 1; }

#  enough -a: loads, floats intact
for opts in "-a6000 -p20000" "-a5000 -p20000" "-a6000 -p30000 -c200000"; do
	"$LISPF4" $opts fa.img < chk.lsp > chk.txt 2>&1
	st=$?
	[ "$st" -ne 0 ] && { echo "reload with [$opts] died (exit status $st)"; tail -5 chk.txt; exit 1; }
	grep -q '(FL 4000 1.5 2.5 4000.5 4000.5)' chk.txt || { echo "reload with [$opts]: floats wrong"; grep 'FL' chk.txt; exit 1; }
done

#  too small an -a: refused, not loaded wrong
for opts in "-a1500 -p20000" "-a3000 -p20000" "-a4000 -p20000"; do
	"$LISPF4" $opts fa.img < chk.lsp > chk.txt 2>&1
	st=$?
	if grep -q '(FL ' chk.txt; then
		echo "reload with [$opts] was accepted:"; grep 'FL\|Space' -A1 chk.txt | head -6; exit 1
	fi
	[ "$st" -eq 0 ] && { echo "reload with [$opts] exited 0 without loading"; tail -5 chk.txt; exit 1; }
	[ "$st" -ge 128 ] && { echo "reload with [$opts] was killed (exit status $st)"; exit 1; }
done
exit 0
