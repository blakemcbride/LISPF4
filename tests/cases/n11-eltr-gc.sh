# N11: ELTR handed MKREAL a pointer into PNAME -- the array's float slot --
# but MKREAL reads its argument only after making room, and making room can
# run GARB(3), which compacts PNAME.  When a dead string below the array was
# reclaimed, the array moved and the pointer was stale: ELTR returned the
# bytes of the string that had moved there, as a float.  When those bytes
# were not a finite float, MKREAL's clamp wrote FLT_MAX back through the
# stale pointer, into the middle of an unrelated string.  ELTR now copies the
# value out of PNAME before calling MKREAL.
#
# Two runs: one fills with "s" (the read), one with byte 0xFF, whose float
# pattern is a NaN (the write).  The sizes are tuned to basic.img; if the
# image changes the case may stop reaching the bug, but it cannot fail
# spuriously.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rc=0
for fill in s ff; do
	if [ "$fill" = ff ]; then
		printf '(SETQ FFS "\377")\n' > drv.lsp
	else
		printf '(SETQ FFS "s")\n' > drv.lsp
	fi
	cat >> drv.lsp <<'EOF'
(PROGN (SETQ JUNK (STRALLOC 2000 "j")) (SETQ A (ARRAY 2 0 2)) (SETR A 1 3.25) (SETR A 2 7.5) (SETQ FILL (STRALLOC 2400 FFS)) (SETQ JUNK NIL) NIL)
(PROG (V N) (SETQ N 0) LOOP (SETQ V (ELTR A 1)) (COND ((NULL (EQUAL V 3.25)) (RETURN (LIST (QUOTE BAD) V N)))) (SETQ N (ADD1 N)) (COND ((GREATERP N 4000) (RETURN (LIST (QUOTE NOBAD) N)))) (GO LOOP))
(PROG (K R) (SETQ K 0) LP (SETQ K (ADD1 K)) (COND ((GREATERP K (NCHARS FILL)) (RETURN (LIST (QUOTE FILL) (NCHARS FILL) R)))) (COND ((NULL (EQUAL (SUBSTRING FILL K K) FFS)) (SETQ R (CONS K R)))) (GO LP))
(PLUS 400 27)
(EXIT)
EOF
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
	else
		"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
	fi
	st=$?
	if [ "$st" -ne 0 ]; then
		echo "fill $fill: exit status $st"; rc=1; continue
	fi
	if ! grep -q '(NOBAD 4001)' out.txt; then
		echo "fill $fill: ELTR returned something other than 3.25 --"
		tr -d '\000' < out.txt | grep -a 'BAD' | head -2
		rc=1
	fi
	if ! grep -q '(FILL 2400 NIL)' out.txt; then
		echo "fill $fill: an unrelated string was overwritten --"
		tr -d '\000' < out.txt | grep -a '(FILL' | head -2
		rc=1
	fi
	grep -q '427' out.txt || { echo "fill $fill: session did not survive"; rc=1; }
done
exit $rc
