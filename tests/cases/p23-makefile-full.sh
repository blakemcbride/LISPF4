# P23: no file write was checked.  F4_WRITE_CHAR, F4_WRITE and F4_WRITE_LF
# ignored PUTC, F4_CLOSE ignored FCLOSE, and (XCALL 2 n) answered n whatever
# had happened -- so on a full disk MAKEFILE printed "COMPLETE." and renamed a
# truncated file over the good one, defeating N14's write-then-rename.  The
# file layer now keeps a per-unit "a write was lost" flag that survives
# REWIND, (XCALL 2 n) answers NIL when it is set, and MAKEFILE abandons.
#
# A file-size limit stands in for the full disk; /dev/full is used as well
# where it exists.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > mk.lsp <<'EOF2'
(MAKEFILE (QUOTE EDIT) "ed.lisp" T)
(LIST (QUOTE AFTER) (PLUS 400 21))
(EXIT)
EOF2

#  first with room: the good file
"$LISPF4" "$LISPF4_IMG" < mk.lsp > good.txt 2>&1 || { echo "MAKEFILE failed with room to write"; tail -5 good.txt; exit 1; }
grep -q 'MAKEFILE EDIT COMPLETE' good.txt || { echo "MAKEFILE did not complete with room to write"; tail -5 good.txt; exit 1; }
tail -1 ed.lisp | grep -q '^STOP' || { echo "the good file does not end in STOP"; exit 1; }
size=`wc -c < ed.lisp`
cp ed.lisp ed.good

#  then with a 4-block limit on any file this process writes.  Output goes
#  through a pipe: a pipe is not subject to the limit.
( trap '' XFSZ 2>/dev/null; ulimit -f 4 2>/dev/null || exit 77
  "$LISPF4" "$LISPF4_IMG" < mk.lsp 2>&1 | cat > full.txt )
if [ $? -eq 77 ]; then
	echo "ulimit -f not available; size-limit half skipped" > /dev/null
else
	grep -q 'MAKEFILE EDIT COMPLETE' full.txt && { echo "MAKEFILE said COMPLETE with the file cut short:"; ls -l ed.lisp; exit 1; }
	grep -q 'MAKEFILE EDIT ABANDONED' full.txt || { echo "MAKEFILE did not say ABANDONED"; tail -6 full.txt; exit 1; }
	grep -q 'CAN NOT WRITE' full.txt || { echo "MAKEFILE gave no reason"; tail -6 full.txt; exit 1; }
	cmp -s ed.lisp ed.good || { echo "the previous ed.lisp was replaced (now `wc -c < ed.lisp` bytes, was $size)"; exit 1; }
	[ -f ed.lisp.tmp ] && { echo "ed.lisp.tmp was left behind"; exit 1; }
	grep -q '(AFTER 421)' full.txt || { echo "session did not survive"; tail -6 full.txt; exit 1; }
fi

#  the primitive: a close that loses data answers NIL, a good one the unit
if [ -c /dev/full ]; then
	cat > prim.lsp <<'EOF2'
(SETQ U (OPEN0 "/dev/full" NIL NIL))
(PROGN (OUTUNIT U) (PRINT (QUOTE HELLO)) (OUTUNIT T) (LIST (QUOTE FULL) (XCALL 2 U)))
(SETQ V (OPEN0 "ok.txt" NIL NIL))
(PROGN (OUTUNIT V) (PRINT (QUOTE HELLO)) (OUTUNIT T) (LIST (QUOTE OK) (NUMBERP (XCALL 2 V))))
(EXIT)
EOF2
	"$LISPF4" "$LISPF4_IMG" < prim.lsp > prim.txt 2>&1
	grep -q '(FULL NIL)' prim.txt || { echo "closing a unit on /dev/full did not answer NIL:"; grep 'FULL' prim.txt; exit 1; }
	grep -q '(OK ' prim.txt && ! grep -q '(OK NIL)' prim.txt || { echo "closing a good unit failed:"; grep 'OK' prim.txt; exit 1; }
	grep -q HELLO ok.txt || { echo "ok.txt was not written"; exit 1; }
fi
exit 0
