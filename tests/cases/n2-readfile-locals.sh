# N2: READFILE ran each form of the file with plain EVAL inside its own PROG,
# so a file that assigned TEMP, LFN or FILE assigned READFILE's locals rather
# than the globals.  And K7 had put the ERRORSET label in the same PROG as the
# cleanup it guards, so an error IN the cleanup was caught by the same label
# and the cleanup ran again: with TEMP = 42, (IOTAB 1 TEMP) failed, SYSERROR
# did (GO* ERRORSET), landed on READFILE's label, ran (IOTAB 1 TEMP) again --
# forever, about 40 MB of the same two lines a second.  The read loop now has
# a PROG of its own that holds the label and returns a flag; the cleanup runs
# once, outside it; and the forms go through (EVALA X NIL), as LOAD's do, so
# they set the user's globals.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > cap.lisp <<'LISP'
(SETQ TEMP 42)
(SETQ LFN 3)
(SETQ FILE (QUOTE FROMFILE))
(SETQ &&X (QUOTE XX))
STOP
LISP

cat > bad.lisp <<'LISP'
(SETQ B1 1)
(NOSUCHFN 3)
(SETQ B2 2)
STOP
LISP

cat > drv.lsp <<'LISP'
(PROGN (SYSFLAG 1 NIL) (SETQ TEMP 1) (QUOTE READY))
(READFILE "cap.lisp")
(LIST (QUOTE GLOBALS) TEMP LFN FILE &&X)
(NLSETQ (READFILE "bad.lisp"))
(QUOTE AFTER-BAD)
(PLUS 400 23)
(EXIT)
LISP

#  The pre-fix interpreter never stops printing, so cap what is kept; the
#  timeout then ends it.  The exit status is not used -- head may close the
#  pipe first -- the content is what is checked.
if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 200000 > out.txt
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 200000 > out.txt
fi

n=`wc -c < out.txt`
[ "$n" -ge 200000 ] && { echo "READFILE ran away: output reached the 200000-byte cap"; head -12 out.txt; exit 1; }
grep -q '(GLOBALS 42 3 FROMFILE XX)' out.txt || {
	echo "the file's SETQs did not reach the globals"
	grep 'GLOBALS\|IOTAB\|---' out.txt | head -8
	exit 1
}
grep -q 'bad.lisp - ABANDONED' out.txt || { echo "a failing file is no longer reported ABANDONED"; exit 1; }
grep -q 'AFTER-BAD' out.txt || { echo "the session did not get past the failing READFILE"; exit 1; }
grep -q '423' out.txt || { echo "the session did not survive"; tail -5 out.txt; exit 1; }
grep -q 'Bye' out.txt || { echo "no clean exit"; tail -5 out.txt; exit 1; }
exit 0
