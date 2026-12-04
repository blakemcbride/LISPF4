# P5: N24 made LOAD, READFILE and MAKEFILE push a cleanup form on *RESETLST,
# which LISPX drains after a reset.  SYSOUT rolled the image out with that
# entry still on the list, and an image starts with a reset -- so an image
# saved from inside a LOADed file printed "file - ABANDONED" at every start,
# and one saved from a MAKEFILE E command printed "MAKEFILE pkg ABANDONED",
# deleted <file>.tmp from the current directory and put back that MAKEFILE's
# print settings, every time it was started.  SYSOUT now rolls out with an
# empty *RESETLST and puts the list back afterwards.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

run() {
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$1" < "$2" > "$3" 2>&1
	else
		"$LISPF4" "$1" < "$2" > "$3" 2>&1
	fi
}

printf '(LIST (QUOTE START) MARKER *RESETLST (PLUS 400 21))\n(EXIT)\n' > start.lsp

#  saved from inside LOAD and from inside READFILE; the file goes on after
#  the SYSOUT, and its own cleanup must still be pending in this session
for how in LOAD READFILE; do
	printf '(SETQ MARKER (QUOTE %s))\n(SYSOUT "in%s.img")\n(SETQ AFTER (QUOTE WENT-ON))\nSTOP\n' $how $how > so.lisp
	printf '(%s "so.lisp")\n(LIST (QUOTE SAVER) AFTER *RESETLST)\n(EXIT)\n' $how > save.lsp
	run "$LISPF4_IMG" save.lsp save.out
	st=$?
	[ "$st" -ne 0 ] && { echo "$how: saving session exit status $st"; tail -6 save.out; exit 1; }
	grep -q '(SAVER WENT-ON NIL)' save.out || { echo "$how: the saving session did not carry on cleanly"; tail -8 save.out; exit 1; }
	[ -s in$how.img ] || { echo "$how: no image written"; exit 1; }
	run in$how.img start.lsp start.out
	st=$?
	[ "$st" -ne 0 ] && { echo "$how: saved image exit status $st"; tail -6 start.out; exit 1; }
	grep -q 'ABANDONED' start.out && { echo "$how: the saved image replays the cleanup:"; grep 'ABANDONED' start.out; exit 1; }
	grep -q "(START $how NIL 421)" start.out || { echo "$how: saved image did not start cleanly"; tail -6 start.out; exit 1; }
done

#  saved from a MAKEFILE E command
cat > save.lsp <<'EOF2'
(CURFILE MK)
(SETQ MARKER (QUOTE MAKEFILE))
(SETQ MKCOMS (QUOTE C))
(DE MKF (X) X)
(SETQQ MKVARS ((E (SYSOUT "inmk.img"))))
(MAKEFILE (QUOTE MK) "mk.lisp" T)
(EXIT)
EOF2
run "$LISPF4_IMG" save.lsp save.out
grep -q 'MAKEFILE MK COMPLETE' save.out || { echo "MAKEFILE: did not complete"; tail -8 save.out; exit 1; }
echo precious > mk.lisp.tmp
run inmk.img start.lsp start.out
st=$?
[ "$st" -ne 0 ] && { echo "MAKEFILE: saved image exit status $st"; tail -6 start.out; exit 1; }
grep -q 'ABANDONED' start.out && { echo "MAKEFILE: the saved image replays the cleanup:"; grep 'ABANDONED' start.out; exit 1; }
[ -f mk.lisp.tmp ] || { echo "MAKEFILE: starting the saved image deleted mk.lisp.tmp"; exit 1; }
grep -q '(START MAKEFILE NIL 421)' start.out || { echo "MAKEFILE: saved image did not start cleanly"; tail -6 start.out; exit 1; }
exit 0
