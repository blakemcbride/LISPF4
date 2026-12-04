# N45 (second item): ROLLOUT to a unit opened for input reported success
# and wrote nothing -- F4_WRITE ignores PUTC's result, and ROLLOU's closing
# REWIND clears the stream's error flag.  ROLLOU now checks the flag (and
# flushes) before rewinding, and ROLLOUT makes a failed write an
# illegal-argument error, as it does for a unit that is not open.  Where
# /dev/full exists, SYSOUT onto it now fails instead of saying SAVED.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf 'x\n' > in45.txt
rm -f out45.img
cat > drv.lsp <<'EOF'
(SETQ U (OPEN 20 "in45.txt" (QUOTE OLD) (QUOTE UNFORMATTED)))
(LIST (QUOTE R) (ERRORSET (QUOTE (ROLLOUT U)) T) (ERRORN))
(CLOSE U)
(SETQ U (OPEN 20 "out45.img" (QUOTE NEW) (QUOTE UNFORMATTED)))
(LIST (QUOTE W) (ROLLOUT U))
(CLOSE U)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(R NIL 7)' out.txt || { echo "ROLLOUT to an input unit did not fail:"; grep '(R ' out.txt; rc=1; }
[ "$(wc -c < in45.txt)" -eq 2 ] || { echo "the input file changed"; rc=1; }
grep -q '(W 20)' out.txt || { echo "ROLLOUT to an output unit failed"; rc=1; }
[ -s out45.img ] || { echo "ROLLOUT wrote no image"; rc=1; }
printf '(LIST (QUOTE OK) (EQUAL (PLUS 2 3) 5))\n(EXIT)\n' | "$LISPF4" out45.img > out3.txt 2>&1
grep -q '(OK T)' out3.txt || { echo "the image ROLLOUT wrote does not load"; rc=1; }
if [ -w /dev/full ]; then
	printf '(LIST (QUOTE S) (ERRORSET (QUOTE (SYSOUT "/dev/full")) T))\n(EXIT)\n' > drv2.lsp
	"$LISPF4" "$LISPF4_IMG" < drv2.lsp > out2.txt 2>&1
	grep -q 'SAVED' out2.txt && { echo "SYSOUT onto a full disk said SAVED"; rc=1; }
	grep -q '(S NIL)' out2.txt || { echo "SYSOUT onto a full disk did not fail:"; grep '(S ' out2.txt; rc=1; }
fi
exit $rc
