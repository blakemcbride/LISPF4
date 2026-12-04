# N43 (third item): UsersGuide.txt documents (OPEN file io no) and
# (CLOSE file), from systems without symbolic file names.  The functions of
# those names take (OPEN unit file OLD|NEW FORMATTED|UNFORMATTED) and
# (CLOSE unit), and called as documented they quietly returned NIL --
# XCALL rejected the non-number unit without a word.  Documentation/ is
# read-only, so the functions now say so: a unit that is not a number is an
# illegal argument.  A file that cannot be opened still gives NIL.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE O) (ERRORSET (QUOTE (OPEN (QUOTE FOO) (QUOTE I) 20)) T) (ERRORN))
(LIST (QUOTE C) (ERRORSET (QUOTE (CLOSE (QUOTE FOO))) T) (ERRORN))
(LIST (QUOTE O2) (OPEN 25 "no-such-file-n43" (QUOTE OLD) (QUOTE FORMATTED)))
(LIST (QUOTE C2) (CLOSE 25))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'OPEN - FOO' out.txt || { echo "OPEN with a non-number unit gave no error"; rc=1; }
grep -q 'CLOSE - FOO' out.txt || { echo "CLOSE with a non-number unit gave no error"; rc=1; }
grep -q '(O NIL 10)' out.txt || { echo "OPEN's error is not an illegal argument:"; grep '(O ' out.txt; rc=1; }
grep -q '(C NIL 7)' out.txt || { echo "CLOSE's error is not an illegal argument:"; grep '(C ' out.txt; rc=1; }
grep -q '(O2 NIL)' out.txt || { echo "OPEN of a missing OLD file changed:"; grep '(O2 ' out.txt; rc=1; }
grep -q '(C2 25)' out.txt || { echo "CLOSE of a unit changed:"; grep '(C2 ' out.txt; rc=1; }
exit $rc
