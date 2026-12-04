# N45 (fourth item): IOTAB took its value through GETNUM, which truncates a
# float, so (IOTAB 8 78.9) set the right margin to 78 without a word; and
# SYSFLAG accepted any atom up to T in the atom table -- (SYSFLAG 6 'READ)
# -- while the C tests the flags two ways (== T for upshift, != NIL for the
# rest), so such a value was on for some and off for others.  IOTAB now
# refuses a float that is not a whole number (a whole one stays legal: an
# integer past the small range is a float, and PRINTLEVEL must take its old
# value back), and SYSFLAG takes only NIL or T.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE C) (ERRORSET (QUOTE (IOTAB 8 78.9)) NIL) (IOTAB 8))
(LIST (QUOTE W) (IOTAB 8 77.0) (IOTAB 8 78))
(LIST (QUOTE P) (PRINTLEVEL 2.0E9) (PRINTLEVEL 1000) (PRINTLEVEL))
(LIST (QUOTE D) (ERRORSET (QUOTE (SYSFLAG 6 (QUOTE READ))) NIL) (SYSFLAG 6))
(LIST (QUOTE E) (SYSFLAG 6 NIL) (SYSFLAG 6 T) (SYSFLAG 6))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(C NIL 78)' out.txt || { echo "IOTAB took a fractional value:"; grep '(C ' out.txt; rc=1; }
grep -q '(W 78 77)' out.txt || { echo "IOTAB refused a whole-number float"; rc=1; }
grep -q '(P [0-9]* 2.E9 1000)' out.txt || { echo "PRINTLEVEL did not take a large value back:"; grep '(P ' out.txt; rc=1; }
grep -q '(D NIL T)' out.txt || { echo "SYSFLAG took an atom other than NIL or T:"; grep '(D ' out.txt; rc=1; }
grep -q '(E T NIL T)' out.txt || { echo "SYSFLAG with NIL and T went wrong"; rc=1; }
exit $rc
