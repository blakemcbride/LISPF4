# N44: RPLSTRING added its start position to the byte offset before testing
# it against the length.  A float start of 3.0E9 comes back from GETNUM as
# 2**31-1, so (RPLSTRING "abc" 3.0E9 "x") overflowed a signed int --
# harmless in practice, undefined behaviour all the same.  The start is now
# tested first.  The overflow itself shows only under the UBSan build (make
# testdebug), where a "runtime error" line fails this case.
#
# U1.16 (.blake/UnmatchedFunctionality.md) changed what the in-range cases
# answer: the manual says "error if there is not enough room in x for y", so
# a start past the end and a replacement that runs off the end are errors
# now, not a silent no-op and a silent truncation.  A float start is still
# handed to the SUBR as it is, which is the path N44 is about.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE A) (RPLSTRING "abc" 3.0E9 "x"))
(LIST (QUOTE B) (ERRORSET (QUOTE (RPLSTRING "abc" 4 "x")) NIL))
(LIST (QUOTE C) (ERRORSET (QUOTE (RPLSTRING "abc" 3 "xy")) NIL))
(LIST (QUOTE E) (RPLSTRING "abc" 3 "x"))
(LIST (QUOTE D) (RPLSTRING "abc" 1 "xy"))
(EXIT)
EOF

UBSAN_OPTIONS=print_stacktrace=0 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'runtime error' out.txt && { echo "undefined behaviour:"; grep 'runtime error' out.txt; rc=1; }
grep -q '(A "abc")' out.txt || { echo "a huge start changed the string:"; grep '(A ' out.txt; rc=1; }
grep -q '(B NIL)' out.txt || { echo "a start past the end was not an error:"; grep '(B ' out.txt; rc=1; }
grep -q '(C NIL)' out.txt || { echo "a replacement running off the end was not an error:"; grep '(C ' out.txt; rc=1; }
grep -q '(E "abx")' out.txt || { echo "a start at the last character went wrong:"; grep '(E ' out.txt; rc=1; }
grep -q '(D "xyc")' out.txt || { echo "a start at 1 went wrong:"; grep '(D ' out.txt; rc=1; }
exit $rc
