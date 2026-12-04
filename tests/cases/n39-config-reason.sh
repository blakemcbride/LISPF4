# N39: CLAUDE.md's own example, -c200000 -a5000, was rejected with only
# "Invalid memory configuration (...)", because main() requires print names
# (-p, default 5000) to be at least atoms + 100 -- a rule stated in a source
# comment and nowhere else.  The message now names each rule that failed,
# the usage text states the rules, and its line about spaces (the number
# may be attached or the next argument) is corrected.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rc=0
"$LISPF4" -c200000 -a5000 "$LISPF4_IMG" < /dev/null > bad.txt 2>&1
st=$?
[ "$st" -eq 1 ] || { echo "-a5000 with the default -p: exit status $st, not 1"; rc=1; }
grep -q 'print names (-p) must be at least atoms (-a) + 100' bad.txt || { echo "the message did not say which rule failed:"; head -3 bad.txt; rc=1; }
grep -q 'no space between' bad.txt && { echo "the usage text still says the number must be attached"; rc=1; }
"$LISPF4" -s100 -a50 "$LISPF4_IMG" < /dev/null > bad2.txt 2>&1
grep -q 'stack (-s) must be at least 500' bad2.txt || { echo "-s100 was not explained"; rc=1; }
grep -q 'atoms (-a) must be at least 100' bad2.txt || { echo "-a50 was not explained"; rc=1; }
printf '(PLUS 2 3)\n(EXIT)\n' > drv.lsp
"$LISPF4" -c200000 -a5000 -p6000 "$LISPF4_IMG" < drv.lsp > ok.txt 2>&1
st=$?
[ "$st" -eq 0 ] || { echo "-c200000 -a5000 -p6000: exit status $st"; rc=1; }
grep -q '^_*5$' ok.txt || { echo "-c200000 -a5000 -p6000 did not run"; rc=1; }
exit $rc
