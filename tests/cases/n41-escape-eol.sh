# N41: a % at the very end of a line was overwritten by the end-of-line
# separator, so (QUOTE AB% / CD) read as AB -- the escape silently gone and
# the line end still ending the token.  No atom can hold a line end, and a
# string that spans one drops it, so the escape now does the same: it is
# spent on the line end, which is not delivered, and the token continues
# with the next line (AB%/CD reads as ABCD).  The next line's first
# character is read normally, so a ( there still opens a list.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf '(LIST (QUOTE A) (QUOTE AB%%\nCD) (QUOTE X))\n(LIST (QUOTE B) (QUOTE AB%% CD))\n(LIST (QUOTE C) (QUOTE (AB%%\n(X))))\n(LIST (QUOTE D) "ab%%\ncd")\n(LIST (QUOTE E) (QUOTE %%%%) (QUOTE A%%(B))\n(LIST (QUOTE F) (NCHARS (QUOTE AB%%\nCD)))\n(EXIT)\n' > drv.lsp

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(A ABCD X)' out.txt || { echo "a % at the end of a line did not continue the atom:"; grep '(A ' out.txt; rc=1; }
grep -q '(F 4)' out.txt || { echo "the continued atom has the wrong length"; rc=1; }
grep -q '(B AB% CD)' out.txt || { echo "an escaped blank changed"; rc=1; }
grep -q '(C (AB (X)))' out.txt || { echo "the next line's first character was escaped"; rc=1; }
grep -q '(D "abcd")' out.txt || { echo "a string spanning a line changed"; rc=1; }
grep -q '(E %% A%(B)' out.txt || { echo "ordinary escapes changed"; rc=1; }
exit $rc
