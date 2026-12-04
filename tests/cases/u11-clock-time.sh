# U2.47, U2.48 (.blake/UnmatchedFunctionality.md): CLOCK with an argument is the
# manual's millisecond clock (0 time of day, 1 its value at start, 2 processor
# time, 3 collection time) and TIME with a form runs it, prints the time and
# returns the form's value.  With no argument both are what LISPF4 documents:
# whole seconds since start, and the time of day as a string.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE A) (NULL (NULL (FIXP (CLOCK)))) (NULL (NULL (STRINGP (TIME)))))
(LIST (QUOTE B) (NULL (NULL (FIXP (CLOCK 0)))) (EQ (CLOCK 1) (CLOCK 1)) (NULL (LESSP (CLOCK 2) 0)) (NULL (NULL (FIXP (CLOCK 3)))) (CLOCK 9))
(PROGN (SETQ C0 (CLOCK 0)) (SETQ I 0) (QUOTE READY))
(PROG NIL LP (COND ((LESSP (CLOCK 0) (PLUS C0 40)) (SETQ I (ADD1 I)) (GO LP))) (RETURN (LIST (QUOTE C) (GREATERP I 0) (LESSP (DIFFERENCE (CLOCK 0) C0) 2000))))
(LIST (QUOTE D) (GREATERP (CLOCK 2) 0))
(LIST (QUOTE E) (TIME (PLUS 1 2)))
(PROGN (SETQ N 0) (LIST (QUOTE F) (TIME (SETQ N (ADD1 N)) 5) N))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
rc=0
grep -q '(A T T)' out.txt || { echo "(CLOCK) or (TIME) with no argument changed:"; grep '(A ' out.txt; rc=1; }
grep -q '(B T T T T NIL)' out.txt || { echo "the millisecond clocks:"; grep '(B ' out.txt; rc=1; }
grep -q '(C T T)' out.txt || { echo "(CLOCK 0) does not advance in milliseconds:"; grep '(C ' out.txt; rc=1; }
grep -q '(D T)' out.txt || { echo "(CLOCK 2) is still 0 after a 40 ms loop"; rc=1; }
grep -q '(E 3)' out.txt || { echo "TIME did not return the value of its form:"; grep '(E ' out.txt; rc=1; }
grep -q '(F 5 5)' out.txt || { echo "TIME did not run its form 5 times:"; grep '(F ' out.txt; rc=1; }
[ "$(grep -c ' SECONDS$' out.txt)" -eq 2 ] || { echo "TIME did not print the time"; rc=1; }
[ $rc -ne 0 ] && tail -20 out.txt
exit $rc
