# N15: end-of-file on a file unit was invisible to READ -- SHIFT switched to
# the terminal and the read carried on from there -- so LOAD and READFILE,
# which stop only at STOP, went on evaluating whatever was typed next, under
# LOAD's rules (no values printed), until the user happened to type STOP.  A
# file cut off inside a form had it finished from the keyboard; inside a
# string, every following line became string content.  And LOAD-LOOP's key
# (NIL STOP) ended a load early at a NIL datum, still reporting LOADED.
# LOAD and READFILE now name their unit with (XCALL 3 unit): its end-of-file
# reads as STOP between data, and inside a form or string raises
# "--- End of file inside a form", which abandons the load.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf '(SETQ Z 1)\n' > nostop.lisp
printf '(SETQ LA 1)\nNIL\n(SETQ LB 2)\nSTOP\n' > nil.lisp
printf '(SETQ Q1 1)\n(SETQ Q2 (LIST 1\n' > trunc.lisp
printf '(SETQ S1 1)\n(SETQ S2 "abc\n' > str.lisp
printf '(SETQ I1 1)\n' > inner.lisp
printf '(SETQ O1 1)\n(LOAD "inner.lisp")\n(SETQ O2 2)\nSTOP\n' > outer.lisp
printf '(SETQ RD (LIST (READ) (READ) (READ)))\nA B\n' > rd.lisp
printf '(SETQ NN 7)' > nonl.lisp

cat > drv.lsp <<'EOF'
(LOAD "nostop.lisp")
(QUOTE TYPED1)
(LOAD "nil.lisp")
(LIST (QUOTE NIL-DATUM) LA LB)
(LOAD "trunc.lisp")
(LIST (QUOTE TRUNC) Q1 (BOUNDP (QUOTE Q2)))
(LOAD "str.lisp")
(LIST (QUOTE STR) S1 (BOUNDP (QUOTE S2)))
(LOAD "outer.lisp")
(LIST (QUOTE NESTED) O1 I1 O2)
(LOAD "rd.lisp")
(LIST (QUOTE RD) RD)
(LOAD "nonl.lisp")
(LIST (QUOTE NONL) NN)
(READFILE "nostop.lisp")
(QUOTE TYPED2)
(READFILE "trunc.lisp")
(QUOTE TYPED3)
(PLUS 400 15)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st (the terminal was read as the rest of a file?)"; rc=1; }
grep -q 'EOF read from standard input' out.txt && { echo "a load read the terminal to its end"; rc=1; }
#  The typed form must be read at the top level, after LOAD has finished.
awk '/nostop.lisp - LOADED/{l=NR} /^_*TYPED1$/{t=NR} END{exit !(l && t && l < t)}' out.txt ||
	{ echo "LOAD of a file without STOP did not end at the end of the file"; rc=1; }
grep -q '^_*(NIL-DATUM 1 2)$' out.txt || { echo "a NIL datum ended the load early"; grep 'NIL-DATUM' out.txt; rc=1; }
grep -q 'trunc.lisp - ABANDONED' out.txt || { echo "LOAD of a file cut off inside a form was not abandoned"; rc=1; }
grep -q '^_*(TRUNC 1 NIL)$' out.txt || { echo "the truncated form was evaluated or the load did not return"; grep 'TRUNC' out.txt; rc=1; }
grep -q 'str.lisp - ABANDONED' out.txt || { echo "LOAD of a file cut off inside a string was not abandoned"; rc=1; }
grep -q '^_*(STR 1 NIL)$' out.txt || { echo "an unterminated string swallowed the terminal"; rc=1; }
grep -q '^_*(NESTED 1 1 2)$' out.txt || { echo "a nested LOAD without STOP broke the outer one"; grep 'NESTED' out.txt; rc=1; }
grep -q '^_*(RD (A B STOP))$' out.txt || { echo "READ past the end of a loaded file did not give STOP"; grep '(RD' out.txt; rc=1; }
grep -q '^_*(NONL 7)$' out.txt || { echo "a last line with no newline was lost"; rc=1; }
grep -q '^_*TYPED2$' out.txt || { echo "READFILE of a file without STOP did not return to the top level"; rc=1; }
grep -q -- '--- End of file inside a form' out.txt || { echo "READFILE of a truncated file gave no diagnostic"; rc=1; }
grep -q '^_*TYPED3$' out.txt || { echo "READFILE of a truncated file did not return to the top level"; rc=1; }
grep -q '^_*415$' out.txt || { echo "session did not survive"; rc=1; }
[ $rc -ne 0 ] && tail -15 out.txt
exit $rc
