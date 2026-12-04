# N8: PRETTYPRINT indents by moving the left print margin (IOTAB 7) two
# columns right and put it back only on a normal return.  Since M2 a
# function body that holds a circular or over-deep constant, or an array,
# makes MAKEFILE fail in the middle of PRETTYPRINT, and the margin was left
# at 3 for the rest of the session: every value printed indented, and since
# the prompt is printed at the margin, the _ and : prompts disappeared.
# PRETTYPRINT now catches a failure, restores the margin, and re-raises with
# ERRORB, so MAKEFILE still reports ABANDONED.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(CURFILE ZZ)
(SETQ CL (LIST 1 2 3))
(PROGN (RPLACD (CDDR CL) CL) NIL)
(PROGN (PUTD 'ZF (LIST 'LAMBDA NIL (LIST 'QUOTE CL))) NIL)
(SETQ ZZCOMS (QUOTE (ZZ)))
(MAKEFILE (QUOTE ZZ) "zz.lisp")
(LIST (QUOTE MARGIN) (IOTAB 7))
(PLUS 400 8)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -5 out.txt; exit 1; }
grep -q 'MAKEFILE ZZ ABANDONED' out.txt || { echo "MAKEFILE was not ABANDONED"; tail -8 out.txt; exit 1; }
grep -q '(MARGIN 1)' out.txt || { echo "the left margin was not restored:"; grep 'MARGIN' out.txt; exit 1; }
grep -q '^_408$' out.txt || { echo "the prompt did not come back at column 1"; grep '408' out.txt; exit 1; }
exit 0
