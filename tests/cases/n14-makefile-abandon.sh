# N14: MAKEFILE opened its destination for writing -- truncating it --
# before it wrote a byte, and wrote straight into it.  An ABANDONED run (an
# array value, a circular constant, any error in MAKEFILE-BODY) had already
# destroyed the previous good copy and left a file cut off where the failure
# happened, with no STOP; the terminal said only ABANDONED.  MAKEFILE now
# writes <file>.tmp and renames it over the destination (XCALL 4) only when
# the body succeeded; otherwise it deletes the temporary file (XCALL 5).

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(CURFILE AB)
(DEFINEQ (ABF (LAMBDA NIL 1)))
(SETQ ABVARS (QUOTE (ABV)))
(SETQ ABCOMS (QUOTE (AB)))
(SETQ ABV 5)
(MAKEFILE (QUOTE AB) "ab.lisp")
(SETQ ABV (ARRAY 2 0 0))
(MAKEFILE (QUOTE AB) "ab.lisp")
(SETQ ABV NIL)
(LOAD "ab.lisp")
(LIST (QUOTE KEPT) ABV)
(SETQ ABV 6)
(MAKEFILE (QUOTE AB) "ab.lisp")
(SETQ ABV NIL)
(LOAD "ab.lisp")
(LIST (QUOTE REPLACED) ABV)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'MAKEFILE AB ABANDONED' out.txt || { echo "the array value did not abandon MAKEFILE"; rc=1; }
grep -q '^_*(KEPT 5)$' out.txt || { echo "an abandoned MAKEFILE destroyed the previous file:"; grep 'KEPT' out.txt; rc=1; }
grep -q '^_*(REPLACED 6)$' out.txt || { echo "a successful MAKEFILE did not replace the file"; grep 'REPLACED' out.txt; rc=1; }
grep -q '^STOP$' ab.lisp || { echo "ab.lisp has no STOP"; rc=1; }
[ -f ab.lisp.tmp ] && { echo "the temporary file was left behind"; rc=1; }
[ $rc -ne 0 ] && tail -12 out.txt
exit $rc
