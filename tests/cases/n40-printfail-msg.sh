# N40: two loose ends of M2's "fail rather than print something that will
# not read back".  The failure was reported as ERRTYP 9, "--- Illegal
# argument (subr3)", next to an argument such as (PRINTLENGTH 10000); it now
# has a message of its own, MAXMES+2 "--- Cannot print for read-back", kept
# in C beside N15's MAXMES+1.  And for an array (M9) PRINAT returned
# through L20, which does not flush, so the half line meant for the file --
# MAKEFILE's "(RPAQQ ABV " -- came out on the terminal in front of the
# message; it now goes through L18 as the depth and length cases do.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rm -f ab.lisp ab.lisp.tmp
cat > drv.lsp <<'EOF'
(SETQ ABV (ARRAY 3 0 0))
(SETQ ABCOMS (QUOTE (AB)))
(SETQ ABFNS NIL)
(SETQ ABVARS (QUOTE (ABV)))
(MAKEFILE (QUOTE AB) "ab.lisp")
(SYSFLAG 6 NIL)
(LIST (QUOTE E) (ERRORSET (QUOTE (PRIN0 ABV)) NIL) (ERRORN))
(SYSFLAG 6 T)
(ERRORMESS 42)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'Illegal argument (subr3)' out.txt && { echo "the read-back failure still says Illegal argument (subr3)"; rc=1; }
[ "$(grep -c 'Cannot print for read-back' out.txt)" -ge 2 ] || { echo "no read-back failure message (or ERRORMESS 42 refused)"; rc=1; }
grep -q '(RPAQQ ABV' out.txt && { echo "MAKEFILE's half line reached the terminal:"; grep '(RPAQQ ABV' out.txt; rc=1; }
grep -q 'MAKEFILE AB ABANDONED' out.txt || { echo "MAKEFILE did not abandon"; rc=1; }
grep -q '(E NIL 42)' out.txt || { echo "ERRORN is not 42:"; grep '(E ' out.txt; rc=1; }
exit $rc
