# N43 (second item): MAKEFILE wrote an unbound package variable as
# (RPAQQ X NIL) and said "COMPLETE." -- MAKEF-VARSX took the value through
# MAKEF-EVAL, whose ERRORSET turned "unbound" into NIL, so loading the file
# bound a variable that had no value.  It now leaves an unbound variable out
# and says so on the terminal.  Variables named X and V -- the names of the
# writing lambda's own locals -- still get their own values.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rm -f zz.lisp zz.lisp.tmp
cat > drv.lsp <<'EOF'
(SETQ ZZCOMS (QUOTE (ZZ)))
(SETQ ZZFNS NIL)
(SETQ ZZVARS (QUOTE (ZZA ZZB X V (VARS ZZC))))
(SETQ ZZA 5)
(SETQ X 11)
(SETQ V 12)
(SETQ ZZC NIL)
(MAKEFILE (QUOTE ZZ) "zz.lisp")
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
[ -f zz.lisp ] || { echo "MAKEFILE wrote no file"; exit 1; }
grep -q 'RPAQQ ZZB' zz.lisp && { echo "the unbound variable was written:"; grep 'RPAQQ ZZB' zz.lisp; rc=1; }
grep -q 'ZZB IS UNBOUND - NOT WRITTEN' out.txt || { echo "no warning about the unbound variable"; rc=1; }
grep -q '(RPAQQ ZZA 5)' zz.lisp || { echo "a bound variable was not written"; rc=1; }
grep -q '(RPAQQ X 11)' zz.lisp || { echo "X was not written with its own value:"; grep 'RPAQQ X ' zz.lisp; rc=1; }
grep -q '(RPAQQ V 12)' zz.lisp || { echo "V was not written with its own value:"; grep 'RPAQQ V ' zz.lisp; rc=1; }
grep -q '(RPAQQ ZZC NIL)' zz.lisp || { echo "a variable bound to NIL was left out"; rc=1; }
grep -q 'MAKEFILE ZZ COMPLETE' out.txt || { echo "MAKEFILE did not complete"; rc=1; }
exit $rc
