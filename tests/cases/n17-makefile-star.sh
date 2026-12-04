# N17: a file command (VARS * ZLIST) means "the variables named in the value
# of ZLIST" (lispf4.orig, InterLisp).  When the comment marker was renamed
# from * to -*- the key in MAKEF-MAPC* was renamed with it, so the clause
# became dead: (VARS * ZLIST) was taken literally and MAKEFILE wrote
# (RPAQQ * NIL) and (RPAQQ ZLIST ...), omitted ZA and ZB, and said COMPLETE.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(CURFILE ZZ)
(DEFINEQ (ZZF (LAMBDA NIL 1)))
(SETQ ZA 1)
(SETQ ZB 2)
(SETQ ZLIST (QUOTE (ZA ZB)))
(SETQ ZZVARS (QUOTE ((VARS * ZLIST))))
(SETQ ZZCOMS (QUOTE (ZZ)))
(MAKEFILE (QUOTE ZZ) "zz.lisp")
(PROGN (SETQ ZA NIL) (SETQ ZB NIL) 0)
(LOAD "zz.lisp")
(LIST (QUOTE RELOADED) ZA ZB)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'MAKEFILE ZZ COMPLETE' out.txt || { echo "MAKEFILE did not complete"; rc=1; }
grep -q 'RPAQQ \* ' zz.lisp && { echo "the * was written as a variable"; rc=1; }
grep -q '(RPAQQ ZA 1)' zz.lisp || { echo "ZA was not written"; rc=1; }
grep -q '(RPAQQ ZB 2)' zz.lisp || { echo "ZB was not written"; rc=1; }
grep -q '^_*(RELOADED 1 2)$' out.txt || { echo "ZA and ZB did not reload"; rc=1; }
[ $rc -ne 0 ] && { grep RPAQQ zz.lisp; tail -6 out.txt; }
exit $rc
