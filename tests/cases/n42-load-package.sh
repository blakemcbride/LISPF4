# N42: LOAD makes the loaded file's package the current one -- FILEHEADER
# calls CURFILE -- which DevelopmentProcess.txt documents and the workflow
# relies on (load a package, keep defining into it).  But it did so
# silently: after (CURFILE MYPKG) and (LOAD "quote.lisp"), every new DEFINEQ
# went into QUOTEFNS and a later MAKEFILE of MYPKG left it out without a
# word.  The behaviour stays; LOAD now says when it changed the package.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/quote.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(CURFILE MYPKG)
(LOAD "quote.lisp")
(DEFINEQ (NEWFN (LAMBDA NIL 1)))
(LIST (QUOTE IN) CURFILE (AND (MEMB (QUOTE NEWFN) QUOTEFNS) T))
(LOAD "quote.lisp")
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'CURRENT PACKAGE NOW QUOTE - WAS MYPKG' out.txt || { echo "LOAD changed the current package silently"; rc=1; }
[ "$(grep -c 'CURRENT PACKAGE NOW' out.txt)" -eq 1 ] || { echo "a LOAD that did not change the package reported a change"; rc=1; }
grep -q '(IN QUOTE T)' out.txt || { echo "the documented behaviour changed:"; grep '(IN ' out.txt; rc=1; }
exit $rc
