# N43 (fifth item): HELP -- which DEFINE calls on a bad defining form --
# could only be left with (RESET), and its (PRINT x T), (PRIN1 x T) and
# (READ T) lost the T (PRIN1, PRINT and READ take no unit), so it used the
# current units: called during a LOAD it read the loaded file as its
# commands, and at the file's end prompted forever.  It now switches to the
# terminal, reads from it, and on OK puts both units back and returns NIL,
# so LOAD carries on with the rest of the file.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf "(DEFINE '(BAR))\n(SETQ AFTER 1)\nSTOP\n" > f.lisp
cat > drv.lsp <<'EOF'
(LOAD "f.lisp")
(SETQ TYPED 2)
OK
(LIST (QUOTE R) AFTER TYPED)
(EXIT)
EOF

timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 100000 > out.txt
rc=0
grep -q 'INCORRECT DEFINING FORM' out.txt || { echo "HELP was not called"; rc=1; }
grep -q 'f.lisp - LOADED' out.txt || { echo "LOAD did not finish after OK"; rc=1; }
grep -q '(R 1 2)' out.txt || { echo "HELP did not read the terminal, or LOAD lost the rest of the file:"; grep '(R ' out.txt; rc=1; }
[ "$(grep -c '^:' out.txt)" -le 3 ] || { echo "HELP kept prompting"; rc=1; }
grep -q 'Bye' out.txt || { echo "the session did not reach EXIT"; rc=1; }
exit $rc
