# N24 follow-up: the N24 fix put the reset cleanup loop into LISPX itself,
# with a PROG local E -- and every top-level form is evaluated inside
# LISPX's frame, so a user's top-level E lived in that binding rather than
# in E's global value cell, and the next reset (which re-enters LISPX)
# bound it afresh to NIL.  The loop now lives in LISPX-RESET; LISPX binds
# nothing, as before.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(SETQ E 5)
(DEFINEQ (GETE (LAMBDA NIL E)))
(RESET)
(LIST (QUOTE AFTER) E (GETE))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(AFTER 5 5)' out.txt || { echo "a top-level E did not survive a reset:"; grep '(AFTER' out.txt; rc=1; }
exit $rc
