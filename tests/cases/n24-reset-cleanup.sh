# N24: K7 made an error inside LOAD, READFILE or MAKEFILE clean up, but a
# reset -- list space exhausted, a fatal stack overflow, (RESET) in a loaded
# file -- unwinds straight to the top level and skipped it all: the unit
# OPEN0 handed out was never closed, so after about 88 resets every LOAD
# answered CAN NOT OPEN; MAKEFILE left GC messages off and its print limits
# (1000000/10000) in force, and left its .tmp file behind with no message.
# Each of the three now pushes a cleanup form on *RESETLST and pops it when
# it returns; LISPX, which the interpreter re-enters after every reset, runs
# whatever is still pending, newest first.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf '(QUOTE A)\n(RESET)\n(QUOTE B)\nSTOP\n' > r.lisp
printf '(LOAD "r.lisp")\n(QUOTE NOT-REACHED)\nSTOP\n' > outer.lisp
cat > m.lisp <<'EOF'
(SETQ RSCOMS (QUOTE (RS)))
(SETQ RSFNS NIL)
(SETQ RSVARS (QUOTE ((E (RESET)))))
(MAKEFILE (QUOTE RS) "rs.lisp")
STOP
EOF
{
  echo '(LOAD "m.lisp")'
  echo '(LIST (QUOTE AFTER) (SYSFLAG 1) (PRINTLEVEL) (PRINTLENGTH) (SYSFLAG 6))'
  echo '(READFILE "r.lisp")'
  echo '(LOAD "outer.lisp")'
  i=0
  while [ $i -lt 95 ]; do echo '(LOAD "r.lisp")'; i=$((i + 1)); done
  echo '(LIST (QUOTE LAST) *RESETLST (OPEN0 "r.lisp" T NIL))'
  echo '(EXIT)'
} > drv.lsp

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(AFTER T 1000 1000 T)' out.txt || { echo "a reset in MAKEFILE left its settings in force:"; grep '(AFTER' out.txt; rc=1; }
grep -q '^_*MAKEFILE RS ABANDONED' out.txt || { echo "a reset in MAKEFILE said nothing"; rc=1; }
[ -f rs.lisp.tmp ] && { echo "a reset in MAKEFILE left rs.lisp.tmp behind"; rc=1; }
[ -f rs.lisp ] && { echo "a reset in MAKEFILE produced rs.lisp"; rc=1; }
grep -q 'outer.lisp - ABANDONED' out.txt || { echo "a reset in a nested LOAD did not clean up the outer one"; rc=1; }
grep -q 'CAN NOT OPEN' out.txt && { echo "units leaked: LOAD answered CAN NOT OPEN after resets"; rc=1; }
grep -q '(LAST NIL [0-9][0-9]*)' out.txt || { echo "units leaked or *RESETLST left pending:"; grep '(LAST' out.txt; rc=1; }
exit $rc
