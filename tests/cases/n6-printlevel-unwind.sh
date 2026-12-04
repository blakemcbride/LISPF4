# N6 (secondary point): TRACE-PRINT, BREAK-BT and EDITPR printed under
# (PRINTLEVEL (PRINTLEVEL n) body), which puts the user's PRINTLEVEL back
# only if body returns.  An error inside -- here a traced argument too deep
# to print with SYSFLAG 6 off -- left it at 3 for the rest of the session,
# whether the error was caught by ERRORSET, left with ! to top level, or
# left with ! to an outer break.  They now push the restoring form on
# *RESETLST, which ERRORSET, the break loop and the reset all drain back to
# their own mark (RESET-DRAIN).  Normal use leaves *RESETLST empty.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (F2 (LAMBDA (X) X)))
(TRACE F2)
(PRINTLEVEL 1000)
(SYSFLAG 6 NIL)
(LIST (QUOTE E) (ERRORSET (QUOTE (F2 (QUOTE ((((((A))))))))) NIL))
(SYSFLAG 6 T)
(LIST (QUOTE P1) (PRINTLEVEL))
(SYSFLAG 6 NIL)
(F2 (QUOTE ((((((A))))))))
!
(SYSFLAG 6 T)
(LIST (QUOTE P2) (PRINTLEVEL))
(SYSFLAG 6 NIL)
(F2 (QUOTE ((((((A))))))))
(PRINTLEVEL 7)
(F2 (QUOTE ((((((((((A))))))))))))
!
(LIST (QUOTE IN1) (PRINTLEVEL))
!
(SYSFLAG 6 T)
(LIST (QUOTE P3) (PRINTLEVEL) *RESETLST)
(F2 3)
(EDITF F2 (P) (OK))
(LIST (QUOTE R) *RESETLST (PRINTLEVEL))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(E NIL)' out.txt || { echo "the traced call did not fail as set up"; rc=1; }
grep -q '(P1 1000)' out.txt || { echo "an error caught by ERRORSET left PRINTLEVEL changed:"; grep '(P1 ' out.txt; rc=1; }
grep -q '(P2 1000)' out.txt || { echo "a break left with ! left PRINTLEVEL changed:"; grep '(P2 ' out.txt; rc=1; }
grep -q '(IN1 7)' out.txt || { echo "! to an outer break did not restore its PRINTLEVEL:"; grep '(IN1 ' out.txt; rc=1; }
grep -q '(P3 1000 NIL)' out.txt || { echo "the reset did not restore PRINTLEVEL or left entries:"; grep '(P3 ' out.txt; rc=1; }
grep -q -- '--] F2 (3)' out.txt || { echo "tracing no longer prints"; rc=1; }
grep -q '(R NIL 1000)' out.txt || { echo "normal tracing or editing left an entry on *RESETLST:"; grep '(R ' out.txt; rc=1; }
exit $rc
