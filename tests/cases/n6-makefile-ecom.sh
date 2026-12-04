# N6: MAKEFILE turned SYSFLAG 6 off for its whole run, so that the FILE
# cannot carry a truncation graphic -- but an (E ...) file command evaluates
# arbitrary forms in the middle of that run, with output sent back to the
# terminal, and every print there was held to the read-back rule too.  A
# traced function's entry line is truncated on purpose, so it failed and
# the function never ran; (PRINT array) failed; and MAKEF-EVAL evaluated
# each form under an ERRORSET with ERRFLG NIL, so the failure vanished
# without a word and MAKEFILE still said COMPLETE.  The E branch (and the
# BAD PRETTYCOM diagnostic) now run in the user's print state -- terminal
# unit, SYSFLAG 6, PRINTLEVEL, PRINTLENGTH -- and an E form that fails is
# reported by name.
#
# U1.28 (.blake/UnmatchedFunctionality.md): a bad command used to be reported
# and the file written without it, MAKEFILE still saying COMPLETE.  It
# abandons the MAKEFILE now, so the bad command has a run of its own below.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (FOO (LAMBDA (X) (CAR X))))
(TRACE FOO)
(SETQ ARR (ARRAY 2 0 0))
(CURFILE TR)
(DEFINEQ (TRF (LAMBDA NIL 1)))
(SETQ TRVARS (QUOTE ((E (FOO (QUOTE (1 (2 (3 (4 (5)))))))) (E (PRINT (QUOTE STARTED)) (PRINT ARR) (NOSUCHFN 1) (SETQ FLAG (QUOTE RAN))))))
(SETQ TRCOMS (QUOTE (TR)))
(SETQ BEFORE (LIST (SYSFLAG 6) (PRINTLEVEL) (PRINTLENGTH) (IOTAB 5)))
(MAKEFILE (QUOTE TR) "tr.lisp")
(LIST (QUOTE FLAG) FLAG)
(LIST (QUOTE SAME) (EQUAL BEFORE (LIST (SYSFLAG 6) (PRINTLEVEL) (PRINTLENGTH) (IOTAB 5))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -5 out.txt; exit 1; }
rc=0
grep -q '^\[-- FOO 1' out.txt || { echo "the traced function did not run (no exit line)"; rc=1; }
grep -q '^_*STARTED$' out.txt || { echo "the first E form did not print"; rc=1; }
grep -q '^#[0-9]' out.txt || { echo "(PRINT ARR) printed nothing"; rc=1; }
grep -q 'E COMMAND FAILED: (NOSUCHFN 1)' out.txt || { echo "the failing E form was not reported"; rc=1; }
grep -q '(FLAG RAN)' out.txt || { echo "the forms after the failing one did not run"; rc=1; }
grep -q 'MAKEFILE TR COMPLETE' out.txt || { echo "MAKEFILE did not complete"; rc=1; }
grep -q '(SAME T)' out.txt || { echo "MAKEFILE did not restore the print state"; rc=1; }
[ -f tr.lisp ] || { echo "no tr.lisp"; exit 1; }
grep -q 'STARTED$\|^#[0-9]\|FOO 1' tr.lisp && { echo "E output went into the file"; rc=1; }
grep -q '^STOP' tr.lisp || { echo "tr.lisp has no STOP"; rc=1; }
[ $rc -ne 0 ] && tail -20 out.txt

cat > bad.lsp <<'EOF'
(CURFILE BD)
(DEFINEQ (BDF (LAMBDA NIL 1)))
(SETQ BDVARS (QUOTE ((BOGUS 1 2))))
(SETQ BDCOMS (QUOTE (BD)))
(SETQ BEFORE (LIST (SYSFLAG 6) (PRINTLEVEL) (PRINTLENGTH) (IOTAB 5)))
(LIST (QUOTE VALUE) (MAKEFILE (QUOTE BD) "bd.lisp"))
(LIST (QUOTE SAME) (EQUAL BEFORE (LIST (SYSFLAG 6) (PRINTLEVEL) (PRINTLENGTH) (IOTAB 5))))
(EXIT)
EOF
"$LISPF4" "$LISPF4_IMG" < bad.lsp > bad.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "bad command: exit status $st"; tail -5 bad.txt; exit 1; }
grep -q 'BAD PRETTYCOM:  (BOGUS 1 2)' bad.txt || { echo "the bad prettycom was not reported"; rc=1; }
grep -q 'MAKEFILE BD ABANDONED' bad.txt || { echo "a bad prettycom did not abandon the MAKEFILE"; rc=1; }
grep -q '(VALUE NIL)' bad.txt || { echo "MAKEFILE with a bad prettycom did not answer NIL"; rc=1; }
grep -q '(SAME T)' bad.txt || { echo "the abandoned MAKEFILE did not restore the print state"; rc=1; }
[ -f bd.lisp ] && { echo "the abandoned MAKEFILE left bd.lisp"; rc=1; }
[ -f bd.lisp.tmp ] && { echo "the abandoned MAKEFILE left bd.lisp.tmp"; rc=1; }
exit $rc
