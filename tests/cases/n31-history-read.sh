# N31: history.lisp redefined READ itself to record every datum in *HLIST,
# so with (HIST ON) data read by a program, every form and the STOP of a
# LOADed file, and editor and break commands all became history entries:
# (SETQ D (READ)) + (SOME DATA), then (REDO), re-ran (SOME DATA).  Now only
# LISPX's own top-level read records (LISPXREAD), and READ is the SUBR again.
# Separately, (REDO 99) and (HFIX 7) returned (INVALID PARAMETER) as the form
# to run, so they died with "Undefined function INVALID"; they now return a
# form whose value is that message.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

printf '(SETQ QQ 1)\n(SETQ QQ 2)\nSTOP\n' > f.lisp
cat > drv.lsp <<'EOF'
(HIST ON)
(SETQ D (READ))
(SOME DATA)
(LOAD "f.lisp")
(PLUS 1 2)
(??)
(REDO)
(REDO 99)
(HFIX 7)
(LIST (QUOTE LEN) (LENGTH (CAR *HLIST)) D)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '^[0-9]*\.  (SOME DATA)' out.txt && { echo "data read by a program became a history entry"; rc=1; }
grep -q '^[0-9]*\.  (SETQ QQ\|^[0-9]*\.  STOP' out.txt && { echo "a loaded file's forms became history entries"; rc=1; }
grep -q '^3\.  (PLUS 1 2)' out.txt || { echo "top-level forms were not recorded in order"; rc=1; }
grep -q 'Undefined function' out.txt && { echo "(REDO 99) or (HFIX 7) ran (INVALID PARAMETER)"; rc=1; }
[ "$(grep -c '^_*(INVALID PARAMETER)' out.txt)" -eq 2 ] || { echo "(REDO 99)/(HFIX 7) did not say INVALID PARAMETER"; rc=1; }
grep -q '(LEN 5 (SOME DATA))' out.txt || { echo "wrong history length or READ result:"; grep '(LEN' out.txt; rc=1; }
exit $rc
