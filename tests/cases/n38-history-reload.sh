# N38: *HLIST is a TCONC pair whose CDR must be the last cell of its CAR.
# It was in HISTORYVARS, so MAKEFILE wrote it as two independent lists and
# LOAD rebuilt them unshared: after (MAKEFILE 'HISTORY ...) and (LOAD ...) of
# the result, new entries were TCONCed onto a detached cell and never showed.
# *HLIST is no longer saved; a P command sets it to NIL only when it is
# unbound, so a reload leaves the live history alone.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rm -f h.lisp
cat > drv.lsp <<'EOF'
(HIST ON)
(QUOTE OLD1)
(MAKEFILE (QUOTE HISTORY) "h.lisp")
(LOAD "h.lisp")
(QUOTE NEW1)
(HIST OFF)
(LIST (QUOTE H) (CAR *HLIST) (EQ (CDR *HLIST) (LAST (CAR *HLIST))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'h.lisp - LOADED' out.txt || { echo "the MAKEFILE output did not load"; rc=1; }
grep -q "(H ('OLD1 (MAKEFILE 'HISTORY \"h.lisp\") (LOAD \"h.lisp\") 'NEW1) T)" out.txt || { echo "entries after the reload were lost:"; grep '(H ' out.txt; rc=1; }
exit $rc
