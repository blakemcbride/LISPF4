# N7: M2 made printing for read-back (SYSFLAG 6 off) fail rather than
# truncate, but the limits that decided failure were display limits.
# MAKEFILE's PRINTLENGTH of 10 000 refused a 15 000-element list, and the
# 100 000-node budget refused 600 references to one 200-element list (800
# cells, 120 600 printed nodes) and reported it as (PRINTLENGTH 100000).
# PRIN1 now looks for a cycle first: a cycle fails at once as CIRCULAR; an
# acyclic structure is printed whole, with no length limit and a node budget
# of ten million, reported as (NODES n) when an exponentially shared DAG
# reaches it.  The heap is raised so LOAD can rebuild the unshared copy.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (MKL (LAMBDA (N) (PROG (R) L (COND ((ZEROP N) (RETURN R))) (SETQ R (CONS N R)) (SETQ N (SUB1 N)) (GO L)))))
(PROGN (SETQ S (MKL 200)) (SETQ V (MAPCAR (MKL 600) (QUOTE (LAMBDA (X) S)))) 0)
(PROGN (SETQ W (MKL 15000)) 0)
(CURFILE NB)
(SETQ NBFNS NIL)
(SETQ NBCOMS (QUOTE (NB)))
(SETQ NBVARS (QUOTE (V W)))
(MAKEFILE (QUOTE NB) "nb.lisp")
(PROGN (SETQ V0 V) (SETQ W0 W) (SETQ V NIL) (SETQ W NIL) 0)
(LOAD "nb.lisp")
(LIST (QUOTE SAME) (EQUAL V V0) (EQUAL W W0) (LENGTH W))
(PROGN (SETQ RING (LIST 1 2 3)) (RPLACD (CDDR RING) RING) 0)
(SETQ NBVARS (QUOTE (RING)))
(MAKEFILE (QUOTE NB) "ring.lisp")
(PROGN (SETQ D (QUOTE (A))) (RPT 30 (QUOTE (SETQ D (LIST D D)))) 0)
(SETQ NBVARS (QUOTE (D)))
(MAKEFILE (QUOTE NB) "dag.lisp")
(LIST (QUOTE FLAG) (SYSFLAG 6))
(PLUS 400 7)
(EXIT)
EOF

if command -v timeout > /dev/null 2>&1; then
	timeout 60 "$LISPF4" -c400000 "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
else
	"$LISPF4" -c400000 "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
fi
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
n=`grep -c 'MAKEFILE NB COMPLETE' out.txt`
[ "$n" -eq 1 ] || { echo "MAKEFILE refused acyclic data (COMPLETE seen $n times, expected 1):"; grep -A1 'Illegal argument' out.txt | head -4; rc=1; }
grep -q '^_*(SAME T T 15000)$' out.txt || { echo "the written data did not reload EQUAL"; grep 'SAME' out.txt; rc=1; }
grep -q 'PRIN0 - CIRCULAR' out.txt || { echo "a ring was not reported as CIRCULAR"; rc=1; }
grep -q 'PRIN0 - (NODES 10000000)' out.txt || { echo "an exponential DAG was not stopped by the node budget"; rc=1; }
[ `grep -c 'MAKEFILE NB ABANDONED' out.txt` -eq 2 ] || { echo "the ring and the DAG were not both abandoned"; rc=1; }
grep -q '^_*(FLAG T)$' out.txt || { echo "SYSFLAG 6 was not restored"; rc=1; }
grep -q '^_*407$' out.txt || { echo "session did not survive"; rc=1; }
[ -f ring.lisp ] && { echo "the abandoned ring.lisp was left behind"; rc=1; }
[ $rc -ne 0 ] && tail -12 out.txt
exit $rc
