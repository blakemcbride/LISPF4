# N22: prolog2 renamed a clause's variable X to (?V . X) and PVARP took any
# list whose CAR is ?V for a renamed variable -- but ?V is also a legal user
# variable, so any list TAIL starting with it looked like one: (PQ (= ?V 5))
# printed "(?V 5) = (5)", and after (<- (LIKES ?V WINE)) the query
# (PQ (LIKES TOM ?W)) answered ?W = ?W.  The marker is now a cons made at
# load time, which no datum the user types can be EQ to.  And the LISP and
# IS builtins EVALed user forms inside the solver, so a free variable named
# like one of its locals (B D G P C F R S ...) saw the solver's value: with
# (SETQ D 10), (PQ (LISP (EQUAL D 10))) answered NO.  They now evaluate with
# EVSTK in the environment PQ (or PQUERY) was called from.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/prolog2.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(LOAD "prolog2.lisp")
(PQ (= ?V 5))
(<- (LIKES ?V WINE))
(PQ (LIKES TOM ?W))
(SETQ D 10)
(PQ (LISP (EQUAL D 10)))
(PQ (IS ?X (PLUS D 1)))
(DEFINEQ (CALLPQ (LAMBDA (K) (PQ (IS ?Y (TIMES K 2))))))
(CALLPQ 21)
(<- (APP NIL ?L ?L))
(<- (APP (?H . ?T) ?L (?H . ?R)) (APP ?T ?L ?R))
(PQ (APP ?A ?B (1 2)))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '^_*?V = 5$' out.txt || { echo "a user variable ?V was taken for a renamed one"; rc=1; }
grep -q '^_*?W = WINE$' out.txt || { echo "a clause using ?V did not resolve"; rc=1; }
grep -q '^_*YES$' out.txt || { echo "a LISP form saw the solver's D"; rc=1; }
grep -q '^_*?X = 11$' out.txt || { echo "an IS form saw the solver's D"; rc=1; }
grep -q '^_*?Y = 42$' out.txt || { echo "an IS form did not see the caller's local K"; rc=1; }
grep -q '^?A = (1)$' out.txt || { echo "ordinary renaming (APP) broke"; rc=1; }
[ $rc -ne 0 ] && sed -n '/LOADED/,$p' out.txt | head -30
exit $rc
