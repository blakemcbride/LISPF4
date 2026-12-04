# N35: EVERY and SOME bind X (and FN1, FN2), MERGE and MERGE--- bind A and B,
# and DSORT binds DATA, around the call to the user's function, so a
# predicate using a free variable of that name saw the internal one:
# (SETQ X 5), (EVERY '(1 2 3) '(LAMBDA (Y) (LESSP Y X))) gave
# "LESSP - (1 2 3)".  They now apply the user's function with APPLYSTK in
# the environment they were called from, as SUBSET and MAPCONC do;
# NOTANY/NOTEVERY pass their own caller's environment through.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(SETQ X 5)
(SETQ A 2)
(SETQ B 100)
(LIST (QUOTE E) (EVERY (QUOTE (1 2 3)) (QUOTE (LAMBDA (Y) (LESSP Y X)))) (EVERY (QUOTE (1 9)) (QUOTE (LAMBDA (Y) (LESSP Y X)))))
(LIST (QUOTE S) (SOME (QUOTE (7 1 3)) (QUOTE (LAMBDA (Y) (LESSP Y X)))) (NOTANY (QUOTE (7 8)) (QUOTE (LAMBDA (Y) (LESSP Y X)))) (NOTEVERY (QUOTE (1 8)) (QUOTE (LAMBDA (Y) (LESSP Y X)))))
(LIST (QUOTE D) (DSORT (LIST 3 1 2) (QUOTE (LAMBDA (P Q) (LESSP (TIMES P A) (TIMES Q A))))) (DSORT (LIST (QUOTE C) (QUOTE A) (QUOTE B))))
(LIST (QUOTE M) (MERGE (LIST 1 4 9) (LIST 2 3 10) (QUOTE (LAMBDA (P Q) (LESSP (PLUS P B) (PLUS Q B))))))
(DEFINEQ (LOC (LAMBDA (X) (EVERY (QUOTE (1 2)) (QUOTE (LAMBDA (Y) (LESSP Y X)))))))
(LIST (QUOTE L) (LOC 3) (LOC 2))
(DEFINEQ (LOC2 (LAMBDA (K) (DSORT (LIST 3 1 2) (QUOTE (LAMBDA (P Q) (LESSP (TIMES K P) (TIMES K Q))))))))
(LIST (QUOTE L2) (LOC2 1) (LOC2 -1))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'Illegal argument' out.txt && { echo "a user predicate saw an internal variable:"; grep -A1 'Illegal argument' out.txt | head -4; rc=1; }
grep -q '(E T NIL)' out.txt || { echo "EVERY wrong"; rc=1; }
grep -q '(S (1 3) T T)' out.txt || { echo "SOME/NOTANY/NOTEVERY wrong"; rc=1; }
grep -q '(D (1 2 3) (A B C))' out.txt || { echo "DSORT wrong"; rc=1; }
grep -q '(M (1 2 3 4 9 10))' out.txt || { echo "MERGE wrong"; rc=1; }
grep -q '(L T NIL)' out.txt || { echo "EVERY did not see its caller's local X"; rc=1; }
grep -q '(L2 (1 2 3) (3 2 1))' out.txt || { echo "DSORT did not see its caller's local K"; rc=1; }
exit $rc
