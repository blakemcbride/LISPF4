# N37: in match.lisp, a segment (? ...) or (?? ...) with minimum 0 could not
# match nothing at the end of the data: (MATCH '(A (? (0 T NIL V T))) '(A))
# was NIL (and V was never set), while the same segment before a B matched
# (A B).  The end-of-data branch of MATCH only handled a pattern that is
# itself (? ...); it now tries a segment element empty.  And MATCHA1/MATCHP1
# accepted an exhausted datum only when no pattern followed, so two trailing
# min-0 segments failed; they now match the rest of the pattern against NIL.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/match.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(LOAD "match.lisp")
(LIST (QUOTE R1) (MATCH (QUOTE (A (? (0 T NIL V T)))) (QUOTE (A))) V)
(LIST (QUOTE R2) (MATCH (QUOTE (A (? (0 T NIL V T)) B)) (QUOTE (A B))))
(LIST (QUOTE R3) (MATCH (QUOTE (A (? (0 T NIL V T)) (? (0 T NIL W T)))) (QUOTE (A))))
(LIST (QUOTE R4) (MATCH (QUOTE (A (? (1 T NIL V T)))) (QUOTE (A))))
(LIST (QUOTE R5) (MATCH (QUOTE (A (? (0 T NIL V T)))) (QUOTE (A X Y))) V)
(LIST (QUOTE R6) (MATCH (QUOTE (A (?? (0 T NIL V NIL OR) (NUMBERP)))) (QUOTE (A))) (MATCH (QUOTE (A (?? (0 T NIL V NIL OR) (NUMBERP)))) (QUOTE (A 1 2))) V)
(LIST (QUOTE R7) (MATCH (QUOTE (A B)) (QUOTE (A))) (MATCH (QUOTE (A *)) (QUOTE (A))) (MATCH (QUOTE (A **)) (QUOTE (A))) (MATCH NIL NIL))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'Unbound variable' out.txt && { echo "the segment variable was never set"; rc=1; }
grep -q '(R1 T NIL)' out.txt || { echo "a min-0 segment did not match nothing at the end"; rc=1; }
grep -q '(R2 T)' out.txt || { echo "a min-0 segment before an element broke"; rc=1; }
grep -q '(R3 T)' out.txt || { echo "two trailing min-0 segments did not match nothing"; rc=1; }
grep -q '(R4 NIL)' out.txt || { echo "a min-1 segment matched nothing"; rc=1; }
grep -q '(R5 T (X Y))' out.txt || { echo "a trailing segment did not collect the rest"; rc=1; }
grep -q '(R6 T T (1 2))' out.txt || { echo "a min-0 ?? segment did not match nothing at the end"; rc=1; }
grep -q '(R7 NIL NIL NIL T)' out.txt || { echo "ordinary end-of-data matches changed"; rc=1; }
exit $rc
