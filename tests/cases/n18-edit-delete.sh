# N18: the editor's (n) on a one-element list climbs to the parent and
# replaces the current expression there -- but it took the position from
# (LENGTH parent), not from where the current expression sits, so it
# deleted or replaced the parent's LAST element: (EDITS '(A (B) C) '(2 (1)))
# gave (A (B)), a silent wrong edit.  The position is now found with MEMB,
# and the emptied list becomes NIL in place.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE R1) (EDITS (QUOTE (A (B) C)) (QUOTE (2 (1)))))
(LIST (QUOTE R2) (EDITS (QUOTE (A (B) C D)) (QUOTE (2 (1)))))
(LIST (QUOTE R3) (EDITS (QUOTE ((B) C)) (QUOTE (1 (1)))))
(LIST (QUOTE R4) (EDITS (QUOTE (A ((B)) C)) (QUOTE (2 1 (1)))))
(LIST (QUOTE R5) (EDITS (QUOTE (A (B C) D)) (QUOTE (2 (1)))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
for want in '(R1 (A NIL C))' '(R2 (A NIL C D))' '(R3 (NIL C))' '(R4 (A (NIL) C))' '(R5 (A (C) D))'; do
	grep -q -F "$want" out.txt || { echo "expected $want"; rc=1; }
done
[ $rc -ne 0 ] && grep '(R[0-9]' out.txt
exit $rc
