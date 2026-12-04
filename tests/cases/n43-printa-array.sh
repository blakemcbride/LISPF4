# N43 (sixth item): PRINTA wrote the SETI/SETR/SETA calls that fill an
# array but not the ARRAY call that creates it, so its output reloaded only
# into a session where the variable already held an array of the same
# shape.  It now writes (SETQ var (ARRAY s si sf)) first; the output is
# fed to a fresh interpreter and the array checked.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/printa.lisp" "$ROOT/ifdo.lisp" "$ROOT/match.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(LOAD "printa.lisp")
(SETQ AR (ARRAY 5 2 1))
(SETI AR 1 7)
(SETI AR 2 8)
(SETR AR 1 2.5)
(SETA AR 1 (QUOTE X))
(SETA AR 2 (QUOTE (A B)))
(PRINTA AR)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
grep '^_*(SET' out.txt | sed 's/^_*//' > re.lsp
printf '(LIST (QUOTE R) (ARRAYSIZE AR) (ELTI AR 1) (ELTI AR 2) (ELTR AR 1) (ELT AR 1) (ELT AR 2))\n(EXIT)\n' >> re.lsp
"$LISPF4" "$LISPF4_IMG" < re.lsp > out2.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(SETQ AR (ARRAY 5 2 1))' re.lsp || { echo "PRINTA wrote no ARRAY call"; rc=1; }
grep -q '(R (5 2 1) 7 8 2.5 X (A B))' out2.txt || { echo "PRINTA's output did not rebuild the array:"; grep '(R \|---' out2.txt; rc=1; }
exit $rc
