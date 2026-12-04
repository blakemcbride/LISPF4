# N21: ITP-C split an infix expression with MATCH patterns whose left
# segment is minimal, so it split at the FIRST operator and grouped right
# to left: 10 - 3 - 2 was 9, 8 / 4 / 2 was 4, 2 * 3 / 6 was 0.  ^ could not
# work at all: the implicit-multiplication rule took (2 ^ 3) first, and the
# EXPT it would have emitted was defined nowhere.  And DO ... RET LIST
# returned its list reversed.  The additive and multiplicative levels now
# split at the last binary operator; a factor parser handles unary minus,
# right-associative ^ and juxtaposition; EXPT is in basic2; RET LIST is
# DREVERSEd.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LOAD "ifdo.lisp")
(LIST (QUOTE A1) (ITP 10 - 3 - 2) (ITP 8 / 4 / 2) (ITP 2 * 3 / 6) (ITP 1 - 2 - 3 + 4) (ITP 17 \ 5))
(LIST (QUOTE A2) (ITP 2 ^ 3) (ITP 2 ^ 3 ^ 2) (ITP - 2 ^ 2) (ITP 2 * - 3) (ITP 10 - - 3))
(PROGN (SETQ X 3) (LIST (QUOTE A3) (ITP 2 X ^ 2) (ITP (1 + 2) * 3) (ITP X ^ 2 + 1) (ITP 2 * (10 - 4) / 3)))
(LIST (QUOTE A4) (ITP 5 > 3) (ITP Y = 2 + 3) Y)
(LIST (QUOTE A5) (EXPT 2 10) (EXPT 3 0) (EXPT 2 -2) (EXPT 1.5 2))
(LIST (QUOTE A6) (DO FOR VAR I BEG 1 END 3 RET LIST DO I))
(EXIT)
EOF

cp "$ROOT/match.lisp" "$ROOT/ifdo.lisp" . || exit 1
"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'ifdo.lisp - LOADED' out.txt || { echo "ifdo.lisp did not load"; rc=1; }
for want in '(A1 5 1 1 0 2)' '(A2 8 512 -4 -6 13)' '(A3 18 9 10 4)' '(A4 T 5 5)' '(A5 1024 1 .25 2.25)' '(A6 (1 2 3))'; do
	grep -q -F "$want" out.txt || { echo "expected $want"; rc=1; }
done
[ $rc -ne 0 ] && grep '(A[0-9]\|^---\|EVAL -' out.txt
exit $rc
