# P18, the Lisp-layer items:
#  - MAKEFILE wrote a function that has no definition as "(NAME NIL)" and
#    said COMPLETE.; loading the file then defined NAME as NIL.  It is left
#    out, with a warning, as an unbound variable already was (N43).
#  - HFIX on a history entry that is an atom printed "NOT EDITABLE" and then
#    appended NIL to the history.
#  - NOT was not defined.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > in.lsp <<'EOF2'
(CURFILE MK)
(SETQ MKCOMS (QUOTE C))
(DE MKF (X) X)
(DE MKG (Y) (NOT Y))
(SETQQ MKFNS (MKF NOSUCHFN MKG))
(SETQQ MKVARS NIL)
(MAKEFILE (QUOTE MK) "mk.lisp" T)
(LIST (QUOTE NOT) (NOT NIL) (NOT 5) (MKG NIL))
(EXIT)
EOF2
"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1 || { echo "MAKEFILE session failed"; tail -5 out.txt; exit 1; }
grep -q 'NOSUCHFN IS UNDEFINED - NOT WRITTEN' out.txt || { echo "no warning for the undefined function"; tail -6 out.txt; exit 1; }
grep -q 'MAKEFILE MK COMPLETE' out.txt || { echo "MAKEFILE did not complete"; tail -6 out.txt; exit 1; }
grep -q '^(NOSUCHFN' mk.lisp && { echo "mk.lisp defines NOSUCHFN:"; grep -A1 '^(NOSUCHFN' mk.lisp; exit 1; }
grep -q '^(MKF' mk.lisp && grep -q '^(MKG' mk.lisp || { echo "mk.lisp lost a real function"; exit 1; }
grep -q '(NOT T NIL T)' out.txt || { echo "NOT is wrong or undefined"; grep 'NOT' out.txt | tail -3; exit 1; }

cat > in.lsp <<'EOF2'
(HIST ON)
T
(SETQ H1 (LENGTH (CAR *HLIST)))
(HFIX 1)
(LIST (QUOTE GREW) (DIFFERENCE (LENGTH (CAR *HLIST)) H1) (MEMB NIL (CAR *HLIST)))
(EXIT)
EOF2
"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1 || { echo "history session failed"; tail -5 out.txt; exit 1; }
grep -q 'NOT EDITABLE' out.txt || { echo "HFIX on an atom entry did not say NOT EDITABLE"; tail -6 out.txt; exit 1; }
grep -q '(GREW [0-9]* NIL)' out.txt || { echo "HFIX put NIL into the history:"; grep 'GREW' out.txt; exit 1; }
exit 0
