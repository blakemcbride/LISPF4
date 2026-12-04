# N23: FUNC1VARS's P command is bootstrap scaffolding -- it installs a
# minimal PUTD and points CURFILEFNS at CURFNS while basic.img is built,
# before DEBUG2 and MAKEF exist -- but it ran again on every (LOAD
# "func1.lisp") in a running image: PUTD reverted to the weak version (so
# UNBREAK restored a stale definition), CURFILEFNS was pointed at CURFNS
# while CURFILE said FUNC1, and CURFNS -- the CUR package's function list --
# was wiped.  The lines now run only when CURFILE is not defined yet.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cp "$ROOT/func1.lisp" . || exit 1
cat > drv.lsp <<'EOF'
(DEFINEQ (KEEPME (LAMBDA NIL 0)))
(LOAD "func1.lisp")
(LIST (QUOTE AFTER) CURFILE CURFILEFNS (AND (MEMB (QUOTE KEEPME) CURFNS) T))
(DEFINEQ (FOO (LAMBDA (X) 1)))
(BREAK FOO)
(DEFINEQ (FOO (LAMBDA (X) 2)))
(UNBREAK FOO)
(LIST (QUOTE FOO) (FOO 0))
(LIST (QUOTE IN) (AND (MEMB (QUOTE FOO) FUNC1FNS) T) (AND (MEMB (QUOTE FOO) CURFNS) T))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q 'func1.lisp - LOADED' out.txt || { echo "func1.lisp did not load"; rc=1; }
grep -q '(AFTER FUNC1 FUNC1FNS T)' out.txt || { echo "reloading FUNC1 repointed CURFILEFNS or wiped CURFNS:"; grep '(AFTER' out.txt; rc=1; }
grep -q '(FOO 2)' out.txt || { echo "after reloading FUNC1, UNBREAK restored a stale definition"; rc=1; }
grep -q '(IN T NIL)' out.txt || { echo "a later DEFINEQ was not filed under FUNC1"; rc=1; }
exit $rc
