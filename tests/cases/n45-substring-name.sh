# N45 (first item): a substring's own print name is empty -- its characters
# are in the string it is a substring of -- and MKCHA, which turns a file
# name into C characters for OPEN0 and XCALL, read the print name directly.
# So (OPEN0 (SUBSTRING "xsub45.txt" 2) ...) and XCALL 4 (rename) and 5
# (delete) refused a substring name.  MKCHA now decodes it through GETPN,
# as every string operation does.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rm -f sub45.txt sub45b.txt
cat > drv.lsp <<'EOF'
(SETQ F (SUBSTRING "xsub45.txt" 2))
(SETQ U (OPEN0 F NIL NIL))
(LIST (QUOTE U) (AND (NUMBERP U) T))
(OUTUNIT U)
(PRINT (QUOTE HELLO))
(OUTUNIT T)
(XCALL 2 U)
(LIST (QUOTE R) (XCALL 4 (LIST F (SUBSTRING "xsub45b.txt" 2))))
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(U T)' out.txt || { echo "OPEN0 refused a substring name"; rc=1; }
grep -q '(R "sub45b.txt")' out.txt || { echo "XCALL 4 refused a substring name"; rc=1; }
[ -f sub45b.txt ] && grep -q HELLO sub45b.txt || { echo "the file was not written and renamed"; rc=1; }
printf '(LIST (QUOTE D) (XCALL 5 (SUBSTRING "xsub45b.txt" 2)))\n(EXIT)\n' > drv2.lsp
"$LISPF4" "$LISPF4_IMG" < drv2.lsp > out2.txt 2>&1
grep -q '(D "sub45b.txt")' out2.txt || { echo "XCALL 5 refused a substring name"; rc=1; }
[ -f sub45b.txt ] && { echo "XCALL 5 did not delete the file"; rc=1; }
exit $rc
