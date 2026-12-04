# P28 (found while fixing P25): PRIN1 sets the left margin for a sublist to
# "one past the open parenthesis, but at most MARG - 3".  With a right margin
# of 3 or less -- (IOTAB 8 1) is legal -- that is zero or negative, and the
# next line started at PRBUFF(-2), inside RDBUFF.  It is clamped to 1, as
# E14 clamped the PROG-label outdent.  Before the fix this shows only under
# UBSan ("index -3 out of bounds"): the stray write lands in the input buffer.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

for m in 1 2 3 4 5; do
	cat > in.lsp <<EOF2
(PROGN (IOTAB 8 $m) (PRINT '(A (B C) "str" 1.5 (QUOTE Z) (X . Y))) (PRIN0 '(PROG (X) L1 (FOO (A B) (QUOTE C)) (RETURN X)) T T) (TERPRI) (PRINT (CONCAT '(A B) 12)) (IOTAB 8 78))
(LIST 'AFTER (PLUS 400 21))
(EXIT)
EOF2
	if command -v timeout > /dev/null 2>&1; then
		timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	else
		"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
	fi
	st=$?
	[ "$st" -ne 0 ] && { echo "right margin $m: exit status $st"; tail -4 out.txt; exit 1; }
	grep -q 'runtime error\|AddressSanitizer' out.txt && { echo "right margin $m: sanitizer report"; grep -m1 'runtime error\|SUMMARY' out.txt; exit 1; }
	grep -q '(AFTER 421)' out.txt || { echo "right margin $m: the form after it was not read correctly"; tail -4 out.txt; exit 1; }
done
exit 0
