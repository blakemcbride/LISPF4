# P19: SHIFT collects a token in ABUFF, 160 characters, with no bound on the
# store.  That was safe while a token ended at the edge of the card.  K1 made
# a cut card continue the token, N41 made a % at a line end continue it, and a
# string is flushed to PNAME only at a line end -- so 161 characters of either
# on one line overran ABUFF into RDBUFF, PRBUFF, BUFF, the message table and
# the PNAME pointer.  A 300-character string came back mangled, a 700-character
# one overwrote the messages, a 3000-character atom was a SIGSEGV.  A full
# buffer is now moved to PNAME: appended to the string being read, or, for any
# other token, made the start of a string that RATOM returns (as PACK does for
# a name too long to be an atom).

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

rep() { awk -v s="$1" -v n="$2" 'BEGIN { for (i = 0; i < n; i++) printf "%s", s }'; }

{
	echo "(SETQ S \"`rep xy 150`\")"
	echo "(LIST 'S300 (NCHARS S) (STREQUAL S (CONCAT \"`rep xy 50`\" \"`rep xy 50`\" \"`rep xy 50`\")))"
	echo "(SETQ B (QUOTE `rep D 160`))"
	echo "(LIST 'A160 (LITATOM B) (NCHARS B))"
	echo "(SETQ A (QUOTE `rep d 161`))"
	echo "(LIST 'A161 (LITATOM A) (NCHARS A) (EQ (NTHCHAR A 161) 'D))"
	echo "(LIST 'A3000 (NCHARS (QUOTE `rep D 3000`)))"
	echo "(SETQ L \"`rep abcdefg 100`\")"
	echo "(LIST 'S700 (NCHARS L) (EQ (NTHCHAR L 700) 'g))"
	#  a token continued over line ends with %, 70 + 70 + 70 = 210 characters
	echo "(SETQ C (QUOTE `rep E 70`%"
	echo "`rep F 70`%"
	echo "`rep G 70`))"
	echo "(LIST 'C210 (NCHARS C) (EQ (NTHCHAR C 210) 'G))"
	echo "(SETQ N `rep 1 200`)"
	echo "(LIST 'NUM (FLOATP N))"
	echo "(LIST 'AFTER (QUOTE SHORT) (NCHARS \"abc\") (PLUS 400 21))"
	echo "(EXIT)"
} > in.lsp

if command -v timeout > /dev/null 2>&1; then
	timeout 60 "$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
else
	"$LISPF4" "$LISPF4_IMG" < in.lsp > out.txt 2>&1
fi
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
for want in '(S300 300 T)' '(A160 T 160)' '(A161 NIL 161 T)' '(A3000 3000)' \
            '(S700 700 T)' '(C210 210 T)' '(NUM ' '(AFTER SHORT 3 421)'; do
	grep -qF "$want" out.txt || { echo "missing: $want"; grep -E '^_*\((S300|A160|A161|A3000|S700|C210|NUM|AFTER)' out.txt; exit 1; }
done
#  the message table sits behind the buffers; the exit banner comes from it
grep -q 'Exit from Lisp F4' out.txt || { echo "exit banner damaged"; tail -5 out.txt; exit 1; }
grep -q 'BROKEN' out.txt && { echo "a break occurred"; grep -B3 BROKEN out.txt | head; exit 1; }
exit 0
