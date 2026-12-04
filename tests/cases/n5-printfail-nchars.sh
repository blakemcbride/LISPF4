# N5: M2 made PRIN1 fail, when SYSFLAG 6 is off, rather than draw a
# truncation graphic (#nnn, ---, ...) -- the read-back rule for files.  Only
# PRIN0 turns that failure into an error.  NCHARS, PACK, UNPACK and CONCAT
# print too, through NCHARS_, and there the failure was left pending: each
# returned a wrong value ((0), (NIL), ""), the ERRORSET around it reported
# success, and the error fired at the next EVAL, blamed on SETQ.  These build
# text, not a file, so NCHARS_ now holds them to the display rule, as before
# M2, and puts SYSFLAG 6 back as it found it.
#
# Regression from M2 (commit 276f5c4): this fails against the ninth-pass
# build, not against the shipped one.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(PROGN (SETQ A (ARRAY 3 0 0)) (SYSFLAG 6 NIL) (QUOTE READY))
(PROGN (SETQ R1 (ERRORSET (QUOTE (NCHARS A)) T)) (QUOTE AFTER-NCHARS))
(PROGN (SETQ R2 (ERRORSET (QUOTE (UNPACK A)) T)) (QUOTE AFTER-UNPACK))
(PROGN (SETQ R3 (ERRORSET (QUOTE (CONCAT A)) T)) (QUOTE AFTER-CONCAT))
(PROGN (SETQ R4 (ERRORSET (QUOTE (PACK (LIST A))) T)) (QUOTE AFTER-PACK))
(PROGN (PRINTLEVEL 2) (SETQ R5 (NCHARS (QUOTE ((((A))))))) (PRINTLEVEL 1000) (QUOTE AFTER-DEEP))
(LIST (QUOTE FLAG6) (SYSFLAG 6 T))
(LIST R1 R2 R3 R4 R5)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -5 out.txt; exit 1; }
if grep -v -e '--- Reset' -e 'GBC' out.txt | grep -q -- '^[_:]*--- '; then
	echo "an error was raised (or deferred to the next form):"
	grep -v -e '--- Reset' -e 'GBC' out.txt | grep -A2 -- '^[_:]*--- ' | head -6
	exit 1
fi
for w in AFTER-NCHARS AFTER-UNPACK AFTER-CONCAT AFTER-PACK AFTER-DEEP; do
	grep -q "^_*$w\$" out.txt || { echo "$w missing"; exit 1; }
done
grep -q '(FLAG6 NIL)' out.txt || { echo "SYSFLAG 6 was not left as the user set it"; exit 1; }
grep -Eq '^_*\(\([45]\) \(\(#( [0-9]){3,4}\)\) \("#[0-9]{3,4}"\) \(#[0-9]{3,4}\) 7\)$' out.txt || {
	echo "wrong values:"
	grep '^_*((' out.txt
	exit 1
}
exit 0
