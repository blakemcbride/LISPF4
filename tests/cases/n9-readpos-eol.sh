# N9: K1 made SHIFT deliver a line's end-of-line once and record that it had
# (RD_EOLSENT), reading the next card only when a character is next asked
# for.  READPOS (IOTAB 2) moves the read position back into a line whose end
# has already been delivered, and did not clear the flag -- so when the
# scanner reached the end of the rewound line again it went straight on to
# the next card with no separator, and the last token of one line and the
# first of the next were read as one atom.  READPOS now clears it.
#
# Regression from K1 (commit 08a3c1b): this fails against the ninth-pass
# build, not against the shipped one.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(PROGN (READ) (READPOS 1) (READC) (QUOTE X))
abcdef
GHI
(PLUS 400 9)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -5 out.txt; exit 1; }
grep -q 'BCDEFGHI' out.txt && { echo "two tokens on two lines were read as one atom (BCDEFGHI)"; exit 1; }
grep -q 'EVAL - BCDEF *$' out.txt || { echo "the rest of the rewound line was not read as BCDEF"; grep 'EVAL -' out.txt; exit 1; }
grep -q 'EVAL - GHI *$' out.txt || { echo "the next line was not read as GHI"; grep 'EVAL -' out.txt; exit 1; }
grep -q '409' out.txt || { echo "session did not survive"; exit 1; }
exit 0
