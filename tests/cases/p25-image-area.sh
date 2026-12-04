# P25: I6 made ROLLIN validate the atom and cell tables of an image.  The
# 82-word register area in front of them -- the registers, the system atoms,
# the units, margins and flags -- and the saved NUMADD in the header were still
# used as read, so one damaged byte there was a wild read or a hang: T out of
# range sent the collector past the atom table, IOBUFF or a margin sent the
# printer past its buffer, a negative header word overflowed the size tests.
# Each of these now ends with "not an image" or "Image file is corrupt" and a
# non-zero exit, promptly and without a signal.
#
# Offsets assume the layout this build writes: a 15-word header, 400 words
# of messages, then the register area at byte 1660.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }
command -v dd > /dev/null 2>&1 || exit 0

printf '(PLUS 400 21)\n(EXIT)\n' > in.lsp
#  the untouched image must load
cp "$LISPF4_IMG" m.img
"$LISPF4" m.img < in.lsp > out.txt 2>&1 || { echo "the unmodified image did not load"; exit 1; }
grep -q '421' out.txt || { echo "the unmodified image did not run"; exit 1; }

#  offset:octal-byte   what it is
for mut in 39:200 47:200 55:177 \
           1708:377 1793:377 1731:377 \
           1893:377 1897:377 1919:177 \
           1933:377 1945:377 1947:377 1951:377 1987:377; do
	off=${mut%%:*}
	val=${mut##*:}
	cp "$LISPF4_IMG" m.img
	printf "\\$val" | dd of=m.img bs=1 seek=$off conv=notrunc 2> /dev/null
	if command -v timeout > /dev/null 2>&1; then
		timeout 20 "$LISPF4" m.img < in.lsp > out.txt 2>&1
	else
		"$LISPF4" m.img < in.lsp > out.txt 2>&1
	fi
	st=$?
	[ "$st" -ge 124 ] && { echo "byte $off = \\$val: hung or killed (exit status $st)"; exit 1; }
	[ "$st" -eq 0 ] && grep -q '421' out.txt && continue	# a harmless byte
	[ "$st" -eq 0 ] && { echo "byte $off = \\$val: exit 0 without running"; tail -3 out.txt; exit 1; }
	grep -q 'runtime error\|AddressSanitizer' out.txt && { echo "byte $off = \\$val: sanitizer report"; grep -m1 'runtime error\|SUMMARY' out.txt; exit 1; }
done
exit 0
