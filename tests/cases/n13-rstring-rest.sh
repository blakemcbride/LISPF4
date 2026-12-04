# N13: RSTRING reads a datum to get a line into the buffer, rewinds it with
# (READPOS 1) and collects columns 1..N with READC -- and then returned with
# the read position at column N+1 of that line, so the top-level reader
# carried on from there.  Text past column N was evaluated as forms; a call
# on the same line as its own text, past column N, re-read its own call and
# looped forever; and on the error path the line was re-read with ( still
# primed as a letter, so (NLSETQ (RSTRING 'BAD)) left the session in a break
# even though M3 restores CHTAB.  RSTRING now moves past the end of the line
# on every exit, so the reader starts on a fresh one.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(NLSETQ (RSTRING (QUOTE BAD))) junk
(QUOTE AFTER-ERROR)
(SETQ S (RSTRING 10))
hello world this is text
(LIST (QUOTE LEN) (NCHARS S))
(SETQ S3 (RSTRING 5)) zzz
(LIST (QUOTE S3) (NCHARS S3))
(PLUS 400 13)
(EXIT)
EOF

#  The pre-fix interpreter loops printing on the S3 line; cap what is kept.
if command -v timeout > /dev/null 2>&1; then
	timeout 30 "$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 100000 > out.txt
else
	"$LISPF4" "$LISPF4_IMG" < drv.lsp 2>&1 | head -c 100000 > out.txt
fi

rc=0
n=`wc -c < out.txt`
[ "$n" -ge 100000 ] && { echo "RSTRING looped: output reached the cap"; exit 1; }
grep -q 'Unbound variable' out.txt && { echo "the rest of an RSTRING line was evaluated:"; grep -A1 'Unbound' out.txt | head -4; rc=1; }
grep -q '^_*AFTER-ERROR$' out.txt || { echo "after a failing RSTRING the session was not back at the top level"; grep 'AFTER-ERROR' out.txt; rc=1; }
grep -q '^_*(LEN 10)$' out.txt || { echo "RSTRING 10 did not return 10 characters at the top level"; grep 'LEN' out.txt; rc=1; }
grep -q '^_*(S3 5)$' out.txt || { echo "RSTRING on its own line did not return"; rc=1; }
grep -q '^_*413$' out.txt || { echo "session did not survive at the top level"; rc=1; }
grep -q 'Bye' out.txt || { echo "no clean exit"; rc=1; }
exit $rc
