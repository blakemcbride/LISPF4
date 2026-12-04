# N30: CHTAB read the first byte at the atom's own PNP.  For a substring
# that is the first character of the whole string, not of the window --
# (CHTAB (SUBSTRING "a(c" 2 2)) answered 10, not 2, and setting a type
# through a substring changed the wrong character -- and for an empty
# string or an array it was a neighbouring byte.  STRALLOC decoded the
# window correctly but filled from the byte at JB even when the fill string
# was empty (or an array), so (STRALLOC 3 "") gave whatever followed.  Both
# now decode with GETPN and refuse what has no first character.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(LIST (QUOTE A) (CHTAB (SUBSTRING "a(c" 2 2)) (CHTAB (QUOTE %()) (CHTAB "x") (CHTAB (QUOTE ABC)))
(LIST (QUOTE B) (STRALLOC 3 (SUBSTRING "xyz" 2 3)) (STRALLOC 0 "") (STRALLOC 2 (QUOTE QQ)))
(LIST (QUOTE C) (ERRORSET (QUOTE (CHTAB "")) NIL) (ERRORSET (QUOTE (STRALLOC 3 "")) NIL) (ERRORSET (QUOTE (STRALLOC 3 (SUBSTRING "abc" 4 3))) NIL))
(SETQ AR (ARRAY 3 0 0))
(LIST (QUOTE D) (ERRORSET (QUOTE (CHTAB AR)) NIL) (ERRORSET (QUOTE (STRALLOC 2 AR)) NIL))
(SETQ OLD (CHTAB (SUBSTRING "a*c" 2 2) 8))
(LIST (QUOTE E) OLD (CHTAB (QUOTE *)))
(CHTAB (QUOTE *) OLD)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
grep -q '(A 2 2 10 10)' out.txt || { echo "CHTAB of a substring read the wrong character:"; grep '(A ' out.txt; rc=1; }
grep -q '(B "yyy" "" "QQ")' out.txt || { echo "STRALLOC's ordinary results changed:"; grep '(B ' out.txt; rc=1; }
grep -q '(C NIL NIL NIL)' out.txt || { echo "an empty string was not refused:"; grep '(C ' out.txt; rc=1; }
grep -q '(D NIL NIL)' out.txt || { echo "an array was not refused:"; grep '(D ' out.txt; rc=1; }
grep -q '(E 10 8)' out.txt || { echo "setting a type through a substring changed the wrong character:"; grep '(E ' out.txt; rc=1; }
exit $rc
