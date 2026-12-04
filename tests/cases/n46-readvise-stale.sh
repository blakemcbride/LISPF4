# N46: ADVISED holds (original . advice-list); UNADVISE (and UNTRACE) sets
# the CAR to NIL and keeps the list for READVISE.  ADVISE1 appended new
# advice to that stale list, so after UNTRACE + TRACE, or UNADVISE + a new
# ADVISE, the next UNADVISE + READVISE replayed the old advice as well: a
# trace printed twice, a replaced piece of advice came back.  The first
# ADVISE1 on a function that is not advised now starts a fresh list.  Two
# pieces of advice given while advised still both survive a round trip.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }

cat > drv.lsp <<'EOF'
(DEFINEQ (F1 (LAMBDA (X) X)))
(TRACE F1)
(UNTRACE F1)
(TRACE F1)
(UNADVISE F1)
(READVISE F1)
(F1 3)
(LIST (QUOTE N) (LENGTH (CDR (GETPROP (QUOTE F1) (QUOTE ADVISED)))))
(DEFINEQ (G1 (LAMBDA (X) X)))
(ADVISE G1 (PRINT (QUOTE ADV-A)))
(UNADVISE G1)
(ADVISE G1 (PRINT (QUOTE ADV-B)))
(UNADVISE G1)
(READVISE G1)
(G1 4)
(DEFINEQ (H1 (LAMBDA (X) X)))
(ADVISE H1 (PRINT (QUOTE ADV-C)))
(ADVISE H1 (PRINT (QUOTE ADV-D)))
(UNADVISE H1)
(READVISE H1)
(H1 5)
(EXIT)
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
rc=0
[ "$st" -ne 0 ] && { echo "exit status $st"; rc=1; }
[ "$(grep -c -- '--] F1 (3)' out.txt)" -eq 1 ] || { echo "F1 was traced more than once on entry"; rc=1; }
[ "$(grep -c -- '\[-- F1 3' out.txt)" -eq 1 ] || { echo "F1 was traced more than once on exit"; rc=1; }
grep -q '(N 3)' out.txt || { echo "the advice list kept stale entries:"; grep '(N ' out.txt; rc=1; }
grep -q 'ADV-A' out.txt && { echo "READVISE replayed replaced advice"; rc=1; }
grep -q 'ADV-B' out.txt || { echo "READVISE lost the current advice"; rc=1; }
grep -q 'ADV-C' out.txt && grep -q 'ADV-D' out.txt || { echo "two pieces of advice did not both survive"; rc=1; }
exit $rc
