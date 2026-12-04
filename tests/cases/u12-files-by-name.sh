# U2.12, U2.13, U2.17, U2.21, U2.22 (.blake/UnmatchedFunctionality.md):
#   - PRIN1, PRIN2, PRINT, TERPRI and SPACES take a file argument (T is the
#     terminal), and each output unit keeps its own unfinished line, so text
#     sent to T from inside a redirected section reaches the terminal;
#   - READ, RATOM and READC take a file argument;
#   - files can be used by name: INFILE, OUTFILE, INPUT, OUTPUT, CLOSEF,
#     CLOSEALL, OPENP, RENAMEFILE, DELFILE;
#   - PRETTYPRINT prettyprints with one argument, PP prints on the terminal;
#   - MAKEFILE takes a manual-style fileCOMS command list;
#   - DECLARE, DECLARE: and PRETTYCOMPRINT exist, so a file in the manual's
#     layout loads.

[ -x "$LISPF4" ] || { echo "interpreter $LISPF4 is not executable"; exit 1; }
printf '(A B)\nSECOND\n"third"\n' > in.dat

cat > drv.lsp <<'EOF'
(DE FOO1 (X) (CAR X))
(DE WR NIL (PROG (OLD) (SETQ OLD (OUTFILE "t.out")) (PRIN1 "partial ") (PRIN1 "to-terminal" T) (TERPRI T)
  (SPACES 3 T) (PRIN2 "q" T) (TERPRI T) (PRINT (QUOTE REST)) (PP FOO1) (PRINT (QUOTE (X "y")) "t.out")
  (OUTPUT OLD) (PRINT (QUOTE LATE) "t.out") (RETURN (LIST (QUOTE W) OLD (OUTPUT) (OPENP) (OPENP "t.out")))))
(WR)
(LIST (QUOTE C) (CLOSEF "t.out") (OPENP "t.out") (ERRORSET (QUOTE (PRINT (QUOTE X) "t.out")) NIL))
(DE RD NIL (PROG (OLD R) (SETQ OLD (INFILE "in.dat")) (SETQ R (LIST (READ) (INPUT)))
  (INPUT OLD) (RETURN (LIST (QUOTE R) OLD R (RATOM "in.dat") (READ "in.dat") (READ "in.dat") (CLOSEALL)))))
(RD)
(LIST (QUOTE N) (ERRORSET (QUOTE (INFILE "nosuch.dat")) NIL) (RENAMEFILE "t.out" "u.out") (OPENP))
(SETQ VV (QUOTE (A LIST)))
(PRETTYPRINT (QUOTE (FOO1 VV NOSUCHFN)))
(DE DF (X) (DECLARE (SPECVARS X)) (ADD1 X))
(DECLARE: DONTCOPY (SETQ DQ 1) DONTEVAL@LOAD (SETQ DQ 2) EVAL@LOAD (SETQ DR 3))
(LIST (QUOTE D) (DF 1) DQ DR)
(RPAQQ FOOFNS (FOO1))
(RPAQQ FIE 5)
(RPAQQ FOOCOMS ((FNS * FOOFNS) (VARS FIE) (PROP COLOR G1) (P (PRINT (QUOTE LOADED-P)))))
(PUTPROP (QUOTE G1) (QUOTE COLOR) (QUOTE RED))
(LIST (QUOTE M) (MAKEFILE (QUOTE FOO) "foo.out"))
(PROGN (SETQ FIE 0) (REMPROP (QUOTE G1) (QUOTE COLOR)) (PUTD (QUOTE FOO1) NIL) (QUOTE CLEARED))
(LOAD "il.file")
(LIST (QUOTE L) FIE (GETPROP (QUOTE G1) (QUOTE COLOR)) (FOO1 (QUOTE (Z))) GLV)
(LIST (QUOTE X) (DELFILE "in.dat") (DELFILE "in.dat"))
(EXIT)
EOF
cat > il.head <<'EOF'
(FILECREATED " 4-DEC-78 10:00:00" IL.FILE)
(PRETTYCOMPRINT FOOCOMS)
(DECLARE: DONTCOPY (ADDTOVAR GLV IL))
EOF

"$LISPF4" "$LISPF4_IMG" < drv.lsp > out1.txt 2>&1
# second run: the MAKEFILE output with an Interlisp-style head in front of it
rm -f u.out
printf '(A B)\nSECOND\n"third"\n' > in.dat
[ -f foo.out ] || { echo "MAKEFILE with a fileCOMS command list wrote nothing"; tail -20 out1.txt; exit 1; }
grep -v '^(FILEHEADER' foo.out > body.tmp
cat il.head body.tmp > il.file
"$LISPF4" "$LISPF4_IMG" < drv.lsp > out.txt 2>&1
st=$?
[ "$st" -ne 0 ] && { echo "exit status $st"; tail -8 out.txt; exit 1; }
tr '\n' ' ' < out.txt | tr -s ' ' > flat.txt
rc=0
grep -q '^_*to-terminal$' out.txt || { echo "(PRIN1 x T) did not reach the terminal as its own line"; rc=1; }
grep -q '^   "q"$' out.txt || { echo "(SPACES 3 T) (PRIN2 x T) did not reach the terminal"; rc=1; }
grep -q '(LAMBDA (X) (CAR X))' out.txt || { echo "PP did not print on the terminal"; rc=1; }
grep -q '(W T T ("t.out") "t.out")' flat.txt || { echo "OUTFILE/OUTPUT/OPENP values:"; grep '(W ' out.txt; rc=1; }
grep -q '(C "t.out" NIL NIL)' flat.txt || { echo "CLOSEF, or printing to a closed file:"; grep '(C ' out.txt; rc=1; }
grep -q '(R T ((A B) "in.dat") SECOND "third" STOP ("in.dat"))' flat.txt || { echo "INFILE/INPUT/READ with a file:"; grep '(R ' out.txt; rc=1; }
grep -q '(N NIL "u.out" NIL)' flat.txt || { echo "INFILE of a missing file / RENAMEFILE:"; grep '(N ' out.txt; rc=1; }
grep -q '(NOSUCHFN NOT PRINTABLE)' out.txt || { echo "PRETTYPRINT of an undefined name"; rc=1; }
grep -q '^_*(A LIST)$' out.txt || { echo "PRETTYPRINT of a variable did not print its value"; rc=1; }
grep -q '(D 2 1 3)' flat.txt || { echo "DECLARE / DECLARE: :"; grep '(D ' out.txt; rc=1; }
grep -q '(M FOO)' flat.txt || { echo "MAKEFILE with a fileCOMS command list:"; grep '(M ' out.txt; rc=1; }
grep -q 'il.file - LOADED' out.txt || { echo "a file in the manual's layout did not load"; rc=1; }
grep -q '(L 5 RED Z (IL))' flat.txt || { echo "the loaded file did not restore everything:"; grep '(L ' out.txt; rc=1; }
grep -q '(X "in.dat" NIL)' flat.txt || { echo "DELFILE:"; grep '(X ' out.txt; rc=1; }
[ -f in.dat ] && { echo "DELFILE left the file"; rc=1; }
# what went to the file, and only that
grep -q '^partial REST$' u.out || { echo "the file's own line was not kept whole across output to T:"; cat u.out; rc=1; }
grep -q '^(X "y")$' u.out || { echo "(PRINT x file) did not reach the file"; rc=1; }
grep -q '^LATE$' u.out || { echo "(PRINT x file) after OUTPUT was switched back did not reach the file"; rc=1; }
grep -q 'to-terminal\|"q"\|LAMBDA' u.out && { echo "output meant for the terminal went into the file:"; cat u.out; rc=1; }
[ $rc -ne 0 ] && tail -40 out.txt
exit $rc
