(FILEHEADER EDIT)
(PRINT 'EDIT-PACKAGE)
(PRINT '(VERSION 4))
(DEFINEQ
(EDFIND1ST
  [LAMBDA (A S TRC)
          (PROG (TEMP)
                (COND ((SETQ TEMP
                             (EDFIND1ST2 A
                               (COND ((EDMATCH A (CAR S)) (CDR S))
                                     (S))
                               TRC))
                        (RETURN TEMP)))
           LOOP (SETQ S (CAR TRC))
                (SETQ TRC (CDR TRC))
                (COND ((NULL TRC) (RETURN))
                      ((SETQ TEMP
                             (EDFIND1ST2 A
                               (CDR (MEMB S (CAR TRC)))
                               TRC))
                        (RETURN TEMP))
                      ((GO LOOP])
  
(EDFIND1ST2
  [LAMBDA (A S TRC)
          (PROG (RES)
           LOOP (COND ((NLISTP S) (RETURN))
                      ((EDMATCH A (CAR S))
                        (RETURN (COND ((LISTP (CAR S)) (CONS (CAR S) TRC))
                                      ((EQ S (CAR TRC)) TRC)
                                      ((AND (CDR TRC)
                                            (NEQ (CAR TRC) (CADR TRC))
                                            (TAILP (CAR TRC) (CADR TRC)))
                                        (CONS S (CDR TRC)))
                                      (T (CONS S TRC)))))
                      ((SETQ RES
                             (EDFIND1ST2 A
                               (CAR S)
                               (CONS (CAR S) TRC)))
                        (RETURN RES))
                      ((SETQ S (CDR S)) (GO LOOP])
  
(EDITF
  (NLAMBDA (FN . L)
           (PROG ((ESF (GETPROP FN 'EDIT-SAVE))
                   (VF (VIRGINFN FN))
                   (EDENV (BINDENV FN))
                   RESULT EXIT-TYPE FN-COPY)
                 (AND (NULL ESF)
                      (LISTP VF)
                      (MEMB (CAR VF) '(SUBR FSUBR))
                      (PROGN (PRINT "NOT EDITABLE") (RETURN FN)))
                 (SETQ FN-COPY (COPY (OR ESF VF)))
                 (SETQ RESULT (EDITS-INT (OR ESF VF) FN-COPY L))
                 (SELECTQ EXIT-TYPE
                   (OK (REMPROP FN 'EDIT-SAVE) (PUTD FN RESULT))
                   (SAVE (PUTPROP FN 'EDIT-SAVE RESULT)
                         (OR ESF (PUTD FN FN-COPY)))
                   [STOP (COND (ESF (PUTPROP FN 'EDIT-SAVE RESULT))
                               (T (PUTD FN RESULT]
                   NIL)
                 (RETURN FN))))
  
(EDMATCH
  (LAMBDA (P X)
          (COND ((EQ P '&) T)
                ((NLISTP P)
                  (OR (EQUAL P X)
                      (AND (LITATOM P)
                           (ATOM X)
                           (EQ (NTHCHAR P -1) '$)
                           (OR (EQ P '$) (STRPOS (SUBSTRING P 1 -2) X 1 NIL T))
                           T)))
                ((EQ (CAR P) '--)
                  (OR (NULL (CDR P))
                      (EDMATCH (CDR P) X)
                      (AND (LISTP X) (EDMATCH P (CDR X)))))
                ((NLISTP X) NIL)
                (T (AND (EDMATCH (CAR P) (CAR X))
                        (EDMATCH (CDR P) (CDR X)))))))
  
(EDITP
  (NLAMBDA (A . L)
           (PROG ((PL (GETPROPLIST A)) (EDENV (BINDENV A)) EXIT-TYPE VAL)
                 (SETQ VAL (EDITS-INT PL (COPY PL) L))
                 (SELECTQ EXIT-TYPE
                   ((OK SAVE STOP) (SETPROPLIST A VAL) (RETURN A))
                   NIL)
                 (RETURN VAL))))
  
(EDITPR
  [LAMBDA (X PP DEPTH EPRS)
          (SETQ EPRS (PRINTLEVEL-PUSH DEPTH))
          (COND ((TAILP CL (CADR CTLS))
                  (PRIN1 "--- ")
                  [MAPC X
                        '(LAMBDA
                           (Y)
                           (COND (PP (PRIN0 Y T 0)
                                     (TERPRI)
                                     (SPACES 4))
                                 (T (PRIN2 Y) (SPACES 1]
                  (PRINTL '%)))
                (T (COND (PP (PRIN0 X T 0) (TERPRI))
                         (T (PRINT X)))))
          (RESET-DRAIN EPRS])
  
(EDITS
  (LAMBDA (S EDCOM)
          (PROG (EXIT-TYPE (EDENV (BINDENV S)))
                (RETURN (EDITS-INT S (COPY S) EDCOM)))))

(EDITS-INT
  (LAMBDA (S S-OLD EDCOM)
          (PROG (CL CTLS TEMP X A B L EDBATCH EDRN EDMARKS EDUNFIND EDLASTP EDTRY EDUNDOL
                    (EDSNAP (COPY S)))
                (AND (NLISTP S)
                     (PRINT "NOT EDITABLE")
                     (SETQ EXIT-TYPE 'CANT-EDIT)
                     (RETURN NIL))
                [AND EDCOM (SETQ EDBATCH T) (SETQ EDCOM (APPEND (COPY EDCOM) '(OK]
           START
           B    (SETQ CL S)
                (SETQ CTLS (LIST CL))
           NEXT (COND ((NULL (EQUAL S EDSNAP))
                        (SETQ EDUNDOL (CONS EDSNAP EDUNDOL))
                        (SETQ EDSNAP (COPY S))))
                (SETQ L (COM-READ EDCOM *))
                (COND ((ATOM L) (GO ATOML)))
                (SETQ X (CAR L))
                (SETQ L (CDR L))
                [COND ((NUMBERP X) (GO NUMCARX))
                      ((GETPROP X 'DEEDITL)
                        (SETQ EDCOM
                              (APPEND
                                (APPLY (GETPROP X 'DEEDITL) (LIST L))
                                EDCOM))
                        (GO NEXT))
                      (T (SELECTQ X
                           (R (SETQ EDRN 0)
                              (EDSUBST (CADR L) (CAR L) CL)
                              (AND (ZEROP EDRN) (EDMSG "NOT FOUND")))
                           [S (COND ((AND L (LITATOM (CAR L)))
                                      (SETQ EDCOM
                                            (CONS
                                              '(MARK LISPF4-S)
                                              (APPEND
                                                (EDLOC (CDR L))
                                                (CONS
                                                  (LIST 'LISPF4-SV (CAR L))
                                                  (CONS '(\ LISPF4-S) EDCOM))))))
                                    (T (GO ILLG]
                           (LISPF4-SV
                             (EVSTK (LIST 'SETQ (CAR L)
                                          (LIST 'QUOTE
                                                (COND ((EDTAILP) (CAR CL))
                                                      (T CL))))
                                    EDENV))
                           (N (NCONC CL L))
                           [US (COND ((SETQ TEMP
                                            (COPY
                                              (GETPROP
                                                (CAR L)
                                                'EDITVALUE)))
                                       (SETQ EDCOM
                                             (APPEND
                                               (SUBST TEMP
                                                 (CAR L)
                                                 (CDR L))
                                               EDCOM)))
                                     (T (GO ILLG]
                           (MARK (PUTPROP (CAR L) 'EDITCHAIN CTLS))
                           (LISPF4-XD
                             (AND (EDTAILP)
                                  (LISTP (CAR CL))
                                  (SETQ EDCOM (CONS 1 EDCOM))))
                           (E (SETQ TEMP (EVSTK (CAR L) EDENV))
                              (AND (CADR L) (PRINT TEMP)))
                           [LISPF4-XS
                             (SETQ TEMP (GETPROP (CAR L) 'EDITCHAIN))
                             (COND ((NULL (TAILP TEMP CTLS))
                                     (SETQ CTLS TEMP)
                                     (SETQ CL (CAR TEMP))
                                     (EDMSG "NOT FOUND")))
                             (PUTPROP (CAR L) 'EDITVALUE
                               (COND ((EDTAILP) (CAR CL)) (T CL]
                           [\ (COND ((AND (LITATOM (CAR L))
                                          (SETQ TEMP
                                            (GETPROP
                                              (CAR L)
                                              'EDITCHAIN)))
                                      (SETQ EDUNFIND CTLS)
                                      (SETQ CL (CAR TEMP))
                                      (SETQ CTLS TEMP))
                                    (T (GO ILLG]
                           [: (SETQ EDCOM
                                    (CONS 'UP
                                          (CONS (CONS 1 L) EDCOM]
                           [MBD (OR (EDFIND1ST2 '* L NIL)
                                    (SETQ L (LIST (APPEND L '(*)))))
                                (SETQ EDCOM
                                      (CONS (CONS ':
                                              (SUBST
                                                (COND ((EDTAILP) (CAR CL))
                                                      (T CL))
                                                '* L))
                                            (CONS 1 EDCOM]
                           (XTR (SETQ EDCOM
                                      (APPEND
                                        [CONS
                                          '(MARK LISPF4-XTR)
                                          (APPEND (EDLOC L)
                                            '((LISPF4-XS LISPF4-XTR)
                                                (\ LISPF4-XTR)
                                                (US LISPF4-XTR
                                                    (: LISPF4-XTR))
                                                (LISPF4-XD]
                                        EDCOM)))
                           (B (SETQ EDCOM
                                    (APPEND
                                      (LIST 'UP (CONS -1 L))
                                      EDCOM)))
                           (A (SETQ EDCOM
                                    (APPEND
                                      (LIST 'UP (CONS 'LISPF4-A L))
                                      EDCOM)))
                           (LISPF4-A (RPLACD CL (NCONC L (CDR CL))))
                           [ESET (COND (L (COND
                                            ((LITATOM (CAR L))
                                              (COND
                                                [(CADR L)
                                                  (PUTPROP
                                                    (CAR L)
                                                    'DEEDITA
                                                    (LIST 'QUOTE
                                                      (CDR L]
                                                (T (REMPROP
                                                     (CAR L)
                                                     'DEEDITA]
                           (BF (SETQ EDCOM (CONS 'BF (CONS (CAR L) EDCOM))))
                           (F (COND ((NUMBERP (CADR L))
                                      (RPTQ (CADR L)
                                            (SETQ EDCOM (CONS 'F (CONS (CAR L) EDCOM)))))
                                    ((CADR L)
                                      (OR (AND (EQ (CADR L) T) (EDMATCH (CAR L) CL))
                                          (SETQ EDCOM (CONS 'F (CONS (CAR L) EDCOM)))))
                                    (T (SETQ A
                                             (EDMEMB (CAR L)
                                                     (COND ((EDTAILP) (CDR CL)) (T CL))))
                                       (OR A (EDMSG "NOT FOUND"))
                                       (SETQ EDUNFIND CTLS)
                                       (COND ((NEQ A CL)
                                               (SETQ CTLS
                                                     (CONS A
                                                           (COND ((EDTAILP) (CDR CTLS))
                                                                 (T CTLS))))
                                               (SETQ CL A))))))
                           ((NX BK)
                             (OR (NUMBERP (CAR L)) (GO ILLG))
                             (RPTQ (CAR L) (SETQ EDCOM (CONS X EDCOM))))
                           ((LC LCL) (SETQ EDCOM (APPEND (EDLOC L) EDCOM)))
                           (INSERT
                             (OR (SETQ TEMP (EDSPLIT L '(BEFORE AFTER FOR))) (GO ILLG))
                             (EDAT (CDDR TEMP)
                                   (LIST (CONS (SELECTQ (CADR TEMP)
                                                 (BEFORE 'B)
                                                 (AFTER 'A)
                                                 ':)
                                               (CAR TEMP)))))
                           ((REPLACE CHANGE)
                             (OR (SETQ TEMP (EDSPLIT L '(WITH TO))) (GO ILLG))
                             (EDAT (CAR TEMP) (LIST (CONS ': (CDDR TEMP)))))
                           (DELETE (COND (L (EDAT L '((:)))) (T (SETQ EDCOM (CONS '(:) EDCOM)))))
                           (MOVE
                             (OR (SETQ TEMP (EDSPLIT L '(TO))) (GO ILLG))
                             (SETQ EDCOM
                                   (CONS '(MARK LISPF4-AT)
                                         (APPEND
                                           (EDLOC (CAR TEMP))
                                           '((LISPF4-V LISPF4-MV) (:) (\ LISPF4-AT))
                                           (EDLOC (CDDDR TEMP))
                                           (LIST (LIST 'US
                                                       'LISPF4-MV
                                                       (LIST (SELECTQ (CADDR TEMP)
                                                               (BEFORE 'B)
                                                               (AFTER 'A)
                                                               ':)
                                                             'LISPF4-MV))
                                                 '(\ LISPF4-AT))
                                           EDCOM))))
                           (EXTRACT
                             (OR (SETQ TEMP (EDSPLIT L '(FROM))) (GO ILLG))
                             (EDAT (CDDR TEMP) (LIST (CONS 'XTR (CAR TEMP)))))
                           (EMBED
                             (OR (SETQ TEMP (EDSPLIT L '(IN))) (GO ILLG))
                             (EDAT (CAR TEMP) (LIST (CONS 'MBD (CDDR TEMP)))))
                           (LISPF4-V
                             (PUTPROP (CAR L) 'EDITVALUE
                               (COND ((EDTAILP) (CAR CL)) (T CL))))
                           (I (SETQ EDCOM
                                    (CONS (COND ((CDR L)
                                                  (CONS (CAR L)
                                                        (MAPCAR (CDR L)
                                                                (FUNCTION
                                                                  (LAMBDA (E)
                                                                          (EVSTK E EDENV))))))
                                                (T (CAR L)))
                                          EDCOM)))
                           (COMS (SETQ EDCOM
                                       (APPEND (MAPCAR L
                                                       (FUNCTION
                                                         (LAMBDA (E) (EVSTK E EDENV))))
                                               EDCOM)))
                           (COMSQ (SETQ EDCOM (APPEND L EDCOM)))
                           (LP (SETQ EDTRY
                                     (CONS (LIST 'LP EDCOM (CONS CL (CDR CTLS)) 0) EDTRY))
                               (SETQ EDCOM (APPEND L (LIST (CONS 'LISPF4-LP L)))))
                           (LISPF4-LP
                             (SETQ TEMP (CAR EDTRY))
                             (RPLACA (CDDR TEMP) (CONS CL (CDR CTLS)))
                             (RPLACA (CDDDR TEMP) (ADD1 (CAR (CDDDR TEMP))))
                             (COND ((GREATERP (CAR (CDDDR TEMP)) 29)
                                     (SETQ EDTRY (CDR EDTRY))
                                     (SETQ EDCOM (CADR TEMP))
                                     (PRINTL "MAXLOOP EXCEEDED"))
                                   (T (SETQ EDCOM (APPEND L (LIST (CONS 'LISPF4-LP L)))))))
                           (ORR (OR L (GO ILLG))
                                (SETQ EDTRY
                                      (CONS (LIST 'ORR EDCOM (CONS CL (CDR CTLS)) (CDR L))
                                            EDTRY))
                                (SETQ EDCOM (APPEND (CAR L) (CONS '(LISPF4-TRX) EDCOM))))
                           (LISPF4-TRX (SETQ EDTRY (CDR EDTRY)))
                           (IF (SETQ TEMP (ERRORSET '(EVSTK (CAR L) EDENV) NIL))
                               (COND ((AND TEMP (CAR TEMP))
                                       (SETQ EDCOM (APPEND (CADR L) EDCOM)))
                                     ((CDDR L) (SETQ EDCOM (APPEND (CADDR L) EDCOM)))
                                     (T (EDMSG "IF FAILED"))))
                           (M (COND ((LITATOM (CAR L))
                                      (PUTPROP (CAR L) 'DEEDITA (KWOTE (CDR L))))
                                    (T (PUTPROP (CAAR L) 'DEEDITL
                                         (LIST 'LAMBDA
                                               '(EDL)
                                               (COND ((NULL (CADR L)) (KWOTE (CDDR L)))
                                                     ((LISTP (CADR L))
                                                       (LIST 'SUBPAIR
                                                             (KWOTE (CADR L))
                                                             'EDL
                                                             (KWOTE (CDDR L))))
                                                     (T (LIST 'SUBST
                                                              'EDL
                                                              (KWOTE (CADR L))
                                                              (KWOTE (CDDR L))))))))))
                           (NTH (OR (NUMBERP (SETQ A (CAR L))) (GO ILLG))
                                (AND (LESSP A 0) (SETQ A (PLUS (LENGTH CL) 1 A)))
                                (OR (AND (GREATERP A 0) (LISTP (SETQ A (NTH CL A))))
                                    (GO EMPTY))
                                (COND ((NEQ A CL)
                                        (SETQ CTLS
                                              (CONS A
                                                    (COND ((EDTAILP) (CDR CTLS))
                                                          (T CTLS))))
                                        (SETQ CL A))))
                           (SW (OR (AND (NUMBERP (CAR L))
                                        (NUMBERP (CADR L))
                                        (GREATERP (CAR L) 0)
                                        (GREATERP (CADR L) 0))
                                   (GO ILLG))
                               (SETQ A (NTH CL (CAR L)))
                               (SETQ B (NTH CL (CADR L)))
                               (OR (AND (LISTP A) (LISTP B)) (GO EMPTY))
                               (SETQ TEMP (CAR A))
                               (RPLACA A (CAR B))
                               (RPLACA B TEMP))
                           (P (OR (AND (NUMBERP (CAR L)) (GEQ (CAR L) 0)) (GO ILLG))
                              (COND ((ZEROP (CAR L)) (EDITPR CL NIL (OR (CADR L) 2)))
                                    (T (OR (LISTP (SETQ A (NTH CL (CAR L)))) (GO EMPTY))
                                       (SETQ TEMP (PRINTLEVEL-PUSH (OR (CADR L) 2)))
                                       (PRINT (CAR A))
                                       (RESET-DRAIN TEMP))))
                           (_ (OR (SETQ TEMP (EDUP (CAR L) (CDR CTLS)))
                                  (EDMSG "NOT FOUND"))
                              (SETQ EDUNFIND CTLS)
                              (SETQ CTLS TEMP)
                              (SETQ CL (CAR TEMP)))
                           (GO CONT]
                (GO NEXT)
           CONT (AND (NUMBERP (CAR L))
                     (LESSP (CAR L) 0)
                     (SETQ L (CONS (PLUS (LENGTH CL) 1 (CAR L)) (CDR L))))
                (AND (EQ X 'BI)
                     (NUMBERP (CADR L))
                     (LESSP (CADR L) 0)
                     (SETQ L (LIST (CAR L) (PLUS (LENGTH CL) 1 (CADR L)))))
                (COND ((OR (NULL (NUMBERP (CAR L)))
                           (LESSP (CAR L) 1))
                        (GO ILLG)))
                (OR (SETQ TEMP (NTH CL (CAR L))) (GO EMPTY))
                (AND (MEMB X '(LO BO RO RI))
                     (NLISTP (CAR TEMP))
                     (GO ILLG))
                (SELECTQ X
                  (LO (EDSMASH TEMP (CAAR TEMP) (CDAR TEMP)))
                  (LI (EDSMASH TEMP
                        (CONS (CAR TEMP) (CDR TEMP))
                        NIL))
                  (RO (NCONC (CAR TEMP) (CDR TEMP))
                      (RPLACD TEMP NIL))
                  (RI (OR (NUMBERP (CADR L)) (GO ILLG))
                      (SETQ A (CADR L))
                      (AND (LESSP A 0)
                           (SETQ A (PLUS (LENGTH (CAR TEMP)) 1 A)))
                      (AND (LESSP A 1) (GO ILLG))
                      (SETQ A (NTH (CAR TEMP) A))
                      (OR (CDR A) (GO EMPTY))
                      (RPLACD TEMP (NCONC (CDR A) (CDR TEMP)))
                      (RPLACD A NIL))
                  [BO (EDSMASH TEMP
                        (CAAR TEMP)
                        (NCONC (CDAR TEMP) (CDR TEMP]
                  (BI (AND (CDR L) (NULL (NUMBERP (CADR L))) (GO ILLG))
                      (AND (NUMBERP (CADR L))
                           (LESSP (CADR L) (CAR L))
                           (GO ILLG))
                      (SETQ A
                            (COND ((NULL (NUMBERP (CADR L))) TEMP)
                                  (T (NTH CL (CADR L)))))
                      (OR (LISTP A) (GO EMPTY))
                      (SETQ B (CDR A))
                      (RPLACD A NIL)
                      (EDSMASH TEMP (CONS (CAR TEMP) (CDR TEMP)) B))
                  (GO ILLG))
                (GO NEXT)
           NUMCARX
                [COND ((ZEROP X) (GO ILLG))
                      ((MEMB (CAR L) '(THRU TO)) (GO ILLG))
                      [(LESSP X 0)
                        (COND ((EQ X -1)
                                [SETQ L
                                      (NCONC L
                                        (CONS (CAR CL) (CDR CL]
                                (EDSMASH CL (CAR L) (CDR L)))
                              ([OR (NLISTP
                                     (SETQ A (NTH CL (MINUS (ADD1 X)))))
                                   (NLISTP (CDR A]
                                (GO EMPTY))
                              (T (RPLACD A (NCONC L (CDR A]
                      [(EQ X 1)
                        (COND [L (EDSMASH CL
                                   (CAR L)
                                   (NCONC (CDR L) (CDR CL]
                              ((NLISTP CL) (GO EMPTY))
                              ((AND (NLISTP (CDR CL)) (EDTAILP))
                                (SETQ A (EDPREV (CADR CTLS) CL))
                                (RPLACD A NIL)
                                (COND ((EQ A (CADR CTLS))
                                        (SETQ CTLS (CDR CTLS)))
                                      (T (RPLACA CTLS A)))
                                (SETQ CL (CAR CTLS)))
                              ((NLISTP (CDR CL))
                                (OR (SETQ A (MEMB CL (CADR CTLS)))
                                    (GO ILLG))
                                (SETQ TEMP
                                      (ADD1 (DIFFERENCE
                                              (LENGTH (CADR CTLS))
                                              (LENGTH A))))
                                (SETQ EDCOM
                                      (NCONC
                                        (LIST 0 (LIST TEMP NIL))
                                        EDCOM)))
                              (T (EDSMASH CL (CADR CL) (CDDR CL]
                      ([OR (NLISTP (SETQ A (NTH CL (SUB1 X))))
                           (NLISTP (CDR A]
                        (GO EMPTY))
                      (T (RPLACD A
                           (COND ((CDR A) (NCONC L (CDDR A)))
                                 (T L]
                (GO NEXT)
           ATOML
                (COND ((NULL L) (GO NEXT)))
                (SETQ X L)
                [COND [(NUMBERP X)
                        (COND ((ZEROP X)
                                (OR (CDR CTLS) (GO TOP))
                                (SETQ CTLS (CDR CTLS))
                                (SETQ CL (CAR CTLS)))
                              (T (AND (LESSP X 0)
                                      (SETQ X
                                            (PLUS (LENGTH CL) 1 X)))
                                 (AND (LESSP X 1) (GO EMPTY))
                                 (SETQ X (NTH CL X))
                                 (OR (LISTP X) (GO EMPTY))
                                 (SETQ CL (CAR X))
                                 (SETQ CTLS (CONS CL CTLS]
                      (T (SELECTQ X
                           (P (SETQ EDLASTP CTLS) (EDITPR CL NIL 2))
                           (PP (SETQ EDLASTP CTLS) (EDITPR CL T 2))
                           (MARK (SETQ EDMARKS (CONS CTLS EDMARKS)))
                           [(_ __)
                             (OR EDMARKS (GO ILLG))
                             (SETQ EDUNFIND CTLS)
                             (SETQ CTLS (CAR EDMARKS))
                             (SETQ CL (CAR CTLS))
                             (AND (EQ X '__) (SETQ EDMARKS (CDR EDMARKS]
                           [(\ \P)
                             (SETQ TEMP
                                   (COND ((EQ X '\) EDUNFIND) (T EDLASTP)))
                             (OR TEMP (GO ILLG))
                             (SETQ EDUNFIND CTLS)
                             (SETQ CTLS TEMP)
                             (SETQ CL (CAR CTLS]
                           (OK (SETQ EXIT-TYPE 'OK) (RETURN S))
                           (STOP (SETQ EXIT-TYPE 'STOP)
                                 (RETURN S-OLD))
                           (SAVE (SETQ EXIT-TYPE 'SAVE) (RETURN S))
                           [UP (COND ((TAILP CL (CADR CTLS)))
                                     ((NULL (CDR CTLS)) (GO TOP))
                                     (T (SETQ CTLS (CDR CTLS))
                                        (SETQ CL
                                          (MEMB CL (CAR CTLS)))
                                        (OR (EQ CL (CAR CTLS))
                                            (SETQ CTLS (CONS CL CTLS]
                           (E (SETQ X (EVSTK (COM-READ EDCOM *) EDENV))
                              (OR EDCOM (PRINT X)))
                           [F (SETQ TEMP
                                    (EDFIND1ST
                                      (COM-READ EDCOM *)
                                      CL CTLS))
                              [COND ((NULL TEMP) (EDMSG "NOT FOUND"))
                                    (T (SETQ EDUNFIND CTLS)
                                       (SETQ CTLS TEMP)
                                       (SETQ CL (CAR TEMP]
                              (COND ((ATOM CL)
                                      (SETQ EDCOM (CONS 'UP EDCOM]
                           ((! ^) (SETQ EDUNFIND CTLS) (GO B))
                           [NX (COND ((TAILP CL (CADR CTLS))
                                       (OR (LISTP (CDR CL)) (GO EMPTY))
                                       (SETQ CL (CDR CL))
                                       (RPLACA CTLS CL))
                                     ((NULL (CDR CTLS)) (GO TOP))
                                     ((NLISTP
                                        (CDR (MEMB CL (CADR CTLS))))
                                       (GO EMPTY))
                                     (T (SETQ CTLS (CDR CTLS))
                                        [SETQ CL
                                          (CADR (MEMB CL (CAR CTLS]
                                        (SETQ CTLS (CONS CL CTLS]
                           (? (SETQ EDLASTP CTLS) (EDITPR CL NIL 100))
                           (?? (SETQ EDLASTP CTLS) (EDITPR CL T 100))
                           [S (SETQ A (COM-READ EDCOM *))
                              (COND ((LITATOM A)
                                      (PUTPROP A 'EDITVALUE CL))
                                    (T (GO ILLG]
                           (BK (COND ((TAILP CL (CADR CTLS))
                                       (OR (SETQ A (EDPREV (CADR CTLS) CL)) (GO EMPTY))
                                       (SETQ CL A)
                                       (RPLACA CTLS CL))
                                     ((NULL (CDR CTLS)) (GO TOP))
                                     (T (OR (SETQ A
                                                  (EDPREV (CADR CTLS)
                                                          (MEMB CL (CADR CTLS))))
                                            (GO EMPTY))
                                        (SETQ CTLS (CDR CTLS))
                                        (SETQ CL (CAR A))
                                        (SETQ CTLS (CONS CL CTLS)))))
                           (DELETE (SETQ EDCOM (CONS '(:) EDCOM)))
                           (BF (SETQ TEMP (EDBF (COM-READ EDCOM *)))
                               (OR TEMP (EDMSG "NOT FOUND"))
                               (SETQ EDUNFIND CTLS)
                               (SETQ CTLS TEMP)
                               (SETQ CL (CAR TEMP))
                               (COND ((ATOM CL) (SETQ EDCOM (CONS 'UP EDCOM)))))
                           (UNDO (OR EDUNDOL (EDMSG "NOTHING SAVED"))
                                 (SETQ TEMP (CAR EDUNDOL))
                                 (SETQ EDUNDOL (CDR EDUNDOL))
                                 (EDSMASH S (CAR TEMP) (CDR TEMP))
                                 (SETQ EDSNAP (COPY S))
                                 (PRINTL "UNDONE")
                                 (GO B))
                           (!UNDO (SETQ EDUNDOL (CONS EDSNAP EDUNDOL))
                                  (SETQ TEMP (COPY S-OLD))
                                  (EDSMASH S (CAR TEMP) (CDR TEMP))
                                  (SETQ EDSNAP (COPY S))
                                  (PRINTL "UNDONE")
                                  (GO B))
                           (!0 (SETQ EDCOM (CONS 0 EDCOM)))
                           (!NX (SETQ EDCOM (CONS '(ORR (NX) (0 !NX)) EDCOM)))
                           (TTY: (SETQ A (COND ((EDTAILP) (CAR CL)) (T CL)))
                                 (OR (LISTP A) (GO ILLG))
                                 (SETQ B (COPY A))
                                 (SETQ TEMP EXIT-TYPE)
                                 (EDITS-INT A B NIL)
                                 (AND (EQ EXIT-TYPE 'STOP) (EDSMASH A (CAR B) (CDR B)))
                                 (SETQ EXIT-TYPE TEMP))
                           (COND ((GETPROP X 'DEEDITA)
                                   (SETQ EDCOM
                                         (APPEND
                                           (EVAL (GETPROP X 'DEEDITA))
                                           EDCOM)))
                                 (T (GO ILLG]
                (GO NEXT)
           ILLG (EDMSG "ILLEGAL COMMAND")
           TOP  (EDMSG "ON TOP LEVEL")
           EMPTY
                (EDMSG "LIST EMPTY"))))
  
(EDAT
  (LAMBDA (LOC COMS)
          (SETQ EDCOM
                (CONS '(MARK LISPF4-AT)
                      (APPEND (EDLOC LOC) COMS (CONS '(\ LISPF4-AT) EDCOM))))))
  
(EDBF
  (LAMBDA (P)
          (PROG (EDBF-R EDBF-D) (EDBFW S (LIST S)) (RETURN EDBF-R))))
  
(EDBFW
  (LAMBDA (X CH)
          (PROG (E)
           LP   (COND ((OR EDBF-D (NLISTP X)) (RETURN)))
                (SETQ E (CAR X))
                (COND ((OR (EQ X CL) (EQ E CL)) (SETQ EDBF-D T) (RETURN)))
                (AND (EDMATCH P E)
                     (SETQ EDBF-R
                           (COND ((LISTP E) (CONS E CH))
                                 ((EQ X (CAR CH)) CH)
                                 (T (CONS X CH)))))
                (AND (LISTP E) (EDBFW E (CONS E CH)))
                (SETQ X (CDR X))
                (GO LP))))
  
(EDIT4E
  (LAMBDA (PAT X) (EDMATCH PAT X)))
  
(EDITE
  (LAMBDA (EXPR COMS ATM) (EDITS EXPR COMS)))
  
(EDITFINDP
  (LAMBDA (X PAT FLG)
          (COND ((OR (EDMATCH PAT X) (EDFIND1ST2 PAT X NIL)) T))))
  
(EDITFNS
  (NLAMBDA (EDF$ . EDL$)
           (MAPC (EVAL EDF$)
                 (FUNCTION
                   (LAMBDA (F) (PRINT F) (ERRORSET (CONS 'EDITF (CONS F EDL$)) T))))
           NIL))
  
(EDITV
  (NLAMBDA (EDV$ . EDL$)
           (COND ((LISTP (EVAL EDV$)) (SET EDV$ (EDITS (EVAL EDV$) EDL$)))
                 (T (PRINT "NOT EDITABLE")))
           EDV$))
  
(EDMEMB
  (LAMBDA (P L)
          (PROG NIL
           LP   (COND ((NLISTP L) (RETURN NIL)) ((EDMATCH P (CAR L)) (RETURN L)))
                (SETQ L (CDR L))
                (GO LP))))
  
(EDSPLIT
  (LAMBDA (L KEYS)
          (PROG (R)
           LP   (COND ((NLISTP L) (RETURN NIL))
                      ((MEMB (CAR L) KEYS) (RETURN (CONS (DREVERSE R) L))))
                (SETQ R (CONS (CAR L) R))
                (SETQ L (CDR L))
                (GO LP))))
  
(EDUP
  (LAMBDA (P C)
          (PROG NIL
           LP   (COND ((NULL C) (RETURN NIL))
                      ((AND (LISTP (CAR C))
                            (NULL (AND (CDR C)
                                       (NEQ (CAR C) (CADR C))
                                       (TAILP (CAR C) (CADR C))))
                            (OR (EDMATCH P (CAR C)) (EDMATCH P (CAAR C))))
                        (RETURN C)))
                (SETQ C (CDR C))
                (GO LP))))
  
(ESUBST
  (LAMBDA (NEW OLD EXPR)
          (PROG ((EDRN 0)) (EDSUBST NEW OLD EXPR) (RETURN EXPR))))
  
(EDLOC
  [LAMBDA (L)
          (PROG (R C)
           LOOP (COND ((NULL L) (RETURN (DREVERSE R))))
                (SETQ C (CAR L))
                (SETQ L (CDR L))
                (COND [(MEMB C '(E F S BF))
                        (SETQ R (CONS C R))
                        (AND L (SETQ R (CONS (CAR L) R)) (SETQ L (CDR L]
                      ((OR (NUMBERP C)
                           (AND (LITATOM C)
                                (OR (MEMB C '(P PP OK STOP SAVE UP ! ^ NX ? ?? MARK _ __ \ \P BK DELETE UNDO !UNDO !0 !NX TTY:))
                                    (GETPROP C 'DEEDITA)))
                           (AND (LISTP C)
                                (OR (NUMBERP (CAR C))
                                    (MEMB (CAR C) '(R N S E US MARK \ : MBD XTR B A ESET LO LI RO RI BO BI LISPF4-XS LISPF4-SV LISPF4-XD F BF NX BK LC LCL INSERT REPLACE CHANGE DELETE MOVE EXTRACT EMBED I COMS COMSQ LP ORR IF M NTH SW P _ LISPF4-V LISPF4-LP LISPF4-TRX LISPF4-A))
                                    (AND (LITATOM (CAR C)) (GETPROP (CAR C) 'DEEDITL)))))
                        (SETQ R (CONS C R)))
                      (T (SETQ R (CONS C (CONS 'F R)))))
                (GO LOOP])
  
(EDMSG
  (LAMBDA (MSG)
          (COND (EDTRY
                  (SETQ TEMP (CAR EDTRY))
                  (SETQ EDTRY (CDR EDTRY))
                  (SETQ CTLS (CADDR TEMP))
                  (SETQ CL (CAR CTLS))
                  (SETQ EDCOM (CADR TEMP))
                  (COND ((EQ (CAR TEMP) 'LP)
                          (PRINTL-SP (CAR (CDDDR TEMP)) 'OCCURRENCES)
                          (GO NEXT))
                        ((CAR (CDDDR TEMP))
                          (SETQ EDTRY
                                (CONS (LIST 'ORR EDCOM CTLS (CDR (CAR (CDDDR TEMP))))
                                      EDTRY))
                          (SETQ EDCOM
                                (APPEND (CAAR (CDDDR TEMP)) (CONS '(LISPF4-TRX) EDCOM)))
                          (GO NEXT))
                        (T (EDMSG MSG)))))
          (PRINTL MSG)
          (COND (EDBATCH (SETQ EXIT-TYPE 'STOP) (RETURN S-OLD)))
          (READPOS (IOTAB 4))
          (SETQ EDCOM)
          (GO NEXT)))
  
(EDPREV
  (LAMBDA (L TL)
          (PROG NIL
           LP   (COND ((NLISTP L) (RETURN NIL))
                      ((EQ (CDR L) TL) (RETURN L)))
                (SETQ L (CDR L))
                (GO LP))))
  
(EDSMASH
  (LAMBDA (X A B) (RPLACA X A) (RPLACD X B)))
  
(EDTAILP
  (LAMBDA NIL
          (AND (CDR CTLS)
               (LISTP CL)
               (NEQ CL (CADR CTLS))
               (TAILP CL (CADR CTLS)))))
  
(EDSUBST
  (LAMBDA (NEW OLD S)
          (PROG ((P S))
           LP   (COND ((NLISTP P) (RETURN S))
                      ((EQUAL OLD (CAR P))
                        (RPLACA P (COPY NEW))
                        (SETQ EDRN (ADD1 EDRN)))
                      ((LISTP (CAR P)) (EDSUBST NEW OLD (CAR P))))
                (SETQ P (CDR P))
                (GO LP))))
  
)
(PRINT 'EDITFNS)
(RPAQQ EDITFNS
       (EDFIND1ST EDFIND1ST2 EDITF EDITP EDITPR EDITS EDITS-INT EDLOC EDMATCH EDMSG EDPREV
         EDSMASH EDSUBST EDTAILP EDAT EDBF EDBFW EDIT4E EDITE EDITFINDP EDITFNS EDITV
         EDMEMB EDSPLIT EDUP ESUBST))
(RPAQQ EDITCOMS EDIT-PACKAGE)
(RPAQ EDITGENNR 7)
(PRINT 'EDITVARS)
(RPAQQ EDITVARS (EDENV))
(RPAQQ EDENV 0)
STOP
