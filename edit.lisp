(FILEHEADER EDIT)
(PRINT 'EDIT-PACKAGE)
(PRINT '(VERSION 4))
(DEFINEQ
(EDFIND1ST
  [LAMBDA (A S TRC)
          (PROG (TEMP)
                (COND ((SETQ TEMP (MEMB A (CDR S)))
                        (RETURN (CONS TEMP TRC)))
                      ((SETQ TEMP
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
                        (RETURN (CONS (CAR S) TRC)))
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
                ((NLISTP P) (EQUAL P X))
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
          (PROG (CL CTLS TEMP X A B L EDBATCH EDRN EDMARKS EDUNFIND EDLASTP)
                (AND (NLISTP S)
                     (PRINT "NOT EDITABLE")
                     (SETQ EXIT-TYPE 'CANT-EDIT)
                     (RETURN NIL))
                [AND EDCOM (SETQ EDBATCH T) (SETQ EDCOM (APPEND (COPY EDCOM) '(OK]
           START
           B    (SETQ CL S)
                (SETQ CTLS (LIST CL))
           NEXT (SETQ L (COM-READ EDCOM *))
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
                                      (LIST 'UP (CONS -2 L))
                                      EDCOM)))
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
  
(EDLOC
  [LAMBDA (L)
          (PROG (R C)
           LOOP (COND ((NULL L) (RETURN (DREVERSE R))))
                (SETQ C (CAR L))
                (SETQ L (CDR L))
                (COND [(MEMB C '(E F S))
                        (SETQ R (CONS C R))
                        (AND L (SETQ R (CONS (CAR L) R)) (SETQ L (CDR L]
                      ((OR (NUMBERP C)
                           (AND (LITATOM C)
                                (OR (MEMB C '(P PP OK STOP SAVE UP ! ^ NX ? ?? MARK _ __ \ \P))
                                    (GETPROP C 'DEEDITA)))
                           (AND (LISTP C)
                                (OR (NUMBERP (CAR C))
                                    (MEMB (CAR C) '(R N S E US MARK \ : MBD XTR B A ESET LO LI RO RI BO BI LISPF4-XS LISPF4-SV LISPF4-XD))
                                    (AND (LITATOM (CAR C)) (GETPROP (CAR C) 'DEEDITL)))))
                        (SETQ R (CONS C R)))
                      (T (SETQ R (CONS C (CONS 'F R)))))
                (GO LOOP])
  
(EDMSG
  (LAMBDA (MSG)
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
         EDSMASH EDSUBST EDTAILP))
(RPAQQ EDITCOMS EDIT-PACKAGE)
(RPAQ EDITGENNR 7)
(PRINT 'EDITVARS)
(RPAQQ EDITVARS (EDENV))
(RPAQQ EDENV 0)
STOP
