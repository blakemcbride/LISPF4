(FILEHEADER MAKEF)
(PRINT '(MAKE FILE PACKAGE MODIFIED BY BLAKE MCBRIDE))
(PRINT '(VERSION 8))
(DEFINEQ
(CLOSE
  (LAMBDA (LFN)
          (COND ((NUMBERP LFN) (XCALL 2 LFN))
                (T (SYSERROR 7 'CLOSE LFN)))))
  
(CURFILE
  (NLAMBDA (FILE)
           (SETQ CURFILE FILE)
           (SETQ CURFILEFNS (PACK (LIST FILE 'FNS)))
           (SETQ CURLIBS (ADDLIST FILE CURLIBS))
           (OR (ERRORSET CURFILEFNS NIL) (SET CURFILEFNS NIL))
           FILE))
  
(FILECREATED
  (NLAMBDA (X) (PRIN1 PRETTYHEADER T) (PRIN1 X T) (TERPRI T)))
  
(FILEHEADER
  (NLAMBDA (A) (APPLY* 'CURFILE A) (PRINT (LIST 'FILEHEADER A))))
  
(LOAD
  [LAMBDA (FILE LDFLG PRINTFLG)
          (PROG ([AL (SUBST LDFLG '* '((LDFLG . *] FILENR UNIT X EOFU RS
                 (OLD (CAR (ERRORSET 'CURFILE NIL))))
                (OR (SETQ FILENR (OPEN0 FILE T NIL))
                    (PROGN (PRINTL-SP "CAN NOT OPEN" FILE) (RETURN)))
                (SETQ RS *RESETLST)
                (SETQ *RESETLST
                      (CONS (LIST '(LAMBDA (U F) (CLOSE U) (PRINTL-SP F '- 'ABANDONED))
                                  FILENR
                                  (KWOTE FILE))
                            RS))
                (SETQ UNIT (INUNIT FILENR))
                (SETQ EOFU (XCALL 3 FILENR))
                (IOTAB 2 (IOTAB 4))
                (SETQ X (ERRORSET '(LOAD-LOOP) NIL))
                (SETQ *RESETLST RS)
                (INUNIT UNIT)
                (XCALL 3 EOFU)
                (CLOSE FILENR)
                (COND (X (PRINTL-SP FILE '- 'LOADED)
                         (AND OLD (NEQ OLD CURFILE)
                              (PRINTL-SP "CURRENT PACKAGE NOW" CURFILE "- WAS" OLD))
                         (RETURN FILE))
                      (T (PRINTL-SP FILE '- 'ABANDONED) (RETURN])
  
(LOAD-LOOP
  [LAMBDA NIL
          (PROG (X (ERRFLG T))
           LOOP (SELECTQ
                  (SETQ X (READ))
                  (STOP (RETURN T))
                  (COND (PRINTFLG (PRINT (EVALA X AL)) (GO LOOP))
                        (T (EVALA X AL) (GO LOOP])
  
(MAKEF-E
  (LAMBDA (X)
          (OR (APPLYSTK 'ERRORSET (LIST X T) AL)
              (PRINTL-SP "E COMMAND FAILED:" X))))
  
(MAKEF-EVAL
  (LAMBDA (X) (CAR (APPLYSTK 'ERRORSET (LIST X) AL))))
  
(MAKEF-FNSX
  (LAMBDA (L)
          (AND (EQ (CAR L) '*)
               (CDR L)
               (NULL (CDDR L))
               (SETQ L (MAKEF-EVAL (CADR L))))
          (MAPC L
                '(LAMBDA (F)
                         (OR (AND (LITATOM F) (VIRGINFN F))
                             (OUTUNIT (OUTUNIT T)
                                      (PRINTL-SP F "IS UNDEFINED - NOT WRITTEN")))))
          (PRINTL "(DEFINEQ")
          (PRETTYPRINT
            (SUBSET L '(LAMBDA (F) (AND (LITATOM F) (VIRGINFN F))))
            OPT)
          (PRINTL ")")))
  
(MAKEF-GETPROPS
  [LAMBDA (L)
          (COND ((NLISTP L) NIL)
                ((MEMB (CAR L) SYSPROPS)
                  (MAKEF-GETPROPS (CDDR L)))
                [(OR NIL* (CADR L))
                  (CONS (CAR L)
                        (CONS (CADR L) (MAKEF-GETPROPS (CDDR L]
                (T (MAKEF-GETPROPS (CDDR L])
  
(MAKEF-MAPC*
  (LAMBDA (L FN)
          (SELECTQ (AND (CDR L) (NULL (CDDR L)) (CAR L))
                   (* (MAPC (MAKEF-EVAL (CADR L)) FN))
                   (MAPC L FN))))
  
(MAKEF-OUT
  (NLAMBDA LL
           (PRIN0 (CONS (CAR LL) (EVLIS (CDR LL))) T OPT)
           (TERPRI)))
  
(MAKEF-PROPX
  [LAMBDA (PROPS L NIL*)
          (COND [(EQ PROPS 'ALL)
                  (MAKEF-MAPC* L
                    '(LAMBDA (X)
                             [SETQ X
                                   (CONS X (MAKEF-GETPROPS (CDR X]
                             (COND ((CDR X)
                                     (PRIN0 (CONS 'PUTPROPS X) T OPT)
                                     (TERPRI]
                ((ATOM PROPS) (MAKEF-PROPX (LIST PROPS) L NIL*))
                (T (MAPC PROPS
                         '(LAMBDA
                            (P RES)
                            [MAKEF-MAPC* L
                              '(LAMBDA
                                 (X)
                                 (AND (OR NIL* (GETPROP X P))
                                      (SETQ RES
                                            (CONS
                                              (LIST X (GETPROP X P))
                                              RES]
                            (AND RES
                                 (MAKEF-OUT DEFLIST
                                   (LIST 'QUOTE (REVERSE RES))
                                   (LIST 'QUOTE P])
  
(MAKEF-TTY
  (LAMBDA (&&L &&FN &&OU &&F6 &&PL &&PN)
          (SETQ &&OU (OUTUNIT UNIT))
          (SETQ &&F6 (SYSFLAG 6 TRUNC))
          (SETQ &&PL (PRINTLEVEL DEPTH))
          (SETQ &&PN (PRINTLENGTH LENGTH))
          (MAKEF-MAPC* &&L &&FN)
          (PRINTLENGTH &&PN)
          (PRINTLEVEL &&PL)
          (SYSFLAG 6 &&F6)
          (OUTUNIT &&OU)))
  
(MAKEF-VARSX
  [LAMBDA (L)
          (MAKEF-MAPC* L
            '(LAMBDA (X V)
                     (COND ((SETQ V (APPLYSTK 'ERRORSET (LIST X) AL))
                             (MAKEF-OUT RPAQQ X (CAR V)))
                           (T (OUTUNIT (OUTUNIT T)
                                       (PRINTL-SP X "IS UNBOUND - NOT WRITTEN"])
  
(MAKEFILE
  (LAMBDA (FILE XFILE OPT)
          (PROG ((FNS (PACK (LIST FILE 'FNS)))
                  (VARS (PACK (LIST FILE 'VARS)))
                  (COMS (PACK (LIST FILE 'COMS)))
                  (GEN (PACK (LIST FILE 'GENNR)))
                  UNIT FILENR FNSV VARSV COMSV GENV
                  (AL (BINDENV FILE))
                  GBC TRUNC DEPTH LENGTH DONE TMP RS)
                [COND [(NULL (SETQ COMSV (ERRORSET COMS NIL)))
                        (PRINTL-SP "GIVE VALUE TO VARIABLE" COMS)
                        (SET COMS (SETQ COMSV (READ]
                      (T (SETQ COMSV (CAR COMSV]
                (SETQ FNSV (CAR (ERRORSET FNS NIL)))
                (SETQ VARSV (CAR (ERRORSET VARS NIL)))
                (OR FNSV VARSV
                    (PROGN (PRINTL-SP 'BOTH FNS 'AND VARS 'EMPTY)
                           (RETURN)))
                (SETQ TMP (CONCAT XFILE ".tmp"))
                (OR (SETQ FILENR (OPEN0 TMP NIL NIL))
                    (PROGN (PRINTL-SP "CAN NOT OPEN" TMP) (RETURN)))
                (COND [(CAR (ERRORSET '(NUMBERP (EVAL GEN)) NIL))
                        (SETQ GENV (ADD1 (EVAL GEN]
                      (T (SETQ GENV 0)))
                (SET GEN GENV)
                (REWIND FILENR)
                (SETQ UNIT (OUTUNIT FILENR))
                (SETQ GBC (SYSFLAG 1 NIL))
                (SETQ TRUNC (SYSFLAG 6 NIL))
                (SETQ DEPTH (PRINTLEVEL 1000000))
                (SETQ LENGTH (PRINTLENGTH 10000))
                (AND (GREATERP LENGTH 10000) (PRINTLENGTH LENGTH))
                (SETQ RS *RESETLST)
                (SETQ *RESETLST
                      (CONS (LIST '(LAMBDA (U TF F G TR D L)
                                           (SYSFLAG 1 G)
                                           (SYSFLAG 6 TR)
                                           (PRINTLEVEL D)
                                           (PRINTLENGTH L)
                                           (CLOSE U)
                                           (XCALL 5 TF)
                                           (PRINTL-SP 'MAKEFILE F 'ABANDONED))
                                  FILENR TMP (KWOTE FILE) GBC TRUNC DEPTH LENGTH)
                            RS))
                (SETQ DONE (ERRORSET '(MAKEFILE-BODY) T))
                (SETQ *RESETLST RS)
                (REWIND FILENR)
                (OUTUNIT UNIT)
                (SYSFLAG 1 GBC)
                (SYSFLAG 6 TRUNC)
                (PRINTLEVEL DEPTH)
                (PRINTLENGTH LENGTH)
                (COND ((NULL (CLOSE FILENR))
                        (XCALL 5 TMP)
                        (PRINTL-SP "CAN NOT WRITE" TMP)
                        (PRINTL-SP 'MAKEFILE FILE 'ABANDONED)
                        (RETURN))
                      ((NULL DONE)
                        (XCALL 5 TMP)
                        (PRINTL-SP 'MAKEFILE FILE 'ABANDONED)
                        (RETURN))
                      ((NULL (XCALL 4 (LIST TMP XFILE)))
                        (PRINTL-SP "CAN NOT RENAME" TMP 'TO XFILE)
                        (RETURN)))
                (PRINTL-SP 'MAKEFILE FILE 'COMPLETE.)
                (RETURN FILE))))
  
(MAKEFILE-BODY
  (LAMBDA NIL
          (MAKEF-OUT FILEHEADER FILE)
          (MAKEF-OUT PRINT (LIST 'QUOTE COMSV))
          (MAKEF-OUT PRINT (SUBST GENV '&&X ''(VERSION &&X)))
          (COND (FNSV (SETQ FNSV (DSORT (COPY FNSV)))
                      (MAKEF-FNSX FNSV)
                      (MAKEF-OUT PRINT (LIST 'QUOTE FNS))
                      (MAKEF-OUT RPAQQ FNS FNSV)))
          (MAKEF-OUT RPAQQ COMS COMSV)
          (MAKEF-OUT RPAQ GEN GENV)
          [COND (VARSV (SETQ VARSV (DSORT (COPY VARSV)))
                       (MAKEF-OUT PRINT (LIST 'QUOTE VARS))
                       (MAKEF-OUT RPAQQ VARS VARSV)
                       (MAPC VARSV
                             '(LAMBDA
                                (X)
                                (COND ((LITATOM X)
                                        (MAKEF-VARSX (LIST X)))
                                      ((LISTP X)
                                        (SELECTQ
                                          (CAR X)
                                          (FNS 
                                            (MAKEF-FNSX
                                              (CDR X)))
                                          (VARS
                                            (MAKEF-VARSX (CDR X)))
                                          (PROP
                                            (MAKEF-PROPX
                                              (CADR X)
                                              (CDDR X)
                                              T))
                                          (IFPROP
                                            (MAKEF-PROPX
                                              (CADR X)
                                              (CDDR X)))
                                          (P (MAKEF-MAPC*
                                               (CDR X)
                                               'PRINT))
                                          (E (MAKEF-TTY (CDR X)
                                               'MAKEF-E))
                                          (MAKEF-TTY
                                            (LIST X)
                                            '(LAMBDA (Y)
                                               (PRINTL
                                                 "BAD PRETTYCOM:  "
                                                 Y]
          (PRINT 'STOP)
          T))
  
(OPEN
  (LAMBDA (LFN FILE STATUS FORM)
          (COND ((NULL (NUMBERP LFN)) (SYSERROR 10 'OPEN LFN))
                ((XCALL 1 (LIST LFN FILE STATUS FORM)))
                ((XCALL 2 LFN) NIL))))
  
(PP
  (NLAMBDA L (PRETTYPRINT L T)))
  
(PRETTYPRINT
  (LAMBDA (L OPT POS OK)
          [SETQ POS (IOTAB 7 (PLUS 2 (IOTAB 7]
          (SETQ OK
                (PROG NIL
                      (MAKEF-MAPC* L
                        '(LAMBDA (X)
                                 (PRIN1 "(")
                                 (PRINT X)
                                 (PRIN0 (VIRGINFN X) T OPT)
                                 (PRINTL ")")
                                 (TERPRI)
                                 (PRINTPOS POS)))
                      (RETURN T)
                 ERRORSET
                      (RETURN NIL)))
          (IOTAB 7 POS)
          (OR OK (ERRORB))
          L))
  
(SYSIN
  (LAMBDA (FILE)
          (PROG (LFN)
                (OR (SETQ LFN (OPEN 30 FILE 'OLD 'UNFORMATTED))
                    (PROGN (PRINTL-SP "CAN NOT OPEN" FILE) (RETURN)))
                (ROLLIN LFN)
                (CLOSE LFN))))
  
(SYSOUT
  (LAMBDA (FILE)
          (PROG (LFN RS OK)
                (OR (SETQ LFN (OPEN 30 FILE 'NEW 'UNFORMATTED))
                    (PROGN (PRINTL-SP "CAN NOT OPEN" FILE) (RETURN)))
                (SETQ RS *RESETLST)
                (SETQ *RESETLST NIL)
                (SETQ OK (ERRORSET (LIST 'ROLLOUT LFN) T))
                (SETQ *RESETLST RS)
                (COND ((NULL OK) (CLOSE LFN) (ERRORB)))
                (CLOSE LFN)
                (PRINTL-SP FILE 'SAVED)
                (RETURN FILE))))
  
)
(PRINT 'MAKEFFNS)
(RPAQQ MAKEFFNS
       (CLOSE CURFILE FILECREATED FILEHEADER LOAD LOAD-LOOP MAKEF-E 
              MAKEF-EVAL MAKEF-FNSX MAKEF-GETPROPS MAKEF-MAPC* MAKEF-OUT 
              MAKEF-PROPX MAKEF-TTY MAKEF-VARSX MAKEFILE MAKEFILE-BODY OPEN 
              PP PRETTYPRINT SYSIN SYSOUT))
(RPAQQ MAKEFCOMS (MAKE FILE PACKAGE MODIFIED BY BLAKE MCBRIDE))
(RPAQ MAKEFGENNR 9)
(PRINT 'MAKEFVARS)
[RPAQQ MAKEFVARS
       (CURFILE CURLIBS PRETTYHEADER SYSPROPS (P (RPAQ CURFNS]
(RPAQQ CURFILE MAKEF)
(RPAQQ CURLIBS (HISTORY DEBUG2 EDIT CUR MAKEF DEBUG1 FUNC1 IO1 BASIC2))
(RPAQQ PRETTYHEADER "FILE CREATED ")
(RPAQQ SYSPROPS
       (ADVISED BROKEN EDITCHAIN EDITVALUE EXPR FNCELL TRACED VIRGINFN))
(RPAQ CURFNS)
STOP
