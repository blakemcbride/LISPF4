(FILEHEADER MAKEF)
(PRINT '(MAKE FILE PACKAGE MODIFIED BY BLAKE MCBRIDE))
(PRINT '(VERSION 8))
(DEFINEQ
(CLOSE
  (LAMBDA (LFN)
          (COND ((NUMBERP LFN) (XCALL 2 LFN))
                (T (SYSERROR 7 'CLOSE LFN)))))
  
(CLOSEALL
  (LAMBDA NIL
          (MAPCAR (MAPCAR *OPENFILES 'CAR) 'CLOSEF)))
  
(CLOSEF
  (LAMBDA (F)
          ((LAMBDA (U)
                   (AND (EQ U (INUNIT)) (INUNIT T))
                   (AND (EQ U (OUTUNIT)) (OUTUNIT T))
                   (SETQ *OPENFILES
                         (SUBSET *OPENFILES '(LAMBDA (P) (NEQ (CDR P) U))))
                   (CLOSE U)
                   F)
            (FILE-UNIT F))))
  
(CURFILE
  (NLAMBDA (FILE)
           (SETQ CURFILE FILE)
           (SETQ CURFILEFNS (PACK (LIST FILE 'FNS)))
           (SETQ CURLIBS (ADDLIST FILE CURLIBS))
           (OR (ERRORSET CURFILEFNS NIL) (SET CURFILEFNS NIL))
           FILE))
  
(ADDTOVAR
  (NLAMBDA (ADDV . ADDL)
           (AND (EQ (GETTOPVAL ADDV) 'NOBIND) (SETTOPVAL ADDV NIL))
           (MAPC ADDL
                 '(LAMBDA (ADDX)
                          (OR (MEMBER ADDX (GETTOPVAL ADDV))
                              (SETTOPVAL ADDV
                                (APPEND (GETTOPVAL ADDV) (LIST ADDX))))))
           ADDV))
  
(DECLARE
  (NLAMBDA L NIL))
  
(DECLARE:
  (NLAMBDA DECL
           ((LAMBDA (DECE)
                    (MAPC DECL
                          '(LAMBDA (DECX)
                                   (COND ((LISTP DECX) (AND DECE (EVAL DECX)))
                                         ((EQ DECX 'DONTEVAL@LOAD) (SETQ DECE NIL))
                                         ((MEMB DECX '(EVAL@LOAD DOEVAL@LOAD))
                                           (SETQ DECE T))))))
             T)))
  
(DELFILE
  (LAMBDA (F) (AND (XCALL 5 (MKSTRING F)) F)))
  
(FILE-NAME
  (LAMBDA (U)
          (COND ((CAAR (SOME *OPENFILES '(LAMBDA (P) (EQ (CDR P) U)))))
                ((MEMB U '(5 6)) T)
                (T U))))
  
(FILE-OPEN
  (LAMBDA (F IN FN)
          ((LAMBDA (U)
                   (COND ((NULL U) (SYSERROR 7 FN F NIL))
                         (T (SETQ *OPENFILES
                                  (CONS (CONS (MKSTRING F) U) *OPENFILES))
                            U)))
            (OR (CDR (SASSOC (MKSTRING F) *OPENFILES)) (OPEN0 F IN NIL)))))
  
(FILECREATED
  (NLAMBDA (X)
           (AND PRETTYHEADER
                (PROGN (PRIN1 PRETTYHEADER T) (PRIN1 X T) (TERPRI T)))))
  
(FILEHEADER
  (NLAMBDA (A) (APPLY* 'CURFILE A) (PRINT (LIST 'FILEHEADER A))))
  
(INFILE
  (LAMBDA (F) (FILE-OPEN F T 'INFILE) (INPUT F)))
  
(INPUT
  (LAMBDA (F)
          (COND ((NULL F) (FILE-NAME (INUNIT)))
                (T ((LAMBDA (U)
                            (XCALL 3 (COND ((NUMBERP U) U) (T 0)))
                            (FILE-NAME (INUNIT U)))
                     (FILE-UNIT F))))))
  
(LOAD
  [LAMBDA (FILE LDFLG PRINTFLG)
          (PROG ([AL (SUBST LDFLG '* '((LDFLG . *) (DFNFLG . *] FILENR UNIT X EOFU RS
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
                (COND (X (OR (MEMBER (MKSTRING FILE) FILELST)
                             (SETQ FILELST (CONS (MKSTRING FILE) FILELST)))
                         (PRINTL-SP FILE '- 'LOADED)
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
  
(MAKEF-COM
  (LAMBDA (X)
          (COND ((LITATOM X) (MAKEF-VARSX (LIST X)))
                ((LISTP X)
                  (SELECTQ (CAR X)
                    (FNS (MAKEF-FNSX (CDR X)))
                    (VARS (MAKEF-VARSX (CDR X)))
                    (PROP (MAKEF-PROPX (CADR X) (CDDR X) T))
                    (IFPROP (MAKEF-PROPX (CADR X) (CDDR X)))
                    (PROPS (MAKEF-MAPC* (CDR X)
                             '(LAMBDA (Y)
                                      (MAKEF-PROPX (CADR Y) (LIST (CAR Y)) T))))
                    (ADDVARS (MAKEF-MAPC* (CDR X)
                               '(LAMBDA (Y)
                                        (PRIN0 (CONS 'ADDTOVAR Y) T OPT)
                                        (TERPRI))))
                    (COMS (MAKEF-MAPC* (CDR X) 'MAKEF-COM))
                    (* NIL)
                    (P (MAKEF-MAPC* (CDR X) 'PRINT))
                    (E (MAKEF-TTY (CDR X) 'MAKEF-E))
                    (PROGN (MAKEF-TTY (LIST X)
                             '(LAMBDA (Y) (PRINTL "BAD PRETTYCOM:  " Y)))
                           (ERRORB))))
                (T (MAKEF-TTY (LIST X)
                     '(LAMBDA (Y) (PRINTL "BAD PRETTYCOM:  " Y)))
                   (ERRORB)))))
  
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
          (PRETTYPRINT1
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
                                 (COND
                                   ((OR (GETPROP X P)
                                        (AND NIL*
                                             (MEMB P (PROPNAMES X))))
                                     (SETQ RES
                                           (CONS
                                             (LIST X (GETPROP X P))
                                             RES)))
                                   (NIL*
                                     (OUTUNIT (OUTUNIT T)
                                       (PRINTL-SP "NO" P
                                         "PROPERTY FOR" X]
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
                     (COND ((LISTP X)
                             (MAKEF-OUT RPAQ (CAR X) (CADR X)))
                           ((SETQ V (APPLYSTK 'ERRORSET (LIST X) AL))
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
                  GBC TRUNC DEPTH LENGTH DONE TMP RS COMSC)
                [COND [(NULL (SETQ COMSV (ERRORSET COMS NIL)))
                        (PRINTL-SP "GIVE VALUE TO VARIABLE" COMS)
                        (SET COMS (SETQ COMSV (READ]
                      (T (SETQ COMSV (CAR COMSV]
                (OR XFILE
                    (PROGN (PRINTL-SP "MAKEFILE" FILE "- NO FILE NAME GIVEN")
                           (RETURN)))
                (SETQ FNSV (CAR (ERRORSET FNS NIL)))
                (SETQ VARSV (CAR (ERRORSET VARS NIL)))
                (AND (LISTP COMSV)
                     (SOME COMSV 'LISTP)
                     (EVERY COMSV
                            '(LAMBDA (X)
                                     (OR (LITATOM X)
                                         (AND (LISTP X)
                                              (MEMB (CAR X)
                                                    '(FNS VARS PROP IFPROP PROPS
                                                          ADDVARS COMS * P E))))))
                     (SETQ COMSC COMSV))
                (OR FNSV VARSV COMSC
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
                      (OR (AND COMSC (ASSOC 'FNS COMSC)) (MAKEF-FNSX FNSV))
                      (MAKEF-OUT PRINT (LIST 'QUOTE FNS))
                      (MAKEF-OUT RPAQQ FNS FNSV)))
          (MAKEF-OUT RPAQQ COMS COMSV)
          (MAKEF-OUT RPAQ GEN GENV)
          (AND COMSC (MAPC COMSC 'MAKEF-COM))
          [COND ((AND VARSV (NULL COMSC))
                       (SETQ VARSV (DSORT (COPY VARSV)))
                       (MAKEF-OUT PRINT (LIST 'QUOTE VARS))
                       (MAKEF-OUT RPAQQ VARS VARSV)
                       (MAPC VARSV 'MAKEF-COM]
          (PRINT 'STOP)
          T))
  
(OPENP
  (LAMBDA (F)
          (COND ((NULL F) (MAPCAR *OPENFILES 'CAR))
                ((SASSOC (MKSTRING F) *OPENFILES) F))))
  
(OUTFILE
  (LAMBDA (F) (FILE-OPEN F NIL 'OUTFILE) (OUTPUT F)))
  
(OUTPUT
  (LAMBDA (F)
          (COND ((NULL F) (FILE-NAME (OUTUNIT)))
                (T (FILE-NAME (OUTUNIT (FILE-UNIT F)))))))
  
(OPEN
  (LAMBDA (LFN FILE STATUS FORM)
          (COND ((NULL (NUMBERP LFN)) (SYSERROR 10 'OPEN LFN))
                ((XCALL 1 (LIST LFN FILE STATUS FORM)))
                ((XCALL 2 LFN) NIL))))
  
(PP
  (NLAMBDA L (OUTUNIT (OUTUNIT T) (PRETTYPRINT1 L T)) L))
  
(PRETTYCOMPRINT
  (NLAMBDA (X) (PRINT X T)))
  
(PRETTYPRINT
  (LAMBDA (PRETTYL)
          (AND PRETTYL
               (LITATOM PRETTYL)
               (SETQ PRETTYL
                     (COND ((BOUNDP PRETTYL) (EVAL PRETTYL))
                           (T (LIST PRETTYL)))))
          (PRETTYPRINT1 PRETTYL T)))
  
(PRETTYPRINT1
  (LAMBDA (L OPT POS OK)
          [SETQ POS (IOTAB 7 (PLUS 2 (IOTAB 7]
          (SETQ OK
                (PROG ((AL (COND ((BOUNDP 'AL) AL) (T (BINDENV L)))))
                      (MAKEF-MAPC* L
                        '(LAMBDA (X)
                                 (COND
                                   ((AND (LITATOM X) (VIRGINFN X))
                                     (PRIN1 "(")
                                     (PRINT X)
                                     (PRIN0 (VIRGINFN X) T OPT)
                                     (PRINTL ")")
                                     (TERPRI)
                                     (PRINTPOS POS))
                                   ((AND X (LITATOM X) (BOUNDP X))
                                     (PRIN0 (EVAL X) T OPT)
                                     (TERPRI)
                                     (PRINTPOS POS))
                                   (T (PRINT (LIST X 'NOT 'PRINTABLE))
                                      (PRINTPOS POS)))))
                      (RETURN T)
                 ERRORSET
                      (RETURN NIL)))
          (IOTAB 7 POS)
          (OR OK (ERRORB))
          L))
  
(RENAMEFILE
  (LAMBDA (OLD NEW)
          (AND (XCALL 4 (LIST (MKSTRING OLD) (MKSTRING NEW))) NEW)))
  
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
                (OR FILE
                    (PROGN (PRINTL-SP "SYSOUT - NO FILE NAME GIVEN") (RETURN)))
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
       (ADDTOVAR CLOSE CLOSEALL CLOSEF CURFILE DECLARE DECLARE: DELFILE FILE-NAME FILE-OPEN
              FILECREATED FILEHEADER INFILE INPUT LOAD LOAD-LOOP MAKEF-COM MAKEF-E 
              MAKEF-EVAL MAKEF-FNSX MAKEF-GETPROPS MAKEF-MAPC* MAKEF-OUT 
              MAKEF-PROPX MAKEF-TTY MAKEF-VARSX MAKEFILE MAKEFILE-BODY OPEN 
              OPENP OUTFILE OUTPUT PP PRETTYCOMPRINT PRETTYPRINT PRETTYPRINT1
              RENAMEFILE SYSIN SYSOUT))
(RPAQQ MAKEFCOMS (MAKE FILE PACKAGE MODIFIED BY BLAKE MCBRIDE))
(RPAQ MAKEFGENNR 9)
(PRINT 'MAKEFVARS)
[RPAQQ MAKEFVARS
       (CURFILE CURLIBS FILELST PRETTYHEADER SYSPROPS (P (RPAQ CURFNS]
(RPAQQ CURFILE MAKEF)
(RPAQQ CURLIBS (HISTORY DEBUG2 EDIT CUR MAKEF DEBUG1 FUNC1 IO1 BASIC2))
(RPAQQ FILELST NIL)
(RPAQQ PRETTYHEADER "FILE CREATED ")
(RPAQQ SYSPROPS
       (ADVISED BROKEN EDITCHAIN EDITVALUE EXPR FNCELL TRACED VIRGINFN))
(RPAQ CURFNS)
STOP
