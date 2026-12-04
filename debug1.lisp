(FILEHEADER DEBUG1)
(PRINT 'DEBUG1-PACKAGE)
(PRINT '(VERSION 6))
(DEFINEQ
(*ARGLIST
  (LAMBDA (X) (CADR (GETD X))))
  
(BREAK-BT
  (LAMBDA (AL BTV BTRS)
          (SETQ BTRS (PRINTLEVEL-PUSH *PRINTLEVEL))
          (MAPC (BREAK-SKIP1 (ALIST T)) 'BT-PRINT 'BREAK-SKIP)
          (RESET-DRAIN BTRS)))
  
(BREAK-EVAL
  [LAMBDA (BREAK-FORM)
          (PROG ((*BRKFLG NIL) BREAK-EVAL)
                (RETURN (COND (*BRKEVAL !VALUE)
                              ((OR (NLISTP BREAK-FORM)
                                   (CAR BREAK-FORM))
                                (EVAL BREAK-FORM))
                              ((APPLY
                                 (CADR BREAK-FORM)
                                 (CDDR BREAK-FORM])
  
(BREAK-RECORD
  (LAMBDA (X)
          (AND (LISTP X)
               (BOUNDP '*HIST)
               *HIST
               (NULL (MEMB (CAR X) '(REDO HFIX ?? HIST)))
               (SETQ *HLIST (TCONC *HLIST X)))
          X))
  
(BREAK-SKIP
  [LAMBDA (X)
          (PROG NIL
           LOOP (RETURN (AND X
                             (SELECTQ
                               (CAADR X)
                               (BREAK-EVAL (BREAK-SKIP1 X))
                               (*FORM (CDR X))
                               (COND (BTV (CDR X))
                                     (T (SETQ X (CDR X)) (GO LOOP])
  
(BREAK-SKIP1
  [LAMBDA (X)
          (PROG NIL
           LOOP (COND ((NULL (SETQ X (CDR X))) (RETURN NIL))
                      ((EQ (CAAR X) '*FORM)
                        (SELECTQ
                          (CADAR X)
                          [(BREAK11 SYSERROR)
                            (RETURN (CONS '**BREAK** (CDR X]
                          (GO LOOP)))
                      (T (GO LOOP])
  
(BREAK1
  (NLAMBDA L (APPLYSTK 'BREAK11 L (BINDENV L))))
  
(BREAK11
  [LAMBDA (BRKEXP BRKWHEN BRKFN BRKCOMS SYSERROR)
          ((FSUBR . COND)
            (*BRKFLG ((SUBR . EVAL) BRKEXP))
            (((FSUBR . PROG)
               ((*BR1 ((SUBR . IOTAB) 1 T))
                 (*BR2 ((SUBR . IOTAB) 5 T))
                 (*BRKFLG T))
               (RETURN (PROG (*BRKCOM *BRKEVAL *BRKTY
                                  (*BRKFLG T)
                                  (*BRKAL (BINDENV BRKEXP))
                                  !VALUE
                                  (BRKRS *RESETLST))
                             (OR (BREAK-EVAL BRKWHEN)
                                 (RETURN (BREAK-EVAL BRKEXP)))
                             (IOTAB 2 (IOTAB 4))
                        BREAK11LOOP
                             (AND (NEQ *RESETLST BRKRS) (RESET-DRAIN BRKRS))
                             (PRINT (LIST BRKFN 'BROKEN))
                        L    (SETQ *BRKTY (NULL BRKCOMS))
                             (SETQ *BRKCOM
                                   (COND (BRKCOMS (COM-READ BRKCOMS :))
                                         (T (BREAK-RECORD
                                              (COM-READ BRKCOMS :)))))
                             [SELECTQ *BRKCOM
                               [?= (OR SYSERROR
                                       (PRVARS1
                                         (*ARGLIST BRKFN)
                                         (PRVARS (*ARGLIST BRKFN) *BRKAL]
                               (! (GO* BREAKOUT))
                               (OK (RETURN (BREAK-EVAL BRKEXP)))
                               [GO (RETURN
                                     ((LAMBDA (*BRKV)
                                              (PRIN2 BRKFN)
                                              (PRIN1 " = ")
                                              (PRINT *BRKV))
                                       (BREAK-EVAL BRKEXP]
                               [RETURN
                                 (SETQ *BRKEVAL NIL)
                                 (RETURN
                                   (BREAK-EVAL (COM-READ BRKCOMS :]
                               (EVAL (SETQ *BRKEVAL NIL)
                                     (SETQ !VALUE (BREAK-EVAL BRKEXP))
                                     (PRINTL-SP BRKFN 'EVALUATED)
                                     (SETQ *BRKEVAL T))
                               (!EVAL
                                 (SETQ BRKCOMS
                                       (APPEND '(UB EVAL BR) BRKCOMS)))
                               (!OK (SETQ BRKCOMS
                                          (APPEND '(!EVAL OK) BRKCOMS)))
                               (!GO (SETQ BRKCOMS
                                          (APPEND '(!EVAL GO) BRKCOMS)))
                               (UB (AND (UNBREAK1 BRKFN) *BRKTY (PRINT BRKFN)))
                               (BR (REBREAK1 BRKFN))
                               (ARGS (OR SYSERROR (PRINT (*ARGLIST BRKFN))))
                               (BT (BREAK-BT *BRKAL))
                               (BTV (BREAK-BT *BRKAL T))
                               (COND
                                 ((AND (LITATOM *BRKCOM)
                                       (ASSOC *BRKCOM BREAKMACROS))
                                   (SETQ BRKCOMS
                                         (APPEND
                                           (CDR (ASSOC *BRKCOM BREAKMACROS))
                                           BRKCOMS)))
                                 (T
                               ((LAMBDA *BRKEVAL
                                  ((LAMBDA (*BRKV) (AND *BRKTY (PRINT *BRKV)))
                                    (BREAK-EVAL
                                      (COND
                                        ((AND (LISTP *BRKCOM)
                                              (MEMB (CAR *BRKCOM)
                                                    '(REDO HFIX)))
                                          (EVAL *BRKCOM))
                                        (T *BRKCOM))))))))]
                             (GO L))
                       (IOTAB 1 *BR1)
                       (IOTAB 5 *BR2))
               BREAKOUT
               (GO* BREAK11LOOP)
               (RESET])
  
(BT-PRINT
  [LAMBDA (X)
          (COND ((NLISTP X) (PRINT X))
                ((SELECTQ
                   (CAR X)
                   [*FORM (PRIN2L-SP
                            (CAR X)
                            (SELECTQ
                              (CADR X)
                              (PROG '*PROG)
                              (CDR X]
                   (PRIN2L-SP (CAR X) '= (CDR X])
  
(ERRORB
  (LAMBDA NIL (GO* ERRORSET) (RESET)))
  
(ERRORN
  (LAMBDA NIL LASTERRORN))
  
(ERRORSET
  (LAMBDA (ERRFORM ERRFLG ERRDONE ERRVAL)
          (SETQ ERRVAL
                (PROG ((ERRMARK *RESETLST))
                      (SETQ ERRFORM (LIST (EVAL ERRFORM)))
                      (SETQ ERRDONE T)
                      (RETURN ERRFORM)
                 ERRORSET
                      (AND (NEQ *RESETLST ERRMARK) (RESET-DRAIN ERRMARK))
                      (SETQ ERRDONE T)
                      (RETURN NIL)))
          (COND (ERRDONE ERRVAL) (T (RETURN ERRVAL)))))
  
(ERSETQ
  (NLAMBDA (ERSETX) (ERRORSET ERSETX T)))
  
(PRINTLEVEL-PUSH
  (LAMBDA (N)
          (PROG1 *RESETLST
                 (SETQ *RESETLST
                       (CONS (LIST 'PRINTLEVEL (PRINTLEVEL N)) *RESETLST)))))
  
(RESET-DRAIN
  (LAMBDA (RSMARK)
          (PROG (RSE)
                (OR (NULL RSMARK) (TAILP RSMARK *RESETLST) (RETURN))
           LOOP (COND ((AND *RESETLST (NEQ *RESETLST RSMARK))
                        (SETQ RSE (CAR *RESETLST))
                        (SETQ *RESETLST (CDR *RESETLST))
                        (ERRORSET RSE NIL)
                        (GO LOOP))))))
  
(HELP
  (LAMBDA (HELPX HELPY)
          (OUTUNIT (OUTUNIT T)
                   (TERPRI)
                   (PRIN1 (COND ((OR HELPX HELPY) "HELP:") (T "HELP!")))
                   (TERPRI)
                   (AND (OR HELPX HELPY) (PROGN (PRIN1 HELPX) (TERPRI)))
                   (AND HELPY (PROGN (PRIN1 HELPY) (TERPRI))))
          (BREAK11 NIL T 'HELP NIL T)))
  
(KWOTE
  [LAMBDA (X)
          (COND ((OR (NULL X) (NUMBERP X)) X)
                (T (LIST 'QUOTE X])
  
(NLSETQ
  (NLAMBDA (NLSETX) (ERRORSET NLSETX NIL)))
  
(PRVARS
  [LAMBDA (L AL)
          (COND ((NULL L) NIL)
                ((ATOM L) (EVSTK L AL))
                (T (CONS (EVSTK (CAR L) AL) (PRVARS (CDR L) AL])
  
(PRVARS1
  [LAMBDA (VARS VALS)
          (COND ((NULL VARS) NIL)
                ((NLISTP VARS) (PRIN2L-SP VARS '= VALS))
                (T (PRIN2L-SP (CAR VARS) '= (CAR VALS))
                   (PRVARS1 (CDR VARS) (CDR VALS])
  
(SYSERROR
  (LAMBDA (ERRTYPE FN ARG FORM *BRKFLG SYSERRMARG SYSERRTRUNC)
          (SETTOPVAL 'LASTERRORN ERRTYPE)
          [COND (ERRFLG (SETQ SYSERRMARG (IOTAB 7 1))
                        (SETQ SYSERRTRUNC (SYSFLAG 6 T))
                        (OUTUNIT
                          (OUTUNIT T)
                          (ERRORMESS ERRTYPE)
                          (PRIN2L-SP FN '- ARG))
                        (SYSFLAG 6 SYSERRTRUNC)
                        (IOTAB 7 SYSERRMARG]
          (GO* ERRORSET)
          (BREAK11 FORM T FN NIL T)))
  
)
(PRINT 'DEBUG1FNS)
(RPAQQ DEBUG1FNS
       (*ARGLIST BREAK-BT BREAK-EVAL BREAK-RECORD BREAK-SKIP BREAK-SKIP1 BREAK1 BREAK11 
         BT-PRINT ERRORB ERRORN ERRORSET ERSETQ HELP KWOTE NLSETQ 
         PRINTLEVEL-PUSH PRVARS PRVARS1 RESET-DRAIN SYSERROR))
(RPAQQ DEBUG1COMS DEBUG1-PACKAGE)
(RPAQ DEBUG1GENNR 6)
(PRINT 'DEBUG1VARS)
[RPAQQ DEBUG1VARS
       ((P (RPAQ *PRINTLEVEL 3)
           (RPAQ *BRKFLG NIL)
           (RPAQ LASTERRORN NIL)
           (RPAQ BREAKMACROS NIL)
           (RPAQ ERRFLG T]
(RPAQ *PRINTLEVEL 3)
(RPAQ *BRKFLG NIL)
(RPAQ LASTERRORN NIL)
(RPAQ BREAKMACROS NIL)
(RPAQ ERRFLG T)
STOP
