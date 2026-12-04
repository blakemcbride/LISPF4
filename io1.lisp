(FILEHEADER IO1)
(PRINT 'IO1-PACKAGE)
(PRINT '(VERSION 2))
(DEFINEQ
(-*-
  (FSUBR . QUOTE))
  
(COM-READ
  [NLAMBDA (COMS-- CH)
           (PROG ((COMS (EVAL COMS--)))
                 (COND ((NULL COMS)
                         (SETQ CH (PROMPTTEXT CH))
                         (SETQ COMS (READ))
                         (PROMPTTEXT CH)
                         (RETURN COMS))
                       (T (SET COMS-- (CDR COMS))
                          (RETURN (CAR COMS])
  
(FILE-IN
  (LAMBDA (FILE FN)
          ((LAMBDA (RDU RDE RDV)
                   (SETQ RDV (APPLY FN NIL))
                   (INUNIT RDU)
                   (XCALL 3 RDE)
                   RDV)
            (INUNIT (SETQ FILE (FILE-UNIT FILE)))
            (XCALL 3 (COND ((NUMBERP FILE) FILE) (T 0))))))
  
(FILE-UNIT
  (LAMBDA (F)
          (COND ((OR (EQ F T) (NUMBERP F)) F)
                ((CDR (SASSOC (MKSTRING F) *OPENFILES)))
                (T (SYSERROR 7 'FILE F NIL)))))
  
(INUNIT
  (LAMBDA (N) (IOTAB 1 N)))
  
(OUTUNIT
  (LAMBDA (N) (IOTAB 5 N)))
  
(PRIN1
  (LAMBDA (X FILE)
          (AND FILE (SETQ FILE (OUTUNIT (FILE-UNIT FILE))))
          (PRIN0 X)
          (AND FILE (OUTUNIT FILE))
          X))
  
(PRIN2
  (LAMBDA (X FILE)
          (AND FILE (SETQ FILE (OUTUNIT (FILE-UNIT FILE))))
          (PRIN0 X T)
          (AND FILE (OUTUNIT FILE))
          X))
  
(PRIN2L-SP
  (LAMBDA L
          (MAPC L '(LAMBDA (X) (PRIN2 X) (SPACES 1)))
          (TERPRI)))
  
(PRINT
  (LAMBDA (X FILE)
          (AND FILE (SETQ FILE (OUTUNIT (FILE-UNIT FILE))))
          (PRIN0 X T)
          (TERPRI)
          (AND FILE (OUTUNIT FILE))
          X))
  
(PRINTDEF
  (LAMBDA (X LEFT)
          (COND ((AND (FIXP LEFT) (GREATERP LEFT 0))
                  (SETQ LEFT (IOTAB 7 (ADD1 LEFT)))
                  (IOTAB 6 (IOTAB 7))
                  (PRIN0 X T T)
                  (IOTAB 7 LEFT))
                (T (PRIN0 X T T)))
          NIL))
  
(PRINTL
  (LAMBDA L (MAPC L 'PRIN1) (TERPRI)))
  
(PRINTL-SP
  (LAMBDA L
          (MAPC L '(LAMBDA (X) (PRIN1 X) (SPACES 1)))
          (TERPRI)))
  
(PRINTLENGTH
  (LAMBDA (N) (IOTAB 9 N)))
  
(PRINTLEVEL
  (LAMBDA (N M)
          (COND ((LISTP N) (SETQ M (CDR N)) (SETQ N (CAR N))))
          (AND (FIXP M)
               (IOTAB 9 (COND ((GREATERP M 0) M) (T 1000000))))
          (IOTAB 10 N)))
  
(PRINTPOS
  (LAMBDA (N) (IOTAB 6 N)))
  
(RATOM
  (LAMBDA (FILE)
          (COND (FILE (FILE-IN FILE '(SUBR . RATOM)))
                (T ((SUBR . RATOM))))))
  
(READ
  (LAMBDA (FILE)
          (COND (FILE (FILE-IN FILE '(SUBR . READ)))
                (T ((SUBR . READ))))))
  
(READC
  (LAMBDA (FILE)
          (COND (FILE (FILE-IN FILE '(SUBR . READC)))
                (T ((SUBR . READC))))))
  
(READPOS
  (LAMBDA (N) (IOTAB 2 N)))
  
(SPACES
  [LAMBDA (N FILE)
          (COND (FILE (OUTUNIT (OUTUNIT (FILE-UNIT FILE))
                               (IOTAB 6 (PLUS N (IOTAB 6))))
                      NIL)
                (T (IOTAB 6 (PLUS N (IOTAB 6))) NIL])
  
(TERPRI
  (LAMBDA (FILE)
          (COND (FILE (OUTUNIT (OUTUNIT (FILE-UNIT FILE)) ((SUBR . TERPRI))))
                (T ((SUBR . TERPRI))))
          NIL))
  
)
(PRINT 'IO1FNS)
(RPAQQ IO1FNS                                      (-*- COM-READ FILE-IN FILE-UNIT
                                                   INUNIT OUTUNIT 
                                                   PRIN1 PRIN2 PRIN2L-SP PRINT 
                                                   PRINTDEF PRINTL PRINTL-SP 
                                                   PRINTLENGTH PRINTLEVEL 
                                                   PRINTPOS RATOM READ READC
                                                   READPOS SPACES TERPRI))
(RPAQQ *OPENFILES NIL)
(RPAQQ IO1COMS IO1-PACKAGE)
(RPAQ IO1GENNR 3)
STOP
