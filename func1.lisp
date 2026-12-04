(FILEHEADER FUNC1)
(PRINT 'FUNC1-PACKAGE)
(PRINT '(VERSION 4))
(DEFINEQ
(DE
  (NLAMBDA L (PUTD (CAR L) (CONS 'LAMBDA (CDR L))) (CAR L)))
  
(DEFINE
  [LAMBDA (X)
          (COND ((NULL X) NIL)
                (T (CONS ((LAMBDA
                            (Y CY)
                            [COND [(ATOM Y)
                                    (HELP (CONS Y
                                            '(- INCORRECT DEFINING FORM]
                                  (T (COND ((GETD CY)
                                             (VIRGINFN CY T)))
                                     (PUTD CY
                                           (COND
                                             [(NULL (CDDR Y)) (CADR Y]
                                             (T (CONS 'LAMBDA (CDR Y]
                            (CAR Y))
                           (CAR X)
                           (CAAR X))
                         (DEFINE (CDR X])
 
(DEFUN
  (NLAMBDA L (PUTD (CAR L) (CONS 'LAMBDA (CDR L))) (CAR L)))

(DF
  (NLAMBDA L (PUTD (CAR L) (CONS 'NLAMBDA (CDR L))) (CAR L)))
  
(DM
  (NLAMBDA L
           [PUTD (CAR L)
                 (LIST 'NLAMBDA '$MACRO$
                       (LIST 'EVAL
                             (LIST (CONS 'LAMBDA
                                         (CONS
                                           (LIST (CADR L))
                                           (CDDR L)))
                                   '$MACRO$]
           (CAR L)))
  
(GETD
  (LAMBDA (FN) (AND (NULL LDFLG) ((SUBR . GETD) FN))))
  
(VIRGINFN
  (LAMBDA (X FLG)
          (COND (FLG (AND (UNBREAK1 X) (PRINTL-SP X 'UNBROKEN))
                     (AND (UNADVISE1 X) (PRINTL-SP X 'UNADVISED))))
          (OR (GETPROP X 'VIRGINFN) ((SUBR . GETD) X))))
  
)
(PRINT 'FUNC1FNS)
(RPAQQ FUNC1FNS (DE DEFINE DEFUN DF DM GETD VIRGINFN))
(RPAQQ FUNC1COMS FUNC1-PACKAGE)
(RPAQ FUNC1GENNR 5)
(PRINT 'FUNC1VARS)
[RPAQQ FUNC1VARS
       ((P (COND ((NULL ((SUBR . GETD) 'CURFILE))
                   (RPAQ CURFNS NIL)
                   (RPAQ CURFILEFNS 'CURFNS)
                   (PUTD 'PUTD
                         '(LAMBDA (FN DEF)
                                  (COND ((GETD FN)
                                          (SAVEDEF FN)
                                          (PRINTL-SP FN 'REDEFINED)))
                                  (PUTPROP FN 'FNCELL DEF)
                                  (SET CURFILEFNS
                                       (ADDLIST FN (EVAL CURFILEFNS)))
                                  DEF))))
           (RPAQ LDFLG]
(COND ((NULL ((SUBR . GETD) 'CURFILE)) (RPAQ CURFNS NIL) (RPAQ CURFILEFNS 
'CURFNS) (PUTD 'PUTD '(LAMBDA (FN DEF) (COND ((GETD FN) (SAVEDEF FN) (
PRINTL-SP FN 'REDEFINED))) (PUTPROP FN 'FNCELL DEF) (SET CURFILEFNS (ADDLIST 
FN (EVAL CURFILEFNS))) DEF))))
(RPAQ LDFLG)
STOP
