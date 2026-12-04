(OR (GETD 'MATCH) (READFILE "match.lisp") (PRINT "match.lisp IS NEEDED HERE AND COULD NOT BE LOADED"))
(FILEHEADER IFDO)
(PRINT '(IF AND DO FUNCTIONS WRITTEN BY BLAKE MCBRIDE))
(PRINT '(VERSION 5))
(DEFINEQ
(COMP2
  [LAMBDA (F F2 P Q)
          (COND ((ATOM P) P)
                [(MATCH (LIST F '(? (0 T NIL Q T))) (CAR P))
                  (CONS (EVAL (LIST F2 (LIST 'QUOTE Q)))
                        (COMP2 F F2 (CDR P]
                [(AND (LISTP (CAR P))
                      (EQ (CAAR P) 'QUOTE)
                      (NULL (AND (LISTP (CADAR P))
                                (MEMB (CAR (CADAR P)) '(LAMBDA NLAMBDA)))))
                  (CONS (CAR P) (COMP2 F F2 (CDR P]
                ((CONS (COMP2 F F2 (CAR P)) (COMP2 F F2 (CDR P])
  
(COMPILE
  [LAMBDA (A)
          (MAPC A
                '(LAMBDA (A)
                         (PUTD A
                               (COMP2 'DO 'DO-C
                                 (COMP2 'IF 'IF-C
                                   (COMP2 'ITP 'ITP-C (GETD A])
  
(COMPILEN
  (NLAMBDA A (COMPILE A)))
  
(DO
  (NLAMBDA DO-ARG- (EVAL (DO-C DO-ARG-))))
  
(DO-C
  [LAMBDA (ARG)
          (PROG (EXPR (B 1)
                      (E 1)
                      (I 1)
                      RETE
                      (RETV (GENSYM))
                      LVARS AFTER BODY DIR)
                (SELECTQ
                  (CAR ARG)
                  ((WHILE UNTIL)
                    [SETQ EXPR
                          (IF (EQ 'WHILE (CAR ARG))
                              THEN
                              (CADR ARG)
                              ELSE
                              (LIST 'NULL (CADR ARG]
                    (SETQ BODY
                          (PROG NIL
                                (MAP (CDDR ARG)
                                     '(LAMBDA
                                        (ARG)
                                        (SET (SELECTQ
                                               (CAR ARG)
                                               ((RETURN RET) 'RETE)
                                               ((RETURNV RETV) 'RETV)
                                               (LVARS 'LVARS)
                                               (AFTER 'AFTER)
                                               (DO (RETURN (CDR ARG)))
                                               (RETURN ARG))
                                             (CADR ARG)))
                                     'CDDR)))
                    (RETURN (DOWHILE EXPR RETE RETV LVARS AFTER BODY)))
                  (FOR (SETQ BODY
                             (PROG NIL
                                   (MAP (CDR ARG)
                                        '(LAMBDA
                                           (ARG)
                                           (SET (SELECTQ
                                                  (CAR ARG)
                                                  ((COUNTV VAR) 'EXPR)
                                                  ((BEGINNING BEG) 'B)
                                                  ((ENDING END) 'E)
                                                  ((INCREMENT INC) 'I)
                                                  ((RETURN RET) 'RETE)
                                                  ((RETURNV RETV)
                                                    'RETV)
                                                  ((DIRECTION DIR)
                                                    'DIR)
                                                  (LVARS 'LVARS)
                                                  (AFTER 'AFTER)
                                                  (DO (RETURN
                                                        (CDR ARG)))
                                                  (RETURN ARG))
                                                (CADR ARG)))
                                        'CDDR)))
                       (OR EXPR (SETQ EXPR (GENSYM)))
                       (SETQ LVARS (CONS (LIST EXPR B) LVARS))
                       (AND (LISTP E)
                            (SETQ LVARS (CONS (LIST (GENSYM) E) LVARS))
                            (SETQ E (CAAR LVARS)))
                       (AND (NUMBERP I) (LESSP I 0) (NEQ DIR 'DOWN) (SETQ DIR 'NEG))
                       [SETQ AFTER
                             (COND ((NLISTP AFTER)
                                     (LIST 'SETQ EXPR
                                           (LIST
                                             (COND
                                               ((EQ 'DOWN DIR)
                                                 'DIFFERENCE)
                                               ('PLUS))
                                             EXPR I)))
                                   [(EQ 'PROGN (CAR AFTER))
                                     (APPEND AFTER
                                       (CONS (LIST 'SETQ EXPR
                                               (LIST
                                                 (COND
                                                   ((EQ 'DOWN DIR)
                                                     'DIFFERENCE)
                                                   ('PLUS))
                                                 EXPR I]
                                   ((LIST 'PROGN AFTER
                                          (LIST 'SETQ EXPR
                                            (LIST
                                              (COND
                                                ((EQ 'DOWN DIR)
                                                  'DIFFERENCE)
                                                ('PLUS))
                                              EXPR I]
                       (SETQ EXPR
                             (LIST (COND ((MEMB DIR '(DOWN NEG)) 'GEQ)
                                         ('LEQ))
                                   EXPR E))
                       (RETURN
                         (DOWHILE EXPR RETE RETV LVARS AFTER BODY)))
                  (RETURN (CONS 'PROGN ARG])
  
(DOWHILE
  (LAMBDA (EXPR RET VAR LVARS AFTER LIST)
          (SELECTQ RET
                   (LAST (APPEND
                           (LIST 'PROG
                                 (CONS VAR LVARS)
                                 'LOOP
                                 (LIST 'COND
                                       (LIST (LIST 'NULL EXPR)
                                             (LIST 'RETURN VAR))))
                           (APPEND
                             (REVERSE (CDR (REVERSE LIST)))
                             (LIST (LIST 'SETQ VAR (CAR (LAST LIST)))
                                   'AFTER AFTER
                                   '(GO LOOP)
                                   'END
                                   (LIST 'RETURN VAR)))))
                   (LIST (APPEND
                           (LIST 'PROG
                                 (CONS VAR LVARS)
                                 'LOOP
                                 (LIST 'COND
                                       (LIST (LIST 'NULL EXPR)
                                             (LIST 'RETURN
                                                   (LIST 'DREVERSE VAR)))))
                           (APPEND
                             (REVERSE (CDR (REVERSE LIST)))
                             (LIST (LIST 'SETQ VAR
                                         (LIST 'CONS (CAR (LAST LIST)) VAR))
                                   'AFTER AFTER
                                   '(GO LOOP)
                                   'END
                                   (LIST 'RETURN (LIST 'DREVERSE VAR))))))
                   (APPEND
                     (LIST 'PROG LVARS 'LOOP
                           (LIST 'COND
                                 (LIST (LIST 'NULL EXPR)
                                       (LIST 'RETURN RET))))
                     (APPEND
                       LIST
                       (LIST 'AFTER AFTER
                             '(GO LOOP)
                             'END
                             (LIST 'RETURN RET)))))))
  
(IF
  (NLAMBDA IF-ARGS- (EVAL (IF-C IF-ARGS-))))
  
(IF-C
  [LAMBDA (ARG)
          (PROG ((LEN (LENGTH ARG))
                  (IKL '(THEN ELSEIF ELSE THENRET))
                  (STATE 'INIT)
                  TOTALCOL COL)
                (COND [(AND (EQ LEN 2)
                            (NULL (MEMB (CADR ARG) IKL)))
                        (RETURN
                          (LIST 'COND (LIST (CAR ARG) (CADR ARG]
                      [[EVERY ARG
                              '(LAMBDA (XX) (NULL (MEMB XX IKL]
                        (RETURN
                          (LIST 'COND
                                (LIST (CAR ARG) (CADR ARG))
                                (CONS T (CDDR ARG]
                      (T (RETURN (IF-K ARG IKL])
  
(IF-K
  (LAMBDA (ARG IKL)
          (-*- THE KEYWORD FORM, READ LEFT TO RIGHT.
             PRED, THEN AND ITS FORMS OR THENRET, THEN ELSEIF OR ELSE.
             SEVERAL ITEMS BEFORE THEN ARE ONE CALL - (IF ZEROP N THEN ...) IS
             (IF (ZEROP N) THEN ...) - AND A CLAUSE WITH NO THEN RETURNS ITS
             PREDICATE. ANYTHING ELSE IS AN ERROR RATHER THAN A GUESS.)
          (PROG (CLS P C)
           PRED (SETQ P NIL)
           P1   (COND ((AND ARG (NULL (MEMB (CAR ARG) IKL)))
                        (SETQ P (CONS (CAR ARG) P))
                        (SETQ ARG (CDR ARG))
                        (GO P1)))
                (OR P (RETURN (SYSERROR 10 'IF ARG NIL)))
                (SETQ P (COND ((CDR P) (DREVERSE P)) (T (CAR P))))
                (SETQ C NIL)
                (COND ((EQ (CAR ARG) 'THENRET) (SETQ ARG (CDR ARG)) (GO ENDCL))
                      ((NEQ (CAR ARG) 'THEN) (GO ENDCL)))
                (SETQ ARG (CDR ARG))
           C1   (COND ((AND ARG (NULL (MEMB (CAR ARG) IKL)))
                        (SETQ C (CONS (CAR ARG) C))
                        (SETQ ARG (CDR ARG))
                        (GO C1)))
           ENDCL
                (SETQ CLS (CONS (CONS P (DREVERSE C)) CLS))
                (COND ((NULL ARG))
                      ((EQ (CAR ARG) 'ELSEIF) (SETQ ARG (CDR ARG)) (GO PRED))
                      ((EQ (CAR ARG) 'ELSE)
                        (AND (CDR ARG)
                             (SETQ CLS (CONS (CONS T (CDR ARG)) CLS))))
                      (T (RETURN (SYSERROR 10 'IF ARG NIL))))
                (RETURN (CONS 'COND (DREVERSE CLS))))))
  
(ITP
  (NLAMBDA ITP-ARG- (EVAL (ITP-C ITP-ARG-))))
  
(ITP-C
  [LAMBDA (ARG)
          (PROG (L R)
                (RETURN (COND ((ATOM ARG) ARG)
                              ((MATCH '(*) ARG)
                                (ITP-C (CAR ARG)))
                              ((MATCH
                                 '((?? (1 1 NIL L NIL OR)
                                       (LITATOM))
                                    =
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'SETQ (CAR L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    |
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'OR (ITP-C L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    &
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'AND (ITP-C L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    <
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'LESSP (ITP-C L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    >
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'GREATERP (ITP-C L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    <=
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'LEQ (ITP-C L) (ITP-C R)))
                              ((MATCH
                                 '((? (1 T NIL L T))
                                    >=
                                    (? (1 T NIL R T)))
                                 ARG)
                                (LIST 'GEQ (ITP-C L) (ITP-C R)))
                              [(SETQ L (ITP-B '(+ -) ARG))
                                (LIST (COND ((EQ (CAR L) '+) 'PLUS)
                                            (T 'DIFFERENCE))
                                      (ITP-C (CADR L))
                                      (ITP-C (CADDR L]
                              [(SETQ L (ITP-B '(* / \) ARG))
                                (LIST (COND ((EQ (CAR L) '*) 'TIMES)
                                            ((EQ (CAR L) '/) 'QUOTIENT)
                                            (T 'REMAINDER))
                                      (ITP-C (CADR L))
                                      (ITP-C (CADDR L]
                              (T (ITP-PT ARG])
  
(ITP-B
  [LAMBDA (OPS A)
          (PROG (P OP (I 0) (PREV '-) (X A) LEFT)
           LOOP (COND ((NLISTP X) (GO DONE)))
                (AND (MEMB (CAR X) OPS)
                     (NULL (MEMB PREV '(+ - * / \ ^)))
                     (CDR X)
                     (SETQ P I)
                     (SETQ OP (CAR X)))
                (SETQ PREV (CAR X))
                (SETQ X (CDR X))
                (SETQ I (ADD1 I))
                (GO LOOP)
           DONE (OR P (RETURN))
                (SETQ X A)
           LEFTL (COND ((GREATERP P 0)
                        (SETQ LEFT (CONS (CAR X) LEFT))
                        (SETQ X (CDR X))
                        (SETQ P (SUB1 P))
                        (GO LEFTL)))
                (RETURN (LIST OP (DREVERSE LEFT) (CDR X])
  
(ITP-PF
  [LAMBDA (A)
          (PROG (F)
                (COND ((AND (EQ (CAR A) '-) (CDR A))
                        (SETQ F (ITP-PF (CDR A)))
                        (RETURN (CONS (LIST 'MINUS (CAR F)) (CDR F)))))
                (SETQ F (ITP-C (CAR A)))
                (SETQ A (CDR A))
                (COND ((AND (EQ (CAR A) '^) (CDR A))
                        (SETQ A (ITP-PF (CDR A)))
                        (RETURN (CONS (LIST 'EXPT F (CAR A)) (CDR A)))))
                (RETURN (CONS F A])
  
(ITP-PT
  [LAMBDA (A)
          (PROG (F)
                (SETQ F (ITP-PF A))
                (RETURN (COND ((CDR F)
                                (LIST 'TIMES (CAR F) (ITP-PT (CDR F))))
                              (T (CAR F])
  
)
(PRINT 'IFDOFNS)
(RPAQQ IFDOFNS
       (COMP2 COMPILE COMPILEN DO DO-C DOWHILE IF IF-C IF-K ITP ITP-B ITP-C ITP-PF 
              ITP-PT))
(RPAQQ IFDOCOMS (IF AND DO FUNCTIONS WRITTEN BY BLAKE MCBRIDE))
(RPAQ IFDOGENNR 5)
STOP
