(FILEHEADER BASIC2)
(PRINT 'BASIC2-PACKAGE)
(PRINT '(VERSION 11))
(DEFINEQ
(*
  (FSUBR . QUOTE))
  
(+
  (SUBR . PLUS))
  
(-
  [LAMBDA ARGS
          (COND (((SUBR . EQUAL) 1 ((SUBR . LENGTH) ARGS))
                  ((SUBR . DIFFERENCE) 0 ((SUBR . CAR) ARGS)))
                (T (PROG ((DIFFX ((SUBR . CAR) ARGS)))
                         (SETQ ARGS ((SUBR . CDR) ARGS))
                    LP   (COND (((SUBR . NULL) ARGS) (RETURN DIFFX)))
                         (SETQ DIFFX ((SUBR . DIFFERENCE) DIFFX ((SUBR . CAR) ARGS)))
                         (SETQ ARGS ((SUBR . CDR) ARGS))
                         (GO LP])
  
(/
  [LAMBDA ARGS
          (PROG ((QUOTX ((SUBR . CAR) ARGS)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
           LP   (COND (((SUBR . NULL) ARGS) (RETURN QUOTX)))
                (SETQ QUOTX ((SUBR . QUOTIENT) QUOTX ((SUBR . CAR) ARGS)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(<
  [LAMBDA ARGS
          (PROG NIL
           LP   (COND (((SUBR . NULL) ((SUBR . CDR) ARGS)) (RETURN T))
                      (((SUBR . NULL) ((SUBR . LESSP) ((SUBR . CAR) ARGS)
                                                      ((SUBR . CADR) ARGS)))
                        (RETURN NIL)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(<=
  [LAMBDA ARGS
          (PROG NIL
           LP   (COND (((SUBR . NULL) ((SUBR . CDR) ARGS)) (RETURN T))
                      (((SUBR . GREATERP) ((SUBR . CAR) ARGS)
                                          ((SUBR . CADR) ARGS))
                        (RETURN NIL)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(=
  [LAMBDA ARGS
          (PROG NIL
           LP   (COND (((SUBR . NULL) ((SUBR . CDR) ARGS)) (RETURN T))
                      (((SUBR . NULL) ((SUBR . EQUAL) ((SUBR . CAR) ARGS)
                                                      ((SUBR . CADR) ARGS)))
                        (RETURN NIL)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(>
  [LAMBDA ARGS
          (PROG NIL
           LP   (COND (((SUBR . NULL) ((SUBR . CDR) ARGS)) (RETURN T))
                      (((SUBR . NULL) ((SUBR . GREATERP) ((SUBR . CAR) ARGS)
                                                         ((SUBR . CADR) ARGS)))
                        (RETURN NIL)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(>=
  [LAMBDA ARGS
          (PROG NIL
           LP   (COND (((SUBR . NULL) ((SUBR . CDR) ARGS)) (RETURN T))
                      (((SUBR . LESSP) ((SUBR . CAR) ARGS)
                                       ((SUBR . CADR) ARGS))
                        (RETURN NIL)))
                (SETQ ARGS ((SUBR . CDR) ARGS))
                (GO LP])
  
(ABS
  (LAMBDA (X)
          (COND ((NUMBERP X) (TIMES X (SIGN X))) (T (SYSERROR 7 'ABS X NIL)))))
  
(ADD1VAR
  [NLAMBDA (ADD1X) (SET ADD1X (ADD1 (EVAL ADD1X])
  
(ADDPROP
  [LAMBDA (A IND S FLAG)
          (PUTPROP A IND
                   (PROG ((TEMP (GETPROP A IND)))
                         (RETURN
                           (COND ((NLISTP TEMP) (LIST S))
                                 (FLAG (CONS S TEMP))
                                 (T (NCONC1 TEMP S])
  
(APPEND
  (LAMBDA APPL
          (COND ((NULL (CDR APPL))
                  (PROG ((X (CAR APPL)) R P)
                        (SETQ R (SETQ P (CONS NIL NIL)))
                   LP   (COND ((NLISTP X) (RPLACD P X) (RETURN (CDR R))))
                        (RPLACD P (CONS (CAR X) NIL))
                        (SETQ P (CDR P))
                        (SETQ X (CDR X))
                        (GO LP)))
                ((NULL (CDDR APPL))
                  ((SUBR . APPEND) (CAR APPL) (CADR APPL)))
                (T ((SUBR . APPEND) (CAR APPL) (APPLY 'APPEND (CDR APPL)))))))
  
(APPLY*
  (LAMBDA (FN . L) (APPLYSTK FN L (BINDENV FN))))
  
(ARG
  (NLAMBDA (ARGV ARGM) (CAR (NTH (EVAL ARGV) (EVAL ARGM)))))
  
(ATTACH
  (LAMBDA (X Y)
          (COND ((NULL Y) (CONS X NIL))
                ((NLISTP Y) (SYSERROR 8 'ATTACH Y NIL))
                (T (RPLACD Y (CONS (CAR Y) (CDR Y))) (RPLACA Y X)))))
  
(BOUNDP
  [LAMBDA (BOUNDPX)
          (OR (NULL (NULL (STRINGP BOUNDPX)))
              (NULL (NULL (NUMBERP BOUNDPX)))
              (AND (LITATOM BOUNDPX)
                   (OR (NULL (NULL (ASSOC BOUNDPX (ALIST))))
                       (NEQ (CAR BOUNDPX) 'NOBIND])
  
(CLOCK
  (LAMBDA (N) (COND ((NULL N) ((SUBR . CLOCK))) (T (XCALL 6 N)))))
  
(CHANGEPROP
  [LAMBDA (A P PR)
          (AND (LITATOM A)
               (PROG ((L (GETPROPLIST A)))
                     (AND (NLISTP L) (RETURN))
                LOOP (AND (EQ P (CAR L))
                          (RPLACA L PR)
                          (RETURN A))
                     (AND (NLISTP (SETQ L (CDR L))) (RETURN))
                     (AND (NLISTP (SETQ L (CDR L))) (RETURN))
                     (GO LOOP])
  
(COPY
  (LAMBDA (X) (SUBPAIR NIL NIL X)))
  
(DEFLIST
  [LAMBDA (L PROP)
          (MAPC L
                '(LAMBDA (X) (PUTPROP (CAR X) PROP (CADR X])
  
(DOCOLLECT
  [LAMBDA (ITEM LST)
          (-*- LMM: "30-SEP-76 13:03:33")
          (COND ((NLISTP LST)
                  (RPLACD (SETQ LST (LIST ITEM)) LST))
                (T (CDR (RPLACD LST (CONS ITEM (CDR LST])
  
(DREMOVE
  [LAMBDA (X L)
          (COND ((ATOM L) NIL)
                [(EQ X (CAR L))
                  (COND ((CDR L)
                          (RPLACA L (CADR L))
                          (RPLACD L (CDDR L))
                          (DREMOVE X L]
                (T (PROG ((Z L))
                    LP   [COND ((ATOM (CDR L)) (RETURN Z))
                               ((EQ X (CADR L))
                                 (RPLACD L (CDDR L)))
                               (T (SETQ L (CDR L]
                         (GO LP])
  
(DREVERSE
  (LAMBDA (L)
          (PROG ((L1 L) Y Z)
           LP   [COND ((ATOM (SETQ Y L))
                        (COND ((OR (NULL Z) (NULL (CDR Z)))
                                (RETURN Z))
                              ((NULL (CDDR Z))
                                (SETQ Y (CAR L1))
                                (RPLACA L1 (CAR Z))
                                (RPLACA Z Y)
                                (RPLACD L1 Z)
                                (RPLACD Z NIL)
                                (RETURN L1))
                              (T (RPLACD
                                   (NTH Z (SUB1 (LENGTH Z)))
                                   Z)
                                 (SETQ Y (CAR L1))
                                 (RPLACA L1 (CAR Z))
                                 (RPLACA Z Y)
                                 (RPLACD L1 (CDR Z))
                                 (RPLACD Z NIL)
                                 (RETURN L1]
                (SETQ L (CDR L))
                (SETQ Z (RPLACD Y Z))
                (GO LP))))
  
(DSORT
  (LAMBDA (DATA COMPAREFN)
          (PROG ((SORTTMP1 DATA) (SORTTMP2 (CONS)) (ENV (BINDENV DATA)))
           L2   (COND ((LISTP SORTTMP1)
                        [SETQ SORTTMP1
                              (CDR (RPLACA SORTTMP1
                                     (LIST (CAR SORTTMP1]
                        (GO L2))
                      ((NLISTP DATA) (RETURN DATA))
                      ((EQ COMPAREFN T) (SETQ COMPAREFN 'ALPHORDER))
                      ((NULL COMPAREFN) (SETQ COMPAREFN 'ALPHORDER)))
           L1   (COND [(NLISTP (CDR DATA))
                        (RETURN
                          (RPLACA
                            (RPLACD DATA (CDAR DATA))
                            (CAAR DATA]
                      (T (SETQ SORTTMP1 DATA)))
           LOOP (AND (LISTP SORTTMP1)
                     (LISTP (CDR SORTTMP1))
                     (PROGN (MERGE--- SORTTMP2
                              (CAR SORTTMP1)
                              (CADR SORTTMP1)
                              COMPAREFN
                              ENV)
                            [RPLACD SORTTMP1
                              (SETQ SORTTMP1
                                    (CDDR (RPLACA SORTTMP1
                                            (CDR SORTTMP2]
                            (GO LOOP)))
                (GO L1))))
  
(DSUBST
  (LAMBDA (NEW OLD SOURCE)
          [COND ((LISTP SOURCE)
                  [COND ((EQUAL OLD (CAR SOURCE))
                          (RPLACA SOURCE (COPY NEW)))
                        (T (DSUBST NEW OLD (CAR SOURCE]
                  (COND ((EQUAL OLD (CDR SOURCE))
                          (RPLACD SOURCE (COPY NEW)))
                        (T (DSUBST NEW OLD (CDR SOURCE]
          SOURCE))
  
(ENDCOLLECT
  [LAMBDA (LST TAIL)
          (COND ((NULL LST) TAIL)
                (T (PROG1 (CDR LST) (RPLACD LST TAIL])
  
(EQLENGTH
  [LAMBDA (X N)
          (-*- GENERATED BY PAATERN MATCH. INCLUDED SO USER CAN LOAD CODE THAT 
             HAS BEEN DWIMIFIED AND OR COMPILED INTO A NONCLISP SYSTEM AND RUN 
             IT.)
          (COND ((LESSP N 0) NIL)
                ((ZEROP N) (NLISTP X))
                (T (AND (LISTP (SETQ X (NTH X N)))
                        (NLISTP (CDR X])
  
(EVERY
  (LAMBDA (X FN1 FN2 ENV MAPDONE MAPVAL)
          (OR ENV (SETQ ENV (BINDENV X)))
          (SETQ MAPVAL
                (PROG NIL
                 A    (COND ((NLISTP X) (SETQ MAPDONE T) (RETURN T))
                            ((APPLYSTK FN1 (LIST (CAR X) X) ENV)
                              (SETQ X
                                    (COND ((NULL FN2) (CDR X))
                                          (T (APPLYSTK FN2 (LIST X) ENV))))
                              (GO A))
                            (T (SETQ MAPDONE T) (RETURN)))))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(EXPT
  [LAMBDA (M N)
          (PROG ((R 1) NEG)
                (OR (FIXP N)
                    (RETURN (OR (XCALL 7 (LIST M N)) (SYSERROR 8 'EXPT N NIL))))
                (AND (LESSP N 0) (SETQ NEG T) (SETQ N (MINUS N)))
           LOOP (COND ((ZEROP N)
                        (RETURN (COND (NEG (QUOTIENT 1.0 R))
                                      (T R)))))
                (AND (EQ (REMAINDER N 2) 1) (SETQ R (TIMES R M)))
                (SETQ N (QUOTIENT N 2))
                (AND (GREATERP N 0) (SETQ M (TIMES M M)))
                (GO LOOP])
  
(FIX
  (LAMBDA (N)
          (COND ((NUMBERP N) (CAR (IQUOREM N 1))) (T (SYSERROR 7 'FIX N NIL)))))
  
(FLOAT
  (LAMBDA (N) (QUOTIENT N 1.)))
  
(ERRORMESS
  (LAMBDA (U)
          (COND ((LISTP U)
                  ((SUBR . ERRORMESS) (CAR U))
                  (AND (CDR U) (PRINT (CADR U))))
                (T ((SUBR . ERRORMESS) U)))))
  
(GCGAG
  (LAMBDA (X) (SYSFLAG 1 (COND (X T)))))
  
(GENSYM
  (LAMBDA (CHAR)
          (COND ((NULL CHAR) ((SUBR . GENSYM)))
                (T (PACK (CONS CHAR (CDR (UNPACK ((SUBR . GENSYM))))))))))
  
(GEQ
  (LAMBDA (A B) (NULL (LESSP A B))))
  
(GETDQ
  (NLAMBDA (FN) (GETD FN)))
  
(GETLIS
  [LAMBDA (X PROPS)
          (-*- WT: "31-MAY-79 22:25")
          (PROG [(Z (COND ((LITATOM X) (GETPROPLIST X)) (T X]
           LP   (RETURN (COND ((NLISTP Z) NIL)
                              ((MEMB (CAR Z) PROPS) Z)
                              (T [SETQ Z (CDR (LISTP (CDR Z]
                                 (GO LP])
  
(GETPROPLIST
  (LAMBDA (A)
          (COND ((LITATOM A) (CDR A)) (T (SYSERROR 7 'GETPROPLIST A NIL)))))
  
(GETTOPVAL
  (LAMBDA (ATM)
          (COND ((LITATOM ATM) (CAR ATM)) (T (SYSERROR 7 'GETTOPVAL ATM NIL)))))
  
(INTERSECTION
  (LAMBDA (X Y)
          (PROG ((R (CONS)) S)
           LP   (COND ((NLISTP X) (RETURN (CAR R)))
                      ([COND [(LITATOM (SETQ S (CAR X)))
                               (AND (MEMB S Y)
                                    (NULL (MEMB S (CAR R]
                             (T (AND (MEMBER S Y)
                                     (NULL (MEMBER S (CAR R]
                        (TCONC R S)))
                (SETQ X (CDR X))
                (GO LP))))
  
(LASTN
  (LAMBDA (L N)
          (PROG (X Y)
                (COND ((NLISTP L) (RETURN NIL))
                      ((NULL (SETQ X (NTH L N))) (RETURN)))
           LP   [COND ((NULL (SETQ X (CDR X)))
                        (RETURN (CONS Y L]
                (SETQ Y (NCONC1 Y (CAR L)))
                (SETQ L (CDR L))
                (GO LP))))
  
(LCONC
  [LAMBDA (P A)
          (PROG NIL
                (OR A (RETURN P))
                [AND (NLISTP P) (RETURN (CONS A (LAST A]
                [AND (NLISTP (CDR P))
                     (RPLACA P A)
                     (RETURN (RPLACD P (LAST A]
                (RPLACD (CDR P) A)
                (RETURN (RPLACD P (LAST A])
  
(LEQ
  (LAMBDA (A B) (NULL (GREATERP A B))))
  
(LISTGET
  (LAMBDA (LST PROP)
          (-*- LIKE GETP BUT WORKS ON LISTS, SEARCHING THEM TWO CDRS AT A TIME.)
          (PROG NIL
           LP   [COND ((NLISTP LST) (RETURN))
                      ((EQ (CAR LST) PROP) (RETURN (CADR LST]
                [SETQ LST (CDR (LISTP (CDR LST]
                (GO LP))))
  
(LISTGET1
  (LAMBDA (LST PROP)
          (-*- USED TO BE CALLED GET. LIKE LISTGET BUT ONLY SEARCHES ONE CDR AT 
             A TIME.)
          (PROG NIL
           LP   [COND ((NLISTP LST) (RETURN))
                      ((EQ (CAR LST) PROP) (RETURN (CADR LST]
                (SETQ LST (CDR LST))
                (GO LP))))
  
(LISTPUT
  (LAMBDA (LST PROP VAL)
          (-*- LIKE PUT BUT WORKS ON LISTS. INVERSE OF LISTGET)
          (PROG ((X (OR (LISTP LST) (SYSERROR 9 'LISTPUT LST NIL))) X0)
           LOOP (COND ((NLISTP (CDR X))
                        (-*- ODD PARITY - EITHER
                           (A B C)
                           OR
                           (A B C . D)
                           - DROP THRU AND ADD AT BEGINNING))
                      ((EQ (CAR X) PROP)
                        (-*- FOUND IT)
                        (RPLACA (CDR X) VAL)
                        (RETURN VAL))
                      ([LISTP (SETQ X (CDDR (SETQ X0 X]
                        (GO LOOP))
                      ((NULL X)
                        (-*- RAN OUT WITHOUT FINDING PROP ON EVEN PARITY. ADD AT 
                           END IF X IS NOT NIL, MEANS ENDED IN A NON-LIST 
                           FOLLOWING EVEN PARITY, E.G.
                           (A B . C)
                           SO DROP THROUGH AND ADD AT FRONT.)
                        (RPLACD (CDR X0) (LIST PROP VAL))
                        (RETURN VAL)))
           ADDFRONT
                [RPLNODE LST PROP
                  (CONS VAL (CONS (CAR LST) (CDR LST]
                (RETURN VAL))))
  
(LISTPUT1
  (LAMBDA (LST PROP VAL)
          (-*- USED TO BE CALLED PUTL. LIKE LISTPUT BUT ONLY SEARCHES ONE CDR AT 
             A TIME. INVERSE OF LISTGET1)
          (PROG [(X (OR (LISTP LST) (SYSERROR 9 'LISTPUT1 LST NIL]
           LP   (COND [(NLISTP X)
                        (-*- NOTE NO CHECKS FOR LISTS ENDING IN DOTTED PAIRS.)
                        (NCONC LST (LIST PROP VAL))
                        (RETURN VAL))
                      ((EQ (CAR X) PROP)
                        [COND ((CDR X) (RPLACA (CDR X) VAL))
                              (T (RPLACD X (LIST VAL]
                        (RETURN VAL)))
                (SETQ X (CDR X))
                (GO LP))))
  
(LOGOUT
  (SUBR . EXIT))
  
(LSUBST
  [LAMBDA (NEW OLD EXPR)
          (-*- LMM "16-FEB-82 22:11")
          (-*- SUBSTITUTES X AS A SEGMENT FOR Y IN Z. E.G. LSUBST
             ((A B) Y (X Y Z))
             IS
             (X A B Z)
             NOT MEANINGFUL FOR Y AN ATOM AND CDR OF A LIST. IF X IS NIL, 
             OPERATION EFFECTIVELY DELETES Y, I.E. PRODUCES A COPY WITHOUT Y 
             IN IT.)
          (COND ((NULL EXPR) NIL)
                ((NLISTP EXPR)
                  (COND ((EQ OLD EXPR) NEW) (T EXPR)))
                [(EQUAL OLD (CAR EXPR))
                  (NCONC (COPY NEW) (LSUBST NEW OLD (CDR EXPR]
                (T (CONS (LSUBST NEW OLD (CAR EXPR))
                         (LSUBST NEW OLD (CDR EXPR])
  
(MAP2C
  (LAMBDA (MAPX MAPY MAPFN1 MAPFN2 MAPDONE MAPVAL)
          (SETQ MAPVAL
                (PROG NIL
                 LP   (COND ((OR (NLISTP MAPX) (NLISTP MAPY))
                              (SETQ MAPDONE T)
                              (RETURN)))
                      (APPLY* MAPFN1 (CAR MAPX) (CAR MAPY))
                      (COND (MAPFN2
                              (SETQ MAPX (APPLY* MAPFN2 MAPX))
                              (SETQ MAPY (APPLY* MAPFN2 MAPY)))
                            (T (SETQ MAPX (CDR MAPX))
                               (SETQ MAPY (CDR MAPY))))
                      (GO LP)))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(MAP2CAR
  (LAMBDA (MAPX MAPY MAPFN1 MAPFN2 MAPDONE MAPVAL)
          (SETQ MAPVAL
                (PROG (MAPL MAPE)
                 LP   (COND ((OR (NLISTP MAPX) (NLISTP MAPY))
                              (SETQ MAPDONE T)
                              (RETURN MAPL)))
                      (SETQ MAPE
                            (CONS (APPLY* MAPFN1 (CAR MAPX) (CAR MAPY))
                                  MAPE))
                      (COND (MAPL (RPLACD (CDR MAPE) (RPLACD MAPE)))
                            (T (SETQ MAPL MAPE)))
                      (COND (MAPFN2
                              (SETQ MAPY (APPLY* MAPFN2 MAPY))
                              (SETQ MAPX (APPLY* MAPFN2 MAPX)))
                            (T (SETQ MAPY (CDR MAPY))
                               (SETQ MAPX (CDR MAPX))))
                      (GO LP)))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(MAPCON
  (LAMBDA (MAPX MAPFN1 MAPFN2 MAPDONE MAPVAL)
          (SETQ MAPVAL
                (PROG (MAPL MAPE MAPY)
                 LP   (COND ((NLISTP MAPX) (SETQ MAPDONE T) (RETURN MAPL))
                            ((LISTP (SETQ MAPY (APPLY* MAPFN1 MAPX)))
                              (COND (MAPE (RPLACD MAPE MAPY))
                                    (T (SETQ MAPL (SETQ MAPE MAPY))))
                              (PROG NIL
                               LP   (COND ((SETQ MAPY (CDR MAPE))
                                            (SETQ MAPE MAPY)
                                            (GO LP))))))
                      (SETQ MAPX
                            (COND (MAPFN2 (APPLY* MAPFN2 MAPX))
                                  (T (CDR MAPX))))
                      (GO LP)))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(MAPCONC
  (LAMBDA (MAPX MAPFN1 MAPFN2 MAPDONE MAPVAL)
          (SETQ MAPVAL
                (PROG (MAPL MAPE MAPY)
                 LP   (COND ((NLISTP MAPX) (SETQ MAPDONE T) (RETURN MAPL))
                            ((LISTP (SETQ MAPY (APPLY* MAPFN1 (CAR MAPX))))
                              (COND (MAPE (RPLACD MAPE MAPY))
                                    (T (SETQ MAPL (SETQ MAPE MAPY))))
                              (PROG NIL
                               LP   (COND ((SETQ MAPY (CDR MAPE))
                                            (SETQ MAPE MAPY)
                                            (GO LP))))))
                      (SETQ MAPX
                            (COND (MAPFN2 (APPLY* MAPFN2 MAPX))
                                  (T (CDR MAPX))))
                      (GO LP)))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(MAX
  (LAMBDA A
          (PROG ((B (CAR A)))
           LOOP (OR (SETQ A (CDR A)) (RETURN B))
                (OR (LESSP B (CAR A)) (GO LOOP))
                (SETQ B (CAR A))
                (GO LOOP))))
  
(MERGE
  [LAMBDA (A B COMPAREFN)
          (COND ((NLISTP B) A)
                ((NLISTP A) B)
                (T (ATTACH NIL B)
                   (MERGE---
                     (ATTACH NIL A)
                     (CDR A)
                     (CDR B)
                     (SELECTQ COMPAREFN
                       (NIL 'ALPHORDER)
                       (T '(LAMBDA (A B)
                                   (ALPHORDER
                                     (COND ((LISTP A) (CAR A)) (T A))
                                     (COND ((LISTP B) (CAR B)) (T B)))))
                       COMPAREFN)
                     (BINDENV A))
                   (RPLACD (RPLACA A (CADR A)) (CDDR A))
                   (RPLACD (RPLACA B (CAR A)) (CDR A])
  
(MERGE---
  (LAMBDA (MERGEROOT A B COMPAREFN ENV)
          (PROG NIL
           LOOP [COND ((NLISTP A) (RETURN (RPLACD MERGEROOT B)))
                      ((NLISTP B) (RETURN (RPLACD MERGEROOT A)))
                      [(COND (ENV (APPLYSTK COMPAREFN (LIST (CAR A) (CAR B)) ENV))
                             (T (APPLY* COMPAREFN (CAR A) (CAR B))))
                        (SETQ A
                              (PROG1 (CDR A)
                                     (RPLACD MERGEROOT (RPLACD A NIL]
                      (T (SETQ B
                               (PROG1
                                 (CDR B)
                                 (RPLACD MERGEROOT (RPLACD B NIL]
                (SETQ MERGEROOT (CDR MERGEROOT))
                (GO LOOP))))
  
(MIN
  (LAMBDA A
          (PROG ((B (CAR A)))
           LOOP (OR (SETQ A (CDR A)) (RETURN B))
                (OR (GREATERP B (CAR A)) (GO LOOP))
                (SETQ B (CAR A))
                (GO LOOP))))
  
(MINUS
  (LAMBDA (X)
          (COND ((NUMBERP X) (DIFFERENCE 0 X)) (T (SYSERROR 7 'MINUS X NIL)))))
  
(MINUSP
  (LAMBDA (X)
          (COND ((NUMBERP X) (LESSP X 0)) (T (SYSERROR 7 'MINUSP X NIL)))))
  
(MKATOM
  (LAMBDA (X) (PACK (LIST X))))
  
(MKSTRING
  (LAMBDA (X) (CONCAT X)))
  
(NLEFT
  (LAMBDA (L N TAIL)
          (-*- BVM: " 1-FEB-83 17:20")
          (-*- RETURNS TAIL OF L CONTAINING N ELEMENTS MORE THAN TAIL, E.G. IF 
             TAIL IS NIL
             (THE USUAL CASE)
             NLEFT
             ((A B C D E) 2)
             IS
             (D E)
             %. IF FOO IS
             (A B C D E)
             AND FIE IS
             (CDDDR FOO)
             ,
             (NLEFT FOO 1 FIE)
             IS
             (C D E)
             %.)
          (PROG ((X L) (Y L))
           LP   (COND ((ZEROP N) (GO LP1))
                      ((OR (EQ X TAIL) (NLISTP X)) (RETURN NIL)))
                (SETQ X (CDR X))
                (SUB1VAR N)
                (GO LP)
           LP1  (COND ((OR (EQ X TAIL) (NLISTP X)) (RETURN Y)))
                (SETQ X (CDR X))
                (SETQ Y (CDR Y))
                (GO LP1))))
  
(NOT
  (LAMBDA (X) (NULL X)))
  
(NOTANY
  (LAMBDA (SOMEX SOMEFN1 SOMEFN2)
          (NULL (SOME SOMEX SOMEFN1 SOMEFN2 (BINDENV SOMEX)))))
  
(NOTEVERY
  (LAMBDA (EVERYX EVERYFN1 EVERYFN2)
          (NULL (EVERY EVERYX EVERYFN1 EVERYFN2 (BINDENV EVERYX)))))
  
(NTHCHAR
  [LAMBDA (X N F)
          (PROG ((L (UNPACK X F)))
                (AND (LESSP N 0) (SETQ N (PLUS (LENGTH L) N 1)))
                (RETURN (CAR (NTH L N])
  
(PROPNAMES
  (LAMBDA (A)
          (AND (LITATOM A) (MAPCAR (GETPROPLIST A) 'QUOTE 'CDDR))))
  
(PUTASSOC
  (LAMBDA (KEY VAL L)
          (PROG NIL
                (OR (LISTP L) (RETURN (SYSERROR 9 'PUTASSOC L NIL)))
           LOOP (COND ((EQ KEY (CAAR L))
                        (RPLACD (CAR L) VAL)
                        (RETURN VAL))
                      ((NULL (CDR L))
                        (RPLACD L (LIST (CONS KEY VAL)))
                        (RETURN VAL)))
                (SETQ L (CDR L))
                (GO LOOP))))
  
(PUTDQ
  (NLAMBDA (FN DEF) (PUTD FN DEF) FN))
  
(PUTPROPS
  (NLAMBDA (X . L)
           (MAP L
                '(LAMBDA (A) (PUTPROP X (CAR A) (CADR A)))
                'CDDR)))
  
(QUIT
  (SUBR . EXIT))
  
(RATOMS
  [LAMBDA (A FILE RDTBL)
          (PROG (L X)
           B    (COND ((EQ (SETQ X (RATOM FILE RDTBL)) A)
                        (RETURN (CAR L)))
                      ((SETQ L (TCONC L X)) (GO B])
  
(RECLAIM
  (LAMBDA (N)
          ((SUBR . RECLAIM) (COND ((NUMBERP N) N) (T 0)))))
  
(REMAINDER
  [LAMBDA (A B)
          (COND ((NULL (NUMBERP A)) (SYSERROR 8 'REMAINDER A NIL))
                ((OR (NULL (NUMBERP B)) (ZEROP B)) (SYSERROR 8 'REMAINDER B NIL))
                (T (DIFFERENCE A (TIMES B (FIX (QUOTIENT A B])
  
(REMOVE
  (LAMBDA (X L L1)
          [MAPC L
                '(LAMBDA (A)
                         (OR (EQUAL A X) (SETQ L1 (CONS A L1]
          (REVERSE L1)))
  
(REMPROP
  [LAMBDA (A IND)
          (PROG ((TEMP A) FOUND)
           LOP  (COND ((NULL TEMP) (RETURN FOUND))
                      ((AND (CDR TEMP) (EQ (CADR TEMP) IND))
                        (RPLACD TEMP (CDDDR TEMP))
                        (SETQ FOUND IND)
                        (GO LOP))
                      (T (SETQ TEMP (CDDR TEMP)) (GO LOP])
  
(REMPROPLIST
  [LAMBDA (A L) (MAPC L '(NLAMBDA (B) (REMPROP A B])
  
(RPAQ
  [NLAMBDA (A B) (RPLACA A (EVSTK B (BINDENV A])
  
(RPAQQ
  (NLAMBDA (A B) (RPLACA A B)))
  
(RPLNODE
  (LAMBDA (X A D) (RPLACA X A) (RPLACD X D) X))
  
(RPLNODE2
  (LAMBDA (X Y) (RPLACA X (CAR Y)) (RPLACD X (CDR Y)) X))
  
(NCONC
  (LAMBDA NCL
          (COND ((NULL (CDDR NCL)) ((SUBR . NCONC) (CAR NCL) (CADR NCL)))
                (T ((SUBR . NCONC) (CAR NCL) (APPLY 'NCONC (CDR NCL)))))))
  
(RPLSTRING
  (LAMBDA (X N Y)
          (PROG (LX LY)
                (OR (STRINGP X) (SETQ X (MKSTRING X)))
                (OR (STRINGP Y) (SETQ Y (MKSTRING Y)))
                (SETQ LX (CAR (NLSETQ (NCHARS X))))
                (SETQ LY (CAR (NLSETQ (NCHARS Y))))
                (OR (AND LX LY (FIXP N))
                    (RETURN ((SUBR . RPLSTRING) X N Y)))
                (AND (LESSP N 0) (SETQ N (PLUS LX N 1)))
                (AND (GREATERP N 0)
                     (GREATERP (PLUS N LY -1) LX)
                     (RETURN (SYSERROR 9 'RPLSTRING Y NIL)))
                (RETURN ((SUBR . RPLSTRING) X N Y)))))
  
(RPT
  (LAMBDA (RPTN RPTX RPTD RPTV)
          (SETQ RPTV
                (PROG NIL
                 RPTLP
                      (COND ((GREATERP RPTN 0)
                              (SETQ RPTV (EVAL RPTX))
                              (SETQ RPTN (SUB1 RPTN))
                              (GO RPTLP)))
                      (SETQ RPTD T)
                      (RETURN RPTV)))
          (COND (RPTD RPTV) (T (RETURN RPTV)))))
  
(RPTQ
  (NLAMBDA RPTL
           ((LAMBDA (RPTN RPTV RPTF RPTD)
                    (SETQ RPTV
                          (PROG NIL
                           RPTLP
                                (COND ((NULL (GREATERP RPTN 0))
                                        (SETQ RPTD T)
                                        (RETURN RPTV)))
                                (SETQ RPTF (CDR RPTL))
                           RPTL2
                                (COND (RPTF (SETQ RPTV (EVAL (CAR RPTF)))
                                            (SETQ RPTF (CDR RPTF))
                                            (GO RPTL2)))
                                (SETQ RPTN (SUB1 RPTN))
                                (GO RPTLP)))
                    (COND (RPTD RPTV) (T (RETURN RPTV))))
             (EVAL (CAR RPTL)))))
  
(RSTRING
  [LAMBDA (N)
          (PROG (RES)
                [SETQ RES
                      (PROG ((ST ""))
                            (SETQ N (OR N 75))
                            (MAPC '(%( %) %[ %] %" %' %%)
                                  '(LAMBDA (X) (CHTAB X 10)))
                            (READ)
                            (READPOS 1)
                       LOOP (AND (GEQ N (READPOS))
                                 (SETQ ST (CONCAT ST (READC)))
                                 (GO LOOP))
                            (SETQ ST (REVERSE (UNPACK ST)))
                       LOOP2
                            (AND (EQ '%  (CAR ST))
                                 (SETQ ST (CDR ST))
                                 (GO LOOP2))
                            (RETURN (LIST (PACK (REVERSE ST))))
                       ERRORSET
                            (RETURN NIL]
                (READPOS (ADD1 (IOTAB 4)))
                (MAP '(%( 2 %) 3 %[ 4 %] 5 %" 6 %' 7 %% 23)
                     '(LAMBDA (X) (CHTAB (CAR X) (CADR X)))
                     'CDDR)
                (COND ((NULL RES) (ERRORB)))
                (RETURN (CAR RES])
  
(SAVEDEF
  [LAMBDA (A P)
          (COND ((LISTP A) (MAPCAR A '(LAMBDA (X) (SAVEDEF X P))))
                (T (PROG ((PR (OR P 'EXPR)) (DEF (GETD A)))
                         (AND DEF
                              (NULL P)
                              (LISTP DEF)
                              (MEMB (CAR DEF) '(SUBR FSUBR))
                              (SETQ PR (CAR DEF)))
                         (AND DEF (PUTPROP A PR DEF) (RETURN PR])
  
(SETPROPLIST
  (LAMBDA (A L)
          (COND ((LITATOM A) (RPLACD A L) L)
                (T (SYSERROR 8 'SETPROPLIST A NIL)))))
  
(SETQQ
  (NLAMBDA L (APPLYSTK 'SET L (BINDENV L))))
  
(SETTOPVAL
  (LAMBDA (ATM VAL)
          (COND ((LITATOM ATM) (RPLACA ATM VAL) VAL)
                (T (SYSERROR 8 'SETTOPVAL ATM NIL)))))
  
(SIGN
  (LAMBDA (X)
          (COND ((ZEROP X) 0) ((LESSP 0 X) 1) (T -1))))
  
(SOME
  (LAMBDA (X FN1 FN2 ENV MAPDONE MAPVAL)
          (OR ENV (SETQ ENV (BINDENV X)))
          (SETQ MAPVAL
                (PROG NIL
                 A    (COND ((NLISTP X) (SETQ MAPDONE T) (RETURN))
                            ((APPLYSTK FN1 (LIST (CAR X) X) ENV)
                              (SETQ MAPDONE T)
                              (RETURN X))
                            (T (SETQ X
                                     (COND ((NULL FN2) (CDR X))
                                           (T (APPLYSTK FN2 (LIST X) ENV))))
                               (GO A)))))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(STREQUAL
  (LAMBDA (X Y) (AND (STRINGP X) (STRINGP Y) (EQUAL X Y))))
  
(SUB1VAR
  [NLAMBDA (SUB1X) (SET SUB1X (SUB1 (EVAL SUB1X])
  
(SUBLIS
  (LAMBDA (A S) (SUBPAIR (MAPCAR A 'CAR) (MAPCAR A 'CDR) S)))
  
(SUBSET
  (LAMBDA (L F1 F2 MAPDONE MAPVAL)
          (AND (NULL F2) (SETQ F2 'CDR))
          (SETQ MAPVAL
                (PROG ((A L) (ENV (BINDENV L)) R)
                 LOOP (COND ((LISTP A)
                              (AND (APPLYSTK F1 (LIST (CAR A)) ENV)
                                   (SETQ R (CONS (CAR A) R)))
                              (SETQ A (APPLYSTK F2 (LIST A) ENV))
                              (GO LOOP))
                            (T (SETQ MAPDONE T) (RETURN (DREVERSE R))))))
          (COND (MAPDONE MAPVAL) (T (RETURN MAPVAL)))))
  
(SETARG
  (NLAMBDA (ARGV ARGM ARGX)
           (CAR (RPLACA (NTH (EVAL ARGV) (EVAL ARGM)) (EVAL ARGX)))))
  
(SUBSTRING
  (LAMBDA (X N M)
          ((SUBR . SUBSTRING) (COND ((STRINGP X) X) (T (MKSTRING X))) N M)))
  
(SUBST
  (LAMBDA (X Y S)
          (PROG (R P)
                (COND ((NLISTP S)
                        (RETURN (COND ((AND Y (EQ Y S)) X) (T S)))))
                (SETQ R (SETQ P (CONS NIL NIL)))
           LP   (RPLACD P
                  (CONS (COND ((EQUAL Y (CAR S)) (COPY X))
                              ((LISTP (CAR S)) (SUBST X Y (CAR S)))
                              (T (CAR S)))
                        NIL))
                (SETQ P (CDR P))
                (SETQ S (CDR S))
                (COND ((LISTP S) (GO LP))
                      ((AND S (EQ Y S)) (RPLACD P (COPY X)))
                      (T (RPLACD P S)))
                (RETURN (CDR R)))))
  
(TIME
  (NLAMBDA TIMEL
           (COND ((NULL TIMEL) ((SUBR . TIME)))
                 (T ((LAMBDA (TIMEN TIMEC TIMEV)
                             (OR (AND (FIXP TIMEN) (GREATERP TIMEN 0))
                                 (SETQ TIMEN 1))
                             (SETQ TIMEC (CLOCK 2))
                             (RPT TIMEN '(SETQ TIMEV (EVAL (CAR TIMEL))))
                             (SETQ TIMEC (DIFFERENCE (CLOCK 2) TIMEC))
                             (PRIN1 (QUOTIENT TIMEC (TIMES TIMEN 1000.0)))
                             (PRIN1 " SECONDS")
                             (TERPRI)
                             TIMEV)
                      (EVAL (CADR TIMEL)))))))
  
(TCONC
  [LAMBDA (P A)
          (PROG ((B (LIST A)))
                [AND (NLISTP P) (RETURN (CONS B (LAST B]
                [AND (NLISTP (CDR P))
                     (RPLACA P B)
                     (RETURN (RPLACD P (LAST B]
                (RPLACD (CDR P) B)
                (RETURN (RPLACD P B])
  
(UNION
  (LAMBDA (X Y)
          (-*- LMM "31-DEC-78 14:47")
          (PROG (VAL)
           LP   [COND ((NLISTP X) (RETURN (ENDCOLLECT VAL Y)))
                      ([COND ((LITATOM (CAR X))
                               (NULL (MEMB (CAR X) Y)))
                             (T (NULL (MEMBER (CAR X) Y]
                        (SETQ VAL (DOCOLLECT (CAR X) VAL]
                (SETQ X (CDR X))
                (GO LP))))
  
(UNSAVEDEF
  [LAMBDA (A P)
          (COND ((LISTP A) (MAPCAR A '(LAMBDA (X) (UNSAVEDEF X P))))
                (T (PROG ((PR (OR P 'EXPR)) DEF)
                         (SETQ DEF (GETPROP A PR))
                         (AND DEF (PUTPROP A 'FNCELL DEF) (RETURN PR))
                         (RETURN '(NOTHING FOUND])
  
)
(PRINT 'BASIC2FNS)
(RPAQQ BASIC2FNS
       (* + - / < <= = > >= ABS ADD1VAR ADDPROP APPEND APPLY* ARG ATTACH BOUNDP 
          CHANGEPROP CLOCK COPY DEFLIST DOCOLLECT DREMOVE DREVERSE DSORT 
          DSUBST ENDCOLLECT EQLENGTH ERRORMESS EVERY EXPT FIX FLOAT GCGAG GENSYM GEQ GETDQ GETLIS 
          GETPROPLIST GETTOPVAL INTERSECTION LASTN LCONC LEQ LISTGET LISTGET1 
          LISTPUT LISTPUT1 LOGOUT LSUBST MAP2C MAP2CAR MAPCON MAPCONC MAX 
          MERGE MERGE--- MIN MINUS MINUSP MKATOM MKSTRING NCONC NLEFT NOT NOTANY 
          NOTEVERY NTHCHAR PROPNAMES PUTASSOC PUTDQ PUTPROPS QUIT RATOMS 
          RECLAIM REMAINDER REMOVE REMPROP REMPROPLIST RPAQ RPAQQ RPLNODE RPLNODE2 
          RPLSTRING RPT RPTQ RSTRING SAVEDEF SETARG SETPROPLIST SETQQ SETTOPVAL SIGN SOME STREQUAL 
          SUB1VAR SUBLIS SUBSET SUBST SUBSTRING TCONC TIME UNION UNSAVEDEF))
(RPAQQ BASIC2COMS BASIC2-PACKAGE)
(RPAQ BASIC2GENNR 11)
STOP
