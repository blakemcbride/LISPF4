(FILEHEADER ILISP)
(PRINT '(INTERLISP FUNCTIONS))
(PRINT '(VERSION 0))
(DEFINEQ
(ARGLIST
  (LAMBDA (FN)
          ((LAMBDA (DEF)
                   (COND ((NLISTP DEF) (ERROR "ARGS NOT AVAILABLE" FN))
                         ((EQ (CAR DEF) 'FSUBR) 'U)
                         ((EQ (CAR DEF) 'SUBR)
                           (SELECTQ (SUBRNARGS (CDR DEF))
                             (0 NIL)
                             (1 '(U))
                             (2 '(U V))
                             (3 '(U V W))
                             'U))
                         (T (CADR DEF))))
            (FNDEF FN))))
  
(ARGTYPE
  (LAMBDA (FN)
          (SELECTQ (FNTYP FN)
            ((EXPR SUBR) 0)
            ((FEXPR FSUBR) 1)
            ((EXPR* SUBR*) 2)
            ((FEXPR* FSUBR*) 3)
            NIL)))
  
(CAAAAR
  (LAMBDA (X) (CAR (CAAAR X))))
  
(CAAADR
  (LAMBDA (X) (CAR (CAADR X))))
  
(CAADAR
  (LAMBDA (X) (CAR (CADAR X))))
  
(CAADDR
  (LAMBDA (X) (CAR (CADDR X))))
  
(CADAAR
  (LAMBDA (X) (CAR (CDAAR X))))
  
(CADADR
  (LAMBDA (X) (CAR (CDADR X))))
  
(CADDAR
  (LAMBDA (X) (CAR (CDDAR X))))
  
(CADDDR
  (LAMBDA (X) (CAR (CDDDR X))))
  
(CDAAAR
  (LAMBDA (X) (CDR (CAAAR X))))
  
(CDAADR
  (LAMBDA (X) (CDR (CAADR X))))
  
(CDADAR
  (LAMBDA (X) (CDR (CADAR X))))
  
(CDADDR
  (LAMBDA (X) (CDR (CADDR X))))
  
(CDDAAR
  (LAMBDA (X) (CDR (CDAAR X))))
  
(CDDADR
  (LAMBDA (X) (CDR (CDADR X))))
  
(CDDDAR
  (LAMBDA (X) (CDR (CDDAR X))))
  
(CDDDDR
  (LAMBDA (X) (CDR (CDDDR X))))
  
(EQP
  (LAMBDA (X Y)
          (COND ((EQ X Y) T)
                ((AND (NUMBERP X) (NUMBERP Y)) (ZEROP (DIFFERENCE X Y))))))
  
(ERROR
  (LAMBDA (MESS1 MESS2 NOBREAK)
          (SETTOPVAL 'LASTERRORN 17)
          (COND (ERRFLG
                  (OUTUNIT (OUTUNIT T)
                           (COND ((OR MESS1 MESS2)
                                   (PRIN1 MESS1)
                                   (COND ((ATOM MESS1) (SPACES 1)) (T (TERPRI)))
                                   (COND ((STRINGP MESS2) (PRIN1 MESS2) (TERPRI))
                                         (T (PRINT MESS2))))
                                 (T (PRIN1 "ERROR") (TERPRI))))))
          (GO* ERRORSET)
          (COND (NOBREAK (RESET)) (T (BREAK11 NIL T 'ERROR NIL T)))))
  
(ERROR!
  (LAMBDA NIL (ERRORB)))
  
(EXPRP
  (LAMBDA (FN)
          (SETQ FN (FNDEF FN))
          (AND (LISTP FN) (NULL (MEMB (CAR FN) '(SUBR FSUBR))) T)))
  
(FNDEF
  (LAMBDA (FN) (COND ((LITATOM FN) (GETD FN)) (T FN))))
  
(FNSPREADP
  (LAMBDA (A) (OR (NULL A) (AND (LISTP A) (NULL (CDR (LAST A)))))))
  
(FNTYP
  (LAMBDA (FN)
          (SETQ FN (FNDEF FN))
          (COND ((NLISTP FN) NIL)
                ((EQ (CAR FN) 'LAMBDA)
                  (COND ((FNSPREADP (CADR FN)) 'EXPR) (T 'EXPR*)))
                ((EQ (CAR FN) 'NLAMBDA)
                  (COND ((FNSPREADP (CADR FN)) 'FEXPR) (T 'FEXPR*)))
                ((EQ (CAR FN) 'SUBR)
                  (COND ((EQ (SUBRNARGS (CDR FN)) 'N) 'SUBR*) (T 'SUBR)))
                ((EQ (CAR FN) 'FSUBR) 'FSUBR*)
                ((EQ (CAR FN) 'FUNARG) 'FUNARG))))
  
(IDIFFERENCE
  (LAMBDA (X Y) (DIFFERENCE (FIX X) (FIX Y))))
  
(IEQP
  (LAMBDA (N M) (EQP (FIX N) (FIX M))))
  
(IGEQ
  (LAMBDA (X Y) (AND (GEQ (FIX X) (FIX Y)) T)))
  
(IGREATERP
  (LAMBDA (X Y) (AND (GREATERP (FIX X) (FIX Y)) T)))
  
(ILEQ
  (LAMBDA (X Y) (AND (LEQ (FIX X) (FIX Y)) T)))
  
(ILESSP
  (LAMBDA (X Y) (AND (LESSP (FIX X) (FIX Y)) T)))
  
(IMAX
  (LAMBDA L (APPLY 'MAX (MAPCAR L 'FIX))))
  
(IMIN
  (LAMBDA L (APPLY 'MIN (MAPCAR L 'FIX))))
  
(IMINUS
  (LAMBDA (X) (MINUS (FIX X))))
  
(IPLUS
  (LAMBDA L (APPLY 'PLUS (MAPCAR L 'FIX))))
  
(IQUOTIENT
  (LAMBDA (X Y) (QUOTIENT (FIX X) (FIX Y))))
  
(IREMAINDER
  (LAMBDA (X Y) (REMAINDER (FIX X) (FIX Y))))
  
(ITIMES
  (LAMBDA L (APPLY 'TIMES (MAPCAR L 'FIX))))
  
(LDIFF
  (LAMBDA (X Y Z)
          (PROG (R P)
                (SETQ R (SETQ P (CONS NIL NIL)))
           LP   (COND ((EQ X Y) (RETURN (COND (Z (NCONC Z (CDR R))) (T (CDR R)))))
                      ((NLISTP X) (RETURN (ERROR "LDIFF: NOT A TAIL" Y))))
                (RPLACD P (CONS (CAR X) NIL))
                (SETQ P (CDR P))
                (SETQ X (CDR X))
                (GO LP))))
  
(LINELENGTH
  (LAMBDA (N) (IOTAB 8 N)))
  
(MKLIST
  (LAMBDA (X) (COND ((OR (LISTP X) (NULL X)) X) (T (LIST X)))))
  
(MOVD
  (LAMBDA (FROM TO COPYFLG)
          (PUTD TO (COND (COPYFLG (COPY (GETD FROM))) (T (GETD FROM))))
          TO))
  
(NARGS
  (LAMBDA (FN)
          (SETQ FN (FNDEF FN))
          (COND ((NLISTP FN) NIL)
                ((EQ (CAR FN) 'FSUBR) 1)
                ((EQ (CAR FN) 'SUBR)
                  (COND ((EQ (SETQ FN (SUBRNARGS (CDR FN))) 'N) 1) (T FN)))
                ((FNSPREADP (CADR FN)) (LENGTH (CADR FN)))
                (T 1))))
  
(RESETFORM
  (NLAMBDA RESETL
           (EVAL (CONS 'RESETLST
                       (CONS (LIST 'RESETSAVE (CAR RESETL)) (CDR RESETL))))))
  
(RESETLST
  (NLAMBDA RESETX
           ((LAMBDA (RESETM RESETV)
                    (SETQ RESETV (ERRORSET (CONS 'PROGN RESETX) ERRFLG))
                    (RESET-DRAIN RESETM)
                    (COND (RESETV (CAR RESETV)) (T (ERRORB))))
             *RESETLST)))
  
(RESETSAVE
  (NLAMBDA RESETX
           (COND ((LITATOM (CAR RESETX))
                   ((LAMBDA (RESETV)
                            (SETQ *RESETLST
                                  (CONS (LIST 'SETTOPVAL
                                              (KWOTE (CAR RESETX))
                                              (KWOTE (GETTOPVAL (CAR RESETX))))
                                        *RESETLST))
                            (SETTOPVAL (CAR RESETX) RESETV))
                     (EVAL (CADR RESETX))))
                 (T ((LAMBDA (RESETV RESETF)
                             (SETQ *RESETLST
                                   (CONS (COND ((CDR RESETX) (CADR RESETX))
                                               (T (LIST (CAR RESETF) (KWOTE RESETV))))
                                         *RESETLST))
                             RESETV)
                      (EVAL (CAR RESETX))
                      (COND ((EQ (CAAR RESETX) 'SETQ) (CADDR (CAR RESETX)))
                            (T (CAR RESETX))))))))
  
(RESETVAR
  (NLAMBDA (RESETA RESETN RESETF)
           (EVAL (LIST 'RESETLST (LIST 'RESETSAVE RESETA RESETN) RESETF))))
  
(SORT
  (LAMBDA (DATA COMPAREFN)
          (DSORT DATA
                 (COND ((EQ COMPAREFN T)
                         '(LAMBDA (A B)
                                  (ALPHORDER (COND ((LISTP A) (CAR A)) (T A))
                                             (COND ((LISTP B) (CAR B)) (T B)))))
                       (T COMPAREFN)))))
  
(STRPOS
  (LAMBDA (X Y START SKIP ANCHOR TAIL)
          (PROG (LX LY J)
                (OR (STRINGP X) (SETQ X (MKSTRING X)))
                (OR (STRINGP Y) (SETQ Y (MKSTRING Y)))
                (SETQ LX (NCHARS X))
                (SETQ LY (NCHARS Y))
                (COND ((NULL START) (SETQ START 1))
                      ((LESSP START 0) (SETQ START (PLUS LY START 1))))
                (AND (LESSP START 1) (RETURN NIL))
                (AND SKIP (SETQ SKIP (NTHCHAR SKIP 1)))
           OUTER
                (AND (GREATERP (PLUS START LX -1) LY) (RETURN NIL))
                (SETQ J 1)
           INNER
                (COND ((GREATERP J LX)
                        (RETURN (COND (TAIL (PLUS START LX)) (T START))))
                      ((OR (AND SKIP (EQ (NTHCHAR X J) SKIP))
                           (EQ (NTHCHAR X J) (NTHCHAR Y (PLUS START J -1))))
                        (SETQ J (ADD1 J))
                        (GO INNER)))
                (AND ANCHOR (RETURN NIL))
                (SETQ START (ADD1 START))
                (GO OUTER))))
  
(SUBRNARGS
  (LAMBDA (X)
          (COND ((SETQ X (SOME SUBRARGS '(LAMBDA (G) (MEMB X (CDR G))))) (CAAR X))
                (T 1))))
  
(SUBRP
  (LAMBDA (FN)
          (SETQ FN (FNDEF FN))
          (AND (LISTP FN) (MEMB (CAR FN) '(SUBR FSUBR)) T)))
  
(TAB
  (LAMBDA (POS MINSPACES FILE)
          (PROG (P)
                (AND FILE (SETQ FILE (OUTUNIT (FILE-UNIT FILE))))
                (SETQ P (SUB1 (PRINTPOS)))
                (COND ((EQ MINSPACES T)
                        (AND (LESSP P POS) (SPACES (DIFFERENCE POS P))))
                      ((GREATERP (PLUS P (OR MINSPACES 1)) POS)
                        (TERPRI)
                        (SPACES POS))
                      (T (SPACES (DIFFERENCE POS P))))
                (AND FILE (OUTUNIT FILE))
                (RETURN NIL))))
(ANTILOG
  (LAMBDA (X) (MATHFN 3 X NIL 'ANTILOG)))

(ARCCOS
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 8) (T 28)) X NIL 'ARCCOS)))

(ARCSIN
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 7) (T 27)) X NIL 'ARCSIN)))

(ARCTAN
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 9) (T 29)) X NIL 'ARCTAN)))

(ARCTAN2
  (LAMBDA (Y X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 10) (T 30)) Y X 'ARCTAN2)))

(CASECONV
  (LAMBDA (X LO FLG)
          (COND ((LISTP X)
                  (MAPCAR X (FUNCTION (LAMBDA (Y) (CASECONV Y LO FLG)))))
                ((OR (NULL X) (NUMBERP X)) X)
                (T (PROG (L R)
                         (SETQ L (CHCON X))
                         (SETQ R
                               (MAPCAR L
                                       (FUNCTION
                                         (LAMBDA (C)
                                                 (PROG1 (COND ((AND LO (NULL FLG) (GREATERP C 64) (LESSP C 91))
                                                                (PLUS C 32))
                                                              ((AND (OR FLG (NULL LO))
                                                                    (GREATERP C 96)
                                                                    (LESSP C 123))
                                                                (DIFFERENCE C 32))
                                                              (T C))
                                                        (SETQ FLG NIL))))))
                         (RETURN (COND ((STRINGP X)
                                         (APPLY 'CONCAT (MAPCAR R '(LAMBDA (C) (XCALL 10 C)))))
                                       (T (PACKC R)))))))))

(CHARACTER
  (LAMBDA (N)
          (COND ((AND (FIXP N) (GREATERP N 47) (LESSP N 58)) (DIFFERENCE N 48))
                (T (OR (AND (NUMBERP N) (XCALL 10 N)) (SYSERROR 7 'CHARACTER N NIL))))))

(CHCON
  (LAMBDA (X FLG)
          (PROG (R (I (NCHARS (SETQ X (MKSTRING X)))))
           LP   (COND ((ZEROP I) (RETURN R)))
                (SETQ R (CONS (XCALL 10 (SUBSTRING X I I)) R))
                (SETQ I (SUB1 I))
                (GO LP))))

(CHCON1
  (LAMBDA (X) (XCALL 10 (COND ((NUMBERP X) (MKSTRING X)) (T X)))))

(COS
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 5) (T 25)) X NIL 'COS)))

(COUNT
  (LAMBDA (X)
          (PROG ((N 0))
           LP   (COND ((NLISTP X) (RETURN N)))
                (SETQ N (PLUS N 1 (COUNT (CAR X))))
                (SETQ X (CDR X))
                (GO LP))))

(DSUBLIS
  (LAMBDA (ALST EXPR)
          (PROG (P)
                (COND ((NLISTP EXPR)
                        (RETURN (COND ((AND EXPR (SETQ P (ASSOC EXPR ALST))) (CDR P))
                                      (T EXPR)))))
                (RPLACA EXPR (DSUBLIS ALST (CAR EXPR)))
                (RPLACD EXPR (DSUBLIS ALST (CDR EXPR)))
                (RETURN EXPR))))

(EQMEMB
  (LAMBDA (X Y) (COND ((EQ X Y) T) ((AND (LISTP Y) (MEMB X Y)) T))))

(ERRORX
  (LAMBDA (ERXM) (SYSERROR (CAR ERXM) NIL (CADR ERXM) NIL)))

(FDIFFERENCE
  (LAMBDA (X Y) (DIFFERENCE (FLOAT X) Y)))

(FMAX
  (LAMBDA L (FLOAT (APPLY 'MAX L))))

(FMIN
  (LAMBDA L (FLOAT (APPLY 'MIN L))))

(FMINUS
  (LAMBDA (X) (FLOAT (MINUS X))))

(FPLUS
  (LAMBDA L (FLOAT (APPLY 'PLUS (CONS 0.0 L)))))

(FQUOTIENT
  (LAMBDA (X Y) (QUOTIENT (FLOAT X) Y)))

(FREMAINDER
  (LAMBDA (X Y)
          (SETQ X (FLOAT X))
          (DIFFERENCE X (TIMES Y (FLOAT (FIX (QUOTIENT X Y)))))))

(FTIMES
  (LAMBDA L (FLOAT (APPLY 'TIMES (CONS 1.0 L)))))

(GCD
  (LAMBDA (X Y)
          (PROG (R)
                (SETQ X (ABS (FIX X)))
                (SETQ Y (ABS (FIX Y)))
           LP   (COND ((ZEROP Y) (RETURN X)))
                (SETQ R (REMAINDER X Y))
                (SETQ X Y)
                (SETQ Y R)
                (GO LP))))

(L-CASE
  (LAMBDA (X FLG) (CASECONV X T FLG)))

(LDIFFERENCE
  (LAMBDA (X Y)
          (PROG (R)
           LP   (COND ((NLISTP X) (RETURN (DREVERSE R))))
                (OR (MEMBER (CAR X) Y) (SETQ R (CONS (CAR X) R)))
                (SETQ X (CDR X))
                (GO LP))))

(LLSH
  (LAMBDA (N M) (LOGOP 5 (LIST M) N 'LLSH)))

(LOG
  (LAMBDA (X) (MATHFN 2 X NIL 'LOG)))

(LOGAND
  (LAMBDA L (LOGOP 1 L -1 'LOGAND)))

(LOGOP
  (LAMBDA (OP L V FN)
          (PROG NIL
           LP   (COND ((NULL L) (RETURN V)))
                (SETQ V
                      (OR (AND (NUMBERP V)
                               (NUMBERP (CAR L))
                               (XCALL 9 (LIST OP (FIX V) (FIX (CAR L)))))
                          (SYSERROR 7 FN (COND ((NUMBERP V) (CAR L)) (T V)) NIL)))
                (SETQ L (CDR L))
                (GO LP))))

(LOGOR
  (LAMBDA L (LOGOP 2 L 0 'LOGOR)))

(LOGXOR
  (LAMBDA L (LOGOP 3 L 0 'LOGXOR)))

(LRSH
  (LAMBDA (N M) (LOGOP 5 (LIST (MINUS M)) N 'LRSH)))

(LSH
  (LAMBDA (N M) (LOGOP 4 (LIST M) N 'LSH)))

(MAPATOMS
  (LAMBDA (FN) (MAPC (OBLIST) FN)))

(MATHFN
  (LAMBDA (OP X Y FN)
          (OR (AND (NUMBERP X) (XCALL 8 (COND (Y (LIST OP X Y)) (T (LIST OP X)))))
              (SYSERROR 7 FN X NIL))))

(MOVD?
  (LAMBDA (FROM TO COPYFLG)
          (COND ((GETD TO) NIL) (T (MOVD FROM TO COPYFLG)))))

(NILL
  (LAMBDA L NIL))

(PACK*
  (LAMBDA L (PACK L)))

(PACKC
  (LAMBDA (L)
          (PROG (F)
                (SETQ F (SYSFLAG 4))
                (SYSFLAG 4 NIL)
                (SETQ L (PACK (MAPCAR L 'CHARACTER)))
                (SYSFLAG 4 F)
                (RETURN L))))

(PUTDQ?
  (NLAMBDA (FN DEF) (COND ((GETD FN) NIL) (T (PUTD FN DEF) FN))))

(RAND
  (LAMBDA (LOWER UPPER)
          (PROG (R)
                (SETQ RANDSTATE (XCALL 9 (LIST 6 RANDSTATE)))
                (SETQ R (QUOTIENT RANDSTATE 536870912.0))
                (RETURN (COND ((AND (FIXP LOWER) (FIXP UPPER))
                                (PLUS LOWER
                                      (FIX (TIMES R (ADD1 (DIFFERENCE UPPER LOWER))))))
                              (T (PLUS LOWER (TIMES R (DIFFERENCE UPPER LOWER)))))))))

(RANDSET
  (LAMBDA (X)
          (COND ((EQ X T) (SETQ RANDSTATE (REMAINDER (ABS (CLOCK 0)) 536870909)))
                ((FIXP X) (SETQ RANDSTATE X)))
          RANDSTATE))

(RESETVARS
  (NLAMBDA RESETX
           (EVAL (CONS 'RESETLST
                       (NCONC (MAPCAR (CAR RESETX)
                                      (FUNCTION
                                        (LAMBDA (V)
                                                (COND ((LISTP V) (CONS 'RESETSAVE V))
                                                      (T (LIST 'RESETSAVE V NIL))))))
                              (LIST (CONS 'PROG (CONS NIL (CDR RESETX)))))))))

(RSH
  (LAMBDA (N M) (LOGOP 4 (LIST (MINUS M)) N 'RSH)))

(SIN
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 4) (T 24)) X NIL 'SIN)))

(SMALLP
  (LAMBDA (X) (AND (FIXP X) X)))

(SQRT
  (LAMBDA (X) (MATHFN 1 X NIL 'SQRT)))

(STRPOSL
  (LAMBDA (A STR START NEG)
          (PROG (N)
                (SETQ STR (MKSTRING STR))
                (SETQ N (NCHARS STR))
                (OR START (SETQ START 1))
                (AND (LESSP START 0) (SETQ START (PLUS N START 1)))
           LP   (COND ((OR (GREATERP START N) (LESSP START 1)) (RETURN NIL))
                      ((EQ (NULL (MEMB (NTHCHAR STR START) A)) (AND NEG T))
                        (RETURN START)))
                (SETQ START (ADD1 START))
                (GO LP))))

(SUBATOM
  (LAMBDA (X N M) (MKATOM (SUBSTRING X N M))))

(TAN
  (LAMBDA (X RADIANSFLG)
          (MATHFN (COND (RADIANSFLG 6) (T 26)) X NIL 'TAN)))

(U-CASE
  (LAMBDA (X) (CASECONV X NIL NIL)))

(U-CASEP
  (LAMBDA (X)
          (COND ((LISTP X) (EVERY X 'U-CASEP))
                (T (NULL (SOME (CHCON X)
                               '(LAMBDA (C) (AND (GREATERP C 96) (LESSP C 123)))))))))

(CHTGET
  (LAMBDA (TYPES)
          (PROG (R (C 127))
           LP   (COND ((ZEROP C) (RETURN R)))
                (AND (MEMB (CHTAB (XCALL 10 C)) TYPES) (SETQ R (CONS C R)))
                (SETQ C (SUB1 C))
                (GO LP))))

(CHTSET
  (LAMBDA (LST FLG TYPE)
          (OR FLG
              (MAPC (CHTGET (LIST TYPE))
                    (FUNCTION (LAMBDA (C) (CHTAB (XCALL 10 C) 10)))))
          (MAPC LST
                (FUNCTION
                  (LAMBDA (C)
                          (CHTAB (COND ((NUMBERP C) (XCALL 10 C)) (T C))
                                 (COND ((EQ FLG 0) 10) (T TYPE))))))
          (CHTAB (XCALL 10 32) 1)
          NIL))

(ENDFILE
  (LAMBDA (FILE) (PRINT 'STOP FILE) (CLOSEF FILE)))

(ESCAPE
  (LAMBDA (FLG)
          (EQ (CHTAB (XCALL 10 37) (COND (FLG 23) (T 10))) 23)))

(FILEFNSLST
  (LAMBDA (FILE)
          (SETQ FILE (PACK (LIST FILE 'FNS)))
          (AND (BOUNDP FILE) (EVAL FILE))))

(GETBRK
  (LAMBDA NIL (CHTGET '(2 3 4 5 6 8))))

(GETSEPR
  (LAMBDA NIL (CHTGET '(1))))

(INFILEP
  (LAMBDA (FILE)
          (PROG (U)
                (COND ((SETQ U (OPEN0 FILE T NIL)) (CLOSE U) (RETURN FILE))))))

(LOAD?
  (LAMBDA (FILE LDFLG PRINTFLG)
          (COND ((MEMBER (MKSTRING FILE) FILELST) NIL)
                (T (LOAD FILE LDFLG PRINTFLG)))))

(LOADFNS
  (LAMBDA (FNS FILE LDFLG VARS)
          (PROG (AL U IU EOFU RS X R)
                (SETQ AL (SUBST LDFLG '* '((LDFLG . *) (DFNFLG . *))))
                (OR (SETQ U (OPEN0 FILE T NIL)) (SYSERROR 7 'LOADFNS FILE NIL))
                (SETQ RS *RESETLST)
                (SETQ *RESETLST (CONS (LIST 'CLOSE U) RS))
                (SETQ IU (INUNIT U))
                (SETQ EOFU (XCALL 3 U))
                (IOTAB 2 (IOTAB 4))
                (SETQ X (ERRORSET '(LOADFNS-LOOP) T))
                (SETQ *RESETLST RS)
                (INUNIT IU)
                (XCALL 3 EOFU)
                (CLOSE U)
                (RETURN (COND (X (DREVERSE R)) (T (ERRORB)))))))

(LOADFNS-LOOP
  (LAMBDA NIL
          (PROG (X)
           LP   (SETQ X (READ))
                (COND ((EQ X 'STOP) (RETURN T))
                      ((NLISTP X))
                      ((EQ (CAR X) 'DEFINEQ)
                        (MAPC (CDR X)
                              (FUNCTION
                                (LAMBDA (D)
                                        (COND ((OR (EQ FNS T) (EQMEMB (CAR D) FNS))
                                                (EVALA (LIST 'DEFINEQ D) AL)
                                                (SETQ R (CONS (CAR D) R))))))))
                      ((AND VARS
                            (MEMB (CAR X) '(RPAQQ RPAQ ADDTOVAR))
                            (OR (EQ VARS T) (EQMEMB (CADR X) VARS)))
                        (EVALA X AL)
                        (SETQ R (CONS (CADR X) R))))
                (GO LP))))

(LOADFROM
  (LAMBDA (FILE FNS LDFLG) (LOADFNS FNS FILE LDFLG T)))

(LOADVARS
  (LAMBDA (VARS FILE LDFLG) (LOADFNS NIL FILE LDFLG VARS)))

(OPENFILE
  (LAMBDA (FILE ACCESS) (FILE-OPEN FILE (NEQ ACCESS 'OUTPUT) 'OPENFILE) FILE))

(PEEKC
  (LAMBDA (FILE)
          (COND (FILE (FILE-IN FILE 'PEEKC))
                (T (PROG1 ((SUBR . READC)) (READPOS (SUB1 (READPOS))))))))

(POSITION
  (LAMBDA (FILE N)
          (PROG (P)
                (AND FILE (SETQ FILE (OUTUNIT (FILE-UNIT FILE))))
                (SETQ P (SUB1 (PRINTPOS)))
                (AND N (PRINTPOS (ADD1 N)))
                (AND FILE (OUTUNIT FILE))
                (RETURN P))))

(PRINTNUM
  (LAMBDA (FORMAT NUMBER FILE)
          (PROG (S W I F (N (CADR FORMAT)) (M (CADDR FORMAT)) (Z (CDDDR FORMAT)))
                (COND ((NEQ (CAR FORMAT) 'FLOAT) (SETQ S (MKSTRING (FIX NUMBER))))
                      ((OR (NULL M) (ZEROP M))
                        (SETQ Z (CDR Z))
                        (SETQ S (MKSTRING (FLOAT NUMBER))))
                      (T (SETQ Z (CDR Z))
                         (SETQ F (ABS (FLOAT NUMBER)))
                         (SETQ W (EXPT 10 M))
                         (SETQ I (FIX F))
                         (SETQ F (FIX (PLUS (TIMES (DIFFERENCE F I) W) .5)))
                         (COND ((GEQ F W) (SETQ I (ADD1 I)) (SETQ F (DIFFERENCE F W))))
                         (SETQ S (MKSTRING F))
                         (RPTQ (DIFFERENCE M (NCHARS S)) (SETQ S (CONCAT 0 S)))
                         (SETQ S (CONCAT (COND ((MINUSP NUMBER) '-) (T "")) I '%. S))))
                (AND N
                     (RPTQ (DIFFERENCE N (NCHARS S))
                           (SETQ S
                                 (COND ((CADR Z) (CONCAT S " "))
                                       ((CAR Z) (CONCAT 0 S))
                                       (T (CONCAT " " S))))))
                (PRIN1 S FILE)
                (RETURN NUMBER))))

(READLINE
  (LAMBDA NIL
          (PROG (R)
           LP   (COND ((READP) (SETQ R (CONS (READ) R)) (GO LP)))
                (RETURN (DREVERSE R)))))

(SETBRK
  (LAMBDA (LST FLG) (CHTSET LST FLG 8)))

(SETSEPR
  (LAMBDA (LST FLG) (CHTSET LST FLG 1)))

(WHEREIS
  (LAMBDA (NAME)
          (SUBSET CURLIBS (FUNCTION (LAMBDA (L) (MEMB NAME (FILEFNSLST L)))))))

(WRITEFILE
  (LAMBDA (X FILE)
          (PROG (U OU)
                (AND X (LITATOM X) (SETQ X (EVAL X)))
                (OR (SETQ U (OPEN0 FILE NIL NIL)) (SYSERROR 7 'WRITEFILE FILE NIL))
                (SETQ OU (OUTUNIT U))
                (MAPC X (FUNCTION (LAMBDA (E) (PRIN0 E T T) (TERPRI))))
                (PRINT 'STOP)
                (OUTUNIT OU)
                (CLOSE U)
                (RETURN FILE))))

(ADD
  (NLAMBDA ADD$X
           (SET (CAR ADD$X)
                (APPLY 'PLUS (CONS (EVAL (CAR ADD$X)) (MAPCAR (CDR ADD$X) 'EVAL))))))

(CREATE
  (NLAMBDA CRE$X
           ((LAMBDA (CRE$V)
                    (COND ((GETPROP (CAR CRE$X) 'RECTYPE) (CONS (CAR CRE$X) CRE$V))
                          (T CRE$V)))
             (REC-MAKE (GETPROP (CAR CRE$X) 'RECORD) (CDR CRE$X)))))

(FETCH
  (NLAMBDA FET$X
           (PROG (FET$P FET$V)
                 (SETQ FET$P
                       (OR (GETPROP (CAR FET$X) 'RECFIELD)
                           (SYSERROR 7 'FETCH (CAR FET$X) NIL)))
                 (SETQ FET$V (EVAL (CAR (LAST FET$X))))
            LP   (COND ((NULL FET$P) (RETURN FET$V)))
                 (SETQ FET$V (COND ((EQ (CAR FET$P) 'A) (CAR FET$V)) (T (CDR FET$V))))
                 (SETQ FET$P (CDR FET$P))
                 (GO LP))))

(FOR
  (NLAMBDA FOR$X (FOR-RUN FOR$X)))

(FOR-RUN
  (LAMBDA (L)
          (PROG (VAR P K OPS OP BODY INIT TEST STEP
                     (KW '(IN ON FROM TO BY WHILE UNTIL WHEN UNLESS FIRST FINALLY DO
                              COLLECT SUM COUNT JOIN ALWAYS NEVER THEREIS)))
                (COND ((NULL (MEMB (CAR L) KW)) (SETQ VAR (CAR L)) (SETQ L (CDR L))))
           LP   (COND ((NULL L) (GO BUILD)))
                (SETQ K (CAR L))
                (SETQ L (CDR L))
                (SETQ OPS NIL)
           L2   (COND ((AND L (NULL (MEMB (CAR L) KW)))
                        (SETQ OPS (NCONC1 OPS (CAR L)))
                        (SETQ L (CDR L))
                        (GO L2)))
                (COND ((MEMB K '(DO COLLECT SUM COUNT JOIN ALWAYS NEVER THEREIS))
                        (SETQ OP K)
                        (SETQ BODY (CONS 'PROGN OPS)))
                      (T (SETQ P (CONS (CONS K OPS) P))))
                (GO LP)
           BUILD
                (COND ((SETQ K (ASSOC 'IN P))
                        (SETQ INIT (LIST (LIST 'SETQ '$$LST (CADR K))))
                        (SETQ TEST
                              (LIST '(COND ((NLISTP $$LST) (GO $$OUT)))
                                    (LIST 'SETQ VAR '(CAR $$LST))))
                        (SETQ STEP (LIST '(SETQ $$LST (CDR $$LST)))))
                      ((SETQ K (ASSOC 'ON P))
                        (SETQ INIT (LIST (LIST 'SETQ VAR (CADR K))))
                        (SETQ TEST (LIST (LIST 'COND (LIST (LIST 'NLISTP VAR) '(GO $$OUT)))))
                        (SETQ STEP (LIST (LIST 'SETQ VAR (LIST 'CDR VAR)))))
                      ((OR (ASSOC 'FROM P) (ASSOC 'TO P) (ASSOC 'BY P))
                        (SETQ K (OR (CADR (ASSOC 'BY P)) 1))
                        (SETQ INIT (LIST (LIST 'SETQ VAR (OR (CADR (ASSOC 'FROM P)) 1))))
                        (COND ((ASSOC 'TO P)
                                (SETQ INIT
                                      (NCONC1 INIT (LIST 'SETQ '$$END (CADR (ASSOC 'TO P)))))
                                (SETQ TEST
                                      (LIST (LIST 'COND
                                                  (LIST (LIST (COND ((AND (NUMBERP K) (MINUSP K))
                                                                      'LESSP)
                                                                    (T 'GREATERP))
                                                              VAR
                                                              '$$END)
                                                        '(GO $$OUT)))))))
                        (SETQ STEP (LIST (LIST 'SETQ VAR (LIST 'PLUS VAR K))))))
                (AND (SETQ K (ASSOC 'WHILE P))
                     (SETQ TEST (NCONC1 TEST (LIST 'OR (CADR K) '(GO $$OUT)))))
                (AND (SETQ K (ASSOC 'UNTIL P))
                     (SETQ TEST (NCONC1 TEST (LIST 'AND (CADR K) '(GO $$OUT)))))
                (AND (SETQ K (ASSOC 'WHEN P))
                     (SETQ TEST (NCONC1 TEST (LIST 'OR (CADR K) '(GO $$ITER)))))
                (AND (SETQ K (ASSOC 'UNLESS P))
                     (SETQ TEST (NCONC1 TEST (LIST 'AND (CADR K) '(GO $$ITER)))))
                (SETQ BODY
                      (SELECTQ OP
                        (COLLECT (LIST 'SETQ '$$VAL (LIST 'CONS BODY '$$VAL)))
                        (JOIN (LIST 'SETQ '$$VAL (LIST 'NCONC '$$VAL BODY)))
                        (SUM (LIST 'SETQ '$$VAL (LIST 'PLUS '$$VAL BODY)))
                        (COUNT (LIST 'AND BODY '(SETQ $$VAL (ADD1 $$VAL))))
                        (ALWAYS (LIST 'OR BODY '(RETURN NIL)))
                        (NEVER (LIST 'AND BODY '(RETURN NIL)))
                        (THEREIS (LIST 'AND BODY (LIST 'RETURN (OR VAR T))))
                        BODY))
                (RETURN
                  (EVAL (CONS 'PROG
                              (CONS (APPEND (AND VAR (LIST VAR))
                                            (LIST '$$LST
                                                  '$$END
                                                  (LIST '$$VAL
                                                        (SELECTQ OP
                                                          ((SUM COUNT) 0)
                                                          ((ALWAYS NEVER) T)
                                                          NIL))))
                                    (APPEND INIT
                                            (CDR (ASSOC 'FIRST P))
                                            '($$LP)
                                            TEST
                                            (LIST BODY '$$ITER)
                                            STEP
                                            '((GO $$LP) $$OUT)
                                            (CDR (ASSOC 'FINALLY P))
                                            (LIST (COND ((EQ OP 'COLLECT)
                                                          '(RETURN (DREVERSE $$VAL)))
                                                        (T '(RETURN $$VAL))))))))))))

(POP
  (NLAMBDA (POP$V)
           (PROG1 (CAR (EVAL POP$V)) (SET POP$V (CDR (EVAL POP$V))))))

(PUSH
  (NLAMBDA PUSH$X
           (MAPC (CDR PUSH$X)
                 (FUNCTION
                   (LAMBDA (PUSH$E)
                           (SET (CAR PUSH$X) (CONS (EVAL PUSH$E) (EVAL (CAR PUSH$X)))))))
           (EVAL (CAR PUSH$X))))

(REC-FIELDS
  (LAMBDA (F PATH)
          (COND ((NULL F))
                ((LITATOM F) (PUTPROP F 'RECFIELD (REVERSE PATH)))
                ((LISTP F)
                  (REC-FIELDS (CAR F) (CONS 'A PATH))
                  (REC-FIELDS (CDR F) (CONS 'D PATH))))))

(REC-MAKE
  (LAMBDA (F ASG)
          (COND ((NULL F) NIL)
                ((LITATOM F)
                  (PROG NIL
                   LP   (COND ((NULL ASG) (RETURN NIL))
                              ((EQ (CAR ASG) F) (RETURN (EVAL (CADDR ASG)))))
                        (SETQ ASG (CDDDR ASG))
                        (GO LP)))
                ((LISTP F) (CONS (REC-MAKE (CAR F) ASG) (REC-MAKE (CDR F) ASG))))))

(RECORD
  (NLAMBDA (REC$N REC$F)
           (PUTPROP REC$N 'RECORD REC$F)
           (REMPROP REC$N 'RECTYPE)
           (REC-FIELDS REC$F NIL)
           REC$N))

(REPLACE
  (NLAMBDA REP$X
           (PROG (REP$P REP$C REP$V)
                 (SETQ REP$P
                       (OR (GETPROP (CAR REP$X) 'RECFIELD)
                           (SYSERROR 7 'REPLACE (CAR REP$X) NIL)))
                 (SETQ REP$X (CDR REP$X))
                 (AND (EQ (CAR REP$X) 'OF) (SETQ REP$X (CDR REP$X)))
                 (SETQ REP$C (EVAL (CAR REP$X)))
                 (SETQ REP$V (EVAL (CAR (LAST REP$X))))
            LP   (COND ((CDR REP$P)
                         (SETQ REP$C
                               (COND ((EQ (CAR REP$P) 'A) (CAR REP$C)) (T (CDR REP$C))))
                         (SETQ REP$P (CDR REP$P))
                         (GO LP)))
                 (COND ((EQ (CAR REP$P) 'A) (RPLACA REP$C REP$V))
                       (T (RPLACD REP$C REP$V)))
                 (RETURN REP$V))))

(TYPERECORD
  (NLAMBDA (REC$N REC$F)
           (PUTPROP REC$N 'RECORD REC$F)
           (PUTPROP REC$N 'RECTYPE T)
           (REC-FIELDS REC$F '(D))
           REC$N))

(WHILE
  (NLAMBDA FOR$X (FOR-RUN (CONS 'WHILE FOR$X))))

)
(PRINT 'ILISPFNS)
(RPAQQ ILISPFNS
       (ARGLIST ARGTYPE CAAAAR CAAADR CAADAR CAADDR CADAAR CADADR CADDAR
         CADDDR CDAAAR CDAADR CDADAR CDADDR CDDAAR CDDADR CDDDAR CDDDDR EQP
         ERROR ERROR! EXPRP FNDEF FNSPREADP FNTYP IDIFFERENCE IEQP IGEQ
         IGREATERP ILEQ ILESSP IMAX IMIN IMINUS IPLUS IQUOTIENT IREMAINDER
         ITIMES LDIFF LINELENGTH MKLIST MOVD NARGS RESETFORM RESETLST RESETSAVE
         RESETVAR SORT STRPOS SUBRNARGS SUBRP TAB
         ANTILOG ARCCOS ARCSIN ARCTAN ARCTAN2 CASECONV CHARACTER CHCON
         CHCON1 COS COUNT DSUBLIS EQMEMB ERRORX FDIFFERENCE FMAX FMIN
         FMINUS FPLUS FQUOTIENT FREMAINDER FTIMES GCD L-CASE
         LDIFFERENCE LLSH LOG LOGAND LOGOP LOGOR LOGXOR LRSH LSH
         MAPATOMS MATHFN MOVD? NILL PACK* PACKC PUTDQ?
         RAND RANDSET RESETVARS RSH SIN SMALLP SQRT STRPOSL SUBATOM
         TAN U-CASE U-CASEP
         CHTGET CHTSET ENDFILE ESCAPE FILEFNSLST GETBRK GETSEPR
         INFILEP LOAD? LOADFNS LOADFNS-LOOP LOADFROM LOADVARS OPENFILE
         PEEKC POSITION PRINTNUM READLINE SETBRK SETSEPR WHEREIS
         WRITEFILE
         ADD CREATE FETCH FOR FOR-RUN POP PUSH REC-FIELDS REC-MAKE
         RECORD REPLACE TYPERECORD WHILE))
(RPAQQ ILISPCOMS (INTERLISP FUNCTIONS))
(RPAQ ILISPGENNR 0)
(PRINT 'ILISPVARS)
(RPAQQ ILISPVARS
       (SUBRARGS (RANDSTATE 1)
         (P (MAPC '((FMEMB . MEMB) (FASSOC . ASSOC) (FLAST . LAST) (FLENGTH . LENGTH)
                    (FNTH . NTH) (FRPLACA . RPLACA) (FRPLACD . RPLACD)
                    (FRPLNODE . RPLNODE) (FRPLNODE2 . RPLNODE2) (FGETD . GETD)
                    (FRPTQ . RPTQ) (FGTP . GREATERP) (FGREATERP . GREATERP)
                    (FLESSP . LESSP) (FCHARACTER . CHARACTER) (DCHCON . CHCON)
                    (GETATOMVAL . GETTOPVAL) (SETATOMVAL . SETTOPVAL))
                  (FUNCTION (LAMBDA (X) (MOVD (CDR X) (CAR X))))))))
(RPAQ RANDSTATE 1)
(MAPC '((FMEMB . MEMB) (FASSOC . ASSOC) (FLAST . LAST) (FLENGTH . LENGTH)
        (FNTH . NTH) (FRPLACA . RPLACA) (FRPLACD . RPLACD)
        (FRPLNODE . RPLNODE) (FRPLNODE2 . RPLNODE2) (FGETD . GETD)
        (FRPTQ . RPTQ) (FGTP . GREATERP) (FGREATERP . GREATERP)
        (FLESSP . LESSP) (FCHARACTER . CHARACTER) (DCHCON . CHCON)
        (GETATOMVAL . GETTOPVAL) (SETATOMVAL . SETTOPVAL))
      (FUNCTION (LAMBDA (X) (MOVD (CDR X) (CAR X)))))
(RPAQQ SUBRARGS
       ((0 BTV* CLOCK DATE EJECT EXIT GENSYM LISPX RATOM READ READC READP RESET
           TERPRI TIME)
         (2 ADDLIST ALPHORDER APPEND APPLY ASSOC CHTAB CONS DIFFERENCE ELT ELTI
            ELTR EQ EQUAL EVALA EVSTK GETPROP GREATERP IOTAB IQUOREM LESSP MEMB
            MEMBER NCHARS NCONC NCONC1 NEQ NTH PACK QUOTIENT RPLACA RPLACD RPT
            SASSOC SET STRALLOC TAILP UNPACK XCALL)
         (3 APPLYA APPLYSTK ARRAY MAP MAPC MAPCAR MAPLIST OPEN0 PRIN0 PUTPROP
            RPLSTRING SETA SETI SETR SUBPAIR SUBSTRING SYSERROR)
         (N CONCAT LIST PLUS SYSFLAG TIMES)))
STOP
