 (FILEHEADER HISTORY)
 (PRINT '(HISTORY FUNCTIONS))
 (PRINT '(VERSION 2))
 (DEFINEQ
 (LISPX
   (LAMBDA (LISPXX)
           (PROG (LISPXD LISPXV LISPXE)
                 (AND LISPXX (RETURN (EVAL LISPXX)))
                 (LISPX-RESET)
            LOOP (SETQ LISPXD NIL)
                 (SETQ LISPXV NIL)
                 (SETQ LISPXE (CDR *HLIST))
                 (SETQ LISPXV
                       (PROG NIL
                             (RETURN (PROG1 (EVAL (LISPX-EVENT (LISPXREAD)))
                                            (SETQ LISPXD T)))))
                 (OR LISPXD (SETQ LISPXV (SYSERROR 6 'RETURN LISPXV NIL)))
                 (AND *HIST
                      (NEQ (CDR *HLIST) LISPXE)
                      (SETQ *HVALS (CONS (CONS (CDR *HLIST) (SETQ IT LISPXV)) *HVALS)))
                 (PRIN0 LISPXV T T)
                 (TERPRI)
                 (TERPRI)
                 (GO LOOP))))
   
 (LISPX-RESET
   (LAMBDA NIL
           (AND (BOUNDP '*RESETLST) (RESET-DRAIN NIL))))
   
 (LISPX-PAREN
   (LAMBDA NIL
           (PROG NIL
            LP   (COND ((NULL (READP)) (RETURN NIL)))
                 (SELECTQ (CHTAB (PEEKC))
                   (1 (READC) (GO LP))
                   ((2 4) (RETURN T))
                   (RETURN NIL)))))
   
 (LISPXREAD
   (LAMBDA NIL
           (PROG (X M)
                 (SETQ X (READ))
                 (AND (LITATOM X) (SETQ M (ASSOC X LISPXMACROS)) (SETQ X (CADR M)))
                 (COND ((AND (MEMB X '(REDO ?? FIX USE UNDO)) (NULL (BOUNDP X)))
                         (SETQ X
                               (CONS (COND ((EQ X 'FIX) 'HFIX) (T X))
                                     (COND ((MEMB X '(USE UNDO)) (READLINE))
                                           (T (MAPCAR (READLINE) 'KWOTE))))))
                       ((AND X (LITATOM X) (LISPX-PAREN))
                         (SETQ M (READ))
                         (SETQ X
                               (CONS X
                                     (COND ((MEMB (ARGTYPE X) '(1 3)) M)
                                           (T (MAPCAR M 'KWOTE)))))))
                 (AND (LISTP X)
                      (MEMB (CAR X) '(REDO HFIX USE))
                      (RETURN (EVAL X)))
                 (AND (BOUNDP '*HIST)
                      *HIST
                      [OR (NLISTP X)
                          (AND (NEQ '?? (CAR X))
                               (NEQ 'HIST (CAR X]
                      (SETQ *HLIST (TCONC *HLIST X)))
                 (RETURN X))))
   
 (REDO
   (LAMBDA (N1)
           (PROG (LN S)
                 (AND (NULL *HLIST) (RETURN))
                 (SETQ LN (LENGTH (CAR *HLIST)))
                 (SETQ N1 (HIST-EVENT N1 LN))
                 (AND (OR (NULL (NUMBERP N1))
                          (GREATERP 1 N1)
                          (GREATERP N1 LN))
                      (RETURN ''(INVALID PARAMETER)))
                 (SETQ S (CAR (NTH (CAR *HLIST) N1)))
                 (AND *HIST (TCONC *HLIST S))
                 (PRINT S)
                 (RETURN S))))
   
 (??
   [LAMBDA (N1 N2 N3)
           (AND *HLIST
                (PROG [(LN (LENGTH (CAR *HLIST]
                      (COND ((AND (NULL N1) (NULL N2))
                              (SETQ N1 (MAX 1 (DIFFERENCE LN 15)))
                              (SETQ N2 LN)))
                      [COND ((AND (NUMBERP N1) (LESSP N1 0))
                              [SETQ N1
                                    (MAX 1 (ADD1 (PLUS LN N1]
                              [AND (NUMBERP N2)
                                   (SETQ N2
                                         (MIN LN (SUB1 (PLUS N1 N2]
                              (AND (NULL N2) (SETQ N2 LN]
                      (AND (NULL N1) (SETQ N1 LN))
                      (AND (NULL N2) (SETQ N2 N1))
                      (AND (EQ N2 T) (SETQ N2 LN))
                      [AND (OR (NULL (NUMBERP N1))
                               (NULL (NUMBERP N2))
                               (GREATERP 1 N1)
                               (GREATERP N1 LN)
                               (GREATERP N1 N2))
                           (RETURN (PRINT '(INVALID PARAMETER]
                      (PROG ((SHLIST (NTH (CAR *HLIST) N1)))
                       LOOP (AND (NUMBERP N3) (SPACES N3))
                            (PRIN1 N1)
                            (PRIN1 '".  ")
                            (PRIN1 (CAR SHLIST))
                            (TERPRI)
                            (SETQ N1 (ADD1 N1))
                            (SETQ SHLIST (CDR SHLIST))
                            (AND (GREATERP N1 N2) (RETURN (TERPRI)))
                            (GO LOOP])
   
 (HIST-EVENT
   (LAMBDA (N LN)
           (COND ((NULL N) LN)
                 ((NUMBERP N) (COND ((LESSP N 0) (PLUS LN N 1)) (T N)))
                 (T (PROG ((L (REVERSE (CAR *HLIST))))
                     LP   (COND ((NULL L) (RETURN NIL))
                                ((OR (EQUAL N (CAR L))
                                     (AND (LISTP (CAR L))
                                          (OR (EQ N (CAAR L))
                                              (EDFIND1ST2 N (CAR L) NIL))))
                                  (RETURN LN)))
                          (SETQ L (CDR L))
                          (SETQ LN (SUB1 LN))
                          (GO LP))))))
   
 (USE
   (NLAMBDA L
            (PROG (NEW OLD LN S)
             LP1  (COND ((AND L (NEQ (CAR L) 'FOR))
                          (SETQ NEW (NCONC1 NEW (CAR L)))
                          (SETQ L (CDR L))
                          (GO LP1)))
                  (SETQ L (CDR L))
             LP2  (COND ((AND L (NEQ (CAR L) 'IN))
                          (SETQ OLD (NCONC1 OLD (CAR L)))
                          (SETQ L (CDR L))
                          (GO LP2)))
                  (AND (NULL *HLIST) (RETURN))
                  (SETQ LN (LENGTH (CAR *HLIST)))
                  (SETQ L (HIST-EVENT (CADR L) LN))
                  (AND (OR (NULL (NUMBERP L)) (GREATERP 1 L) (GREATERP L LN))
                       (RETURN ''(INVALID PARAMETER)))
                  (SETQ S (COPY (CAR (NTH (CAR *HLIST) L))))
             LP3  (COND ((AND NEW OLD)
                          (SETQ S (SUBST (CAR NEW) (CAR OLD) S))
                          (SETQ NEW (CDR NEW))
                          (SETQ OLD (CDR OLD))
                          (GO LP3)))
                  (AND *HIST (TCONC *HLIST S))
                  (PRINT S)
                  (RETURN S))))
   
 (VALUEOF
   (LAMBDA (N)
           (PROG ((LN (LENGTH (CAR *HLIST))))
                 (SETQ N
                       (COND ((OR (NULL N) (MINUSP N)) (HIST-EVENT N (SUB1 LN)))
                             (T N)))
                 (RETURN (CDR (ASSOC (NTH (CAR *HLIST) N) *HVALS))))))
   
 (HIST
   (NLAMBDA (*H-P1 *H-N)
            (COND ((EQ *H-P1 'ON) (SETQ *HIST 'ON) 'HIST-ON)
                  ((NULL *HIST) "INVALID PARAMETER: HISTORY MODE IS OFF.")
                  ((EQ *H-P1 'OFF) (SETQ *HIST) 'HIST-OFF)
                  [(EQ *H-P1 'RESET)
                    (PROG [(LN (LENGTH (CAR *HLIST]
                          (SETQ *HVALS)
                          (SETQ *UNDOLST)
                          (COND ((NULL *H-N)
                                  (SETQ *HLIST)
                                  (RETURN 'HIST-RESET))
                                ((AND (NUMBERP *H-N)
                                      (GREATERP LN *H-N)
                                      (GREATERP *H-N -1))
                                  [COND ((ZEROP *H-N) (SETQ *HLIST))
                                        (T (RPLACA *HLIST
                                             (NTH (CAR *HLIST)
                                                  (ADD1 (DIFFERENCE LN *H-N]
                                  (PRIN1 'HIST-RESET)
                                  (PRIN1 '"   LAST ")
                                  (PRIN1 *H-N)
                                  (PRIN1 '" ELEMENTS SAVED")
                                  (RETURN (TERPRI)))
                                (T (PRINT '(INVALID PARAMETER))
                                   (RETURN]
                  (T 'INVALID-PARAMETER))))
   
 (HFIX
   (LAMBDA (N1)
           (PROG (LN S)
                 (AND (NULL *HLIST) (RETURN))
                 (SETQ LN (LENGTH (CAR *HLIST)))
                 (SETQ N1 (HIST-EVENT N1 LN))
                 (AND (OR (NULL (NUMBERP N1))
                          (GREATERP 1 N1)
                          (GREATERP N1 LN))
                      (RETURN ''(INVALID PARAMETER)))
                 (SETQ S (COPY (CAR (NTH (CAR *HLIST) N1))))
                 (AND (NLISTP S) (RETURN ''(NOT EDITABLE)))
                 (SETQ S (EDITS S))
                 (AND *HIST (TCONC *HLIST S))
                 (PRINT S)
                 (RETURN S))))
   
 (LISPX-EVENT
   (LAMBDA (LXEX)
           (COND ((NULL *HIST) (SETQ LISPXHIST NIL) LXEX)
                 (T (SETQ *UNDOEV LXEX)
                    (SETQ *UNDOHC (AND (NEQ (CDR *HLIST) LISPXE) (CDR *HLIST)))
                    (SETQ LISPXHIST T)
                    (LISPX/ LXEX)))))
   
 (LISPX/
   (LAMBDA (X FN LISPX/VARS)
           (COND (FN (CDR (LISPX/1 (CONS FN X)))) (T (LISPX/1 X)))))
   
 (LISPX/C
   (LAMBDA (A D X)
           (COND ((AND (EQ A (CAR X)) (EQ D (CDR X))) X) (T (CONS A D)))))
   
 (LISPX/1
   (LAMBDA (X)
           (COND ((NLISTP X) X)
                 ((LISTP (CAR X)) (LISPX/L X))
                 (T (SELECTQ (CAR X)
                      ((QUOTE GO FUNCTION) X)
                      ((LAMBDA NLAMBDA PROG)
                        (LISPX/C (CAR X)
                          (LISPX/C (CADR X)
                            ((LAMBDA (LISPX/VARS) (LISPX/L (CDDR X)))
                              (LISPX/V (CADR X) LISPX/VARS))
                            (CDR X))
                          X))
                      (COND (LISPX/C 'COND (LISPX/L (CDR X) 'CL) X))
                      (SELECTQ
                        (LISPX/C 'SELECTQ
                          (LISPX/C (LISPX/1 (CADR X))
                            (LISPX/L (CDDR X) 'SEL)
                            (CDR X))
                          X))
                      (PROG ((F (CAR X)) A)
                            (AND (SETQ A (ASSOC F LISPXFNS))
                                 (NULL (AND (EQ F 'SETQ)
                                            (MEMB (CADR X) LISPX/VARS)))
                                 (SETQ F (CDR A)))
                            (RETURN
                              (LISPX/C F
                                (COND ((SETQ A (ASSOC (CAR X) LISPX/MAPS))
                                        (LISPX/L (CDR X) 'MAP (CDR A)))
                                      ((AND (MEMB (ARGTYPE (CAR X)) '(1 3))
                                            (NULL (MEMB (CAR X) LISPX/EVALS)))
                                        (CDR X))
                                      (T (LISPX/L (CDR X))))
                                X))))))))
   
 (LISPX/V
   (LAMBDA (V L)
           (PROG NIL
                 (AND V (NLISTP V) (RETURN (CONS V L)))
            LP   (COND ((NLISTP V) (RETURN L)))
                 (SETQ L (CONS (COND ((LISTP (CAR V)) (CAAR V)) (T (CAR V))) L))
                 (SETQ V (CDR V))
                 (GO LP))))
   
 (LISPX/L
   (LAMBDA (L MODE POS)
           (PROG ((P L) (I 1) R E N)
            LP   (COND ((NLISTP P)
                         (RETURN (COND (R (RPLACD E P) R) (T L)))))
                 (SETQ N (CAR P))
                 (SETQ N
                       (SELECTQ MODE
                         (NIL (LISPX/1 N))
                         (CL (LISPX/L N))
                         (SEL (COND ((NLISTP (CDR P)) (LISPX/1 N))
                                    ((LISTP N)
                                      (LISPX/C (CAR N) (LISPX/L (CDR N)) N))
                                    (T N)))
                         (COND ((MEMB I POS) (LISPX/F N)) (T (LISPX/1 N)))))
                 (COND (R (SETQ N (LIST N)) (RPLACD E N) (SETQ E N))
                       ((NEQ N (CAR P))
                         (SETQ R (LDIFF L P))
                         (SETQ N (LIST N))
                         (COND (R (RPLACD (LAST R) N)) (T (SETQ R N)))
                         (SETQ E N)))
                 (SETQ P (CDR P))
                 (SETQ I (ADD1 I))
                 (GO LP))))
   
 (LISPX/F
   (LAMBDA (X)
           (PROG (A)
                 (RETURN
                   (COND ((OR (NLISTP X)
                              (NULL (MEMB (CAR X) '(QUOTE FUNCTION)))
                              (NLISTP (CDR X)))
                           (LISPX/1 X))
                         ((LISTP (CADR X))
                           (COND ((MEMB (CAADR X) '(LAMBDA NLAMBDA))
                                   (LISPX/C (CAR X)
                                     (LISPX/C (LISPX/1 (CADR X)) (CDDR X) (CDR X))
                                     X))
                                 (T X)))
                         ((SETQ A (ASSOC (CADR X) LISPXFNS))
                           (CONS (CAR X) (CONS (CDR A) (CDDR X))))
                         (T X))))))
   
 (UNDOSAVE
   (LAMBDA (UNDOFORM HISTENTRY)
           (PROG ((R (OR HISTENTRY LISPXHIST)) C)
                 (COND ((EQ R T)
                         (SETQ R (LIST *UNDOEV *UNDOHC NIL 0 NIL))
                         (SETQ LISPXHIST R)
                         (SETQ *UNDOLST (CONS R *UNDOLST))
                         (AND (SETQ C (NTH *UNDOLST 30)) (RPLACD C NIL))))
                 (COND ((OR (NULL R) (EQ (CADDR R) 'NOSAVE)) (RETURN NIL)))
                 (SETQ C (CDDDR R))
                 (COND ((AND #UNDOSAVES
                             (NULL (MINUSP (CAR C)))
                             (NULL (LESSP (CAR C) (ABS #UNDOSAVES))))
                         (RPLACA (CDDR R) 'NOSAVE)
                         (RPLACA (CDR C) NIL)
                         (AND (GREATERP #UNDOSAVES 0)
                              (PRINT (LIST #UNDOSAVES 'UNDOSAVES 'NOT 'SAVING) T))
                         (RETURN NIL)))
                 (OR (MINUSP (CAR C)) (RPLACA C (ADD1 (CAR C))))
                 (RPLACA (CDR C) (CONS UNDOFORM (CADR C)))
                 (RETURN UNDOFORM))))
   
 (UNDO-FORMS
   (LAMBDA (F)
           (PROG NIL
            LP   (COND (F (APPLY (CAAR F) (CDAR F))
                          (SETQ F (CDR F))
                          (GO LP))))))
   
 (UNDO-PROP
   (LAMBDA (A IND)
           (PROG ((L (GETPROPLIST A)))
            LP   (COND ((OR (NLISTP L) (NLISTP (CDR L)))
                         (RETURN (LIST '/REMPROP A IND)))
                       ((EQ (CAR L) IND)
                         (RETURN (LIST '/PUTPROP A IND (CADR L)))))
                 (SETQ L (CDDR L))
                 (GO LP))))
   
 (UNDO (NLAMBDA L (UNDOLISPX L)))
   
 (UNDOLISPX
   (LAMBDA (LINE)
           (PROG ((S (CAR LINE)) (L *UNDOLST) R I)
                 (AND L (EQ (CAR L) LISPXHIST) (SETQ L (CDR L)))
                 (COND ((NULL LINE)
                         (RETURN
                           (PROG NIL
                            LP   (COND ((NULL L) (RETURN '(NOTHING SAVED)))
                                       ((SETQ R (UNDOLISPX1 (CAR L) T))
                                         (RETURN R)))
                                 (SETQ L (CDR L))
                                 (GO LP))))
                       ((NUMBERP S)
                         (SETQ I (LENGTH (CAR *HLIST)))
                         (AND (MINUSP S)
                              (SETQ S
                                    (PLUS (COND (*UNDOHC (SUB1 I)) (T I))
                                          S 1)))
                         (AND (OR (GREATERP 1 S) (GREATERP S I))
                              (RETURN '(INVALID PARAMETER)))
                         (SETQ S (NTH (CAR *HLIST) S))))
            LP   (COND ((NULL L) (RETURN '(NOTHING SAVED))))
                 (SETQ R (CAR L))
                 (SETQ I (CAR R))
                 (COND ((COND ((NUMBERP (CAR LINE)) (EQ S (CADR R)))
                              (T (OR (EQUAL S I)
                                     (AND (LISTP I)
                                          (OR (EQ S (CAR I))
                                              (AND (NEQ (CAR I) 'UNDO)
                                                   (EDFIND1ST2 S I NIL)))))))
                         (RETURN (OR (UNDOLISPX1 R) '(NOTHING SAVED)))))
                 (SETQ L (CDR L))
                 (GO LP))))
   
 (UNDOLISPX1
   (LAMBDA (EVENT FLG)
           (PROG ((F (CAR (CDDDDR EVENT))))
                 (COND ((NULL F) (RETURN NIL))
                       ((CADDR EVENT)
                         (RETURN (COND (FLG NIL) (T '(ALREADY UNDONE)))))
                       ((AND FLG (EQ (CAR (LISTP (CAR EVENT))) 'UNDO))
                         (RETURN NIL)))
                 (UNDO-FORMS F)
                 (/RPLACA (CDDR EVENT) T)
                 (RETURN (LIST (COND ((LISTP (CAR EVENT)) (CAAR EVENT))
                                     (T (CAR EVENT)))
                               'UNDONE)))))
   
 (UNDONLSETQ
   (NLAMBDA (UNDOX)
            (PROG ((UNDOH (LIST NIL NIL NIL -1 NIL)) UNDOV)
                  (SETQ UNDOV
                        ((LAMBDA (LISPXHIST) (ERRORSET UNDOX NIL)) UNDOH))
                  (COND ((LISTP UNDOV)
                          (MAPC (REVERSE (CAR (CDDDDR UNDOH))) 'UNDOSAVE)
                          (RETURN UNDOV)))
                  ((LAMBDA (LISPXHIST) (UNDO-FORMS (CAR (CDDDDR UNDOH)))) NIL)
                  (RETURN NIL))))
   
 (RESETUNDO
   (LAMBDA (X)
           (COND ((NULL X) (SETQ LISPXHIST (LIST NIL LISPXHIST NIL -1 NIL)))
                 (T ((LAMBDA (LISPXHIST) (UNDO-FORMS (CAR (CDDDDR X)))) NIL)
                    (SETQ LISPXHIST (CADR X))
                    T))))
   
 (NEW/FN
   (LAMBDA (FN)
           (PROG ((S (PACK (LIST '/ FN))))
                 (OR (ASSOC FN LISPXFNS) (NCONC1 LISPXFNS (CONS FN S)))
                 (OR (MEMB S /FNS) (NCONC1 /FNS S))
                 (RETURN S))))
   
 (SAVESET
   (LAMBDA (SAVESET$N SAVESET$V)
           (AND (LITATOM SAVESET$N)
                (UNDOSAVE (LIST '/SETTOPVAL SAVESET$N (GETTOPVAL SAVESET$N))))
           (SET SAVESET$N SAVESET$V)))
   
 (SAVESETQ
   (NLAMBDA (SAVESET$A SAVESET$B) (SAVESET SAVESET$A (EVAL SAVESET$B))))
   
 (SAVESETQQ (NLAMBDA (SAVESET$A SAVESET$B) (SAVESET SAVESET$A SAVESET$B)))
   
 (/RPLACA
   (LAMBDA (X Y)
           (AND (OR (LISTP X) (LITATOM X))
                (UNDOSAVE (LIST '/RPLACA X (CAR X))))
           (RPLACA X Y)))
   
 (/RPLACD
   (LAMBDA (X Y)
           (AND (OR (LISTP X) (LITATOM X))
                (UNDOSAVE (LIST '/RPLACD X (CDR X))))
           (RPLACD X Y)))
   
 (/RPLNODE
   (LAMBDA (X A D)
           (AND (LISTP X) (UNDOSAVE (LIST '/RPLNODE X (CAR X) (CDR X))))
           (RPLNODE X A D)))
   
 (/NCONC
   (LAMBDA L
           (MAP L
                '(LAMBDA (X)
                         (AND (CDR X)
                              (LISTP (CAR X))
                              (SETQ X (LAST (CAR X)))
                              (UNDOSAVE (LIST '/RPLACD X (CDR X))))))
           (APPLY 'NCONC L)))
   
 (/NCONC1
   (LAMBDA (L X)
           (AND (LISTP L)
                ((LAMBDA (C) (UNDOSAVE (LIST '/RPLACD C (CDR C)))) (LAST L)))
           (NCONC1 L X)))
   
 (/PUTPROP
   (LAMBDA (A IND V)
           (AND (LITATOM A) (UNDOSAVE (UNDO-PROP A IND)))
           (PUTPROP A IND V)))
   
 (/REMPROP
   (LAMBDA (A IND)
           (AND (LITATOM A)
                ((LAMBDA (U) (AND (EQ (CAR U) '/PUTPROP) (UNDOSAVE U)))
                  (UNDO-PROP A IND)))
           (REMPROP A IND)))
   
 (/PUTD
   (LAMBDA (FN DEF)
           (AND (LITATOM FN) (UNDOSAVE (LIST '/PUTD FN (GETD FN))))
           (PUTD FN DEF)))
   
 (/SETTOPVAL
   (LAMBDA (A V)
           (AND (LITATOM A) (UNDOSAVE (LIST '/SETTOPVAL A (GETTOPVAL A))))
           (SETTOPVAL A V)))
   
 (/SETA
   (LAMBDA (A I V) (UNDOSAVE (LIST '/SETA A I (ELT A I))) (SETA A I V)))
   
 )
 (PRINT 'HISTORYFNS)
 (RPAQQ HISTORYFNS
        (LISPX LISPX-PAREN LISPX-RESET LISPXREAD REDO ?? HIST HIST-EVENT HFIX USE
          VALUEOF LISPX-EVENT LISPX/ LISPX/1 LISPX/C LISPX/L LISPX/V LISPX/F UNDOSAVE
          UNDO-FORMS UNDO-PROP UNDO UNDOLISPX UNDOLISPX1 UNDONLSETQ RESETUNDO NEW/FN
          SAVESET SAVESETQ SAVESETQQ /RPLACA /RPLACD /RPLNODE /NCONC /NCONC1 /PUTPROP
          /REMPROP /PUTD /SETTOPVAL /SETA))
 (RPAQQ HISTORYCOMS (HISTORY FUNCTIONS))
 (RPAQ HISTORYGENNR 2)
 (PRINT 'HISTORYVARS)
 (RPAQQ HISTORYVARS
        (*HIST *HVALS IT LISPXMACROS (P (OR (BOUNDP '*HLIST) (RPAQ *HLIST)))
          *UNDOLST *UNDOEV *UNDOHC LISPXHIST #UNDOSAVES LISPXFNS /FNS LISPX/MAPS
          LISPX/EVALS
          (P ((LAMBDA (HISTORYFNS)
                        (MAPC '(ATTACH ADDPROP MOVD PUTDQ DEFINEQ DE DREMOVE DREVERSE DSUBST LCONC
                                 TCONC MAPCONC MAPCON PUTASSOC RPLNODE2)
                              '(LAMBDA (X)
                                       (PUTD (CDR (ASSOC X LISPXFNS))
                                             (SUBLIS (CDDDR LISPXFNS) (GETD X)))))
                        (MOVD '/SETTOPVAL '/SETATOMVAL)
                        (MOVD 'SAVESET '/SET))
                NIL))))
 (RPAQQ *HIST NIL)
 (RPAQQ *HVALS NIL)
 (RPAQQ IT NIL)
 (RPAQQ LISPXMACROS NIL)
 (OR (BOUNDP '*HLIST) (RPAQ *HLIST))
 (RPAQQ *UNDOLST NIL)
 (RPAQQ *UNDOEV NIL)
 (RPAQQ *UNDOHC NIL)
 (RPAQQ LISPXHIST NIL)
 (RPAQQ #UNDOSAVES -50)
 (RPAQQ LISPXFNS
        ((SET . SAVESET) (SETQ . SAVESETQ) (SETQQ . SAVESETQQ) (RPLACA . /RPLACA)
          (RPLACD . /RPLACD) (RPLNODE . /RPLNODE) (RPLNODE2 . /RPLNODE2)
          (NCONC . /NCONC) (NCONC1 . /NCONC1) (ATTACH . /ATTACH) (PUTPROP . /PUTPROP)
          (ADDPROP . /ADDPROP) (REMPROP . /REMPROP) (PUTD . /PUTD) (PUTDQ . /PUTDQ)
          (MOVD . /MOVD) (DEFINEQ . /DEFINEQ) (DE . /DE) (DREMOVE . /DREMOVE)
          (DREVERSE . /DREVERSE) (DSUBST . /DSUBST) (LCONC . /LCONC) (TCONC . /TCONC)
          (MAPCONC . /MAPCONC) (MAPCON . /MAPCON) (PUTASSOC . /PUTASSOC)
          (SETA . /SETA) (SETTOPVAL . /SETTOPVAL) (SETATOMVAL . /SETATOMVAL)))
 (RPAQQ /FNS
        (/RPLACA /RPLACD /RPLNODE /RPLNODE2 /NCONC /NCONC1 /ATTACH /PUTPROP /ADDPROP
          /REMPROP /PUTD /PUTDQ /MOVD /DEFINEQ /DE /DREMOVE /DREVERSE /DSUBST /LCONC
          /TCONC /MAPCONC /MAPCON /PUTASSOC /SETA /SETTOPVAL /SETATOMVAL /SET))
 (RPAQQ LISPX/MAPS
        ((MAPC 2 3) (MAP 2 3) (MAPCAR 2 3) (MAPLIST 2 3) (MAPCONC 2 3) (MAPCON 2 3)
          (EVERY 2 3) (SOME 2 3) (NOTANY 2 3) (NOTEVERY 2 3) (SUBSET 2) (APPLY 1)
          (APPLY* 1) (SORT 2)))
 (RPAQQ LISPX/EVALS (SETQ AND OR PROGN ERSETQ NLSETQ UNDONLSETQ RESETLST RPTQ))
 ((LAMBDA (HISTORYFNS)
            (MAPC '(ATTACH ADDPROP MOVD PUTDQ DEFINEQ DE DREMOVE DREVERSE DSUBST LCONC
                     TCONC MAPCONC MAPCON PUTASSOC RPLNODE2)
                  '(LAMBDA (X)
                           (PUTD (CDR (ASSOC X LISPXFNS))
                                 (SUBLIS (CDDDR LISPXFNS) (GETD X)))))
            (MOVD '/SETTOPVAL '/SETATOMVAL)
            (MOVD 'SAVESET '/SET))
    NIL)
 STOP
