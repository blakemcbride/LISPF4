(FILEHEADER DEBUG2)
(PRINT '(DEBUG PACKAGE 2))
(PRINT '(VERSION 0))
(DEFINEQ
(ADDINNAME
  [LAMBDA (F)
          (COND [(NLISTP F)
                  (PROG ((A (GETPROP F 'ALIAS)))
                        (COND ((AND A (NULL (MEMB (CDR A) (GETPROP (CAR A) 'NAMESCHANGED))))
                                (RETURN (OR (ADDINNAME (LIST (CDR A) 'IN (CAR A))) F)))
                              (T (RETURN F]
                ((EQ (CADR F) 'IN)
                  (PROG (NEW (FN (CAR F)) (IFN (CADDR F)) ND)
                        (OR (GETD FN) (RETURN))
                        (SETQ NEW (INNAME FN IFN))
                        (COND ((MEMB FN (GETPROP IFN 'NAMESCHANGED))
                                (RETURN NEW)))
                        (SETQ ND (SUBST NEW FN (GETD IFN)))
                        (AND (EQUAL ND (GETD IFN)) (RETURN))
                        (OR (GETPROP IFN 'VIRGINFN)
                            (PUTPROP IFN 'VIRGINFN (GETD IFN)))
                        (PUTPROP IFN 'FNCELL ND)
                        (ADDPROP IFN 'NAMESCHANGED FN)
                        (PUTPROP NEW 'FNCELL (GETD FN))
                        (PUTPROP NEW 'ALIAS (CONS IFN FN))
                        (RETURN NEW])
  
(ADVISE
  (NLAMBDA (FN . L)
           (COND ((AND (LISTP FN) (EQ (CAR FN) 'QUOTE))
                   (SETQ L (MAPCAR L 'EVAL))
                   (SETQ FN (CADR FN))))
           (COND ((DEBUG-INLIST FN)
                   (MAPCAR (DEBUG-INLIST FN)
                           '(LAMBDA (F) (APPLY 'ADVISE1 (CONS F L)))))
                 ((AND (LISTP FN) (NEQ (CADR FN) 'IN))
                   (MAPCAR FN '(LAMBDA (F) (APPLY 'ADVISE1 (CONS F L)))))
                 ((NULL (GETD (COND ((LISTP FN) (CAR FN)) (T FN))))
                   (SYSERROR 2 'ADVISE FN NIL))
                 (T (APPLY 'ADVISE1 (CONS FN L))))))

(ADVISE1
  (LAMBDA (FN . L)
          (PROG (WHEN WHAT WHERE
                      (BR (UNBREAK1 FN))
                      [NEW (GETD (SETQ FN (ADDINNAME FN]
                      (TMP (GETPROP FN 'ADVISED)))
                (OR NEW (RETURN NIL))
                (OR L (PROGN (AND BR (REBREAK1 FN)) (RETURN NIL)))
                (OR (GETPROP FN 'VIRGINFN)
                    (PUTPROP FN 'VIRGINFN NEW))
                [OR TMP (PUTPROP FN 'ADVISED (SETQ TMP (CONS]
                [COND ((CAR TMP))
                      (T (RPLACA TMP NEW)
                         (RPLACD TMP NIL)
                         (SETQ NEW (ADVISE-BODY NEW]
                (NCONC1 TMP L)
                (SETQ WHAT (CAR (LAST L)))
                (SETQ WHEN (COND ((CDR L) (CAR L)) ('BEFORE)))
                (SETQ WHERE (COND ((CDDR L) (CADR L))))
                (PUTPROP FN 'FNCELL NEW)
                (SETQ NEW (CADDR NEW))
                (SETQ TMP
                      (SELECTQ WHEN
                        (BIND (CADR NEW))
                        (AFTER (CAR (CDDDR NEW)))
                        (AROUND (CAR (CDDDR (CADDR (CADDR NEW)))))
                        (CADDR (CADDR (CADDR NEW)))))
                (COND ((NULL WHAT))
                      ((EQ WHEN 'AROUND)
                        (RPLACA (CDR TMP) (SUBST (CADR TMP) '* WHAT)))
                      ((MEMB WHERE '(FIRST TOP))
                        (RPLACD TMP (CONS WHAT (CDR TMP))))
                      (T (NCONC1 TMP WHAT)))
                (OR (EQ FN (CAR ADVISEDFNS))
                    (SETQ ADVISEDFNS (ADDLIST FN (DREMOVE FN ADVISEDFNS))))
                (AND BR (REBREAK1 FN))
                (RETURN FN))))
  
(ADVISE-BODY
  (LAMBDA (FN)
          (PROG ((BDY (LAMBDAEQV FN)) FORM)
                (SETQ FORM (CDDR BDY))
                [RPLACA FORM
                        (SUBST (CAR FORM)
                               'FORM
                               '(PROG (!VALUE)
                                      (SETQ !VALUE
                                            (PROG NIL (PROGN) (RETURN FORM)))
                                      (PROGN)
                                      (RETURN !VALUE]
                (RETURN BDY))))
  
(BREAK
  [NLAMBDA L
           (MAPCAR L
                   '(LAMBDA (FN)
                            (AND (LISTP FN)
                                 (EQ (CAR FN) 'QUOTE)
                                 (SETQ FN (CADR FN)))
                            (COND ((AND (LISTP FN) (NEQ (CADR FN) 'IN))
                                    (OR (APPLY 'BREAK0 FN)
                                        (LIST (CAR FN) 'NOT 'DEFINED)))
                                  ((BREAK0 FN T))
                                  ((LISTP FN)
                                    (LIST (CAR FN) 'NOT 'FOUND 'IN (CADDR FN)))
                                  (T (LIST FN 'NOT 'DEFINED])
  
(BREAK-BODY
  (LAMBDA (NEW)
          (PROG ((BDY (LAMBDAEQV NEW)))
                (RPLACA (CDDR BDY)
                        (LIST 'BREAK1 (CADDR BDY) BRKWHEN FN BRKCOMS))
                (RETURN BDY))))
  
(BREAK0
  (LAMBDA (FN BRKWHEN BRKCOMS)
          (COND
            ((DEBUG-INLIST FN)
              (MAPCAR (DEBUG-INLIST FN)
                      '(LAMBDA (F) (BREAK0 F BRKWHEN BRKCOMS))))
            ((AND (LISTP FN) (NEQ (CADR FN) 'IN))
              (MAPCAR FN '(LAMBDA (F) (BREAK0 F BRKWHEN BRKCOMS))))
            (T (SETQ FN (ADDINNAME FN))
               (PROG (NEW (TMP (GETPROP FN 'BROKEN)))
                     (COND ((AND TMP (CAR TMP))
                             (PUTPROP FN 'FNCELL (CAR TMP))
                             (RPLACA TMP NIL)))
                     (OR (SETQ NEW (GETD FN)) (RETURN NIL))
                     (OR (GETPROP FN 'VIRGINFN)
                         (PUTPROP FN 'VIRGINFN NEW))
                     (COND ((NULL TMP)
                             (PUTPROP FN 'BROKEN
                               (LIST NEW BRKWHEN BRKCOMS)))
                           (T (RPLACA TMP NEW)
                              (RPLACD TMP (LIST BRKWHEN BRKCOMS))))
                     (SETQ NEW (BREAK-BODY NEW))
                     (PUTPROP FN 'FNCELL NEW)
                     (OR (EQ FN (CAR BROKENFNS))
                         (SETQ BROKENFNS (ADDLIST FN (DREMOVE FN BROKENFNS))))
                     (RETURN FN))))))
  
(DEBUG-INLIST
  (LAMBDA (FN)
          (AND (LISTP FN)
               (EQ (CADR FN) 'IN)
               (OR (LISTP (CAR FN)) (LISTP (CADDR FN)))
               (MAPCONC
                 (COND ((LISTP (CAR FN)) (CAR FN)) (T (LIST (CAR FN))))
                 '(LAMBDA (DBF)
                          (MAPCAR
                            (COND ((LISTP (CADDR FN)) (CADDR FN))
                                  (T (LIST (CADDR FN))))
                            '(LAMBDA (DBG) (LIST DBF 'IN DBG))))))))
  
(DEBUG-LAST
  (LAMBDA (LST PROP ON)
          (CAR (SOME LST
                     '(LAMBDA (X)
                              (SETQ X (GETPROP X PROP))
                              (AND X (COND (ON (CAR X)) (T (NULL (CAR X))))))))))
  
(DEBUG-TRACED
  (LAMBDA NIL
          (SUBSET ADVISEDFNS
                  '(LAMBDA (X) (AND (GETPROP X 'TRACED) (CAR (GETPROP X 'ADVISED)))))))
  
(INNAME
  (LAMBDA (F IN) (PACK (LIST F '-IN- IN))))
  
(LAMBDAEQV
  [LAMBDA (NEW)
          (SELECTQ (CAR NEW)
                   (FUNARG (LIST (CAR NEW)
                                 (LAMBDAEQV (CADR NEW))
                                 (CADDR NEW)))
                   [(LAMBDA NLAMBDA)
                     (LIST (CAR NEW)
                           (CADR NEW)
                           (COND ((CDDDR NEW)
                                   (CONS 'PROGN (CDDR NEW)))
                                 ((CADDR NEW]
                   (LIST (COND ((EQ (CAR NEW) 'SUBR) 'LAMBDA)
                               (T 'NLAMBDA))
                         'ARGS
                         (LIST 'APPLY (LIST 'QUOTE NEW) 'ARGS])
  
(PUTD1
  (LAMBDA (FN DEF)
          (COND ((AND (GETD FN) (NEQ DFNFLG T))
                  (SAVEDEF FN)
                  (PRIN2L-SP FN 'REDEFINED)))
          (MAPC (GETPROP FN 'NAMESCHANGED)
                '(LAMBDA (INX)
                         (SETQ INX (INNAME INX FN))
                         (REMPROP INX 'ALIAS)
                         (REMPROP INX 'TRACED)
                         (REMPROP INX 'ADVISED)
                         (REMPROP INX 'BROKEN)
                         (REMPROP INX 'VIRGINFN)
                         (REMPROP INX 'FNCELL)
                         (SETQ ADVISEDFNS (REMOVE INX ADVISEDFNS))
                         (SETQ BROKENFNS (REMOVE INX BROKENFNS))))
          (REMPROP FN 'NAMESCHANGED)
          (REMPROP FN 'TRACED)
          (REMPROP FN 'VIRGINFN)
          [COND ((GETPROP FN 'ADVISED)
                  (RPLACA (GETPROP FN 'ADVISED]
          [COND ((GETPROP FN 'BROKEN)
                  (RPLACA (GETPROP FN 'BROKEN]
          (PUTPROP FN 'FNCELL DEF)
          (SET CURFILEFNS (ADDLIST FN (EVAL CURFILEFNS)))
          DEF))
  
(PUTD
  (LAMBDA (FN DEF)
          (COND ((OR (NULL (LITATOM FN)) (AND DEF (NLISTP DEF)))
                  (SYSERROR 8 'PUTD (COND ((LITATOM FN) DEF) (T FN)) NIL))
                ((AND (MEMB DFNFLG '(PROP ALLPROP))
                      (OR (EQ DFNFLG 'ALLPROP) ((SUBR . GETD) FN)))
                  (PUTPROP FN 'EXPR DEF)
                  DEF)
                (T (PUTD1 FN DEF)))))
  
(READVISE
  [NLAMBDA L
           (MAPCAR (COND ((EQUAL L '(T))
                           (LIST (DEBUG-LAST ADVISEDFNS 'ADVISED NIL)))
                         (L)
                         (T ADVISEDFNS))
                   '(LAMBDA (FN)
                            (SETQ FN (THEINNAME FN))
                            (PROG ((OLD (GETPROP FN 'ADVISED)))
                                  (COND ((AND OLD (NULL (CAR OLD)))
                                          (PUTPROP FN 'ADVISED)
                                          [MAPC
                                            (CDR OLD)
                                            '(LAMBDA
                                               (ADV)
                                               (APPLY 'ADVISE1
                                                 (CONS FN ADV]
                                          (RETURN FN))
                                        (T (RETURN NIL])
  
(REBREAK
  (NLAMBDA L
           (MAPCAR (COND ((EQUAL L '(T))
                           (LIST (DEBUG-LAST BROKENFNS 'BROKEN NIL)))
                         (L)
                         (T BROKENFNS))
                   '(LAMBDA (FN)
                            (OR (REBREAK1 FN)
                                (LIST FN '- 'NO 'BREAK 'INFORMATION 'SAVED))))))
  
(REBREAK1
  [LAMBDA (FN)
          (SETQ FN (ADDINNAME FN))
          (PROG ((OLD (GETPROP FN 'BROKEN)))
                (COND ((AND OLD (NULL (CAR OLD)))
                        (BREAK0 FN (CADR OLD) (CADDR OLD))
                        (RETURN FN))
                      (T (RETURN NIL])
  
(REMINNAME
  [LAMBDA (FN ALIAS)
          (COND ((NLISTP FN)
                  [COND ((SETQ ALIAS (GETPROP FN 'ALIAS))
                          [PUTPROP
                            (CAR ALIAS)
                            'FNCELL
                            (SUBST (CDR ALIAS)
                                   (INNAME (CDR ALIAS) (CAR ALIAS))
                                   (GETD (CAR ALIAS]
                          (PUTPROP
                            (CAR ALIAS)
                            'NAMESCHANGED
                            (REMOVE
                              (CDR ALIAS)
                              (GETPROP (CAR ALIAS) 'NAMESCHANGED]
                  FN)
                ((EQ (CADR FN) 'IN)
                  (REMINNAME (INNAME (CAR FN) (CADDR FN])
  
(THEINNAME
  [LAMBDA (X)
          (COND ((NLISTP X) X)
                ((EQ (CADR X) 'IN) (INNAME (CAR X) (CADDR X])
  
(TRACE
  [NLAMBDA L
           (MAPCAR L
                   '(LAMBDA (FN IFN TRV)
                            (SETQ TRV T)
                            (AND (LISTP FN)
                                 (EQ (CAR FN) 'QUOTE)
                                 (SETQ FN (CADR FN)))
                            (COND ((AND (LISTP FN) (NEQ (CADR FN) 'IN))
                                    (SETQ TRV (CONS 'ONLY (CDR FN)))
                                    (SETQ FN (CAR FN))))
                            (SETQ IFN (THEINNAME FN))
                            (COND ((GETPROP IFN 'TRACED) NIL)
                                  ((AND (LITATOM FN) (NULL (GETD FN)))
                                    (LIST FN 'NOT 'DEFINED))
                                  ((NULL (ADVISE1 FN
                                           (LIST 'TRACE-PRINT
                                             (KWOTE IFN)
                                             (KWOTE TRV))))
                                    NIL)
                                  (T (PUTPROP IFN 'TRACED T)
                                     (ADVISE1 FN 'BIND
                                       '(*TRACEN (ADD1 *TRACEN)))
                                     (ADVISE1 FN 'AFTER
                                       (LIST 'TRACE-PRINT (KWOTE IFN])
  
(TRACE-PRINT
  [LAMBDA (FN FLG TRRS)
          (COND
            (*TRACING NIL)
            (T (PROG ((*TRACING T))
                     (AND (GREATERP *TRACEN 15) (SETQ *TRACEN -1))
                     (RPTQ *TRACEN (PROGN (PRIN1 'I) (SPACES 2)))
                     (SETQ TRRS (PRINTLEVEL-PUSH *PRINTLEVEL))
                     (COND [FLG (PRIN1 "--]")
                                (SPACES 1)
                                (PRIN2 FN)
                                (SPACES 1)
                                (COND ((EQ FLG T)
                                        (PRINT (PRVARS (*ARGLIST FN)
                                                       (BINDENV FN))))
                                      ((CDR FLG)
                                        (PRINT (PRVARS (CDR FLG)
                                                       (BINDENV FN))))
                                      (T (TERPRI]
                           (T (PRIN1 "[--")
                              (SPACES 1)
                              (PRIN2 FN)
                              (SPACES 1)
                              (PRINT !VALUE)))
                     (RESET-DRAIN TRRS])
  
(UNADVISE
  (NLAMBDA L
           (MAPCAR (COND ((EQUAL L '(T))
                           (LIST (DEBUG-LAST ADVISEDFNS 'ADVISED T)))
                         (L)
                         (T ADVISEDFNS))
                   'UNADVISE1)))
  
(UNADVISE1
  (LAMBDA (FN)
          (SETQ FN (THEINNAME FN))
          (PROG ((OLD (GETPROP FN 'ADVISED)) (BR (UNBREAK1 FN)))
                (OR OLD (RETURN NIL))
                (OR (CAR OLD) (RETURN NIL))
                (PUTPROP FN 'FNCELL (CAR OLD))
                (RPLACA OLD NIL)
                (COND (BR (REBREAK1 FN)) ((REMINNAME FN)))
                (RETURN FN))))
  
(UNBREAK
  (NLAMBDA L
           (MAPCAR (COND ((EQUAL L '(T))
                           (LIST (DEBUG-LAST BROKENFNS 'BROKEN T)))
                         (L)
                         (T (UNION (DEBUG-TRACED) BROKENFNS)))
                   '(LAMBDA (FN)
                            (COND ((GETPROP (THEINNAME FN) 'TRACED)
                                    (UNBREAK1 FN)
                                    (REMPROP (THEINNAME FN) 'TRACED)
                                    (UNADVISE1 FN))
                                  ((UNBREAK1 FN))
                                  (T '(NOT BROKEN)))))))
  
(UNBREAK1
  (LAMBDA (FN)
          (SETQ FN (THEINNAME FN))
          (PROG ((OLD (GETPROP FN 'BROKEN)))
                (OR OLD (RETURN NIL))
                (OR (CAR OLD) (RETURN NIL))
                (PUTPROP FN 'FNCELL (CAR OLD))
                (RPLACA OLD NIL)
                (OR (CAR (GETPROP FN 'ADVISED)) (REMINNAME FN))
                (RETURN FN))))
  
(UNTRACE
  [NLAMBDA L
           (MAPCAR [OR L
                       (REMOVE NIL
                         (MAPCAR ADVISEDFNS
                           '(LAMBDA
                              (X)
                              (AND (GETPROP X 'TRACED) X]
                   '(LAMBDA (FN)
                            (SETQ FN (THEINNAME FN))
                            (REMPROP FN 'TRACED)
                            (UNADVISE1 FN])
  
)
(PRINT 'DEBUG2FNS)
(RPAQQ DEBUG2FNS
       (ADDINNAME ADVISE ADVISE1 ADVISE-BODY BREAK BREAK-BODY BREAK0 DEBUG-INLIST DEBUG-LAST
         DEBUG-TRACED INNAME LAMBDAEQV 
         PUTD PUTD1 READVISE REBREAK REBREAK1 REMINNAME THEINNAME TRACE TRACE-PRINT 
         UNADVISE UNADVISE1 UNBREAK UNBREAK1 UNTRACE))
(RPAQQ DEBUG2COMS (DEBUG PACKAGE 2))
(RPAQ DEBUG2GENNR 0)
(PRINT 'DEBUG2VARS)
[RPAQQ DEBUG2VARS
       ((P (RPAQ BROKENFNS) (RPAQ *BRKFLG) (RPAQ DFNFLG))
         (P (RPAQ ADVISEDFNS)
            (RPAQ !ADVISEFLG)
            (RPAQ *TRACEN -1)
            (RPAQ *TRACING)
            (RPAQ *PRINTLEVEL 3]
(RPAQ BROKENFNS)
(RPAQ *BRKFLG)
(RPAQ DFNFLG)
(RPAQ ADVISEDFNS)
(RPAQ !ADVISEFLG)
(RPAQ *TRACEN -1)
(RPAQ *TRACING)
(RPAQ *PRINTLEVEL 3)
STOP
