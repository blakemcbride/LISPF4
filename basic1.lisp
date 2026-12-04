'BASIC1-PACKAGE
(MAPC '(1 2 3 4 5 6 7) '(LAMBDA (X) (SYSFLAG X T]
(IOTAB 4 150)
(IOTAB 8 78)
[PUTPROP 'PUTD 'FNCELL '(LAMBDA (FN DEF) (PUTPROP FN 'FNCELL DEF]
[PUTD 'DEFINEQ '(NLAMBDA L (MAPC L '(LAMBDA (X) (PUTD (CAR X) (CADR X]
[PUTD 'FILEHEADER '(NLAMBDA (A) (PRINT (LIST 'FILEHEADER A]
[PUTD 'READFILE
      '(LAMBDA (FILE)
               (PROG (LFN TEMP OK EOFU)
                     (OR (SETQ LFN (OPEN0 FILE T NIL))
                         (RETURN))
                     (SETQ TEMP (IOTAB 1 LFN))
                     (SETQ EOFU (XCALL 3 LFN))
                     (SETQ OK
                           (PROG (&&X)
                            LOOP (SELECTQ (SETQ &&X (READ))
                                          (STOP (RETURN T))
                                          (EVALA &&X NIL))
                                 (GO LOOP)
                            ERRORSET
                                 (RETURN NIL)))
                     (IOTAB 1 TEMP)
                     (XCALL 3 EOFU)
                     (XCALL 2 LFN)
                     (AND OK (RETURN LFN))
                     (PRIN1 FILE)
                     (PRIN1 " - ABANDONED")
                     (TERPRI)
                     (RETURN]
(PUTD 'PRINT '(LAMBDA (A) (PRIN0 A T) (TERPRI) A))
