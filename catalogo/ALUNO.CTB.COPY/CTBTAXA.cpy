      *================================================================*
      * CTBTAXA  - TABELA DE TAXAS DE INTERCAMBIO E DE TARIFA DE       *
      *            BANDEIRA, POR BANDEIRA E IRD                        *
      * LRECL 80, RECFM FB. ORDENADA POR BANDEIRA E IRD.               *
      * TAXAS EM PERCENTUAL COM 4 DECIMAIS (14000 = 1,4000%).          *
      *================================================================*
       01  REG-TAXA.
           05  TX-BANDEIRA            PIC X(01).
           05  TX-IRD                 PIC X(02).
           05  TX-DESCRICAO           PIC X(30).
           05  TX-TAXA-INTERCAMBIO    PIC 9(01)V9(04).
           05  TX-TARIFA-BANDEIRA     PIC 9(01)V9(04).
           05  FILLER                 PIC X(37).
