      *================================================================*
      * CTBVAL   - TRANSACAO VALORADA (LAYOUT FIXO DO DESAFIO)         *
      * LRECL 100, RECFM FB. GRAVADO PELO CTBVALOR (STEP040), NA       *
      * ORDEM DO SORT: BANDEIRA, IRD E RRN.                            *
      *================================================================*
       01  REG-VALORADA.
           05  VL-BANDEIRA            PIC X(01).
           05  VL-RRN                 PIC X(12).
           05  VL-NUM-CARTAO          PIC X(16).
           05  VL-TIPO-TRANSACAO      PIC X(01).
               88  VL-VENDA                     VALUE 'V'.
               88  VL-ESTORNO                   VALUE 'E'.
           05  VL-DATA-COMPRA         PIC 9(08).
           05  VL-VALOR               PIC 9(09)V99.
           05  VL-IRD                 PIC X(02).
           05  VL-ESTABELECIMENTO     PIC X(12).
           05  VL-INTERCAMBIO         PIC 9(07)V99.
           05  VL-TARIFA              PIC 9(07)V99.
           05  FILLER                 PIC X(19).
