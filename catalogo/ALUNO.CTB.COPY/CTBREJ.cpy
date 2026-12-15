      *================================================================*
      * CTBREJ   - REJEITADAS NA VALIDACAO (LAYOUT FIXO DO DESAFIO)    *
      * LRECL 100, RECFM FB. GRAVADO PELO CTBVALID (STEP020).          *
      *================================================================*
       01  REG-REJEITADA.
      *    O DETALHE COMO CHEGOU NO LOTE (CTBLOTE)
           05  RJ-DETALHE             PIC X(80).
           05  RJ-MOTIVO              PIC X(02).
      *    VALOR QUE ENTRA NA CONFERENCIA: ZERO QUANDO NAO E NUMERICO
           05  RJ-VALOR-CONTROLE      PIC 9(09)V99.
           05  FILLER                 PIC X(07).
