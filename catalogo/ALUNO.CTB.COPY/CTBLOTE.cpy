      *================================================================*
      * CTBLOTE  - LOTE DE COMPENSACAO RECEBIDO PELA PROCESSADORA DO   *
      *            EMISSOR: HEADER (0), DETALHES (1) E TRAILER (9)     *
      * LRECL 80, RECFM FB. OS DETALHES CHEGAM FORA DE ORDEM DE RRN.   *
      *================================================================*
       01  REG-LOTE.
           05  LT-TIPO-REGISTRO       PIC X(01).
               88  LT-HEADER                    VALUE '0'.
               88  LT-DETALHE                   VALUE '1'.
               88  LT-TRAILER                   VALUE '9'.
           05  LT-CORPO               PIC X(79).
      *--- DETALHE: UMA APRESENTACAO (POSICOES 1 A 80) ----------------*
           05  LT-DETALHE-R REDEFINES LT-CORPO.
      *        A = ALFA, B = BETA, G = GAMA                    (POS 2)
               10  LT-BANDEIRA        PIC X(01).
      *        REFERENCIA UNICA DA APRESENTACAO (DE 37)     (POS 3-14)
               10  LT-RRN             PIC X(12).
               10  LT-NUM-CARTAO      PIC X(16).
      *        V = VENDA, E = ESTORNO                         (POS 31)
               10  LT-TIPO-TRANSACAO  PIC X(01).
                   88  LT-VENDA                 VALUE 'V'.
                   88  LT-ESTORNO               VALUE 'E'.
      *        DE 38: BRANCOS QUANDO NAO HOUVE AUTORIZACAO (POS 32-37)
               10  LT-COD-AUTORIZACAO PIC X(06).
      *        AAAAMMDD                                     (POS 38-45)
               10  LT-DATA-COMPRA     PIC 9(08).
               10  LT-DATA-COMPRA-R REDEFINES LT-DATA-COMPRA.
                   15  LT-ANO-COMPRA  PIC 9(04).
                   15  LT-MES-COMPRA  PIC 9(02).
                   15  LT-DIA-COMPRA  PIC 9(02).
      *        SEMPRE POSITIVO; O SENTIDO VEM DO TIPO      (POS 46-56)
               10  LT-VALOR           PIC 9(09)V99.
      *        INDICADOR DA TAXA DE INTERCAMBIO (IRD)      (POS 57-58)
               10  LT-IRD             PIC X(02).
               10  LT-MCC             PIC X(04).
               10  LT-ESTABELECIMENTO PIC X(12).
               10  FILLER             PIC X(06).
      *--- HEADER -----------------------------------------------------*
           05  LT-HEADER-R REDEFINES LT-CORPO.
               10  LT-H-DATA-PROC     PIC 9(08).
               10  LT-H-ID-LOTE       PIC X(08).
               10  FILLER             PIC X(63).
      *--- TRAILER: TOTAIS DE CONTROLE DOS DETALHES -------------------*
           05  LT-TRAILER-R REDEFINES LT-CORPO.
               10  LT-T-QTD           PIC 9(07).
               10  LT-T-VALOR         PIC 9(13)V99.
               10  FILLER             PIC X(57).
