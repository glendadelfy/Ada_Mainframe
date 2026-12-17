      * PROGRAMA : CTBLIQUI                                            *
      * PARTE 4  : RELATORIO DE LIQUIDACAO (STEP050)                   *
      * OBJETIVO : LISTA AS TRANSACOES VALORADAS COM O CARTAO          *
      *            MASCARADO, TOTALIZA POR BANDEIRA (QUEBRA), CALCULA  *
      *            A POSICAO LIQUIDA DO EMISSOR COM CADA BANDEIRA E    *
      *            FECHA O LOTE: ACEITAS + REJEITADAS = TRAILER.       *
      * REGRA    : POSICAO = VENDAS - ESTORNOS                         *
      *                    - (INTERCAMBIO DAS VENDAS                   *
      *                       - INTERCAMBIO DOS ESTORNOS)              *
      *                    + TARIFAS (DE VENDAS E DE ESTORNOS)         *
      *            POSITIVA = A PAGAR A BANDEIRA                       *
      *            NEGATIVA = A RECEBER DA BANDEIRA                    *
      * ENTRADAS : DD VALORADA - CTBVAL,  FB 100, POR BANDEIRA/IRD/RRN *
      *            DD REJEITA  - CTBREJ,  FB 100                       *
      *            DD LOTE     - CTBLOTE, FB 80 (HEADER E TRAILER)     *
      * SAIDA    : DD RELATO   - RELATORIO, FB 132                     *
      * RETORNO  : 0 = LOTE FECHADO, 8 = FECHAMENTO NAO CONFERE,       *
      *            16 = ERRO DE ARQUIVO                                *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTBLIQUI.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT VALORADA   ASSIGN TO VALORADA
                  FILE STATUS IS WS-FS-VALORADA.
           SELECT REJEITADAS ASSIGN TO REJEITA
                  FILE STATUS IS WS-FS-REJEITA.
           SELECT LOTE       ASSIGN TO LOTE
                  FILE STATUS IS WS-FS-LOTE.
           SELECT RELATORIO  ASSIGN TO RELATO
                  FILE STATUS IS WS-FS-RELATO.

       DATA DIVISION.
       FILE SECTION.
       FD  VALORADA
           RECORDING MODE IS F.
           COPY CTBVAL.
       FD  REJEITADAS
           RECORDING MODE IS F.
           COPY CTBREJ.
       FD  LOTE
           RECORDING MODE IS F.
           COPY CTBLOTE.
       FD  RELATORIO
           RECORDING MODE IS F.
       01  REG-RELATORIO              PIC X(132).

       WORKING-STORAGE SECTION.
       01  WS-FS-VALORADA             PIC X(02).
           88  WS-FS-VAL-OK                     VALUE '00'.
           88  WS-FS-VAL-FIM                    VALUE '10'.
       01  WS-FS-REJEITA              PIC X(02).
           88  WS-FS-REJ-OK                     VALUE '00'.
           88  WS-FS-REJ-FIM                    VALUE '10'.
       01  WS-FS-LOTE                 PIC X(02).
           88  WS-FS-LOTE-OK                    VALUE '00'.
           88  WS-FS-LOTE-FIM                   VALUE '10'.
       01  WS-FS-RELATO               PIC X(02).
           88  WS-FS-REL-OK                     VALUE '00'.

       01  WS-FIM-VALORADA            PIC X(01) VALUE 'N'.
           88  WS-ACABOU-VALORADA               VALUE 'S'.
       01  WS-FIM-REJEITA             PIC X(01) VALUE 'N'.
           88  WS-ACABOU-REJEITA                VALUE 'S'.
       01  WS-FIM-LOTE                PIC X(01) VALUE 'N'.
           88  WS-ACABOU-LOTE                   VALUE 'S'.

       01  WS-RC                      PIC 9(02)     VALUE ZERO.
       01  WS-ID-LOTE                 PIC X(08)     VALUE SPACES.
       01  WS-DATA-PROC               PIC 9(08)     VALUE ZERO.
       01  WS-DATA-PROC-R REDEFINES WS-DATA-PROC.
           05  WS-DP-ANO              PIC 9(04).
           05  WS-DP-MES              PIC 9(02).
           05  WS-DP-DIA              PIC 9(02).
       01  WS-BANDEIRA-ATUAL          PIC X(01)     VALUE SPACES.
       01  WS-NOME-BANDEIRA           PIC X(10)     VALUE SPACES.

      *--- MASCARAMENTO DO CARTAO (6 PRIMEIROS E 4 ULTIMOS) -----------*
       01  WS-CARTAO-ABERTO           PIC X(16)     VALUE SPACES.
       01  WS-CARTAO-MASC             PIC X(16)     VALUE SPACES.

      *--- TOTAIS DA BANDEIRA EM ANDAMENTO ----------------------------*
       01  WS-BAND-QTD-VENDAS         PIC 9(07)      VALUE ZERO.
       01  WS-BAND-VAL-VENDAS         PIC 9(13)V99   VALUE ZERO.
       01  WS-BAND-QTD-ESTORNOS       PIC 9(07)      VALUE ZERO.
       01  WS-BAND-VAL-ESTORNOS       PIC 9(13)V99   VALUE ZERO.
       01  WS-BAND-INTERCAMBIO        PIC S9(13)V99  VALUE ZERO.
       01  WS-BAND-TARIFA             PIC 9(13)V99   VALUE ZERO.
       01  WS-BAND-POSICAO            PIC S9(13)V99  VALUE ZERO.

      *--- TOTAL DO DIA -----------------------------------------------*
       01  WS-TOT-POSICAO             PIC S9(13)V99  VALUE ZERO.
       01  WS-SITUACAO                PIC X(10)      VALUE SPACES.

      *--- FECHAMENTO DO LOTE -----------------------------------------*
       01  WS-T-QTD                   PIC 9(07)      VALUE ZERO.
       01  WS-T-VALOR                 PIC 9(13)V99   VALUE ZERO.
       01  WS-ACE-QTD                 PIC 9(07)      VALUE ZERO.
       01  WS-ACE-VALOR               PIC 9(13)V99   VALUE ZERO.
       01  WS-REJ-QTD                 PIC 9(07)      VALUE ZERO.
       01  WS-REJ-VALOR               PIC 9(13)V99   VALUE ZERO.
       01  WS-SOMA-QTD                PIC 9(07)      VALUE ZERO.
       01  WS-SOMA-VALOR              PIC 9(13)V99   VALUE ZERO.

      *--- LINHAS DO RELATORIO ----------------------------------------*
       01  WS-LINHA                   PIC X(132)     VALUE SPACES.
       01  WS-TRACOS                  PIC X(132)     VALUE ALL '-'.

       01  WS-CAB1.
           05  FILLER PIC X(48) VALUE
               'CTBLIQUI - RELATORIO DE LIQUIDACAO POR BANDEIRA'.
           05  FILLER PIC X(06) VALUE 'LOTE: '.
           05  WS-C1-LOTE             PIC X(08).
           05  FILLER PIC X(26) VALUE
               '   DATA DE PROCESSAMENTO: '.
           05  WS-C1-DIA              PIC 9(02).
           05  FILLER PIC X(01) VALUE '/'.
           05  WS-C1-MES              PIC 9(02).
           05  FILLER PIC X(01) VALUE '/'.
           05  WS-C1-ANO              PIC 9(04).
           05  FILLER PIC X(34) VALUE SPACES.

       01  WS-CAB-BANDEIRA.
           05  FILLER PIC X(09) VALUE 'BANDEIRA '.
           05  WS-CB-NOME             PIC X(10).
           05  FILLER PIC X(113) VALUE SPACES.

       01  WS-CAB-COLUNAS.
           05  FILLER PIC X(18) VALUE 'CARTAO'.
           05  FILLER PIC X(14) VALUE 'RRN'.
           05  FILLER PIC X(10) VALUE 'TIPO'.
           05  FILLER PIC X(06) VALUE 'IRD'.
           05  FILLER PIC X(16) VALUE '           VALOR'.
           05  FILLER PIC X(16) VALUE '     INTERCAMBIO'.
           05  FILLER PIC X(16) VALUE '          TARIFA'.
           05  FILLER PIC X(36) VALUE SPACES.

       01  WS-DETALHE.
           05  WS-D-CARTAO            PIC X(16).
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-D-RRN               PIC X(12).
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-D-TIPO              PIC X(07).
           05  FILLER                 PIC X(03) VALUE SPACES.
           05  WS-D-IRD               PIC X(02).
           05  FILLER                 PIC X(06) VALUE SPACES.
           05  WS-D-VALOR             PIC ZZZ,ZZZ,ZZ9.99.
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-D-INTERCAMBIO       PIC ZZZ,ZZZ,ZZ9.99.
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-D-TARIFA            PIC ZZZ,ZZZ,ZZ9.99.
           05  FILLER                 PIC X(36) VALUE SPACES.

       01  WS-SUB-QTD-VALOR.
           05  FILLER                 PIC X(04) VALUE SPACES.
           05  WS-SQ-ROTULO           PIC X(40).
           05  WS-SQ-QTD              PIC ZZZ,ZZ9.
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-SQ-VALOR            PIC ---,---,---,--9.99.
           05  FILLER                 PIC X(01) VALUE SPACES.
           05  WS-SQ-SITUACAO         PIC X(10).
           05  FILLER                 PIC X(50) VALUE SPACES.

       01  WS-TOT-LINHA.
           05  FILLER PIC X(44) VALUE
               'POSICAO TOTAL DO DIA (SOMA DAS BANDEIRAS)'.
           05  FILLER                 PIC X(09) VALUE SPACES.
           05  WS-TL-POSICAO          PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05  FILLER                 PIC X(01) VALUE SPACES.
           05  WS-TL-SITUACAO         PIC X(10).
           05  FILLER                 PIC X(50) VALUE SPACES.

       01  WS-FEC-CAB.
           05  FILLER PIC X(40) VALUE 'FECHAMENTO DO LOTE'.
           05  FILLER PIC X(07) VALUE '    QTD'.
           05  FILLER PIC X(20) VALUE '               VALOR'.
           05  FILLER PIC X(65) VALUE SPACES.

       01  WS-FEC-LINHA.
           05  WS-FL-ROTULO           PIC X(40).
           05  WS-FL-QTD              PIC ZZZ,ZZ9.
           05  FILLER                 PIC X(02) VALUE SPACES.
           05  WS-FL-VALOR            PIC ZZZ,ZZZ,ZZZ,ZZ9.99.
           05  FILLER                 PIC X(65) VALUE SPACES.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-INICIAR THRU 1000-INICIAR-FIM
           PERFORM 2000-PROCESSAR THRU 2000-PROCESSAR-FIM
              UNTIL WS-ACABOU-VALORADA
           PERFORM 3000-FINALIZAR THRU 3000-FINALIZAR-FIM
           STOP RUN.
       0000-PRINCIPAL-FIM.
           EXIT.

       1000-INICIAR.
           OPEN INPUT VALORADA
           IF NOT WS-FS-VAL-OK
              DISPLAY 'CTBLIQUI - ERRO NO OPEN DE VALORADA. FS='
                      WS-FS-VALORADA
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           OPEN INPUT REJEITADAS
           IF NOT WS-FS-REJ-OK
              DISPLAY 'CTBLIQUI - ERRO NO OPEN DE REJEITA. FS='
                      WS-FS-REJEITA
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           OPEN INPUT LOTE
           IF NOT WS-FS-LOTE-OK
              DISPLAY 'CTBLIQUI - ERRO NO OPEN DO LOTE. FS='
                      WS-FS-LOTE
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           OPEN OUTPUT RELATORIO
           IF NOT WS-FS-REL-OK
              DISPLAY 'CTBLIQUI - ERRO NO OPEN DE RELATO. FS='
                      WS-FS-RELATO
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           PERFORM 1100-LER-CONTROLE THRU 1100-LER-CONTROLE-FIM
              UNTIL WS-ACABOU-LOTE
           CLOSE LOTE
           PERFORM 1200-SOMAR-REJEITADA THRU 1200-SOMAR-REJEITADA-FIM
              UNTIL WS-ACABOU-REJEITA
           CLOSE REJEITADAS
           MOVE WS-ID-LOTE             TO WS-C1-LOTE
           MOVE WS-DP-DIA              TO WS-C1-DIA
           MOVE WS-DP-MES              TO WS-C1-MES
           MOVE WS-DP-ANO              TO WS-C1-ANO
           MOVE WS-CAB1                TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-TRACOS              TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           PERFORM 8000-LER-VALORADA THRU 8000-LER-VALORADA-FIM.
       1000-INICIAR-FIM.
           EXIT.

       1100-LER-CONTROLE.
           READ LOTE
           EVALUATE TRUE
              WHEN WS-FS-LOTE-FIM
                 SET WS-ACABOU-LOTE    TO TRUE
              WHEN NOT WS-FS-LOTE-OK
                 DISPLAY 'CTBLIQUI - ERRO NO READ DO LOTE. FS='
                         WS-FS-LOTE
                 PERFORM 9900-ERRO THRU 9900-ERRO-FIM
              WHEN LT-HEADER
                 MOVE LT-H-ID-LOTE     TO WS-ID-LOTE
                 MOVE LT-H-DATA-PROC   TO WS-DATA-PROC
              WHEN LT-TRAILER
                 MOVE LT-T-QTD         TO WS-T-QTD
                 MOVE LT-T-VALOR       TO WS-T-VALOR
           END-EVALUATE.
       1100-LER-CONTROLE-FIM.
           EXIT.

       1200-SOMAR-REJEITADA.
           READ REJEITADAS
           EVALUATE TRUE
              WHEN WS-FS-REJ-OK
                 ADD 1                 TO WS-REJ-QTD
                 ADD RJ-VALOR-CONTROLE TO WS-REJ-VALOR
              WHEN WS-FS-REJ-FIM
                 SET WS-ACABOU-REJEITA TO TRUE
              WHEN OTHER
                 DISPLAY 'CTBLIQUI - ERRO NO READ DE REJEITA. FS='
                         WS-FS-REJEITA
                 PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-EVALUATE.
       1200-SOMAR-REJEITADA-FIM.
           EXIT.

       2000-PROCESSAR.
      *    (4.8) QUEBRA POR BANDEIRA. WS-BANDEIRA-ATUAL EM BRANCO
      *    INDICA QUE AINDA NAO HA BANDEIRA ABERTA PARA FECHAR.
           IF VL-BANDEIRA NOT = WS-BANDEIRA-ATUAL
              IF WS-BANDEIRA-ATUAL NOT = SPACES
                 PERFORM 2300-FECHAR-BANDEIRA
                    THRU 2300-FECHAR-BANDEIRA-FIM
              END-IF
              PERFORM 2100-ABRIR-BANDEIRA THRU 2100-ABRIR-BANDEIRA-FIM
           END-IF
           PERFORM 2200-DETALHE THRU 2200-DETALHE-FIM
           PERFORM 8000-LER-VALORADA THRU 8000-LER-VALORADA-FIM.
       2000-PROCESSAR-FIM.
           EXIT.

       2100-ABRIR-BANDEIRA.
           MOVE VL-BANDEIRA            TO WS-BANDEIRA-ATUAL
           EVALUATE VL-BANDEIRA
              WHEN 'A'  MOVE 'ALFA'    TO WS-NOME-BANDEIRA
              WHEN 'B'  MOVE 'BETA'    TO WS-NOME-BANDEIRA
              WHEN 'G'  MOVE 'GAMA'    TO WS-NOME-BANDEIRA
              WHEN OTHER
                 MOVE VL-BANDEIRA      TO WS-NOME-BANDEIRA
           END-EVALUATE
           MOVE ZERO TO WS-BAND-QTD-VENDAS   WS-BAND-VAL-VENDAS
                        WS-BAND-QTD-ESTORNOS WS-BAND-VAL-ESTORNOS
                        WS-BAND-INTERCAMBIO  WS-BAND-TARIFA
                        WS-BAND-POSICAO
           MOVE SPACES                 TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-NOME-BANDEIRA       TO WS-CB-NOME
           MOVE WS-CAB-BANDEIRA        TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-CAB-COLUNAS         TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM.
       2100-ABRIR-BANDEIRA-FIM.
           EXIT.

       2200-DETALHE.
           MOVE VL-NUM-CARTAO          TO WS-CARTAO-ABERTO
           PERFORM 9800-MASCARAR-CARTAO THRU 9800-MASCARAR-CARTAO-FIM
           MOVE WS-CARTAO-MASC         TO WS-D-CARTAO
           MOVE VL-RRN                 TO WS-D-RRN
           MOVE VL-IRD                 TO WS-D-IRD
           MOVE VL-VALOR               TO WS-D-VALOR
           MOVE VL-INTERCAMBIO         TO WS-D-INTERCAMBIO
           MOVE VL-TARIFA              TO WS-D-TARIFA
      *    (4.5) O ESTORNO DEVOLVE O INTERCAMBIO (SUBTRAI), MAS A
      *    TARIFA E CUSTO NOS DOIS CASOS (SEMPRE SOMA).
           IF VL-VENDA
              MOVE 'VENDA'             TO WS-D-TIPO
              ADD 1                    TO WS-BAND-QTD-VENDAS
              ADD VL-VALOR             TO WS-BAND-VAL-VENDAS
              ADD VL-INTERCAMBIO       TO WS-BAND-INTERCAMBIO
           ELSE
              MOVE 'ESTORNO'           TO WS-D-TIPO
              ADD 1                    TO WS-BAND-QTD-ESTORNOS
              ADD VL-VALOR             TO WS-BAND-VAL-ESTORNOS
              SUBTRACT VL-INTERCAMBIO  FROM WS-BAND-INTERCAMBIO
           END-IF
           ADD VL-TARIFA               TO WS-BAND-TARIFA
           ADD 1                       TO WS-ACE-QTD
           ADD VL-VALOR                TO WS-ACE-VALOR
           MOVE WS-DETALHE             TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM.
       2200-DETALHE-FIM.
           EXIT.

       2300-FECHAR-BANDEIRA.
      *    (4.5) POSICAO = VENDAS - ESTORNOS - INTERCAMBIO + TARIFAS
           COMPUTE WS-BAND-POSICAO = WS-BAND-VAL-VENDAS
                                   - WS-BAND-VAL-ESTORNOS
                                   - WS-BAND-INTERCAMBIO
                                   + WS-BAND-TARIFA
           MOVE SPACES                 TO WS-SUB-QTD-VALOR
           MOVE 'VENDAS'               TO WS-SQ-ROTULO
           MOVE WS-BAND-QTD-VENDAS     TO WS-SQ-QTD
           MOVE WS-BAND-VAL-VENDAS     TO WS-SQ-VALOR
           PERFORM 8600-IMPRIMIR-SUB THRU 8600-IMPRIMIR-SUB-FIM
           MOVE 'ESTORNOS'             TO WS-SQ-ROTULO
           MOVE WS-BAND-QTD-ESTORNOS   TO WS-SQ-QTD
           MOVE WS-BAND-VAL-ESTORNOS   TO WS-SQ-VALOR
           PERFORM 8600-IMPRIMIR-SUB THRU 8600-IMPRIMIR-SUB-FIM
           MOVE 'INTERCAMBIO (VENDAS - ESTORNOS)' TO WS-SQ-ROTULO
           MOVE ZERO                   TO WS-SQ-QTD
           MOVE WS-BAND-INTERCAMBIO    TO WS-SQ-VALOR
           PERFORM 8600-IMPRIMIR-SUB THRU 8600-IMPRIMIR-SUB-FIM
           MOVE 'TARIFA DE BANDEIRA'   TO WS-SQ-ROTULO
           MOVE WS-BAND-TARIFA         TO WS-SQ-VALOR
           PERFORM 8600-IMPRIMIR-SUB THRU 8600-IMPRIMIR-SUB-FIM
           MOVE 'POSICAO LIQUIDA COM A BANDEIRA' TO WS-SQ-ROTULO
      *    POSICAO SEM SINAL: O SENTIDO APARECE NA SITUACAO.
           IF WS-BAND-POSICAO < ZERO
              COMPUTE WS-SQ-VALOR = WS-BAND-POSICAO * -1
           ELSE
              MOVE WS-BAND-POSICAO     TO WS-SQ-VALOR
           END-IF
           PERFORM 2400-SITUACAO THRU 2400-SITUACAO-FIM
           MOVE WS-SITUACAO            TO WS-SQ-SITUACAO
           PERFORM 8600-IMPRIMIR-SUB THRU 8600-IMPRIMIR-SUB-FIM
           ADD WS-BAND-POSICAO         TO WS-TOT-POSICAO.
       2300-FECHAR-BANDEIRA-FIM.
           EXIT.

      *--- DEVOLVE EM WS-SITUACAO A SITUACAO DE WS-BAND-POSICAO -------*
       2400-SITUACAO.
      *    (4.5) A SITUACAO VEM DO SINAL DE WS-BAND-POSICAO.
           EVALUATE TRUE
              WHEN WS-BAND-POSICAO > ZERO
                 MOVE 'A PAGAR'        TO WS-SITUACAO
              WHEN WS-BAND-POSICAO < ZERO
                 MOVE 'A RECEBER'      TO WS-SITUACAO
              WHEN OTHER
                 MOVE 'ZERADA'         TO WS-SITUACAO
           END-EVALUATE.
       2400-SITUACAO-FIM.
           EXIT.

       3000-FINALIZAR.
           IF WS-BANDEIRA-ATUAL NOT = SPACES
              PERFORM 2300-FECHAR-BANDEIRA
                 THRU 2300-FECHAR-BANDEIRA-FIM
           END-IF
           PERFORM 3100-TOTAL-DIA THRU 3100-TOTAL-DIA-FIM
           PERFORM 3200-FECHAMENTO THRU 3200-FECHAMENTO-FIM
           CLOSE VALORADA RELATORIO
           DISPLAY 'CTBLIQUI - RC=' WS-RC
           MOVE WS-RC                  TO RETURN-CODE.
       3000-FINALIZAR-FIM.
           EXIT.

       3100-TOTAL-DIA.
           MOVE SPACES                 TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-TRACOS              TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-TOT-POSICAO         TO WS-BAND-POSICAO
           IF WS-BAND-POSICAO < ZERO
              COMPUTE WS-TL-POSICAO = WS-BAND-POSICAO * -1
           ELSE
              MOVE WS-BAND-POSICAO     TO WS-TL-POSICAO
           END-IF
           PERFORM 2400-SITUACAO THRU 2400-SITUACAO-FIM
           MOVE WS-SITUACAO            TO WS-TL-SITUACAO
           MOVE WS-TOT-LINHA           TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM.
       3100-TOTAL-DIA-FIM.
           EXIT.

       3200-FECHAMENTO.
           MOVE SPACES                 TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-TRACOS              TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE WS-FEC-CAB             TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE 'TOTAL DO LOTE (TRAILER)' TO WS-FL-ROTULO
           MOVE WS-T-QTD               TO WS-FL-QTD
           MOVE WS-T-VALOR             TO WS-FL-VALOR
           PERFORM 8700-IMPRIMIR-FEC THRU 8700-IMPRIMIR-FEC-FIM
           MOVE 'ACEITAS (VALORADAS NESTE RELATORIO)' TO WS-FL-ROTULO
           MOVE WS-ACE-QTD             TO WS-FL-QTD
           MOVE WS-ACE-VALOR           TO WS-FL-VALOR
           PERFORM 8700-IMPRIMIR-FEC THRU 8700-IMPRIMIR-FEC-FIM
           MOVE 'REJEITADAS NA VALIDACAO' TO WS-FL-ROTULO
           MOVE WS-REJ-QTD             TO WS-FL-QTD
           MOVE WS-REJ-VALOR           TO WS-FL-VALOR
           PERFORM 8700-IMPRIMIR-FEC THRU 8700-IMPRIMIR-FEC-FIM
           COMPUTE WS-SOMA-QTD   = WS-ACE-QTD + WS-REJ-QTD
           COMPUTE WS-SOMA-VALOR = WS-ACE-VALOR + WS-REJ-VALOR
           MOVE 'ACEITAS + REJEITADAS' TO WS-FL-ROTULO
           MOVE WS-SOMA-QTD            TO WS-FL-QTD
           MOVE WS-SOMA-VALOR          TO WS-FL-VALOR
           PERFORM 8700-IMPRIMIR-FEC THRU 8700-IMPRIMIR-FEC-FIM
      *    (4.6) SO FECHA SE QUANTIDADE E VALOR FOREM IGUAIS AO TRAILER
           IF WS-SOMA-QTD = WS-T-QTD
              AND WS-SOMA-VALOR = WS-T-VALOR
              MOVE 'SITUACAO: LOTE FECHADO' TO WS-LINHA
           ELSE
              MOVE 'SITUACAO: FECHAMENTO NAO CONFERE' TO WS-LINHA
              MOVE 8                   TO WS-RC
           END-IF
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           DISPLAY 'CTBLIQUI - ' WS-LINHA (1:60).
       3200-FECHAMENTO-FIM.
           EXIT.

       8000-LER-VALORADA.
           READ VALORADA
           EVALUATE TRUE
              WHEN WS-FS-VAL-OK
                 CONTINUE
              WHEN WS-FS-VAL-FIM
                 SET WS-ACABOU-VALORADA TO TRUE
              WHEN OTHER
                 DISPLAY 'CTBLIQUI - ERRO NO READ DE VALORADA. FS='
                         WS-FS-VALORADA
                 PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-EVALUATE.
       8000-LER-VALORADA-FIM.
           EXIT.

       8500-IMPRIMIR.
           WRITE REG-RELATORIO FROM WS-LINHA
           IF NOT WS-FS-REL-OK
              DISPLAY 'CTBLIQUI - ERRO NO WRITE DE RELATO. FS='
                      WS-FS-RELATO
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF.
       8500-IMPRIMIR-FIM.
           EXIT.

       8600-IMPRIMIR-SUB.
           MOVE WS-SUB-QTD-VALOR       TO WS-LINHA
           IF WS-SQ-ROTULO (1:6) NOT = 'VENDAS'
              AND WS-SQ-ROTULO (1:8) NOT = 'ESTORNOS'
              MOVE SPACES              TO WS-LINHA (45:7)
           END-IF
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM
           MOVE SPACES                 TO WS-SQ-SITUACAO.
       8600-IMPRIMIR-SUB-FIM.
           EXIT.

       8700-IMPRIMIR-FEC.
           MOVE WS-FEC-LINHA           TO WS-LINHA
           PERFORM 8500-IMPRIMIR THRU 8500-IMPRIMIR-FIM.
       8700-IMPRIMIR-FEC-FIM.
           EXIT.

       9800-MASCARAR-CARTAO.
      *    (4.7) PCI DSS: 6 PRIMEIROS + 6 ASTERISCOS + 4 ULTIMOS.
           MOVE ALL '*'                TO WS-CARTAO-MASC
           MOVE WS-CARTAO-ABERTO (1:6)  TO WS-CARTAO-MASC (1:6)
           MOVE WS-CARTAO-ABERTO (13:4) TO WS-CARTAO-MASC (13:4).
       9800-MASCARAR-CARTAO-FIM.
           EXIT.

       9900-ERRO.
           DISPLAY 'CTBLIQUI - PROCESSAMENTO INTERROMPIDO. RC=16'
           MOVE 16                     TO RETURN-CODE
           STOP RUN.
       9900-ERRO-FIM.
           EXIT.
           