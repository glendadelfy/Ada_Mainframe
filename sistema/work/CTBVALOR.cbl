      *================================================================*
      * PROGRAMA : CTBVALOR (ESQUELETO DO KIT)                         *
      * PARTE 3  : INTERCAMBIO E TARIFA (STEP040)                      *
      * OBJETIVO : CARREGA A TABELA DE TAXAS EM MEMORIA, BUSCA A TAXA  *
      *            DE CADA TRANSACAO COM SEARCH ALL PELA BANDEIRA E    *
      *            PELO IRD E CALCULA O INTERCAMBIO E A TARIFA, COM    *
      *            ARREDONDAMENTO NA SEGUNDA CASA, TRANSACAO A         *
      *            TRANSACAO.                                          *
      * ENTRADAS : DD ORDENADA - CTBLOTE, FB 80 (SAIDA DO SORT)        *
      *            DD TAXAS    - CTBTAXA, FB 80, ORDENADA POR BANDEIRA *
      *                          E IRD                                 *
      * SAIDA    : DD VALORADA - CTBVAL, FB 100                        *
      * RETORNO  : 0 = OK, 8 = TRANSACAO SEM TAXA CADASTRADA,          *
      *            16 = ERRO DE ARQUIVO OU DE TABELA                   *
      *================================================================*
      * ESQUELETO: ARQUIVOS, FILE STATUS, LEITURA, GRAVACAO E SYSOUT   *
      * JA ESTAO PRONTOS. O GRUPO COMPLETA OS TRECHOS "COMPLETAR".     *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTBVALOR.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ORDENADA   ASSIGN TO ORDENADA
                  FILE STATUS IS WS-FS-ORDENADA.
           SELECT TAXAS      ASSIGN TO TAXAS
                  FILE STATUS IS WS-FS-TAXAS.
           SELECT VALORADA   ASSIGN TO VALORADA
                  FILE STATUS IS WS-FS-VALORADA.

       DATA DIVISION.
       FILE SECTION.
       FD  ORDENADA
           RECORDING MODE IS F.
           COPY CTBLOTE.
       FD  TAXAS
           RECORDING MODE IS F.
           COPY CTBTAXA.
       FD  VALORADA
           RECORDING MODE IS F.
           COPY CTBVAL.

       WORKING-STORAGE SECTION.
       01  WS-FS-ORDENADA             PIC X(02).
           88  WS-FS-ORD-OK                     VALUE '00'.
           88  WS-FS-ORD-FIM                    VALUE '10'.
       01  WS-FS-TAXAS                PIC X(02).
           88  WS-FS-TAX-OK                     VALUE '00'.
           88  WS-FS-TAX-FIM                    VALUE '10'.
       01  WS-FS-VALORADA             PIC X(02).
           88  WS-FS-VAL-OK                     VALUE '00'.

       01  WS-FIM-ORDENADA            PIC X(01) VALUE 'N'.
           88  WS-ACABOU-ORDENADA               VALUE 'S'.
       01  WS-FIM-TAXAS               PIC X(01) VALUE 'N'.
           88  WS-ACABOU-TAXAS                  VALUE 'S'.

      *--- TABELA DE TAXAS EM MEMORIA (SEARCH ALL PELA CHAVE) ---------*
       01  WS-MAX-TAXAS               PIC 9(03) VALUE 50.
       01  WS-QTD-TAXAS               PIC 9(03) VALUE ZERO.
       01  WS-CHAVE-ANTERIOR          PIC X(03) VALUE LOW-VALUES.
      *    COMPLETAR: A TABELA DE TAXAS EM MEMORIA (4.4), ATE 50 LINHAS,
      *    COM OCCURS ... DEPENDING ON WS-QTD-TAXAS, ASCENDING KEY (A
      *    CHAVE E BANDEIRA + IRD) E INDEXED BY, PARA USAR SEARCH ALL.
      *    CADA LINHA GUARDA A CHAVE, A TAXA DE INTERCAMBIO E A TARIFA.
      *--- TABELA DE TAXAS EM MEMORIA --------------------------------*
       01 WS-CHAVE-BUSCA.
           05 WS-BUSCA-BANDEIRA PIC X(01).
           05 WS-BUSCA-IRD      PIC X(02).
       01  WS-TABELA-TAXAS.
           05 WS-TAXA OCCURS 1 TO 50 TIMES
              DEPENDING ON WS-QTD-TAXAS
              ASCENDING KEY IS WS-TB-CHAVE
              INDEXED BY IDX-TAXA.

              10 WS-TB-CHAVE.
                 15 WS-TB-BANDEIRA     PIC X(01).
                 15 WS-TB-IRD          PIC X(02).

              10 WS-TB-INTERCAMBIO     PIC 9V9999.
              10 WS-TB-TARIFA          PIC 9V9999.


       01  WS-CHAVE-ATUAL.
           05 WS-AT-BANDEIRA           PIC X(01).
           05 WS-AT-IRD                PIC X(02).

       01  WS-CALC-INTERCAMBIO         PIC 9(13)V9(06).
       01  WS-CALC-TARIFA              PIC 9(13)V9(06).

       01  WS-RC                      PIC 9(02)     VALUE ZERO.
       01  WS-QTD-LIDAS               PIC 9(07)     VALUE ZERO.
       01  WS-QTD-VALORADAS           PIC 9(07)     VALUE ZERO.
       01  WS-QTD-SEM-TAXA            PIC 9(07)     VALUE ZERO.
       01  WS-TOT-INTERCAMBIO         PIC 9(11)V99  VALUE ZERO.
       01  WS-TOT-TARIFA              PIC 9(11)V99  VALUE ZERO.

       01  WS-QTD-ED                  PIC ZZZ,ZZ9.
       01  WS-VALOR-ED                PIC Z,ZZZ,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-INICIAR THRU 1000-INICIAR-FIM
           PERFORM 2000-PROCESSAR THRU 2000-PROCESSAR-FIM
              UNTIL WS-ACABOU-ORDENADA
           PERFORM 9000-FINALIZAR THRU 9000-FINALIZAR-FIM
           STOP RUN.
       0000-PRINCIPAL-FIM.
           EXIT.

       1000-INICIAR.
           OPEN INPUT TAXAS
           IF NOT WS-FS-TAX-OK
              DISPLAY 'CTBVALOR - ERRO NO OPEN DE TAXAS. FS='
                      WS-FS-TAXAS
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           OPEN INPUT ORDENADA
           IF NOT WS-FS-ORD-OK
              DISPLAY 'CTBVALOR - ERRO NO OPEN DE ORDENADA. FS='
                      WS-FS-ORDENADA
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           OPEN OUTPUT VALORADA
           IF NOT WS-FS-VAL-OK
              DISPLAY 'CTBVALOR - ERRO NO OPEN DE VALORADA. FS='
                      WS-FS-VALORADA
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           PERFORM 1100-CARREGAR-TAXAS THRU 1100-CARREGAR-TAXAS-FIM
           CLOSE TAXAS
           PERFORM 8000-LER-ORDENADA THRU 8000-LER-ORDENADA-FIM.
       1000-INICIAR-FIM.
           EXIT.

       1100-CARREGAR-TAXAS.
           PERFORM 8100-LER-TAXA THRU 8100-LER-TAXA-FIM
           PERFORM 1110-GUARDAR-TAXA THRU 1110-GUARDAR-TAXA-FIM
              UNTIL WS-ACABOU-TAXAS
           MOVE WS-QTD-TAXAS           TO WS-QTD-ED
           DISPLAY 'CTBVALOR - TAXAS CARREGADAS..: ' WS-QTD-ED.
       1100-CARREGAR-TAXAS-FIM.
           EXIT.

       1110-GUARDAR-TAXA.
           IF WS-QTD-TAXAS = WS-MAX-TAXAS
              DISPLAY 'CTBVALOR - TABELA DE TAXAS COM MAIS DE '
                      WS-MAX-TAXAS ' LINHAS'
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           MOVE TX-BANDEIRA TO WS-AT-BANDEIRA
           MOVE TX-IRD      TO WS-AT-IRD

      *    SEARCH ALL EXIGE ORDENACAO RIGOROSA

           IF WS-CHAVE-ATUAL NOT > WS-CHAVE-ANTERIOR
              DISPLAY
                 'CTBVALOR - TABELA DE TAXAS FORA DE ORDEM. '
                 'BANDEIRA=' TX-BANDEIRA
                 ' IRD=' TX-IRD

              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF

           ADD 1 TO WS-QTD-TAXAS

           MOVE TX-BANDEIRA
             TO WS-TB-BANDEIRA (WS-QTD-TAXAS)

           MOVE TX-IRD
             TO WS-TB-IRD (WS-QTD-TAXAS)

           MOVE TX-TAXA-INTERCAMBIO
             TO WS-TB-INTERCAMBIO (WS-QTD-TAXAS)

           MOVE TX-TARIFA-BANDEIRA
             TO WS-TB-TARIFA (WS-QTD-TAXAS)

           MOVE WS-CHAVE-ATUAL
             TO WS-CHAVE-ANTERIOR
      *    COMPLETAR: SOMAR 1 EM WS-QTD-TAXAS E GUARDAR NA TABELA A
      *    LINHA LIDA (TX-BANDEIRA, TX-IRD, TX-TAXA-INTERCAMBIO E
      *    TX-TARIFA-BANDEIRA). O SEARCH ALL EXIGE A TABELA EM ORDEM:
      *    SE A CHAVE (REG-TAXA (1:3)) NAO FOR MAIOR QUE
      *    WS-CHAVE-ANTERIOR, MOSTRE O ERRO E VA PARA 9900-ERRO.
           PERFORM 8100-LER-TAXA THRU 8100-LER-TAXA-FIM.
       1110-GUARDAR-TAXA-FIM.
           EXIT.

       2000-PROCESSAR.
           MOVE LT-BANDEIRA TO WS-BUSCA-BANDEIRA
           MOVE LT-IRD      TO WS-BUSCA-IRD

           ADD 1                       TO WS-QTD-LIDAS
           SEARCH ALL WS-TAXA

               AT END
                  ADD 1 TO WS-QTD-SEM-TAXA

                  DISPLAY
                     'CTBVALOR - TAXA NAO ENCONTRADA. '
                     'RRN=' LT-RRN
                     ' BANDEIRA=' LT-BANDEIRA
                     ' IRD=' LT-IRD

               WHEN WS-TB-CHAVE (IDX-TAXA)
                    = WS-CHAVE-BUSCA

                    PERFORM 2100-CALCULAR

           END-SEARCH
      *    COMPLETAR (4.4): BUSCAR A TAXA DA TRANSACAO COM SEARCH ALL
      *    PELA CHAVE LT-BANDEIRA + LT-IRD.
      *    - ACHOU: PERFORM 2100-CALCULAR;
      *    - NAO ACHOU (AT END): SOMAR 1 EM WS-QTD-SEM-TAXA E MOSTRAR NO
      *      SYSOUT O RRN, A BANDEIRA E O IRD.
           PERFORM 8000-LER-ORDENADA THRU 8000-LER-ORDENADA-FIM.
       2000-PROCESSAR-FIM.
           EXIT.

       2100-CALCULAR.
           MOVE SPACES                 TO REG-VALORADA
           MOVE LT-BANDEIRA            TO VL-BANDEIRA
           MOVE LT-RRN                 TO VL-RRN
           MOVE LT-NUM-CARTAO          TO VL-NUM-CARTAO
           MOVE LT-TIPO-TRANSACAO      TO VL-TIPO-TRANSACAO
           MOVE LT-DATA-COMPRA         TO VL-DATA-COMPRA
           MOVE LT-VALOR               TO VL-VALOR
           MOVE LT-IRD                 TO VL-IRD
           MOVE LT-ESTABELECIMENTO     TO VL-ESTABELECIMENTO
      *    COMPLETAR (4.4): CALCULAR VL-INTERCAMBIO E VL-TARIFA COM A
      *    TAXA ACHADA NA TABELA, ARREDONDANDO (ROUNDED) NA SEGUNDA
      *    CASA: VALOR X TAXA / 100.
           COMPUTE WS-CALC-INTERCAMBIO =
                   (LT-VALOR *
                    WS-TB-INTERCAMBIO (IDX-TAXA))
                   / 100

           COMPUTE WS-CALC-TARIFA =
                   (LT-VALOR *
                    WS-TB-TARIFA (IDX-TAXA))
                   / 100

      *    ARREDONDAMENTO TRANSACAO A TRANSACAO

           COMPUTE VL-INTERCAMBIO ROUNDED =
                   WS-CALC-INTERCAMBIO

           COMPUTE VL-TARIFA ROUNDED =
                   WS-CALC-TARIFA
           WRITE REG-VALORADA
           IF NOT WS-FS-VAL-OK
              DISPLAY 'CTBVALOR - ERRO NO WRITE DE VALORADA. FS='
                      WS-FS-VALORADA
              PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-IF
           ADD 1                       TO WS-QTD-VALORADAS
           ADD VL-INTERCAMBIO          TO WS-TOT-INTERCAMBIO
           ADD VL-TARIFA               TO WS-TOT-TARIFA.
       2100-CALCULAR-FIM.
           EXIT.

       8000-LER-ORDENADA.
           READ ORDENADA
           EVALUATE TRUE
              WHEN WS-FS-ORD-OK
                 CONTINUE
              WHEN WS-FS-ORD-FIM
                 SET WS-ACABOU-ORDENADA TO TRUE
              WHEN OTHER
                 DISPLAY 'CTBVALOR - ERRO NO READ DE ORDENADA. FS='
                         WS-FS-ORDENADA
                 PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-EVALUATE.
       8000-LER-ORDENADA-FIM.
           EXIT.

       8100-LER-TAXA.
           READ TAXAS
           EVALUATE TRUE
              WHEN WS-FS-TAX-OK
                 CONTINUE
              WHEN WS-FS-TAX-FIM
                 SET WS-ACABOU-TAXAS   TO TRUE
              WHEN OTHER
                 DISPLAY 'CTBVALOR - ERRO NO READ DE TAXAS. FS='
                         WS-FS-TAXAS
                 PERFORM 9900-ERRO THRU 9900-ERRO-FIM
           END-EVALUATE.
       8100-LER-TAXA-FIM.
           EXIT.

       9000-FINALIZAR.
           CLOSE ORDENADA VALORADA
           MOVE WS-QTD-LIDAS           TO WS-QTD-ED
           DISPLAY 'CTBVALOR - TRANSACOES LIDAS..: ' WS-QTD-ED
           MOVE WS-QTD-VALORADAS       TO WS-QTD-ED
           DISPLAY 'CTBVALOR - VALORADAS.........: ' WS-QTD-ED
           MOVE WS-QTD-SEM-TAXA        TO WS-QTD-ED
           DISPLAY 'CTBVALOR - SEM TAXA..........: ' WS-QTD-ED
           MOVE WS-TOT-INTERCAMBIO     TO WS-VALOR-ED
           DISPLAY 'CTBVALOR - SOMA INTERCAMBIO..: ' WS-VALOR-ED
           MOVE WS-TOT-TARIFA          TO WS-VALOR-ED
           DISPLAY 'CTBVALOR - SOMA TARIFA.......: ' WS-VALOR-ED
           IF WS-QTD-SEM-TAXA > ZERO
              MOVE 8                   TO WS-RC
           ELSE 
              MOVE 0 TO WS-RC
           END-IF
           DISPLAY 'CTBVALOR - RC=' WS-RC
           MOVE WS-RC                  TO RETURN-CODE.
       9000-FINALIZAR-FIM.
           EXIT.

       9900-ERRO.
           DISPLAY 'CTBVALOR - PROCESSAMENTO INTERROMPIDO. RC=16'
           MOVE 16                     TO RETURN-CODE
           STOP RUN.
       9900-ERRO-FIM.
           EXIT.
