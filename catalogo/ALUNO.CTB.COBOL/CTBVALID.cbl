      *================================================================*
      * PROGRAMA : CTBVALID (ESQUELETO DO KIT)                         *
      * PARTE 1  : VALIDACAO DO LOTE DE COMPENSACAO (STEP020)          *
      * OBJETIVO : CONFERE O HEADER E O TRAILER DO LOTE, VALIDA CADA   *
      *            DETALHE E SEPARA ACEITAS E REJEITADAS, COM O MOTIVO.*
      * ENTRADA  : DD LOTE     - CTBLOTE, FB 80, JA ORDENADO POR TIPO  *
      *                          DE REGISTRO E RRN (SORT DO STEP010)   *
      * SAIDAS   : DD ACEITAS  - CTBLOTE, FB 80 (SO OS DETALHES)       *
      *            DD REJEITA  - CTBREJ,  FB 100                       *
      * RETORNO  : 0 = TUDO ACEITO, 4 = HOUVE REJEITADA,               *
      *            8 = LOTE RECUSADO, 16 = ERRO DE ARQUIVO             *
      *================================================================*
      * ESQUELETO: ARQUIVOS, FILE STATUS, LEITURA, GRAVACAO E SYSOUT   *
      * JA ESTAO PRONTOS. O GRUPO COMPLETA OS TRECHOS "COMPLETAR".     *
      *================================================================*
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CTBVALID.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT LOTE       ASSIGN TO LOTE
                  FILE STATUS IS WS-FS-LOTE.
           SELECT ACEITAS    ASSIGN TO ACEITAS
                  FILE STATUS IS WS-FS-ACEITAS.
           SELECT REJEITADAS ASSIGN TO REJEITA
                  FILE STATUS IS WS-FS-REJEITA.

       DATA DIVISION.
       FILE SECTION.
       FD  LOTE
           RECORDING MODE IS F.
           COPY CTBLOTE.
       FD  ACEITAS
           RECORDING MODE IS F.
       01  REG-ACEITA                 PIC X(80).
       FD  REJEITADAS
           RECORDING MODE IS F.
           COPY CTBREJ.

       WORKING-STORAGE SECTION.
       01  WS-FS-LOTE                 PIC X(02).
           88  WS-FS-LOTE-OK                    VALUE '00'.
           88  WS-FS-LOTE-FIM                   VALUE '10'.
       01  WS-FS-ACEITAS              PIC X(02).
           88  WS-FS-ACEITAS-OK                 VALUE '00'.
       01  WS-FS-REJEITA              PIC X(02).
           88  WS-FS-REJEITA-OK                 VALUE '00'.

       01  WS-CHAVES.
           05  WS-FIM-LOTE            PIC X(01) VALUE 'N'.
               88  WS-ACABOU-LOTE               VALUE 'S'.
           05  WS-TEM-TRAILER         PIC X(01) VALUE 'N'.
               88  WS-ACHOU-TRAILER             VALUE 'S'.

       01  WS-RC                      PIC 9(02)    VALUE ZERO.
       01  WS-MSG-RECUSA              PIC X(40)    VALUE SPACES.
       01  WS-DATA-PROC               PIC 9(08)    VALUE ZERO.
       01  WS-ID-LOTE                 PIC X(08)    VALUE SPACES.
       01  WS-RRN-ANTERIOR            PIC X(12)    VALUE SPACES.
       01  WS-MOTIVO                  PIC X(02)    VALUE SPACES.
       01  WS-MOTIVO-N REDEFINES WS-MOTIVO
                                      PIC 9(02).
       01  WS-VALOR-CONTROLE          PIC 9(09)V99 VALUE ZERO.

      *--- TOTAIS DE CONTROLE -----------------------------------------*
       01  WS-QTD-DETALHES            PIC 9(07)    VALUE ZERO.
       01  WS-SOMA-VALORES            PIC 9(13)V99 VALUE ZERO.
       01  WS-QTD-ACEITAS             PIC 9(07)    VALUE ZERO.
       01  WS-VAL-ACEITAS             PIC 9(13)V99 VALUE ZERO.
       01  WS-QTD-REJEITADAS          PIC 9(07)    VALUE ZERO.
       01  WS-VAL-REJEITADAS          PIC 9(13)V99 VALUE ZERO.
       01  WS-T-QTD                   PIC 9(07)    VALUE ZERO.
       01  WS-T-VALOR                 PIC 9(13)V99 VALUE ZERO.

      *--- MOTIVOS DE REJEICAO, NA ORDEM EM QUE SAO TESTADOS ----------*
       01  WS-TEXTOS-MOTIVO.
           05  FILLER PIC X(30) VALUE 'BANDEIRA NAO CADASTRADA'.
           05  FILLER PIC X(30) VALUE 'CARTAO INVALIDO'.
           05  FILLER PIC X(30) VALUE 'TIPO DE TRANSACAO INVALIDO'.
           05  FILLER PIC X(30) VALUE 'DATA DA COMPRA INVALIDA'.
           05  FILLER PIC X(30) VALUE 'VALOR INVALIDO OU ZERADO'.
           05  FILLER PIC X(30) VALUE 'VENDA SEM AUTORIZACAO'.
           05  FILLER PIC X(30) VALUE 'APRESENTACAO DUPLICADA'.
       01  WS-TAB-MOTIVO REDEFINES WS-TEXTOS-MOTIVO.
           05  WS-TEXTO-MOTIVO        PIC X(30) OCCURS 7 TIMES.
       01  WS-CONTADORES.
           05  WS-QTD-MOTIVO          PIC 9(07) OCCURS 7 TIMES.
       01  WS-IND                     PIC 9(02)    VALUE ZERO.

       01  WS-QTD-ED                  PIC ZZZ,ZZ9.
       01  WS-VALOR-ED                PIC Z,ZZZ,ZZZ,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-INICIAR THRU 1000-INICIAR-FIM
           PERFORM 2000-PROCESSAR THRU 2000-PROCESSAR-FIM
              UNTIL WS-ACABOU-LOTE OR WS-RC = 8
           IF WS-RC NOT = 8
              PERFORM 3000-CONFERIR-TRAILER
                 THRU 3000-CONFERIR-TRAILER-FIM
           END-IF
           PERFORM 9000-FINALIZAR THRU 9000-FINALIZAR-FIM
           STOP RUN.
       0000-PRINCIPAL-FIM.
           EXIT.

       1000-INICIAR.
           INITIALIZE WS-CONTADORES
           OPEN INPUT LOTE
           IF NOT WS-FS-LOTE-OK
              DISPLAY 'CTBVALID - ERRO NO OPEN DO LOTE. FS=' WS-FS-LOTE
              PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-IF
           OPEN OUTPUT ACEITAS
           IF NOT WS-FS-ACEITAS-OK
              DISPLAY 'CTBVALID - ERRO NO OPEN DE ACEITAS. FS='
                      WS-FS-ACEITAS
              PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-IF
           OPEN OUTPUT REJEITADAS
           IF NOT WS-FS-REJEITA-OK
              DISPLAY 'CTBVALID - ERRO NO OPEN DE REJEITA. FS='
                      WS-FS-REJEITA
              PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-IF
           PERFORM 8000-LER-LOTE THRU 8000-LER-LOTE-FIM
      *    COMPLETAR (4.2): O PRIMEIRO REGISTRO TEM DE SER O HEADER.
      *    - SE FOR: GUARDE LT-H-DATA-PROC EM WS-DATA-PROC E
      *      LT-H-ID-LOTE EM WS-ID-LOTE, E LEIA O PROXIMO REGISTRO;
      *    - SE NAO FOR (OU SE O LOTE ESTIVER VAZIO): MOVA A
      *      MENSAGEM PARA WS-MSG-RECUSA E 8 PARA WS-RC (RECUSADO).
           CONTINUE.
       1000-INICIAR-FIM.
           EXIT.

       2000-PROCESSAR.
           EVALUATE TRUE
              WHEN WS-ACHOU-TRAILER
                 MOVE 'REGISTRO DEPOIS DO TRAILER' TO WS-MSG-RECUSA
                 MOVE 8               TO WS-RC
              WHEN LT-DETALHE
                 PERFORM 2100-VALIDAR-DETALHE
                    THRU 2100-VALIDAR-DETALHE-FIM
              WHEN LT-TRAILER
                 SET WS-ACHOU-TRAILER TO TRUE
                 IF LT-T-QTD IS NUMERIC AND LT-T-VALOR IS NUMERIC
                    MOVE LT-T-QTD     TO WS-T-QTD
                    MOVE LT-T-VALOR   TO WS-T-VALOR
                 ELSE
                    MOVE 'TRAILER COM TOTAIS NAO NUMERICOS'
                                      TO WS-MSG-RECUSA
                    MOVE 8            TO WS-RC
                 END-IF
              WHEN OTHER
                 MOVE 'TIPO DE REGISTRO INVALIDO NO LOTE'
                                      TO WS-MSG-RECUSA
                 MOVE 8               TO WS-RC
           END-EVALUATE
           IF WS-RC NOT = 8
              PERFORM 8000-LER-LOTE THRU 8000-LER-LOTE-FIM
           END-IF.
       2000-PROCESSAR-FIM.
           EXIT.

       2100-VALIDAR-DETALHE.
      *    COMPLETAR (4.2 E 4.3):
      *    - SOMAR 1 EM WS-QTD-DETALHES;
      *    - GUARDAR EM WS-VALOR-CONTROLE O VALOR QUE ENTRA NA
      *      CONFERENCIA DO TRAILER (O LT-VALOR, OU ZERO QUANDO NAO FOR
      *      NUMERICO) E SOMAR ESSE VALOR EM WS-SOMA-VALORES;
      *    - TESTAR AS REGRAS NA ORDEM DOS MOTIVOS 01 A 07 E MOVER PARA
      *      WS-MOTIVO O CODIGO DA PRIMEIRA QUE FALHAR (EVALUATE TRUE);
      *    - GUARDAR O RRN EM WS-RRN-ANTERIOR (MOTIVO 07);
      *    - SEM MOTIVO: PERFORM 2200-GRAVAR-ACEITA;
      *      COM MOTIVO: PERFORM 2300-GRAVAR-REJEITADA.
      *    CUIDADO: CAMPO NUMERICO COM BRANCOS OU LETRAS DA S0C7 NA
      *    PRIMEIRA CONTA. TESTE IS NUMERIC ANTES DE USAR.
           MOVE SPACES                TO WS-MOTIVO.
       2100-VALIDAR-DETALHE-FIM.
           EXIT.

       2200-GRAVAR-ACEITA.
           WRITE REG-ACEITA FROM REG-LOTE
           IF NOT WS-FS-ACEITAS-OK
              DISPLAY 'CTBVALID - ERRO NO WRITE DE ACEITAS. FS='
                      WS-FS-ACEITAS
              PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-IF
           ADD 1                      TO WS-QTD-ACEITAS
           ADD LT-VALOR               TO WS-VAL-ACEITAS.
       2200-GRAVAR-ACEITA-FIM.
           EXIT.

       2300-GRAVAR-REJEITADA.
           MOVE SPACES                TO REG-REJEITADA
           MOVE REG-LOTE              TO RJ-DETALHE
           MOVE WS-MOTIVO             TO RJ-MOTIVO
           MOVE WS-VALOR-CONTROLE     TO RJ-VALOR-CONTROLE
           WRITE REG-REJEITADA
           IF NOT WS-FS-REJEITA-OK
              DISPLAY 'CTBVALID - ERRO NO WRITE DE REJEITA. FS='
                      WS-FS-REJEITA
              PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-IF
           ADD 1                      TO WS-QTD-REJEITADAS
           ADD WS-VALOR-CONTROLE      TO WS-VAL-REJEITADAS
           ADD 1                      TO WS-QTD-MOTIVO (WS-MOTIVO-N).
       2300-GRAVAR-REJEITADA-FIM.
           EXIT.

       3000-CONFERIR-TRAILER.
      *    COMPLETAR (4.2), DEPOIS DE LER O LOTE TODO:
      *    - SEM TRAILER (WS-ACHOU-TRAILER FALSO): LOTE RECUSADO;
      *    - WS-T-QTD DIFERENTE DE WS-QTD-DETALHES, OU WS-T-VALOR
      *      DIFERENTE DE WS-SOMA-VALORES: LOTE RECUSADO;
      *    - LOTE RECUSADO = MENSAGEM EM WS-MSG-RECUSA E 8 EM WS-RC;
      *    - SE O LOTE CONFERE E HOUVE REJEITADA: 4 EM WS-RC.
           CONTINUE.
       3000-CONFERIR-TRAILER-FIM.
           EXIT.

       8000-LER-LOTE.
           READ LOTE
           EVALUATE TRUE
              WHEN WS-FS-LOTE-OK
                 CONTINUE
              WHEN WS-FS-LOTE-FIM
                 SET WS-ACABOU-LOTE    TO TRUE
              WHEN OTHER
                 DISPLAY 'CTBVALID - ERRO NO READ DO LOTE. FS='
                         WS-FS-LOTE
                 PERFORM 9900-ERRO-ARQUIVO THRU 9900-ERRO-ARQUIVO-FIM
           END-EVALUATE.
       8000-LER-LOTE-FIM.
           EXIT.

       9000-FINALIZAR.
           CLOSE LOTE ACEITAS REJEITADAS
           DISPLAY 'CTBVALID - VALIDACAO DO LOTE ' WS-ID-LOTE
                   ' DE ' WS-DATA-PROC
           MOVE WS-QTD-DETALHES        TO WS-QTD-ED
           MOVE WS-SOMA-VALORES        TO WS-VALOR-ED
           DISPLAY 'CTBVALID - DETALHES LIDOS....: ' WS-QTD-ED
                   '  VALOR: ' WS-VALOR-ED
           MOVE WS-T-QTD               TO WS-QTD-ED
           MOVE WS-T-VALOR             TO WS-VALOR-ED
           DISPLAY 'CTBVALID - TRAILER DO LOTE...: ' WS-QTD-ED
                   '  VALOR: ' WS-VALOR-ED
           MOVE WS-QTD-ACEITAS         TO WS-QTD-ED
           MOVE WS-VAL-ACEITAS         TO WS-VALOR-ED
           DISPLAY 'CTBVALID - ACEITAS...........: ' WS-QTD-ED
                   '  VALOR: ' WS-VALOR-ED
           MOVE WS-QTD-REJEITADAS      TO WS-QTD-ED
           MOVE WS-VAL-REJEITADAS      TO WS-VALOR-ED
           DISPLAY 'CTBVALID - REJEITADAS........: ' WS-QTD-ED
                   '  VALOR: ' WS-VALOR-ED
           PERFORM 9100-MOSTRAR-MOTIVO THRU 9100-MOSTRAR-MOTIVO-FIM
              VARYING WS-IND FROM 1 BY 1 UNTIL WS-IND > 7
           IF WS-RC = 8
              DISPLAY 'CTBVALID - LOTE RECUSADO: ' WS-MSG-RECUSA
           END-IF
           DISPLAY 'CTBVALID - RC=' WS-RC
           MOVE WS-RC                  TO RETURN-CODE.
       9000-FINALIZAR-FIM.
           EXIT.

       9100-MOSTRAR-MOTIVO.
           IF WS-QTD-MOTIVO (WS-IND) > ZERO
              MOVE WS-QTD-MOTIVO (WS-IND) TO WS-QTD-ED
              DISPLAY 'CTBVALID -   MOTIVO ' WS-IND ' '
                      WS-TEXTO-MOTIVO (WS-IND) ': ' WS-QTD-ED
           END-IF.
       9100-MOSTRAR-MOTIVO-FIM.
           EXIT.

       9900-ERRO-ARQUIVO.
           DISPLAY 'CTBVALID - PROCESSAMENTO INTERROMPIDO. RC=16'
           MOVE 16                     TO RETURN-CODE
           STOP RUN.
       9900-ERRO-ARQUIVO-FIM.
           EXIT.
