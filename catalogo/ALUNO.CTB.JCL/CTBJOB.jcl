//CTBJOB   JOB ,'CODING TANK COBOL',NOTIFY=&SYSUID,
//             CLASS=A,MSGCLASS=X
//*--------------------------------------------------------------------
//* FECHAMENTO DO LOTE DE COMPENSACAO - JOB DIARIO
//* ANTES DA PRIMEIRA EXECUCAO: SUBMETER O CTBGDG (BASE GDG), UMA VEZ.
//* OS NOMES DOS PROGRAMAS E DOS DDS SAO O CONTRATO ENTRE AS PARTES.
//* O JOB:
//*   - PODE SER SUBMETIDO DE NOVO (O STEP005 APAGA AS SAIDAS);
//*   - PARA NO PONTO CERTO PELO CODIGO DE RETORNO (IF ANINHADOS);
//*   - GRAVA O RELATORIO EM GDG, UMA GERACAO POR EXECUCAO;
//*   - RODA OUTRO LOTE TROCANDO SO A LINHA DO SET LOTE.
//*--------------------------------------------------------------------
//         SET LOTE=&SYSUID..CTB.LOTE.EXEMPLO
//*
//*--------------------------------------------------------------------
//* STEP005 - APAGA AS SAIDAS DA EXECUCAO ANTERIOR
//* MOD: SE O ARQUIVO NAO EXISTE, E CRIADO E APAGADO, SEM ERRO.
//* O RELATORIO NAO ENTRA AQUI: A GDG GUARDA AS GERACOES.
//*--------------------------------------------------------------------
//STEP005  EXEC PGM=IEFBR14
//DEL1     DD DSN=&SYSUID..CTB.LOTE.CLASSIF,
//            DISP=(MOD,DELETE,DELETE),
//            SPACE=(TRK,(1,1)),
//            DCB=(RECFM=FB,LRECL=80)
//DEL2     DD DSN=&SYSUID..CTB.ACEITAS,
//            DISP=(MOD,DELETE,DELETE),
//            SPACE=(TRK,(1,1)),
//            DCB=(RECFM=FB,LRECL=80)
//DEL3     DD DSN=&SYSUID..CTB.REJEITA,
//            DISP=(MOD,DELETE,DELETE),
//            SPACE=(TRK,(1,1)),
//            DCB=(RECFM=FB,LRECL=100)
//DEL4     DD DSN=&SYSUID..CTB.ACEITAS.CLASSIF,
//            DISP=(MOD,DELETE,DELETE),
//            SPACE=(TRK,(1,1)),
//            DCB=(RECFM=FB,LRECL=80)
//DEL5     DD DSN=&SYSUID..CTB.VALORADA,
//            DISP=(MOD,DELETE,DELETE),
//            SPACE=(TRK,(1,1)),
//            DCB=(RECFM=FB,LRECL=100)
//*
//*--------------------------------------------------------------------
//* STEP010 - CLASSIFICA O LOTE POR TIPO DE REGISTRO E RRN (PARTE 2)
//*   SORTIN  ENTRADA: O LOTE DO DIA (VEM DO SET LOTE)
//*   SORTOUT SAIDA:   HEADER PRIMEIRO, DETALHES POR RRN, TRAILER NO FIM
//*   CHAVES: POS 1 (TIPO DE REGISTRO) E POS 3 A 14 (RRN)
//*--------------------------------------------------------------------
//STEP010  EXEC PGM=SORT
//SYSOUT   DD SYSOUT=*
//SORTIN   DD DSN=&LOTE,DISP=SHR
//SORTOUT  DD DSN=&SYSUID..CTB.LOTE.CLASSIF,
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=80)
//SYSIN    DD *
  SORT FIELDS=(1,1,CH,A,3,12,CH,A)
/*
//*
//         IF (STEP010.RC = 0) THEN
//*
//*--------------------------------------------------------------------
//* STEP020 - VALIDACAO DO LOTE (PARTE 1)                PGM=CTBVALID
//*   LOTE    ENTRADA: O LOTE JA CLASSIFICADO PELO STEP010
//*   ACEITAS SAIDA:   DETALHES ACEITOS
//*   REJEITA SAIDA:   DETALHES REJEITADOS, COM O MOTIVO
//*   RC: 0 = TUDO ACEITO, 4 = HOUVE REJEITADA, 8 = LOTE RECUSADO,
//*       16 = ERRO DE ARQUIVO
//*   SO RODA SE O SORT DO LOTE TERMINOU COM RC 0.
//*--------------------------------------------------------------------
//STEP020  EXEC PGM=CTBVALID
//STEPLIB  DD DSN=&SYSUID..CTB.LOAD,DISP=SHR
//LOTE     DD DSN=&SYSUID..CTB.LOTE.CLASSIF,DISP=SHR
//ACEITAS  DD DSN=&SYSUID..CTB.ACEITAS,
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=80)
//REJEITA  DD DSN=&SYSUID..CTB.REJEITA,
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=100)
//SYSOUT   DD SYSOUT=*
//CEEDUMP  DD SYSOUT=*
//*
//         IF (STEP020.RC < 8) THEN
//*
//*--------------------------------------------------------------------
//* STEP030 - CLASSIFICACAO DAS ACEITAS (PARTE 2)        PGM=SORT
//*   SO RODA SE O LOTE NAO FOI RECUSADO: RC 4 (HOUVE REJEITADA) E UM
//*   DIA NORMAL E O JOB CONTINUA.
//*   SORTIN  ENTRADA: AS ACEITAS DO STEP020
//*   SORTOUT SAIDA:   ACEITAS POR BANDEIRA, IRD E RRN
//*   CHAVES: POS 2 (BANDEIRA), POS 57 A 58 (IRD) E POS 3 A 14 (RRN)
//*--------------------------------------------------------------------
//STEP030  EXEC PGM=SORT
//SYSOUT   DD SYSOUT=*
//SORTIN   DD DSN=&SYSUID..CTB.ACEITAS,DISP=SHR
//SORTOUT  DD DSN=&SYSUID..CTB.ACEITAS.CLASSIF,
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=80)
//SYSIN    DD *
  SORT FIELDS=(2,1,CH,A,57,2,CH,A,3,12,CH,A)
/*
//*
//         IF (STEP030.RC = 0) THEN
//*
//*--------------------------------------------------------------------
//* STEP040 - INTERCAMBIO E TARIFA (PARTE 3)             PGM=CTBVALOR
//*   ORDENADA ENTRADA: A SAIDA DO STEP030
//*   TAXAS    ENTRADA: TABELA DE TAXAS (CTBTAXA, FB 80)
//*   VALORADA SAIDA:   TRANSACOES COM INTERCAMBIO E TARIFA
//*   RC: 0 = OK, 8 = TRANSACAO SEM TAXA CADASTRADA, 16 = ERRO
//*   SO RODA SE O SORT DAS ACEITAS TERMINOU COM RC 0.
//*--------------------------------------------------------------------
//STEP040  EXEC PGM=CTBVALOR
//STEPLIB  DD DSN=&SYSUID..CTB.LOAD,DISP=SHR
//ORDENADA DD DSN=&SYSUID..CTB.ACEITAS.CLASSIF,DISP=SHR
//TAXAS    DD DSN=&SYSUID..CTB.TAXAS,DISP=SHR
//VALORADA DD DSN=&SYSUID..CTB.VALORADA,
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=100)
//SYSOUT   DD SYSOUT=*
//CEEDUMP  DD SYSOUT=*
//*
//         IF (STEP040.RC = 0) THEN
//*
//*--------------------------------------------------------------------
//* STEP050 - RELATORIO DE LIQUIDACAO (PARTE 4)          PGM=CTBLIQUI
//*   VALORADA ENTRADA: A SAIDA DO STEP040
//*   REJEITA  ENTRADA: AS REJEITADAS DO STEP020
//*   LOTE     ENTRADA: O LOTE DO DIA (HEADER E TRAILER)
//*   RELATO   SAIDA:   RELATORIO, FB 132, EM GDG
//*   RC: 0 = LOTE FECHADO, 8 = FECHAMENTO NAO CONFERE, 16 = ERRO
//*   SO RODA SE TODAS AS TRANSACOES TINHAM TAXA (STEP040 COM RC 0).
//*--------------------------------------------------------------------
//STEP050  EXEC PGM=CTBLIQUI
//STEPLIB  DD DSN=&SYSUID..CTB.LOAD,DISP=SHR
//VALORADA DD DSN=&SYSUID..CTB.VALORADA,DISP=SHR
//REJEITA  DD DSN=&SYSUID..CTB.REJEITA,DISP=SHR
//LOTE     DD DSN=&LOTE,DISP=SHR
//RELATO   DD DSN=&SYSUID..CTB.RELATO(+1),
//            DISP=(NEW,CATLG,DELETE),
//            SPACE=(TRK,(5,5)),
//            DCB=(RECFM=FB,LRECL=132)
//SYSOUT   DD SYSOUT=*
//CEEDUMP  DD SYSOUT=*
//*
//         ENDIF
//         ENDIF
//         ENDIF
//         ENDIF
