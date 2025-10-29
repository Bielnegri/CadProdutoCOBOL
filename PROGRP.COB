       IDENTIFICATION DIVISION.
       PROGRAM-ID. PROGRPRODUTO.
      *AUTHOR. GABRIEL BENEDITO DE NEGRI.*
      **********************
      *CADASTRO DE PRODUTOS*
      **********************
      *-------------------------------------------------------------------
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CADPROD ASSIGN TO DISK
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CODIGO
               ALTERNATE RECORD KEY IS DENOMINACAO WITH DUPLICATES
               FILE STATUS IS ST-ERRO.
      *
      *-----------------------------------------------------------------
       DATA DIVISION.
       FILE SECTION.
       FD CADPROD
           LABEL RECORD IS STANDARD
           VALUE OF FILE-ID IS "CADPROD.DAT".
       01 REGPROD.
         03 CODIGO         PIC 9(05).
         03 DENOMINACAO    PIC X(20).
         03 UNIDADE        PIC X(02).
         03 QTDESTOQUE     PIC 9(06).
         03 PRECOMEDIO     PIC 9(4)V9(2).
         03 CODIGOFORN     PIC 9(05).
         03 TPPROD         PIC 9(01).
         03 DTCOMPRA       PIC 9(08).
      *-----------------------------------------------------------------
       WORKING-STORAGE SECTION.
       01 W-CONT   PIC 9(06) VALUE ZEROES.
       01 W-OPCAO  PIC X(01) VALUE SPACES.
       01 W-ACT    PIC 9(02) VALUE ZEROES.
       01 MENS     PIC X(50) VALUE SPACES.
       01 LIMPA    PIC X(50) VALUE SPACES.
       01 ST-ERRO  PIC X(02) VALUE "00".
       01 W-SEL    PIC 9(01) VALUE ZEROS.
       01 IND      PIC 9(02) VALUE ZEROS.

       01 TABUNIDADEX.
          03 FILLER    PIC X(15) VALUE "LTLITRO".
          03 FILLER    PIC X(15) VALUE "KGKILOGRAMA".
          03 FILLER    PIC X(15) VALUE "TNTONELADA".
          03 FILLER    PIC X(15) VALUE "MTMETRO".
          03 FILLER    PIC X(15) VALUE "GMGRAMA".
       01 TABUNIDADE REDEFINES TABUNIDADEX.
          03 TBUNIDADE PIC X(15) OCCURS 5 TIMES.
       01 TXTUNIDADE.
           03 TXTUNIDADE1  PIC X(2) VALUE SPACES.
           03 TXTUNIDADE2  PIC X(13) VALUE SPACES.

       01 TABTPPRODX.
          03 FILLER    PIC X(15) VALUE "ACESSORIO".
          03 FILLER    PIC X(15) VALUE "VESTUARIO".
          03 FILLER    PIC X(15) VALUE "MEDICAMENTO".
          03 FILLER    PIC X(15) VALUE "ALIMENTO".
          03 FILLER    PIC X(15) VALUE "UTENSILIO".
       01 TABTPPROD REDEFINES TABTPPRODX.
          03 TBTPPROD PIC X(15) OCCURS 5 TIMES.
       01 TXTTPPROD PIC X(15) VALUE SPACES.
      *
      *-----------------------------------------------------------------
       SCREEN SECTION.
       01 TELA.
          05 BLANK SCREEN.
          05 LINE 02  COLUMN 30 VALUE  "CADASTRO DE PRODUTOS".
          05 LINE 05  COLUMN 01 VALUE  "CODIGO:".
          05 LINE 05  COLUMN 41 VALUE  "CODIGO FORNECEDOR:".
          05 LINE 07  COLUMN 01 VALUE  "DENOMINACAO:".
          05 LINE 09  COLUMN 01 VALUE  "UNIDADE:".
          05 LINE 11  COLUMN 01 VALUE  "QTD ESTOQUE:".
          05 LINE 13  COLUMN 01 VALUE  "PRECO MEDIO:".
          05 LINE 15  COLUMN 01 VALUE  "TIPO PRODUTO:".
          05 LINE 17  COLUMN 01 VALUE  "DATA ULTIMA COMPRA:".
          05 LINE 23  COLUMN 01 VALUE  " MENSAGEM:".
          05 TCODIGO LINE 05 COLUMN 9 PIC 9(5)
          USING CODIGO HIGHLIGHT.
          05 TCODIGOFORN LINE 05 COLUMN 61 PIC 9(05)
          USING CODIGOFORN HIGHLIGHT.
          05 TDENOMINACAO LINE 07 COLUMN 14 PIC X(20)
          USING DENOMINACAO HIGHLIGHT.
          05 TUNIDADE LINE 09 COLUMN 10 PIC X(02)
          USING UNIDADE HIGHLIGHT.
          05 TTXTUNIDADE LINE 09 COLUMN 13 PIC X(13)
          USING TXTUNIDADE2 HIGHLIGHT.
          05 TQTDESTOQUE LINE 11 COLUMN 13 PIC 9(06)
          USING QTDESTOQUE HIGHLIGHT.
          05 TPRECOMEDIO LINE 13 COLUMN 13 PIC 9(4)V9(2)
          USING PRECOMEDIO HIGHLIGHT.
          05 TTPPROD LINE 15 COLUMN 15 PIC 9(01)
          USING TPPROD HIGHLIGHT.
          05 TTXTTPPROD LINE 15 COLUMN 17 PIC X(10)
          USING TXTTPPROD HIGHLIGHT.
          05 TDTCOMPRA LINE 17 COLUMN 21 PIC 9(08)
          USING DTCOMPRA HIGHLIGHT.
      *
       01 TELAUNIDADE.
          05  LINE 14  COLUMN 41 VALUE  "LT-LITRO".
          05  LINE 15  COLUMN 41 VALUE  "KG-KILOGRAMA".
          05  LINE 16  COLUMN 41 VALUE  "TN-TONELADA".
          05  LINE 17  COLUMN 41 VALUE  "MT-METRO".
          05  LINE 18  COLUMN 41 VALUE  "GM-GRAMA".
      *
       01 TELATPPROD.
          05  LINE 14  COLUMN 41 VALUE  "1-ACESSORIO".
          05  LINE 15  COLUMN 41 VALUE  "2-VESTUARIO".
          05  LINE 16  COLUMN 41 VALUE  "3-MEDICAMENTO".
          05  LINE 17  COLUMN 41 VALUE  "4-ALIMENTO".
          05  LINE 18  COLUMN 41 VALUE  "5-UTENSILIO".
      *
       01 TELADTCOMPRA.
          05 LINE 14 COLUMN 41 VALUE "YYYMMDD".
      *-----------------------------------------------------------------
       PROCEDURE DIVISION.
       INICIO.
       R0.
           OPEN I-O CADPROD
           IF ST-ERRO NOT = "00"
               IF ST-ERRO = "30"
                   OPEN OUTPUT CADPROD
                   CLOSE CADPROD
                   MOVE "*** ARQUIVO CADPROD FOI CRIADO **" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R0
               ELSE
                   MOVE "ERRO NA ABERTURA DO ARQUIVO CADPROD" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO ROT-FIM
           ELSE
               NEXT SENTENCE.
      *------------[ INICIALIZACAO DAS VARIAVEIS ]----------------------
       R1.
           MOVE SPACES TO DENOMINACAO UNIDADE
           MOVE SPACES TO TXTUNIDADE TXTTPPROD
           MOVE ZEROS TO CODIGO QTDESTOQUE PRECOMEDIO CODIGOFORN TPPROD
           DTCOMPRA W-SEL.
      *
      *-------------[VISUALIZACAO DA TELA]------------------------------
           DISPLAY TELA.
       R2.
           ACCEPT TCODIGO
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO ROT-FIM.
       LER-CADPROD.
           READ CADPROD
           IF ST-ERRO NOT = "23"
               IF ST-ERRO = "00"
                   PERFORM R5A
                   PERFORM R8A
                   DISPLAY TELA
                   MOVE "*** PRODUTO JA CADASTRAD0 ***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO ACE-001
               ELSE
                   MOVE "ERRO NA LEITURA ARQUIVO CADPROD" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO ROT-FIM
           ELSE
               MOVE "*** PRODUTO NAO CADASTRAD0 ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM.
       R3.
           ACCEPT TCODIGOFORN
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R2.
       R4.
           ACCEPT TDENOMINACAO
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R3.
       R5.
           DISPLAY TELAUNIDADE
           MOVE 1 TO IND
           ACCEPT TUNIDADE.
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R4.
       R5A.
           MOVE TBUNIDADE(IND) TO TXTUNIDADE
           IF TXTUNIDADE1 NOT = UNIDADE
               ADD 1 TO IND
               IF IND < 6
                   GO TO R5A
               ELSE
                   MOVE "***UNIDADE INCORRETA***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R5
           ELSE
               DISPLAY TELA.
       R6.
           ACCEPT TQTDESTOQUE
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R4.
       R7.
           ACCEPT TPRECOMEDIO
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R6.

       R8.
           DISPLAY TELATPPROD
           ACCEPT TTPPROD.
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R7.
           IF TPPROD = 0
               MOVE "***DIGITE APENAS DE 1 ATE 5***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R8.
       R8A.
           MOVE TBTPPROD(TPPROD) TO TXTTPPROD
           DISPLAY TELA.
       R9.
           DISPLAY TELADTCOMPRA
           ACCEPT TDTCOMPRA
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01
               GO TO R8.
           DISPLAY TELA.
      *------------- VERICAR SE E ALTERACAO -----------------
           IF W-SEL = 1
               GO TO ALT-OPC.
       INC-OPC.
           MOVE "S" TO W-OPCAO
           DISPLAY (23, 40) "DADOS OK (S/N) : ".
           ACCEPT (23, 57) W-OPCAO WITH UPDATE
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01 GO TO R9.
               IF W-OPCAO = "N" OR "n"
                   MOVE "*** DADOS RECUSADOS PELO OPERADOR ***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO R1.
               IF W-OPCAO NOT = "S" AND "s"
                   MOVE "*** DIGITE APENAS S=SIM e N=NAO ***" TO MENS
                   PERFORM ROT-MENS THRU ROT-MENS-FIM
                   GO TO INC-OPC.
       INC-WR1.
           WRITE REGPROD
           IF ST-ERRO = "00" OR "02"
               MOVE "*** DADOS GRAVADOS *** " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF ST-ERRO = "22"
               MOVE "* PRODUTO JA EXISTE,DADOS NAO GRAVADOS *" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1
           ELSE
               MOVE "ERRO NA GRAVACAO DO ARQUIVO DE PRODUTO" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO ROT-FIM.

      *
      *****************************************
      * ROTINA DE CONSULTA/ALTERACAO/EXCLUSAO *
      *****************************************
      *
       ACE-001.
           DISPLAY (23, 12) "N=NOVO REGISTRO   A=ALTERAR   E=EXCLUIR"
           ACCEPT (23, 55) W-OPCAO
           IF W-OPCAO NOT = "N" AND W-OPCAO NOT = "A"
           AND W-OPCAO NOT = "E" GO TO ACE-001.
           MOVE SPACES TO MENS
           DISPLAY (23, 12) MENS
           IF W-OPCAO = "N"
               GO TO R1
           ELSE
               IF W-OPCAO = "A"
                   MOVE 1 TO W-SEL
                   GO TO R3.
      *
       EXC-OPC.
           DISPLAY (23, 40) "EXCLUIR   (S/N) : ".
           ACCEPT (23, 57) W-OPCAO
           IF W-OPCAO = "N" OR "n"
               MOVE "*** REGISTRO NAO EXCLUIDO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF W-OPCAO NOT = "S" AND "s"
               MOVE "* DIGITE APENAS S=SIM  e  N=NAO *" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO EXC-OPC.
       EXC-DL1.
           DELETE CADPROD RECORD
           IF ST-ERRO = "00"
               MOVE "*** REGISTRO PRODUTO EXCLUIDO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           MOVE "ERRO NA EXCLUSAO DO REGISTRO "   TO MENS
           PERFORM ROT-MENS THRU ROT-MENS-FIM
           GO TO ROT-FIM.
      *
       ALT-OPC.
           DISPLAY (23, 40) "ALTERAR  (S/N) : ".
           ACCEPT (23, 57) W-OPCAO
           ACCEPT W-ACT FROM ESCAPE KEY
           IF W-ACT = 01 GO TO R9.
           IF W-OPCAO = "N" OR "n"
               MOVE "*** INFORMACOES NAO ALTERADAS *** " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           IF W-OPCAO NOT = "S" AND "s"
               MOVE "*** DIGITE APENAS S=SIM  e  N=NAO ***" TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO ALT-OPC.
       ALT-RW1.
           REWRITE REGPROD
           IF ST-ERRO = "00" OR "02"
               MOVE "*** REGISTRO ALTERADO ***         " TO MENS
               PERFORM ROT-MENS THRU ROT-MENS-FIM
               GO TO R1.
           MOVE "ERRO NA EXCLUSAO DO REGISTRO PRODUTO"   TO MENS
           PERFORM ROT-MENS THRU ROT-MENS-FIM
           GO TO ROT-FIM.
      *-------------------------------------------------------------------------------------------
       ROT-FIM.
           CLOSE CADPROD.
           STOP RUN.

      *---------[ ROTINA DE MENSAGEM ]---------------------
       ROT-MENS.
           MOVE ZEROS TO W-CONT.
       ROT-MENS1.
           DISPLAY (23, 12) MENS.
       ROT-MENS2.
           ADD 1 TO W-CONT
           IF W-CONT < 3000
               GO TO ROT-MENS2
           ELSE
           MOVE SPACES TO MENS
           DISPLAY (23, 12) MENS.
       ROT-MENS-FIM.
                EXIT.
       FIM-ROT-TEMPO.
