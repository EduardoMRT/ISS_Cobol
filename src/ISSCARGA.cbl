      *================================================================
      * ISSCARGA - Carga do cadastro de contribuintes
      *
      * Lê dados/contribuintes.txt (texto) e grava
      * dados/contribuintes.dat (arquivo INDEXADO, com busca por chave).
      * ATENÇÃO: recria o .dat do zero a cada execução.
      *
      * É o programa mais simples do projeto: comece a leitura por ele.
      *
      * COLUNAS (formato fixo, herança do cartão perfurado):
      *   1-6   numeração, hoje em branco
      *   7     * indica comentário
      *   8-11  área A: divisões, seções, parágrafos e nível 01
      *   12-72 área B: os comandos
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ISSCARGA.

      * ENVIRONMENT DIVISION: liga o programa ao mundo externo.
       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
      *    Padrão brasileiro: ponto no milhar, vírgula no decimal.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *    SELECT dá um nome interno ao arquivo físico.
      *    LINE SEQUENTIAL = arquivo texto, uma linha por registro.
      *    FILE STATUS recebe um código de 2 dígitos após cada operação:
      *      00 = certo            10 = fim do arquivo
      *      22 = chave duplicada  23 = não encontrado
      *      35 = o arquivo não existe
           SELECT ARQ-TEXTO ASSIGN TO "dados/contribuintes.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ST-TEXTO.

      *    INDEXED = arquivo com índice, o VSAM KSDS do mainframe.
           SELECT ARQ-CONTRIB ASSIGN TO "dados/contribuintes.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CT-INSCRICAO
               FILE STATUS IS WS-ST-CONTRIB.

      * DATA DIVISION: toda variável é declarada aqui, antes do código.
       DATA DIVISION.
       FILE SECTION.
      * FD descreve o registro. O READ preenche esta área de memória.
       FD  ARQ-TEXTO.
       01  TX-REGISTRO                 PIC X(63).

       FD  ARQ-CONTRIB.
           COPY "CONTRIB.cpy".

       WORKING-STORAGE SECTION.
       01  WS-STATUS.
           05  WS-ST-TEXTO             PIC X(02).
           05  WS-ST-CONTRIB           PIC X(02).

       01  WS-FIM-ARQUIVO              PIC X(01) VALUE "N".
           88  FIM-ARQUIVO             VALUE "S".

      * COMP = inteiro binário, como o int do Java. Bom para contadores.
       01  WS-CONTADORES.
           05  WS-QT-GRAVADOS          PIC 9(08) COMP VALUE ZERO.
           05  WS-QT-RECUSADOS         PIC 9(08) COMP VALUE ZERO.

      * Z = dígito que vira espaço quando é zero à esquerda.
       01  WS-QT-EDITADA               PIC ZZ.ZZZ.ZZ9.

       PROCEDURE DIVISION.
      * PERFORM executa um parágrafo e volta (chamada de método, só que
      * sem parâmetros: todos usam as variáveis da WORKING-STORAGE).
       0000-PRINCIPAL.
           PERFORM 1000-ABRIR
           PERFORM 1100-LER
           PERFORM 2000-GRAVAR UNTIL FIM-ARQUIVO
           PERFORM 9000-ENCERRAR
           STOP RUN.

       1000-ABRIR.
           OPEN INPUT ARQ-TEXTO
           IF WS-ST-TEXTO NOT = "00"
               DISPLAY "ERRO AO ABRIR dados/contribuintes.txt - STATUS "
                   WS-ST-TEXTO
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF
      *    OPEN OUTPUT cria o arquivo vazio, apagando o anterior.
           OPEN OUTPUT ARQ-CONTRIB
           IF WS-ST-CONTRIB NOT = "00"
               DISPLAY "ERRO AO CRIAR dados/contribuintes.dat - STATUS "
                   WS-ST-CONTRIB
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF.

       1100-LER.
           READ ARQ-TEXTO
               AT END SET FIM-ARQUIVO TO TRUE
           END-READ.

       2000-GRAVAR.
      *    MOVE de grupo copia os bytes e preenche todos os campos de
      *    CT-REGISTRO de uma vez, porque os layouts são iguais.
           MOVE TX-REGISTRO TO CT-REGISTRO

           IF CT-INSCRICAO NOT NUMERIC
              OR (NOT CT-ATIVO AND NOT CT-INATIVO)
               ADD 1 TO WS-QT-RECUSADOS
               DISPLAY "LINHA INVALIDA: " TX-REGISTRO
           ELSE
               WRITE CT-REGISTRO
                   INVALID KEY
                       ADD 1 TO WS-QT-RECUSADOS
                       DISPLAY "INSCRICAO REPETIDA: " CT-INSCRICAO
                   NOT INVALID KEY
                       ADD 1 TO WS-QT-GRAVADOS
               END-WRITE
           END-IF

           PERFORM 1100-LER.

       9000-ENCERRAR.
           CLOSE ARQ-TEXTO ARQ-CONTRIB
           MOVE WS-QT-GRAVADOS TO WS-QT-EDITADA
           DISPLAY "CONTRIBUINTES GRAVADOS : " WS-QT-EDITADA
           MOVE WS-QT-RECUSADOS TO WS-QT-EDITADA
           DISPLAY "LINHAS RECUSADAS       : " WS-QT-EDITADA
           IF WS-QT-RECUSADOS > ZERO
               MOVE 4 TO RETURN-CODE
           END-IF.
