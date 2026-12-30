      *================================================================
      * ISSTELA - Cadastro de contribuintes com tela (CRUD)
      *
      * Mantém dados/contribuintes.dat, o mesmo arquivo do ISSPROC.
      * TAB muda de campo, ENTER confirma a tela.
      *
      * De SQL para arquivo indexado:
      *   INSERT -> WRITE       SELECT por chave -> READ
      *   UPDATE -> REWRITE     cursor           -> START + READ NEXT
      *   DELETE -> DELETE
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ISSTELA.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
      *    DYNAMIC permite os dois acessos: direto pela chave e em
      *    sequência (usado na listagem).
           SELECT ARQ-CONTRIB ASSIGN TO "dados/contribuintes.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS DYNAMIC
               RECORD KEY IS CT-INSCRICAO
               FILE STATUS IS WS-ST-CONTRIB.

       DATA DIVISION.
       FILE SECTION.
       FD  ARQ-CONTRIB.
           COPY "CONTRIB.cpy".

       WORKING-STORAGE SECTION.
       01  WS-ST-CONTRIB               PIC X(02).
       01  WS-OPCAO                    PIC X(01).
       01  WS-RESPOSTA                 PIC X(01).
       01  WS-MENSAGEM                 PIC X(70).
       01  WS-TITULO                   PIC X(30).
       01  WS-LINHA                    PIC 9(02).

       01  WS-INDICADORES.
           05  WS-ACHADO               PIC X(01).
               88  ACHADO              VALUE "S".
               88  NAO-ACHADO          VALUE "N".
           05  WS-FIM-LISTA            PIC X(01).
               88  FIM-LISTA           VALUE "S".
               88  NAO-FIM-LISTA       VALUE "N".
           05  WS-DADOS-OK             PIC X(01).
               88  DADOS-OK            VALUE "S".
               88  DADOS-COM-ERRO      VALUE "N".

      * Campos da tela separados do registro do arquivo: só vão para o
      * arquivo depois de validados.
       01  WS-CHAVE-DIGITADA           PIC X(08).
      * JUSTIFIED RIGHT: o MOVE encosta o texto na direita do campo.
       01  WS-CHAVE-DIREITA            PIC X(08) JUSTIFIED RIGHT.

       01  WS-TELA.
           05  WS-INSCRICAO            PIC 9(08).
           05  WS-CNPJ                 PIC X(14).
           05  WS-RAZAO                PIC X(40).
           05  WS-SITUACAO             PIC X(01).

      *----------------------------------------------------------------
      * SCREEN SECTION: as telas são DECLARADAS, com linha e coluna.
      *   VALUE = texto fixo
      *   FROM  = só mostra a variável
      *   USING = mostra e deixa editar
      * DISPLAY desenha a tela; ACCEPT espera o usuário preencher.
      *----------------------------------------------------------------
       SCREEN SECTION.
       01  TL-CABECALHO.
           05  BLANK SCREEN.
           05  LINE 1  COL 1  PIC X(80) FROM WS-TITULO REVERSE-VIDEO.
           05  LINE 22 COL 3  PIC X(70) FROM WS-MENSAGEM HIGHLIGHT.

       01  TL-MENU.
           05  LINE 5  COL 25 VALUE "1 - INCLUIR".
           05  LINE 6  COL 25 VALUE "2 - CONSULTAR".
           05  LINE 7  COL 25 VALUE "3 - ALTERAR".
           05  LINE 8  COL 25 VALUE "4 - EXCLUIR".
           05  LINE 9  COL 25 VALUE "5 - LISTAR".
           05  LINE 10 COL 25 VALUE "0 - SAIR".
           05  LINE 13 COL 25 VALUE "OPCAO: ".
           05  LINE 13 COL 32 PIC X(01) USING WS-OPCAO UNDERLINE.

       01  TL-CHAVE.
           05  LINE 5  COL 5  VALUE "INSCRICAO MUNICIPAL..:".
           05  LINE 5  COL 28 PIC X(08) USING WS-CHAVE-DIGITADA
               UNDERLINE.

       01  TL-DADOS.
           05  LINE 7  COL 5  VALUE "CNPJ (SEM PONTUACAO).:".
           05  LINE 7  COL 28 PIC X(14) USING WS-CNPJ UNDERLINE.
           05  LINE 9  COL 5  VALUE "RAZAO SOCIAL.........:".
           05  LINE 9  COL 28 PIC X(40) USING WS-RAZAO UNDERLINE.
           05  LINE 11 COL 5  VALUE "SITUACAO (A/I).......:".
           05  LINE 11 COL 28 PIC X(01) USING WS-SITUACAO UNDERLINE.

      * Mesmos campos com FROM: aparecem, mas não são editáveis.
       01  TL-MOSTRA.
           05  LINE 5  COL 5  VALUE "INSCRICAO MUNICIPAL..:".
           05  LINE 5  COL 28 PIC 9(08) FROM WS-INSCRICAO.
           05  LINE 7  COL 5  VALUE "CNPJ (SEM PONTUACAO).:".
           05  LINE 7  COL 28 PIC X(14) FROM WS-CNPJ.
           05  LINE 9  COL 5  VALUE "RAZAO SOCIAL.........:".
           05  LINE 9  COL 28 PIC X(40) FROM WS-RAZAO.
           05  LINE 11 COL 5  VALUE "SITUACAO (A/I).......:".
           05  LINE 11 COL 28 PIC X(01) FROM WS-SITUACAO.

       01  TL-CONFIRMA.
           05  LINE 20 COL 3  VALUE "CONFIRMA (S/N)? ".
           05  LINE 20 COL 19 PIC X(01) USING WS-RESPOSTA UNDERLINE.

       01  TL-PAUSA.
           05  LINE 20 COL 3  VALUE "ENTER PARA CONTINUAR ".
           05  LINE 20 COL 24 PIC X(01) USING WS-RESPOSTA.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           PERFORM 1000-ABRIR
           MOVE SPACES TO WS-MENSAGEM
           MOVE SPACE  TO WS-OPCAO
           PERFORM 2000-MENU UNTIL WS-OPCAO = "0"
           CLOSE ARQ-CONTRIB
           STOP RUN.

       1000-ABRIR.
      *    I-O = leitura e gravação no arquivo existente.
           OPEN I-O ARQ-CONTRIB
      *    Status 35: o arquivo ainda não existe. Cria vazio e reabre.
           IF WS-ST-CONTRIB = "35"
               OPEN OUTPUT ARQ-CONTRIB
               CLOSE ARQ-CONTRIB
               OPEN I-O ARQ-CONTRIB
           END-IF
           IF WS-ST-CONTRIB NOT = "00"
               DISPLAY "ERRO AO ABRIR O CADASTRO - STATUS "
                   WS-ST-CONTRIB
               MOVE 16 TO RETURN-CODE
               STOP RUN
           END-IF.

       2000-MENU.
           MOVE "CADASTRO DE CONTRIBUINTES" TO WS-TITULO
           MOVE SPACE TO WS-OPCAO
           DISPLAY TL-CABECALHO
           DISPLAY TL-MENU
           ACCEPT  TL-MENU
           MOVE SPACES TO WS-MENSAGEM

           EVALUATE WS-OPCAO
               WHEN "1"   PERFORM 3000-INCLUIR
               WHEN "2"   PERFORM 4000-CONSULTAR
               WHEN "3"   PERFORM 5000-ALTERAR
               WHEN "4"   PERFORM 6000-EXCLUIR
               WHEN "5"   PERFORM 7000-LISTAR
               WHEN "0"   CONTINUE
               WHEN OTHER MOVE "OPCAO INVALIDA" TO WS-MENSAGEM
           END-EVALUATE.

      *----------------------------------------------------------------
       3000-INCLUIR.
           MOVE "INCLUIR CONTRIBUINTE" TO WS-TITULO
           PERFORM 8000-PEDIR-CHAVE
           EVALUATE TRUE
               WHEN WS-INSCRICAO = ZERO
                   MOVE "INSCRICAO INVALIDA" TO WS-MENSAGEM
               WHEN ACHADO
                   MOVE "INSCRICAO JA CADASTRADA" TO WS-MENSAGEM
               WHEN OTHER
                   MOVE SPACES TO WS-CNPJ WS-RAZAO
                   MOVE "A"    TO WS-SITUACAO
                   PERFORM 8200-EDITAR-DADOS
                   IF WS-RESPOSTA = "S"
                       PERFORM 8300-MOVER-PARA-REGISTRO
                       WRITE CT-REGISTRO
                           INVALID KEY
                               MOVE "ERRO AO INCLUIR" TO WS-MENSAGEM
                           NOT INVALID KEY
                               MOVE "CONTRIBUINTE INCLUIDO"
                                 TO WS-MENSAGEM
                       END-WRITE
                   END-IF
           END-EVALUATE.

       4000-CONSULTAR.
           MOVE "CONSULTAR CONTRIBUINTE" TO WS-TITULO
           PERFORM 8000-PEDIR-CHAVE
           IF ACHADO
               DISPLAY TL-CABECALHO
               DISPLAY TL-MOSTRA
               PERFORM 8900-PAUSA
           ELSE
               MOVE "INSCRICAO NAO CADASTRADA" TO WS-MENSAGEM
           END-IF.

       5000-ALTERAR.
           MOVE "ALTERAR CONTRIBUINTE" TO WS-TITULO
           PERFORM 8000-PEDIR-CHAVE
           IF NAO-ACHADO
               MOVE "INSCRICAO NAO CADASTRADA" TO WS-MENSAGEM
           ELSE
               PERFORM 8200-EDITAR-DADOS
               IF WS-RESPOSTA = "S"
                   PERFORM 8300-MOVER-PARA-REGISTRO
      *            REWRITE regrava o registro que tem esta chave.
                   REWRITE CT-REGISTRO
                       INVALID KEY
                           MOVE "ERRO AO ALTERAR" TO WS-MENSAGEM
                       NOT INVALID KEY
                           MOVE "CONTRIBUINTE ALTERADO" TO WS-MENSAGEM
                   END-REWRITE
               END-IF
           END-IF.

       6000-EXCLUIR.
           MOVE "EXCLUIR CONTRIBUINTE" TO WS-TITULO
           PERFORM 8000-PEDIR-CHAVE
           IF NAO-ACHADO
               MOVE "INSCRICAO NAO CADASTRADA" TO WS-MENSAGEM
           ELSE
               DISPLAY TL-CABECALHO
               DISPLAY TL-MOSTRA
               PERFORM 8800-CONFIRMAR
               IF WS-RESPOSTA = "S"
                   DELETE ARQ-CONTRIB
                       INVALID KEY
                           MOVE "ERRO AO EXCLUIR" TO WS-MENSAGEM
                       NOT INVALID KEY
                           MOVE "CONTRIBUINTE EXCLUIDO" TO WS-MENSAGEM
                   END-DELETE
               END-IF
           END-IF.

       7000-LISTAR.
           MOVE "LISTA DE CONTRIBUINTES" TO WS-TITULO
           SET NAO-FIM-LISTA TO TRUE
           MOVE SPACE TO WS-RESPOSTA
      *    START só posiciona, não lê. Aqui: na primeira chave >= 0.
           MOVE ZERO TO CT-INSCRICAO
           START ARQ-CONTRIB KEY IS NOT LESS THAN CT-INSCRICAO
               INVALID KEY
                   SET FIM-LISTA TO TRUE
                   MOVE "CADASTRO VAZIO" TO WS-MENSAGEM
               NOT INVALID KEY
                   PERFORM 7200-LER-PROXIMO
           END-START
           PERFORM 7100-MOSTRAR-PAGINA
               UNTIL FIM-LISTA OR WS-RESPOSTA = "F".

       7100-MOSTRAR-PAGINA.
           DISPLAY TL-CABECALHO
           DISPLAY "INSCRICAO  CNPJ            RAZAO SOCIAL"
               LINE 3 COL 3
           DISPLAY "SIT" LINE 3 COL 73
      *    PERFORM VARYING é o "for": 14 contribuintes por tela.
           PERFORM VARYING WS-LINHA FROM 5 BY 1
                   UNTIL WS-LINHA > 18 OR FIM-LISTA
               DISPLAY CT-INSCRICAO    LINE WS-LINHA COL 3
               DISPLAY CT-CNPJ         LINE WS-LINHA COL 14
               DISPLAY CT-RAZAO-SOCIAL LINE WS-LINHA COL 30
               DISPLAY CT-SITUACAO     LINE WS-LINHA COL 74
               PERFORM 7200-LER-PROXIMO
           END-PERFORM
           IF NAO-FIM-LISTA
               DISPLAY "(DIGITE F PARA PARAR)" LINE 20 COL 30
           END-IF
           PERFORM 8900-PAUSA.

       7200-LER-PROXIMO.
      *    READ NEXT = FETCH do cursor: segue na ordem da chave.
           READ ARQ-CONTRIB NEXT RECORD
               AT END SET FIM-LISTA TO TRUE
           END-READ.

      *----------------------------------------------------------------
      * ROTINAS COMUNS
      *----------------------------------------------------------------
       8000-PEDIR-CHAVE.
           MOVE SPACES TO WS-CHAVE-DIGITADA
           DISPLAY TL-CABECALHO
           DISPLAY TL-CHAVE
           ACCEPT  TL-CHAVE

      *    O campo é lido como TEXTO e só depois vira número:
      *    "77      " -> "      77" -> "00000077".
      *    Se sobrar algo que não é dígito, vale zero (inválida).
           MOVE FUNCTION TRIM(WS-CHAVE-DIGITADA) TO WS-CHAVE-DIREITA
           INSPECT WS-CHAVE-DIREITA
               REPLACING LEADING SPACE BY ZERO
           IF WS-CHAVE-DIREITA NUMERIC
               MOVE WS-CHAVE-DIREITA TO WS-INSCRICAO
           ELSE
               MOVE ZERO TO WS-INSCRICAO
           END-IF

           MOVE WS-INSCRICAO TO CT-INSCRICAO
           READ ARQ-CONTRIB
               INVALID KEY
                   SET NAO-ACHADO TO TRUE
               NOT INVALID KEY
                   SET ACHADO TO TRUE
                   MOVE CT-CNPJ         TO WS-CNPJ
                   MOVE CT-RAZAO-SOCIAL TO WS-RAZAO
                   MOVE CT-SITUACAO     TO WS-SITUACAO
           END-READ.

       8200-EDITAR-DADOS.
      *    TEST AFTER = do/while: mostra a tela ao menos uma vez e
      *    repete enquanto houver erro.
           PERFORM WITH TEST AFTER UNTIL DADOS-OK
               DISPLAY TL-CABECALHO
               DISPLAY TL-MOSTRA
               DISPLAY TL-DADOS
               ACCEPT  TL-DADOS
               PERFORM 8210-VALIDAR-DADOS
           END-PERFORM
      *    Redesenha sem edição, já com os dados validados.
           DISPLAY TL-CABECALHO
           DISPLAY TL-MOSTRA
           PERFORM 8800-CONFIRMAR.

       8210-VALIDAR-DADOS.
           MOVE FUNCTION UPPER-CASE(WS-CNPJ)     TO WS-CNPJ
           MOVE FUNCTION UPPER-CASE(WS-RAZAO)    TO WS-RAZAO
           MOVE FUNCTION UPPER-CASE(WS-SITUACAO) TO WS-SITUACAO

           SET DADOS-COM-ERRO TO TRUE
           EVALUATE TRUE
      *        Só confere o tamanho. Validar os dígitos verificadores
      *        do CNPJ é um bom exercício (veja o README).
               WHEN WS-CNPJ(14:1) = SPACE
                   MOVE "O CNPJ DEVE TER 14 POSICOES" TO WS-MENSAGEM
               WHEN WS-RAZAO = SPACES
                   MOVE "INFORME A RAZAO SOCIAL"      TO WS-MENSAGEM
               WHEN WS-SITUACAO NOT = "A" AND NOT = "I"
                   MOVE "SITUACAO DEVE SER A OU I"    TO WS-MENSAGEM
               WHEN OTHER
                   MOVE SPACES TO WS-MENSAGEM
                   SET DADOS-OK TO TRUE
           END-EVALUATE.

       8300-MOVER-PARA-REGISTRO.
           MOVE WS-INSCRICAO TO CT-INSCRICAO
           MOVE WS-CNPJ      TO CT-CNPJ
           MOVE WS-RAZAO     TO CT-RAZAO-SOCIAL
           MOVE WS-SITUACAO  TO CT-SITUACAO.

       8800-CONFIRMAR.
           MOVE "N" TO WS-RESPOSTA
           DISPLAY TL-CONFIRMA
           ACCEPT  TL-CONFIRMA
           MOVE FUNCTION UPPER-CASE(WS-RESPOSTA) TO WS-RESPOSTA
           IF WS-RESPOSTA NOT = "S"
               MOVE "OPERACAO CANCELADA" TO WS-MENSAGEM
           END-IF.

       8900-PAUSA.
           MOVE SPACE TO WS-RESPOSTA
           DISPLAY TL-PAUSA
           ACCEPT  TL-PAUSA
           MOVE FUNCTION UPPER-CASE(WS-RESPOSTA) TO WS-RESPOSTA.
