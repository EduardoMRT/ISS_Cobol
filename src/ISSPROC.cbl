      *================================================================
      * ISSPROC - Processamento mensal do ISS (batch)
      *
      * Uso: bin/issproc AAAAMM        ex.: bin/issproc 202612
      *
      * Entradas: dados/notas.txt          notas do mês, em texto
      *           dados/contribuintes.dat  cadastro (feito no ISSCARGA)
      * Saídas:   saida/relatorio.txt      notas e totais
      *           saida/rejeitos.txt       notas recusadas e o motivo
      *
      * Passos:
      *   1. ordena as notas por inscrição municipal e número
      *   2. lê uma a uma, valida e calcula o ISS
      *   3. quando MUDA o contribuinte, imprime o total do anterior.
      *      Isso é a QUEBRA DE CONTROLE, o coração deste programa.
      *
      * Código de retorno (convenção de mainframe, testada no JCL):
      *   0 = tudo certo   4 = terminou com rejeitos   16 = erro grave
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ISSPROC.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
      *    Troca o papel do ponto e da vírgula: 1.234,56 (padrão BR).
      *    Vale para as máscaras e também para os números no código.
           DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ARQ-NOTAS ASSIGN TO "dados/notas.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ST-NOTAS.

      *    Arquivo de trabalho do SORT, gerenciado pelo próprio COBOL.
           SELECT ARQ-SORT ASSIGN TO "saida/sort.tmp".

           SELECT ARQ-ORDENADO ASSIGN TO "saida/notas-ordenadas.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ST-ORDENADO.

      *    RANDOM: aqui só interessa buscar direto pela chave.
           SELECT ARQ-CONTRIB ASSIGN TO "dados/contribuintes.dat"
               ORGANIZATION IS INDEXED
               ACCESS MODE IS RANDOM
               RECORD KEY IS CT-INSCRICAO
               FILE STATUS IS WS-ST-CONTRIB.

           SELECT ARQ-RELATORIO ASSIGN TO "saida/relatorio.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ST-RELATORIO.

           SELECT ARQ-REJEITOS ASSIGN TO "saida/rejeitos.txt"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-ST-REJEITOS.

       DATA DIVISION.
       FILE SECTION.
       FD  ARQ-NOTAS.
       01  EN-REGISTRO                 PIC X(57).

      * SD (e não FD) descreve o arquivo de ordenação.
      * Só a chave precisa ter nome; o resto da linha é FILLER.
       SD  ARQ-SORT.
       01  SR-REGISTRO.
           05  SR-CHAVE                PIC X(16).
           05  FILLER                  PIC X(41).

       FD  ARQ-ORDENADO.
           COPY "NOTA.cpy".

       FD  ARQ-CONTRIB.
           COPY "CONTRIB.cpy".

       FD  ARQ-RELATORIO.
       01  RL-LINHA                    PIC X(115).

       FD  ARQ-REJEITOS.
       01  RJ-REGISTRO.
           05  RJ-MOTIVO               PIC X(32).
           05  RJ-NOTA                 PIC X(57).

       WORKING-STORAGE SECTION.
       01  WS-STATUS.
           05  WS-ST-NOTAS             PIC X(02).
           05  WS-ST-ORDENADO          PIC X(02).
           05  WS-ST-CONTRIB           PIC X(02).
           05  WS-ST-RELATORIO         PIC X(02).
           05  WS-ST-REJEITOS          PIC X(02).

       01  WS-PARAMETRO                PIC X(80).
       01  WS-COMPETENCIA.
           05  WS-COMP-ANO             PIC 9(04).
           05  WS-COMP-MES             PIC 9(02).
               88  WS-COMP-MES-VALIDO  VALUE 1 THRU 12.

       01  WS-INDICADORES.
           05  WS-FIM-NOTAS            PIC X(01) VALUE "N".
               88  FIM-NOTAS           VALUE "S".
           05  WS-CONTRIB-ACHADO       PIC X(01) VALUE "N".
               88  CONTRIB-ACHADO      VALUE "S".
               88  CONTRIB-NAO-ACHADO  VALUE "N".
      *        Só vira "S" quando a primeira nota válida é impressa.
      *        Sem isso, sairia cabeçalho de quem só teve rejeito.
           05  WS-GRUPO-IMPRESSO       PIC X(01) VALUE "N".
               88  GRUPO-IMPRESSO      VALUE "S".
               88  GRUPO-NAO-IMPRESSO  VALUE "N".

      * Dados da nota ANTERIOR: comparar com eles revela a quebra.
      * LOW-VALUES é o menor valor possível, nunca igual a uma chave.
       01  WS-CHAVE-ANTERIOR.
           05  WS-INSCR-ANTERIOR       PIC X(08) VALUE LOW-VALUES.
           05  WS-NUMERO-ANTERIOR      PIC X(08) VALUE LOW-VALUES.

       01  WS-MOTIVO                   PIC X(32).
           88  NOTA-SEM-ERRO           VALUE SPACES.

       01  WS-CONTADORES COMP.
           05  WS-QT-LIDAS             PIC 9(08) VALUE ZERO.
           05  WS-QT-CALCULADAS        PIC 9(08) VALUE ZERO.
           05  WS-QT-CANCELADAS        PIC 9(08) VALUE ZERO.
           05  WS-QT-REJEITADAS        PIC 9(08) VALUE ZERO.
           05  WS-QT-CONTRIBUINTES     PIC 9(08) VALUE ZERO.
           05  WS-QT-LINHAS            PIC 9(04) VALUE ZERO.
           05  WS-QT-PAGINAS           PIC 9(04) VALUE ZERO.

      * Dois conjuntos de acumuladores: um zera a cada contribuinte,
      * o outro soma o relatório inteiro.
       01  WS-TOTAL-CONTRIB COMP-3.
           05  TC-NOTAS                PIC S9(07).
           05  TC-VALOR                PIC S9(11)V99.
           05  TC-DEDUCOES             PIC S9(11)V99.
           05  TC-BASE                 PIC S9(11)V99.
           05  TC-ISS                  PIC S9(11)V99.
           05  TC-RETIDO               PIC S9(11)V99.
           05  TC-RECOLHER             PIC S9(11)V99.

       01  WS-TOTAL-GERAL COMP-3.
           05  TG-NOTAS                PIC S9(07)    VALUE ZERO.
           05  TG-VALOR                PIC S9(11)V99 VALUE ZERO.
           05  TG-DEDUCOES             PIC S9(11)V99 VALUE ZERO.
           05  TG-BASE                 PIC S9(11)V99 VALUE ZERO.
           05  TG-ISS                  PIC S9(11)V99 VALUE ZERO.
           05  TG-RETIDO               PIC S9(11)V99 VALUE ZERO.
           05  TG-RECOLHER             PIC S9(11)V99 VALUE ZERO.

           COPY "CALCPARM.cpy".

      *----------------------------------------------------------------
      * Linhas do relatório: cada 01 é o "desenho" de uma linha.
      * Mover um número para um campo com máscara já o formata.
      *----------------------------------------------------------------
       01  WS-HOJE.
           05  WS-HOJE-ANO             PIC X(04).
           05  WS-HOJE-MES             PIC X(02).
           05  WS-HOJE-DIA             PIC X(02).

       01  LC-TITULO.
           05  FILLER                  PIC X(40)
               VALUE "APURACAO MENSAL DO ISS".
           05  FILLER                  PIC X(13) VALUE "COMPETENCIA: ".
           05  LC-MES                  PIC 9(02).
           05  FILLER                  PIC X(01) VALUE "/".
           05  LC-ANO                  PIC 9(04).
           05  FILLER                  PIC X(10) VALUE SPACES.
           05  FILLER                  PIC X(09) VALUE "EMISSAO: ".
           05  LC-DIA-EMISSAO          PIC X(02).
           05  FILLER                  PIC X(01) VALUE "/".
           05  LC-MES-EMISSAO          PIC X(02).
           05  FILLER                  PIC X(01) VALUE "/".
           05  LC-ANO-EMISSAO          PIC X(04).
           05  FILLER                  PIC X(14) VALUE SPACES.
           05  FILLER                  PIC X(08) VALUE "PAGINA: ".
           05  LC-PAGINA               PIC ZZZ9.

       01  LC-COLUNAS.
           05  FILLER                  PIC X(10) VALUE "NOTA".
           05  FILLER                  PIC X(12) VALUE "DATA".
           05  FILLER                  PIC X(07) VALUE "SERV".
           05  FILLER                  PIC X(19)
               VALUE "    VALOR SERVICO".
           05  FILLER                  PIC X(19)
               VALUE "         DEDUCOES".
           05  FILLER                  PIC X(19)
               VALUE "     BASE CALCULO".
           05  FILLER                  PIC X(07) VALUE " ALIQ".
           05  FILLER                  PIC X(19)
               VALUE "              ISS".
           05  FILLER                  PIC X(03) VALUE "RET".

       01  LC-TRACO                    PIC X(115) VALUE ALL "-".

       01  LG-CONTRIBUINTE.
           05  FILLER                  PIC X(11) VALUE "INSCRICAO: ".
           05  LG-INSCRICAO            PIC 9(08).
           05  FILLER                  PIC X(09) VALUE "   CNPJ: ".
           05  LG-CNPJ                 PIC X(14).
           05  FILLER                  PIC X(03) VALUE SPACES.
           05  LG-RAZAO                PIC X(40).

       01  LD-DETALHE.
           05  LD-NUMERO               PIC Z(07)9.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-DIA                  PIC 9(02).
           05  FILLER                  PIC X(01) VALUE "/".
           05  LD-MES                  PIC 9(02).
           05  FILLER                  PIC X(01) VALUE "/".
           05  LD-ANO                  PIC 9(04).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-SERVICO              PIC X(05).
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-VALOR                PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-DEDUCOES             PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-BASE                 PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-ALIQUOTA             PIC Z9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-ISS                  PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LD-RETIDO               PIC X(03).

      * As colunas de valores ficam alinhadas com as do detalhe.
       01  LT-TOTAL.
           05  LT-TITULO               PIC X(13).
           05  LT-NOTAS                PIC Z.ZZZ.ZZ9.
           05  FILLER                  PIC X(07) VALUE " NOTAS".
           05  LT-VALOR                PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LT-DEDUCOES             PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(02) VALUE SPACES.
           05  LT-BASE                 PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(09) VALUE SPACES.
           05  LT-ISS                  PIC ZZ.ZZZ.ZZZ.ZZ9,99.

       01  LT-IMPOSTO.
           05  FILLER                  PIC X(29) VALUE SPACES.
           05  FILLER                  PIC X(12) VALUE "ISS RETIDO: ".
           05  LT-RETIDO               PIC ZZ.ZZZ.ZZZ.ZZ9,99.
           05  FILLER                  PIC X(20)
               VALUE "    ISS A RECOLHER: ".
           05  LT-RECOLHER             PIC ZZ.ZZZ.ZZZ.ZZ9,99.

       01  WS-LINHA-GUARDADA           PIC X(115).

       01  LR-RESUMO.
           05  LR-TEXTO                PIC X(30).
           05  LR-QUANTIDADE           PIC ZZ.ZZZ.ZZ9.

       PROCEDURE DIVISION.
      *----------------------------------------------------------------
      * O programa inteiro em 6 linhas. O formato "lê o primeiro, repete
      * até o fim, e cada volta termina lendo o próximo" é o padrão
      * clássico de batch (leitura antecipada).
      *----------------------------------------------------------------
       0000-PRINCIPAL.
           PERFORM 1000-INICIAR
           PERFORM 1900-LER-NOTA
           PERFORM 2000-PROCESSAR-NOTA UNTIL FIM-NOTAS
      *    O último grupo não tem "próximo" que provoque a quebra,
      *    então precisa ser fechado na mão. Esquecer esta linha é o
      *    erro mais comum em quebra de controle.
           PERFORM 3000-FECHAR-CONTRIBUINTE
           PERFORM 9000-ENCERRAR
           STOP RUN.

      *================================================================
      * 1000 - PREPARAÇÃO
      *================================================================
       1000-INICIAR.
           PERFORM 1100-VALIDAR-PARAMETRO
           PERFORM 1200-ORDENAR-NOTAS
           PERFORM 1300-ABRIR-ARQUIVOS

           MOVE FUNCTION CURRENT-DATE(1:8) TO WS-HOJE
           MOVE WS-HOJE-DIA TO LC-DIA-EMISSAO
           MOVE WS-HOJE-MES TO LC-MES-EMISSAO
           MOVE WS-HOJE-ANO TO LC-ANO-EMISSAO
           MOVE WS-COMP-MES TO LC-MES
           MOVE WS-COMP-ANO TO LC-ANO

           INITIALIZE WS-TOTAL-CONTRIB
           PERFORM 8000-NOVA-PAGINA.

       1100-VALIDAR-PARAMETRO.
      *    No mainframe este valor viria do PARM= do JCL.
           ACCEPT WS-PARAMETRO FROM COMMAND-LINE
      *    (1:6) é o substring: posição inicial (conta do 1) e tamanho.
           MOVE WS-PARAMETRO(1:6) TO WS-COMPETENCIA

           IF WS-PARAMETRO(1:6) NOT NUMERIC
              OR WS-PARAMETRO(7:) NOT = SPACES
              OR NOT WS-COMP-MES-VALIDO
               DISPLAY "INFORME A COMPETENCIA: bin/issproc AAAAMM"
               PERFORM 9900-ABORTAR
           END-IF.

       1200-ORDENAR-NOTAS.
      *    Abre e fecha só para dar uma mensagem clara se não existir.
           OPEN INPUT ARQ-NOTAS
           IF WS-ST-NOTAS NOT = "00"
               DISPLAY "ERRO AO ABRIR dados/notas.txt - STATUS "
                   WS-ST-NOTAS
               PERFORM 9900-ABORTAR
           END-IF
           CLOSE ARQ-NOTAS

      *    É o ORDER BY do COBOL. USING e GIVING abrem, leem, gravam e
      *    fecham os arquivos sozinhos. A quebra de controle SÓ funciona
      *    se as notas do mesmo contribuinte estiverem juntas.
           SORT ARQ-SORT
               ON ASCENDING KEY SR-CHAVE
               WITH DUPLICATES IN ORDER
               USING  ARQ-NOTAS
               GIVING ARQ-ORDENADO

      *    SORT-RETURN é um registrador especial: zero = deu certo.
           IF SORT-RETURN NOT = ZERO
               DISPLAY "ERRO NA ORDENACAO DAS NOTAS"
               PERFORM 9900-ABORTAR
           END-IF.

       1300-ABRIR-ARQUIVOS.
           OPEN INPUT  ARQ-ORDENADO
           IF WS-ST-ORDENADO NOT = "00"
               DISPLAY "ERRO AO ABRIR AS NOTAS ORDENADAS - STATUS "
                   WS-ST-ORDENADO
               PERFORM 9900-ABORTAR
           END-IF

           OPEN INPUT  ARQ-CONTRIB
           IF WS-ST-CONTRIB NOT = "00"
               DISPLAY "ERRO AO ABRIR O CADASTRO - STATUS "
                   WS-ST-CONTRIB
               DISPLAY "RODE ANTES O PROGRAMA DE CARGA (isscarga)"
               PERFORM 9900-ABORTAR
           END-IF

           OPEN OUTPUT ARQ-RELATORIO
           OPEN OUTPUT ARQ-REJEITOS
           IF WS-ST-RELATORIO NOT = "00" OR WS-ST-REJEITOS NOT = "00"
               DISPLAY "ERRO AO CRIAR OS ARQUIVOS EM saida/"
               PERFORM 9900-ABORTAR
           END-IF.

       1900-LER-NOTA.
           READ ARQ-ORDENADO
               AT END     SET FIM-NOTAS TO TRUE
               NOT AT END ADD 1 TO WS-QT-LIDAS
           END-READ.

      *================================================================
      * 2000 - TRATAMENTO DE CADA NOTA
      *================================================================
       2000-PROCESSAR-NOTA.
      *    >>> A QUEBRA DE CONTROLE <<<
      *    Inscrição diferente da anterior = acabou um contribuinte e
      *    começou outro.
           IF NT-CHAVE(1:8) NOT = WS-INSCR-ANTERIOR
               PERFORM 3000-FECHAR-CONTRIBUINTE
               PERFORM 3100-BUSCAR-CONTRIBUINTE
           END-IF

           PERFORM 2100-VALIDAR-NOTA

      *    EVALUATE TRUE é um if/else if: para no primeiro verdadeiro.
           EVALUATE TRUE
               WHEN NOT NOTA-SEM-ERRO
                   PERFORM 2200-REJEITAR-NOTA
               WHEN NT-CANCELADA
                   ADD 1 TO WS-QT-CANCELADAS
               WHEN OTHER
                   PERFORM 2300-CALCULAR-NOTA
                   PERFORM 2400-IMPRIMIR-NOTA
           END-EVALUATE

           MOVE NT-CHAVE TO WS-CHAVE-ANTERIOR
           PERFORM 1900-LER-NOTA.

       2100-VALIDAR-NOTA.
      *    A ordem importa: primeiro confere se é número, e só depois
      *    compara valores. Fazer conta com campo que não é numérico
      *    derruba o programa no mainframe (o famoso abend S0C7).
           MOVE SPACES TO WS-MOTIVO
           EVALUATE TRUE
               WHEN NT-INSCRICAO NOT NUMERIC
                 OR NT-NUMERO    NOT NUMERIC
                 OR NT-DATA      NOT NUMERIC
                 OR NT-VALOR     NOT NUMERIC
                 OR NT-DEDUCOES  NOT NUMERIC
                 OR NT-ALIQUOTA  NOT NUMERIC
                   MOVE "CAMPO NUMERICO INVALIDO"     TO WS-MOTIVO
               WHEN NOT NT-RETIDO-VALIDO
                 OR NOT NT-SITUACAO-VALIDA
                   MOVE "INDICADOR INVALIDO"          TO WS-MOTIVO
               WHEN NT-CHAVE = WS-CHAVE-ANTERIOR
                   MOVE "NOTA DUPLICADA"              TO WS-MOTIVO
               WHEN CONTRIB-NAO-ACHADO
                   MOVE "CONTRIBUINTE NAO CADASTRADO" TO WS-MOTIVO
               WHEN CT-INATIVO
                   MOVE "CONTRIBUINTE INATIVO"        TO WS-MOTIVO
      *        A função devolve zero quando a data existe de verdade.
               WHEN FUNCTION TEST-DATE-YYYYMMDD(NT-DATA) NOT = ZERO
                   MOVE "DATA INEXISTENTE"            TO WS-MOTIVO
               WHEN NT-COMPETENCIA NOT = WS-COMPETENCIA
                   MOVE "NOTA DE OUTRA COMPETENCIA"   TO WS-MOTIVO
               WHEN NT-VALOR = ZERO
                   MOVE "VALOR DO SERVICO ZERADO"     TO WS-MOTIVO
               WHEN NT-DEDUCOES > NT-VALOR
                   MOVE "DEDUCAO MAIOR QUE O VALOR"   TO WS-MOTIVO
      *        Faixa geral de 2% a 5% da LC 116/2003. As exceções da
      *        lei ficaram de fora para simplificar.
               WHEN NOT NT-ALIQUOTA-VALIDA
                   MOVE "ALIQUOTA FORA DE 2% A 5%"    TO WS-MOTIVO
           END-EVALUATE.

       2200-REJEITAR-NOTA.
           ADD 1 TO WS-QT-REJEITADAS
           MOVE WS-MOTIVO   TO RJ-MOTIVO
           MOVE NT-REGISTRO TO RJ-NOTA
           WRITE RJ-REGISTRO.

       2300-CALCULAR-NOTA.
           MOVE NT-VALOR    TO CP-VALOR
           MOVE NT-DEDUCOES TO CP-DEDUCOES
           MOVE NT-ALIQUOTA TO CP-ALIQUOTA
           MOVE NT-RETIDO   TO CP-RETIDO

           CALL "ISSCALC" USING CP-PARAMETROS

           ADD 1               TO WS-QT-CALCULADAS TC-NOTAS
           ADD CP-VALOR        TO TC-VALOR
           ADD CP-DEDUCOES     TO TC-DEDUCOES
           ADD CP-BASE         TO TC-BASE
           ADD CP-ISS          TO TC-ISS
           ADD CP-ISS-RETIDO   TO TC-RETIDO
           ADD CP-ISS-RECOLHER TO TC-RECOLHER.

       2400-IMPRIMIR-NOTA.
           IF GRUPO-NAO-IMPRESSO
      *        Evita deixar só o nome do contribuinte no pé da página.
               IF WS-QT-LINHAS > 50
                   PERFORM 8000-NOVA-PAGINA
               END-IF
               PERFORM 3200-IMPRIMIR-CONTRIBUINTE
               SET GRUPO-IMPRESSO TO TRUE
               ADD 1 TO WS-QT-CONTRIBUINTES
           END-IF

           MOVE NT-NUMERO   TO LD-NUMERO
           MOVE NT-DIA      TO LD-DIA
           MOVE NT-MES      TO LD-MES
           MOVE NT-ANO      TO LD-ANO
           MOVE NT-SERVICO  TO LD-SERVICO
           MOVE CP-VALOR    TO LD-VALOR
           MOVE CP-DEDUCOES TO LD-DEDUCOES
           MOVE CP-BASE     TO LD-BASE
           MOVE CP-ALIQUOTA TO LD-ALIQUOTA
           MOVE CP-ISS      TO LD-ISS
           IF NT-ISS-RETIDO
               MOVE "SIM" TO LD-RETIDO
           ELSE
               MOVE "NAO" TO LD-RETIDO
           END-IF

           MOVE LD-DETALHE TO RL-LINHA
           PERFORM 8100-GRAVAR-LINHA.

      *================================================================
      * 3000 - INÍCIO E FIM DE CADA CONTRIBUINTE
      *================================================================
       3000-FECHAR-CONTRIBUINTE.
           IF GRUPO-IMPRESSO
               MOVE "TOTAL"     TO LT-TITULO
               MOVE TC-NOTAS    TO LT-NOTAS
               MOVE TC-VALOR    TO LT-VALOR
               MOVE TC-DEDUCOES TO LT-DEDUCOES
               MOVE TC-BASE     TO LT-BASE
               MOVE TC-ISS      TO LT-ISS
               MOVE LT-TOTAL    TO RL-LINHA
               PERFORM 8100-GRAVAR-LINHA

               MOVE TC-RETIDO   TO LT-RETIDO
               MOVE TC-RECOLHER TO LT-RECOLHER
               MOVE LT-IMPOSTO  TO RL-LINHA
               PERFORM 8100-GRAVAR-LINHA

               MOVE SPACES      TO RL-LINHA
               PERFORM 8100-GRAVAR-LINHA

               ADD TC-NOTAS     TO TG-NOTAS
               ADD TC-VALOR     TO TG-VALOR
               ADD TC-DEDUCOES  TO TG-DEDUCOES
               ADD TC-BASE      TO TG-BASE
               ADD TC-ISS       TO TG-ISS
               ADD TC-RETIDO    TO TG-RETIDO
               ADD TC-RECOLHER  TO TG-RECOLHER
           END-IF

      *    INITIALIZE zera os campos numéricos do grupo de uma vez.
           INITIALIZE WS-TOTAL-CONTRIB
           SET GRUPO-NAO-IMPRESSO TO TRUE.

       3100-BUSCAR-CONTRIBUINTE.
      *    Equivale a SELECT ... WHERE inscricao = :x. Como as notas
      *    estão ordenadas, basta UMA busca por contribuinte.
           SET CONTRIB-NAO-ACHADO TO TRUE
           IF NT-INSCRICAO NUMERIC
               MOVE NT-INSCRICAO TO CT-INSCRICAO
               READ ARQ-CONTRIB
                   INVALID KEY     CONTINUE
                   NOT INVALID KEY SET CONTRIB-ACHADO TO TRUE
               END-READ
           END-IF.

       3200-IMPRIMIR-CONTRIBUINTE.
           MOVE CT-INSCRICAO    TO LG-INSCRICAO
           MOVE CT-CNPJ         TO LG-CNPJ
           MOVE CT-RAZAO-SOCIAL TO LG-RAZAO
           WRITE RL-LINHA FROM LG-CONTRIBUINTE
           ADD 1 TO WS-QT-LINHAS.

      *================================================================
      * 8000 - ROTINAS DE IMPRESSÃO
      *================================================================
       8000-NOVA-PAGINA.
           ADD 1 TO WS-QT-PAGINAS
           MOVE WS-QT-PAGINAS TO LC-PAGINA
           IF WS-QT-PAGINAS > 1
               WRITE RL-LINHA FROM SPACES
               WRITE RL-LINHA FROM SPACES
           END-IF
      *    WRITE ... FROM = MOVE para o registro + WRITE.
           WRITE RL-LINHA FROM LC-TITULO
           WRITE RL-LINHA FROM LC-TRACO
           WRITE RL-LINHA FROM LC-COLUNAS
           WRITE RL-LINHA FROM LC-TRACO
           MOVE 4 TO WS-QT-LINHAS
      *    Virou a página no meio de um contribuinte: repete o nome.
           IF GRUPO-IMPRESSO
               PERFORM 3200-IMPRIMIR-CONTRIBUINTE
           END-IF.

       8100-GRAVAR-LINHA.
      *    A linha pronta chega em RL-LINHA. Se a página encheu, ela é
      *    guardada enquanto o cabeçalho usa essa mesma área.
           IF WS-QT-LINHAS >= 55
               MOVE RL-LINHA TO WS-LINHA-GUARDADA
               PERFORM 8000-NOVA-PAGINA
               MOVE WS-LINHA-GUARDADA TO RL-LINHA
           END-IF
           WRITE RL-LINHA
           ADD 1 TO WS-QT-LINHAS.

      *================================================================
      * 9000 - ENCERRAMENTO
      *================================================================
       9000-ENCERRAR.
           PERFORM 9100-IMPRIMIR-TOTAL-GERAL
           CLOSE ARQ-ORDENADO ARQ-CONTRIB ARQ-RELATORIO ARQ-REJEITOS

           DISPLAY "COMPETENCIA " LC-MES "/" LC-ANO " PROCESSADA"
      *    Prova de fechamento: lidas = calculadas + canceladas +
      *    rejeitadas. Todo batch sério confere se não perdeu nada.
           MOVE "NOTAS LIDAS"            TO LR-TEXTO
           MOVE WS-QT-LIDAS              TO LR-QUANTIDADE
           DISPLAY LR-RESUMO
           MOVE "  CALCULADAS"           TO LR-TEXTO
           MOVE WS-QT-CALCULADAS         TO LR-QUANTIDADE
           DISPLAY LR-RESUMO
           MOVE "  CANCELADAS (IGNORADAS)" TO LR-TEXTO
           MOVE WS-QT-CANCELADAS         TO LR-QUANTIDADE
           DISPLAY LR-RESUMO
           MOVE "  REJEITADAS"           TO LR-TEXTO
           MOVE WS-QT-REJEITADAS         TO LR-QUANTIDADE
           DISPLAY LR-RESUMO

           IF WS-QT-LIDAS NOT =
              WS-QT-CALCULADAS + WS-QT-CANCELADAS + WS-QT-REJEITADAS
               DISPLAY "ERRO: AS QUANTIDADES NAO FECHAM"
               PERFORM 9900-ABORTAR
           END-IF

           IF WS-QT-REJEITADAS > ZERO
               DISPLAY "VEJA OS MOTIVOS EM saida/rejeitos.txt"
               MOVE 4 TO RETURN-CODE
           END-IF.

       9100-IMPRIMIR-TOTAL-GERAL.
           IF WS-QT-LINHAS > 50
               PERFORM 8000-NOVA-PAGINA
           END-IF
           MOVE LC-TRACO        TO RL-LINHA
           PERFORM 8100-GRAVAR-LINHA
           MOVE "TOTAL GERAL"   TO LT-TITULO
           MOVE TG-NOTAS        TO LT-NOTAS
           MOVE TG-VALOR        TO LT-VALOR
           MOVE TG-DEDUCOES     TO LT-DEDUCOES
           MOVE TG-BASE         TO LT-BASE
           MOVE TG-ISS          TO LT-ISS
           MOVE LT-TOTAL        TO RL-LINHA
           PERFORM 8100-GRAVAR-LINHA
           MOVE TG-RETIDO       TO LT-RETIDO
           MOVE TG-RECOLHER     TO LT-RECOLHER
           MOVE LT-IMPOSTO      TO RL-LINHA
           PERFORM 8100-GRAVAR-LINHA
           MOVE "CONTRIBUINTES NO RELATORIO" TO LR-TEXTO
           MOVE WS-QT-CONTRIBUINTES TO LR-QUANTIDADE
           MOVE LR-RESUMO       TO RL-LINHA
           PERFORM 8100-GRAVAR-LINHA.

       9900-ABORTAR.
           MOVE 16 TO RETURN-CODE
           STOP RUN.
