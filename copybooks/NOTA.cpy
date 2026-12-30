      *================================================================
      * NOTA.cpy - Layout de uma nota no arquivo dados/notas.txt
      *
      * Copybook é o "import" do COBOL: o compilador cola este texto
      * no lugar do COPY. Assim o layout existe em um lugar só.
      *
      * O arquivo é POSICIONAL: não há separador, cada campo ocupa
      * sempre as mesmas colunas (como no arquivo de remessa de banco).
      *
      * PIC 9(09)V99: o V marca onde fica a vírgula, mas ela NÃO é
      * gravada. O valor 1.500,00 aparece no arquivo como 00000150000.
      *================================================================
       01  NT-REGISTRO.
      *    Grupo: NT-CHAVE enxerga os dois campos juntos (16 bytes).
           05  NT-CHAVE.
      *                                            colunas 01-08
               10  NT-INSCRICAO        PIC 9(08).
      *                                            colunas 09-16
               10  NT-NUMERO           PIC 9(08).
      *                                            colunas 17-24
           05  NT-DATA                 PIC 9(08).
      *    REDEFINES: outra "visão" da MESMA memória, sem copiar nada.
      *    Aqui, a data AAAAMMDD quebrada em pedaços.
           05  NT-DATA-R REDEFINES NT-DATA.
               10  NT-COMPETENCIA.
                   15  NT-ANO          PIC 9(04).
                   15  NT-MES          PIC 9(02).
               10  NT-DIA              PIC 9(02).
      *                                            colunas 25-29
           05  NT-SERVICO              PIC X(05).
      *                                            colunas 30-40
           05  NT-VALOR                PIC 9(09)V99.
      *                                            colunas 41-51
           05  NT-DEDUCOES             PIC 9(09)V99.
      *                                            colunas 52-55
           05  NT-ALIQUOTA             PIC 9(02)V99.
      *    Nível 88: dá um NOME a um valor. Em vez de testar
      *    "IF NT-RETIDO = 'S'", escreve-se "IF NT-ISS-RETIDO".
               88  NT-ALIQUOTA-VALIDA  VALUE 2,00 THRU 5,00.
      *                                            coluna  56
           05  NT-RETIDO               PIC X(01).
               88  NT-ISS-RETIDO       VALUE "S".
               88  NT-RETIDO-VALIDO    VALUE "S" "N".
      *                                            coluna  57
           05  NT-SITUACAO             PIC X(01).
               88  NT-NORMAL           VALUE "N".
               88  NT-CANCELADA        VALUE "C".
               88  NT-SITUACAO-VALIDA  VALUE "N" "C".
