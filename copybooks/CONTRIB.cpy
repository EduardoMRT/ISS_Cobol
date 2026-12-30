      *================================================================
      * CONTRIB.cpy - Registro do cadastro de contribuintes
      * Usado por ISSCARGA, ISSPROC e ISSTELA.
      *================================================================
       01  CT-REGISTRO.
      *    Chave do arquivo indexado (faz o papel da PRIMARY KEY).
           05  CT-INSCRICAO            PIC 9(08).
      *    X e não 9: o CNPJ é identificador, não se faz conta com ele,
      *    e o formato novo da Receita admite letras.
           05  CT-CNPJ                 PIC X(14).
           05  CT-RAZAO-SOCIAL         PIC X(40).
           05  CT-SITUACAO             PIC X(01).
               88  CT-ATIVO            VALUE "A".
               88  CT-INATIVO          VALUE "I".
