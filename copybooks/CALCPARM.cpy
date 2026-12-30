      *================================================================
      * CALCPARM.cpy - Parâmetros trocados com o subprograma ISSCALC
      * É a "assinatura do método". Quem chama e quem é chamado usam o
      * mesmo copybook, então os dois lados nunca ficam diferentes.
      *
      * COMP-3 (packed decimal): dois dígitos por byte. É o tipo padrão
      * para dinheiro em COBOL, com conta decimal exata, como o
      * BigDecimal do Java ou o NUMBER do Oracle.
      * O S indica que o campo aceita sinal.
      *================================================================
       01  CP-PARAMETROS.
           05  CP-ENTRADA.
               10  CP-VALOR            PIC S9(11)V99 COMP-3.
               10  CP-DEDUCOES         PIC S9(11)V99 COMP-3.
               10  CP-ALIQUOTA         PIC S9(02)V99 COMP-3.
               10  CP-RETIDO           PIC X(01).
           05  CP-SAIDA.
               10  CP-BASE             PIC S9(11)V99 COMP-3.
               10  CP-ISS              PIC S9(11)V99 COMP-3.
               10  CP-ISS-RETIDO       PIC S9(11)V99 COMP-3.
               10  CP-ISS-RECOLHER     PIC S9(11)V99 COMP-3.
