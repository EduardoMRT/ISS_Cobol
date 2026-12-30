      *================================================================
      * ISSCALC - Calcula o ISS de UMA nota (subprograma)
      *
      * Não lê arquivo nem mostra nada: recebe valores e devolve
      * valores. Por isso dá para testar sozinho (tests/TSTCALC.cbl).
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. ISSCALC.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
      * LINKAGE SECTION: a memória pertence a quem chamou. Este programa
      * mexe direto na área do outro (passagem por referência).
       LINKAGE SECTION.
           COPY "CALCPARM.cpy".

       PROCEDURE DIVISION USING CP-PARAMETROS.
       0000-PRINCIPAL.
           COMPUTE CP-BASE = CP-VALOR - CP-DEDUCOES

      *    ROUNDED arredonda para as 2 casas do campo de destino.
      *    SEM ele o COBOL simplesmente CORTA os decimais que sobram:
      *    10,005 vira 10,00 em vez de 10,01.
           COMPUTE CP-ISS ROUNDED = CP-BASE * CP-ALIQUOTA / 100

      *    ISS retido: quem recolhe é o tomador do serviço, então o
      *    prestador não tem nada a pagar por esta nota.
           IF CP-RETIDO = "S"
               MOVE CP-ISS             TO CP-ISS-RETIDO
               MOVE ZERO               TO CP-ISS-RECOLHER
           ELSE
               MOVE ZERO               TO CP-ISS-RETIDO
               MOVE CP-ISS             TO CP-ISS-RECOLHER
           END-IF

      *    GOBACK devolve o controle a quem chamou (o "return").
      *    STOP RUN aqui encerraria o sistema inteiro.
           GOBACK.
