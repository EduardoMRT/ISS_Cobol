      *================================================================
      * TSTCALC - Teste do subprograma ISSCALC (o "JUnit" da casa)
      * Cada caso preenche a entrada, chama e compara a saída.
      *================================================================
       IDENTIFICATION DIVISION.
       PROGRAM-ID. TSTCALC.

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES.
           DECIMAL-POINT IS COMMA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
           COPY "CALCPARM.cpy".
       01  WS-CASO                     PIC X(30).
       01  WS-ESPERADO.
           05  WS-ESP-BASE             PIC S9(11)V99 COMP-3.
           05  WS-ESP-RETIDO           PIC S9(11)V99 COMP-3.
           05  WS-ESP-RECOLHER         PIC S9(11)V99 COMP-3.
       01  WS-QT-FALHAS                PIC 9(04) COMP VALUE ZERO.

       PROCEDURE DIVISION.
       0000-PRINCIPAL.
           MOVE "SEM DEDUCAO"             TO WS-CASO
           MOVE 1000,00 TO CP-VALOR
           MOVE 0       TO CP-DEDUCOES
           MOVE 2,00    TO CP-ALIQUOTA
           MOVE "N"     TO CP-RETIDO
           MOVE 1000,00 TO WS-ESP-BASE
           MOVE 0       TO WS-ESP-RETIDO
           MOVE 20,00   TO WS-ESP-RECOLHER
           PERFORM 1000-CONFERIR

           MOVE "DEDUCAO REDUZ A BASE"    TO WS-CASO
           MOVE 400,00  TO CP-DEDUCOES
           MOVE 5,00    TO CP-ALIQUOTA
           MOVE 600,00  TO WS-ESP-BASE
           MOVE 30,00   TO WS-ESP-RECOLHER
           PERFORM 1000-CONFERIR

           MOVE "RETIDO NAO VAI A RECOLHER" TO WS-CASO
           MOVE "S"     TO CP-RETIDO
           MOVE 30,00   TO WS-ESP-RETIDO
           MOVE 0       TO WS-ESP-RECOLHER
           PERFORM 1000-CONFERIR

      *    0,25 x 2% = 0,005: exatamente no meio, arredonda para cima.
           MOVE "ARREDONDA MEIO CENTAVO"  TO WS-CASO
           MOVE 0,25    TO CP-VALOR
           MOVE 0       TO CP-DEDUCOES
           MOVE 2,00    TO CP-ALIQUOTA
           MOVE "N"     TO CP-RETIDO
           MOVE 0,25    TO WS-ESP-BASE
           MOVE 0       TO WS-ESP-RETIDO
           MOVE 0,01    TO WS-ESP-RECOLHER
           PERFORM 1000-CONFERIR

           IF WS-QT-FALHAS > ZERO
               MOVE 1 TO RETURN-CODE
           END-IF
           STOP RUN.

       1000-CONFERIR.
           CALL "ISSCALC" USING CP-PARAMETROS
           IF CP-BASE         = WS-ESP-BASE
              AND CP-ISS-RETIDO   = WS-ESP-RETIDO
              AND CP-ISS-RECOLHER = WS-ESP-RECOLHER
               DISPLAY "OK    " WS-CASO
           ELSE
               ADD 1 TO WS-QT-FALHAS
               DISPLAY "FALHA " WS-CASO
           END-IF.
