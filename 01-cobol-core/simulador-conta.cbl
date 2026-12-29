       IDENTIFICATION DIVISION.
       PROGRAM-ID. SIMULADOR-CONTA.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 WS-CONTA.
          05 WS-TITULAR        PIC X(25).
          05 WS-SALDO          PIC S9(07)V99     VALUE ZEROS.
          05 WS-VALOR          PIC S9(07)V99     VALUE ZEROS.
          05 WS-QTD-OPERACOES  PIC 9(03)         VALUE ZEROS.

       01 WS-CONTROLE.
          05 WS-OPCAO          PIC X(01)         VALUE SPACE.
             88 OP-CREDITO                       VALUE "C" "c".
             88 OP-DEBITO                        VALUE "D" "d".
             88 OP-SAIR                          VALUE "E" "e".
       
       01 WS-SAIDA.
          05 WS-SALDO-EDIT     PIC -Z,ZZZ,ZZ9.99.

       PROCEDURE DIVISION.
       MAIN-PROCEDURE. 
           DISPLAY "MASTER BANK ACCOUNT".
           DISPLAY "===================".
           DISPLAY "Enter account holder's name: " WITH NO ADVANCING.
           ACCEPT WS-TITULAR.
           DISPLAY "ENTER INITIAL BALANCE: " WITH NO ADVANCING.
           ACCEPT WS-SALDO.
           
           PERFORM PROCESSAR-OPCAO UNTIL OP-SAIR.
           
           MOVE WS-SALDO TO WS-SALDO-EDIT
           DISPLAY " "
           DISPLAY "=== RESUMO FINAL ==="
           DISPLAY "Titular: " WS-TITULAR
           DISPLAY "Saldo final: R$ " WS-SALDO-EDIT
           DISPLAY "Quantidade de Operacoes: " WS-QTD-OPERACOES
           STOP RUN.

       PROCESSAR-OPCAO.
           DISPLAY " "
           DISPLAY "[C] Credit | [D] Debit | [E] Exit: "
           DISPLAY "Enter your option: " WITH NO ADVANCING.
           ACCEPT WS-OPCAO.

           EVALUATE TRUE
           WHEN OP-CREDITO
                DISPLAY "Valor do credito: " WITH NO ADVANCING
                ACCEPT WS-VALOR
                ADD WS-VALOR TO WS-SALDO
                MOVE WS-SALDO TO WS-SALDO-EDIT
                ADD 1 TO WS-QTD-OPERACOES
                DISPLAY "Credito OK! Novo saldo: R$ " WS-SALDO-EDIT
           WHEN OP-DEBITO
                DISPLAY "Valor do debito: " WITH NO ADVANCING
                ACCEPT WS-VALOR
                IF WS-VALOR > WS-SALDO
                   DISPLAY "SALDO INSUFICIENTE!"
                ELSE
                   SUBTRACT WS-VALOR FROM WS-SALDO
                   MOVE WS-SALDO TO WS-SALDO-EDIT
                   ADD 1 TO WS-QTD-OPERACOES
                   DISPLAY "Debito OK! Novo saldo: R$ "
                           WS-SALDO-EDIT
                END-IF
           WHEN OP-SAIR
                DISPLAY "Encerrando atendimento..."
           WHEN OTHER
                DISPLAY "OPCAO INVALIDA! Digite C, D ou S."
           END-EVALUATE.
