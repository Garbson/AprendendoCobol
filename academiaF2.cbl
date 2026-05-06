       IDENTIFICATION DIVISION.
       PROGRAM-ID. ACADEMIA.
       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT ALUNOS ASSIGN TO "alunos.dat".
           SELECT ALLUNOSVALIDOS  ASSIGN TO "alunos-validos.dat"
           SELECT ALLUNOSINVALIDOS  ASSIGN TO "alunos-invalidos.dat"
       DATA DIVISION.
       FILE SECTION.
       FD ALUNOS.
       01 REGISTRO-ALUNO.
            05 ID-ALUNO PIC 9(4).
            05 NOME-ALUNO PIC X(25).
            05 FAIXA-ALUNO PIC X(10).
            05 MENSALIDADE-ALUNO PIC 9(3).
            05 FILLER PIC X(7).

       FD ALLUNOSVALIDOS.
       
       WORKING-STORAGE SECTION.
       01  WS-FIM-ARQUIVO PIC X VALUE "N".
       01  WS-CONTADOR    PIC 9(4) VALUE 0.
       01  WS-REGISTROS-INVALIDOS PIC 9(4) VALUE 0.
       01  WS-REGISTRO-VALIDO PIC X VALUE "S".


       PROCEDURE DIVISION.
           OPEN INPUT ALUNOS.
           PERFORM UNTIL WS-FIM-ARQUIVO = "S"
                READ ALUNOS
                    AT END
                        MOVE "S" TO WS-FIM-ARQUIVO
                    NOT AT END
                    MOVE "S" TO WS-REGISTRO-VALIDO
      *             validacao do id
                    IF ID-ALUNO < 0001 AND WS-REGISTRO-VALIDO = "S"
                    DISPLAY "ID INVALIDO"
                    DISPLAY "ID: " ID-ALUNO
                    DISPLAY "NOME: " NOME-ALUNO
                    DISPLAY "FAIXA: " FAIXA-ALUNO
                    ADD 1 TO WS-REGISTROS-INVALIDOS
                    MOVE "N" TO WS-REGISTRO-VALIDO
                    END-IF

      *             validacao da faixa
                    IF
                    FAIXA-ALUNO NOT = "ROXA"
                    AND FAIXA-ALUNO NOT = "VERDE"
                    AND FAIXA-ALUNO NOT = "AMARELA"
                    AND
                    FAIXA-ALUNO NOT = "BRANCA"
                    AND FAIXA-ALUNO NOT = "AZUL"
                    AND FAIXA-ALUNO NOT = "MARROM"
                    AND FAIXA-ALUNO NOT = "PRETA"
                    AND WS-REGISTRO-VALIDO = "S"
                    ADD 1 TO WS-REGISTROS-INVALIDOS
                    MOVE "N" TO WS-REGISTRO-VALIDO
                    END-IF

      *             validacao da mensalidade
                    IF
                    MENSALIDADE-ALUNO < 001
                    AND WS-REGISTRO-VALIDO = "S"
                    ADD 1 TO WS-REGISTROS-INVALIDOS
                    MOVE "N" TO WS-REGISTRO-VALIDO
                    END-IF

                    IF WS-REGISTRO-VALIDO = "S"
                    DISPLAY "ID: " ID-ALUNO
                    DISPLAY "NOME: " NOME-ALUNO
                    DISPLAY "FAIXA: " FAIXA-ALUNO
                    DISPLAY "MENSALIDADE: " MENSALIDADE-ALUNO
                    ADD 1 TO WS-CONTADOR
                    END-IF
                END-READ
           END-PERFORM
           DISPLAY "TOTAL DE REGISTRO VALIDOS: " WS-CONTADOR.
           DISPLAY "TOTAL DE REGISTRO INVALIDOS: "
           WS-REGISTROS-INVALIDOS.
           CLOSE ALUNOS
           STOP RUN.
