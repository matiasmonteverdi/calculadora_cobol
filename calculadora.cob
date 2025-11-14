IDENTIFICATION DIVISION.
       PROGRAM-ID. CALCULADORA.
       AUTHOR. CLAUDE.
       
       ENVIRONMENT DIVISION.
       
       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01  NUM1            PIC 9(5)V99 VALUE ZEROS.
       01  NUM2            PIC 9(5)V99 VALUE ZEROS.
       01  RESULTADO       PIC 9(8)V99 VALUE ZEROS.
       01  OPERACION       PIC X VALUE SPACE.
       01  CONTINUAR       PIC X VALUE 'S'.
       01  VALIDO          PIC 9 VALUE 0.
       
       PROCEDURE DIVISION.
       INICIO.
           PERFORM UNTIL CONTINUAR = 'N' OR CONTINUAR = 'n'
               PERFORM MOSTRAR-MENU
               PERFORM LEER-OPERACION
               IF VALIDO = 1
                   PERFORM LEER-NUMEROS
                   PERFORM CALCULAR
                   PERFORM MOSTRAR-RESULTADO
               END-IF
               PERFORM PREGUNTAR-CONTINUAR
           END-PERFORM
           STOP RUN.
       
       MOSTRAR-MENU.
           DISPLAY "================================".
           DISPLAY "    CALCULADORA EN COBOL".
           DISPLAY "================================".
           DISPLAY "Operaciones disponibles:".
           DISPLAY "  + : Suma".
           DISPLAY "  - : Resta".
           DISPLAY "  * : Multiplicacion".
           DISPLAY "  / : Division".
           DISPLAY "================================".
       
       LEER-OPERACION.
           MOVE 0 TO VALIDO
           DISPLAY "Ingrese la operacion (+, -, *, /): " 
               WITH NO ADVANCING.
           ACCEPT OPERACION.
           
           IF OPERACION = '+' OR OPERACION = '-' 
              OR OPERACION = '*' OR OPERACION = '/'
               MOVE 1 TO VALIDO
           ELSE
               DISPLAY "Operacion no valida. Intente de nuevo."
               DISPLAY " "
           END-IF.
       
       LEER-NUMEROS.
           DISPLAY "Ingrese el primer numero: " WITH NO ADVANCING.
           ACCEPT NUM1.
           DISPLAY "Ingrese el segundo numero: " WITH NO ADVANCING.
           ACCEPT NUM2.
       
       CALCULAR.
           EVALUATE OPERACION
               WHEN '+'
                   ADD NUM1 TO NUM2 GIVING RESULTADO
               WHEN '-'
                   SUBTRACT NUM2 FROM NUM1 GIVING RESULTADO
               WHEN '*'
                   MULTIPLY NUM1 BY NUM2 GIVING RESULTADO
               WHEN '/'
                   IF NUM2 = 0
                       DISPLAY "Error: Division por cero no permitida"
                       MOVE 0 TO RESULTADO
                   ELSE
                       DIVIDE NUM1 BY NUM2 GIVING RESULTADO
                   END-IF
           END-EVALUATE.
       
       MOSTRAR-RESULTADO.
           IF NOT (OPERACION = '/' AND NUM2 = 0)
               DISPLAY " "
               DISPLAY "================================"
               DISPLAY "Resultado: " RESULTADO
               DISPLAY "================================"
               DISPLAY " "
           END-IF.
       
       PREGUNTAR-CONTINUAR.
           DISPLAY "Desea realizar otra operacion? (S/N): " 
               WITH NO ADVANCING.
           ACCEPT CONTINUAR.
           DISPLAY " ".
       
       END PROGRAM CALCULADORA.