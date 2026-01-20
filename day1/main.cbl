       IDENTIFICATION DIVISION.
       PROGRAM-ID. AOC1.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT INPUT-FILE
               ASSIGN TO "data.dat"
               ORGANIZATION IS LINE SEQUENTIAL.

       DATA DIVISION.
       FILE SECTION.
       FD  INPUT-FILE.
       01 BUFFER                PIC X(9).

       WORKING-STORAGE SECTION.
       01 EOF                   PIC X    VALUE "N".

       01 MOVEMENT.
          05 DIRECTION          PIC X.
          05 TICKS              PIC 9(3).

       01 DIAL-POSITION         PIC 9(2) VALUE 50.
       01 TICKS-REMAINING       PIC 9(5).
       01 FULL-CYCLES           PIC 9(5).

       01 MAX-RANGE             PIC 9(2) VALUE 99.
       01 RANGE-SIZE            PIC 9(3) VALUE 100.

       01 ZERO-HITTING-COUNTER  PIC 9(9) VALUE 0.
       01 ZERO-PASSING-COUNTER  PIC 9(9) VALUE 0.

       PROCEDURE DIVISION.

       MAIN.
           OPEN INPUT INPUT-FILE

           PERFORM UNTIL EOF = "Y"
                   READ INPUT-FILE
                   AT END
                      MOVE "Y" TO EOF
                   NOT AT END
                       PERFORM CRACK-SAFE
                   END-READ
           END-PERFORM

           DISPLAY "SOLUTION FOR PART ONE : " ZERO-HITTING-COUNTER
           DISPLAY "SOLUTION FOR PART TWO : " ZERO-PASSING-COUNTER

           CLOSE INPUT-FILE
           GOBACK
           .

       CRACK-SAFE.
           MOVE BUFFER(1:1) TO DIRECTION
           MOVE BUFFER(2:) TO TICKS

           MOVE TICKS TO TICKS-REMAINING
      
      * E.G. DIAL-POSITION SET AT 50, 1099 TICKS REMAINING
      *      1099 / 100 = 10 PASSING THE "0" 10 TIMES
           COMPUTE FULL-CYCLES = TICKS-REMAINING / RANGE-SIZE
           ADD FULL-CYCLES TO ZERO-PASSING-COUNTER

      * E.G. 1099 TICKS REMAINING
      *      1099 - (10 * 100) = 99, TICKS REMAINING = 99
           COMPUTE TICKS-REMAINING =
              TICKS-REMAINING - (FULL-CYCLES * RANGE-SIZE)

           EVALUATE DIRECTION

           WHEN "R"
                IF DIAL-POSITION + TICKS-REMAINING > MAX-RANGE
                   ADD 1 TO ZERO-PASSING-COUNTER
      * E.G. DIAL-POSITION AT 50, TICKS REMAINING : 99
      *      50 + 99 - 100 = 49.
                   COMPUTE DIAL-POSITION =
                      DIAL-POSITION + TICKS-REMAINING
                      - RANGE-SIZE
                ELSE
                   ADD TICKS-REMAINING TO DIAL-POSITION
                END-IF

           WHEN "L"
                IF DIAL-POSITION < TICKS-REMAINING
                   ADD 1 TO ZERO-PASSING-COUNTER
                   COMPUTE DIAL-POSITION =
                      RANGE-SIZE + DIAL-POSITION
                      - TICKS-REMAINING
                ELSE
                   SUBTRACT TICKS-REMAINING FROM DIAL-POSITION
                END-IF

           END-EVALUATE

           IF DIAL-POSITION = 0
              ADD 1 TO ZERO-HITTING-COUNTER
           END-IF
           .