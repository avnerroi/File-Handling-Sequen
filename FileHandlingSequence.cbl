       IDENTIFICATION DIVISION.
       PROGRAM-ID. SEQUENCE-MENU.
      * Programmed by Roi
      * Main menu that loops until 11 (Exit) is chosen.
      * Options 1 to 10 run Sequence 1 to Sequence 10.
      * File handling: every result is also written to
      * SEQUENCE-OUTPUT.TXT.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT OUTPUT-FILE ASSIGN TO "SEQUENCE-OUTPUT.TXT"
               ORGANIZATION IS LINE SEQUENTIAL
               FILE STATUS IS WS-FILE-STATUS.

       DATA DIVISION.
       FILE SECTION.
       FD  OUTPUT-FILE.
       01  OUTPUT-RECORD       PIC X(150).

       WORKING-STORAGE SECTION.

      * ---------- File handling ----------
       01  WS-FILE-STATUS      PIC XX      VALUE SPACES.
       01  WS-LOG-LINE         PIC X(150).
       01  WS-RESULT           PIC X(30).
       01  WS-CELSIUS-ED       PIC -ZZ9.99.
       01  WS-UNIT-PRICE-ED    PIC ZZ9.99.
       01  WS-DIAMETER-ED      PIC ZZ9.99.
       01  WS-BASE-ED          PIC ZZ9.99.
       01  WS-HEIGHT-ED        PIC ZZ9.99.
       01  WS-SIDE1-ED         PIC ZZ9.99.
       01  WS-SIDE2-ED         PIC ZZ9.99.
       01  WS-SIDE3-ED         PIC ZZ9.99.

      * ---------- Menu ----------
       01  WS-CHOICE           PIC 99      VALUE 0.
       01  WS-PAUSE            PIC X.

      * ---------- Sequence 2: Swap numbers ----------
       01  WS-A                PIC 99.
       01  WS-B                PIC 99.
       01  WS-TEMP             PIC 99.
       01  WS-A-ED             PIC Z9.
       01  WS-B-ED             PIC Z9.

      * ---------- Sequence 3: Calculator ----------
       01  WS-X                PIC 99.
       01  WS-Y                PIC 99.
       01  WS-ADDITION         PIC 999.
       01  WS-SUBTRACTION      PIC S999.
       01  WS-MULTIPLICATION   PIC 9999.
       01  WS-DIVISION         PIC 999V99.
       01  WS-ADD-ED           PIC ZZ9.
       01  WS-SUB-ED           PIC ---9.
       01  WS-MULT-ED          PIC ZZZ9.
       01  WS-DIV-ED           PIC ZZ9.99.

      * ---------- Sequence 4: Celsius to Fahrenheit ----------
       01  WS-CELSIUS          PIC S999V99.
       01  WS-FAHRENHEIT       PIC S9(4)V99.
       01  WS-FAHRENHEIT-ED    PIC ----9.99.

      * ---------- Sequence 5: Salesman ----------
       01  WS-SALESMAN-NUMBER  PIC 99.
       01  WS-SALESMAN-NAME    PIC X(30).
       01  WS-UNIT-SOLD        PIC 999.
       01  WS-UNIT-PRICE       PIC 999V99.
       01  WS-TOTAL-SALES      PIC 9(8)V99.
       01  WS-TOTAL-SALES-ED   PIC ZZ,ZZZ,ZZ9.99.

      * ---------- Sequence 6: Average ----------
       01  WS-PRELIM           PIC 999.
       01  WS-MIDTERM          PIC 999.
       01  WS-FINALS           PIC 999.
       01  WS-AVERAGE          PIC 999V99.
       01  WS-AVERAGE-ED       PIC ZZ9.99.

      * ---------- Sequence 7: Square and cube ----------
       01  WS-NUM              PIC S9(5).
       01  WS-SQUARE           PIC S9(10).
       01  WS-CUBE             PIC S9(15).
       01  WS-NUM-ED           PIC -(5)9.
       01  WS-SQUARE-ED        PIC -(10)9.
       01  WS-CUBE-ED          PIC -(15)9.

      * ---------- Sequence 8: Rectangle ----------
       01  WS-LENGTH           PIC 999.
       01  WS-WIDTH            PIC 999.
       01  WS-RECT-AREA        PIC 9(6).
       01  WS-RECT-PERIMETER   PIC 9(4).
       01  WS-RECT-AREA-ED     PIC ZZZ,ZZ9.
       01  WS-RECT-PERIM-ED    PIC Z,ZZ9.

      * ---------- Sequence 9: Circle ----------
       01  WS-DIAMETER         PIC 999V99.
       01  WS-RADIUS           PIC 999V999.
       01  WS-CIRCLE-AREA      PIC 9(6)V99.
       01  WS-CIRCUMFERENCE    PIC 9(4)V99.
       01  WS-CIRCLE-AREA-ED   PIC ZZZ,ZZ9.99.
       01  WS-CIRCUM-ED        PIC Z,ZZ9.99.

      * ---------- Sequence 10: Triangle ----------
       01  WS-BASE             PIC 999V99.
       01  WS-HEIGHT           PIC 999V99.
       01  WS-SIDE1            PIC 999V99.
       01  WS-SIDE2            PIC 999V99.
       01  WS-SIDE3            PIC 999V99.
       01  WS-TRI-AREA         PIC 9(6)V99.
       01  WS-TRI-PERIMETER    PIC 9(4)V99.
       01  WS-TRI-AREA-ED      PIC ZZZ,ZZ9.99.
       01  WS-TRI-PERIM-ED     PIC Z,ZZ9.99.

       PROCEDURE DIVISION.

       MAIN-PARA.
           OPEN OUTPUT OUTPUT-FILE.
           IF WS-FILE-STATUS NOT = "00"
               DISPLAY "Cannot open output file. Status: "
                   WS-FILE-STATUS
               STOP RUN
           END-IF.

           PERFORM UNTIL WS-CHOICE = 11
               PERFORM SHOW-MENU
               EVALUATE WS-CHOICE
                   WHEN 1
                       PERFORM SEQUENCE-1
                   WHEN 2
                       PERFORM SEQUENCE-2
                   WHEN 3
                       PERFORM SEQUENCE-3
                   WHEN 4
                       PERFORM SEQUENCE-4
                   WHEN 5
                       PERFORM SEQUENCE-5
                   WHEN 6
                       PERFORM SEQUENCE-6
                   WHEN 7
                       PERFORM SEQUENCE-7
                   WHEN 8
                       PERFORM SEQUENCE-8
                   WHEN 9
                       PERFORM SEQUENCE-9
                   WHEN 10
                       PERFORM SEQUENCE-10
                   WHEN 11
                       DISPLAY "Exiting program. Goodbye!"
                   WHEN OTHER
                       DISPLAY "Invalid choice. Enter 1 to 11."
               END-EVALUATE
               IF WS-CHOICE NOT = 11
                   PERFORM WAIT-FOR-ENTER
               END-IF
           END-PERFORM.
           CLOSE OUTPUT-FILE.
           DISPLAY "Results saved to SEQUENCE-OUTPUT.TXT".
           STOP RUN.

       SHOW-MENU.
           DISPLAY " ".
           DISPLAY "==============================".
           DISPLAY "          MAIN MENU".
           DISPLAY "==============================".
           DISPLAY " 1  - Print Name".
           DISPLAY " 2  - Swap Numbers".
           DISPLAY " 3  - Sum/Difference/Product/Quotient".
           DISPLAY " 4  - Fahrenheit".
           DISPLAY " 5  - Salesman".
           DISPLAY " 6  - Average".
           DISPLAY " 7  - Square and Cube".
           DISPLAY " 8  - Length and Width".
           DISPLAY " 9  - Circle".
           DISPLAY " 10 - Triangle".
           DISPLAY " 11 - Exit".
           DISPLAY "==============================".
           DISPLAY "Enter your choice: ".
           ACCEPT WS-CHOICE.
           DISPLAY " ".

       WAIT-FOR-ENTER.
           DISPLAY " ".
           DISPLAY "Press Enter to return to the menu...".
           ACCEPT WS-PAUSE.

      * ---------- Write one line to the output file ----------
      * The file is closed and reopened after each write so the
      * line is saved right away, even if the program is closed
      * without choosing 11.
       WRITE-LOG.
           MOVE WS-LOG-LINE TO OUTPUT-RECORD.
           WRITE OUTPUT-RECORD.
           CLOSE OUTPUT-FILE.
           OPEN EXTEND OUTPUT-FILE.

      * ---------- Sequence 1: Print Name ----------
       SEQUENCE-1.
           DISPLAY "Avner Roi".
           DISPLAY "Avner Roi".
           DISPLAY "Avner Roi".
           DISPLAY "Avner Roi".
           DISPLAY "Avner Roi".

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 1 - Print Name | Avner Roi (5 times)"
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 2: Swap Numbers ----------
       SEQUENCE-2.
           MOVE 10 TO WS-A.
           MOVE 5 TO WS-B.

           MOVE WS-A TO WS-A-ED.
           MOVE WS-B TO WS-B-ED.
           DISPLAY "Before Swapping: " FUNCTION TRIM(WS-A-ED) " "
                   FUNCTION TRIM(WS-B-ED).

           MOVE SPACES TO WS-RESULT.
           STRING FUNCTION TRIM(WS-A-ED) " "
                  FUNCTION TRIM(WS-B-ED)
               DELIMITED BY SIZE INTO WS-RESULT.

           MOVE WS-A TO WS-TEMP.
           MOVE WS-B TO WS-A.
           MOVE WS-TEMP TO WS-B.

           MOVE WS-A TO WS-A-ED.
           MOVE WS-B TO WS-B-ED.
           DISPLAY "After Swapping: " FUNCTION TRIM(WS-A-ED) " "
                   FUNCTION TRIM(WS-B-ED).

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 2 - Swap Numbers | Before: "
                  FUNCTION TRIM(WS-RESULT)
                  " | After: " FUNCTION TRIM(WS-A-ED) " "
                  FUNCTION TRIM(WS-B-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 3: Sum, Difference, Product, Quotient ---
       SEQUENCE-3.
           DISPLAY "Enter the value of x: ".
           ACCEPT WS-X.

           DISPLAY "Enter the value of y: ".
           ACCEPT WS-Y.

           ADD WS-X TO WS-Y GIVING WS-ADDITION.
           SUBTRACT WS-Y FROM WS-X GIVING WS-SUBTRACTION.
           MULTIPLY WS-X BY WS-Y GIVING WS-MULTIPLICATION.

           MOVE WS-ADDITION TO WS-ADD-ED.
           MOVE WS-SUBTRACTION TO WS-SUB-ED.
           MOVE WS-MULTIPLICATION TO WS-MULT-ED.

           DISPLAY "Addition: " FUNCTION TRIM(WS-ADD-ED).
           DISPLAY "Subtraction: " FUNCTION TRIM(WS-SUB-ED).
           DISPLAY "Multiplication: " FUNCTION TRIM(WS-MULT-ED).

           IF WS-Y = 0
               DISPLAY "Divide: cannot divide by zero"
               MOVE "cannot divide by zero" TO WS-RESULT
           ELSE
               DIVIDE WS-X BY WS-Y GIVING WS-DIVISION
               MOVE WS-DIVISION TO WS-DIV-ED
               DISPLAY "Divide: " FUNCTION TRIM(WS-DIV-ED)
               MOVE FUNCTION TRIM(WS-DIV-ED) TO WS-RESULT
           END-IF.

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 3 - Calculator | x: " WS-X
                  " y: " WS-Y
                  " | Addition: " FUNCTION TRIM(WS-ADD-ED)
                  " Subtraction: " FUNCTION TRIM(WS-SUB-ED)
                  " Multiplication: " FUNCTION TRIM(WS-MULT-ED)
                  " Divide: " FUNCTION TRIM(WS-RESULT)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 4: Fahrenheit ----------
       SEQUENCE-4.
           DISPLAY "Input the temperature in celsius: ".
           ACCEPT WS-CELSIUS.

           COMPUTE WS-FAHRENHEIT = (WS-CELSIUS * 9 / 5) + 32.

           MOVE WS-FAHRENHEIT TO WS-FAHRENHEIT-ED.
           DISPLAY "Temperature in Fahrenheit: "
                   FUNCTION TRIM(WS-FAHRENHEIT-ED).

           MOVE WS-CELSIUS TO WS-CELSIUS-ED.
           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 4 - Fahrenheit | Celsius: "
                  FUNCTION TRIM(WS-CELSIUS-ED)
                  " | Fahrenheit: "
                  FUNCTION TRIM(WS-FAHRENHEIT-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 5: Salesman ----------
       SEQUENCE-5.
           DISPLAY "Input salesman number: ".
           ACCEPT WS-SALESMAN-NUMBER.

           DISPLAY "Input salesman name: ".
           ACCEPT WS-SALESMAN-NAME.

           DISPLAY "Input unit sold: ".
           ACCEPT WS-UNIT-SOLD.

           DISPLAY "Input unit price: ".
           ACCEPT WS-UNIT-PRICE.

           MULTIPLY WS-UNIT-SOLD BY WS-UNIT-PRICE
               GIVING WS-TOTAL-SALES.

           MOVE WS-TOTAL-SALES TO WS-TOTAL-SALES-ED.
           DISPLAY "The Total Sales is: "
                   FUNCTION TRIM(WS-TOTAL-SALES-ED).

           MOVE WS-UNIT-PRICE TO WS-UNIT-PRICE-ED.
           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 5 - Salesman | No: " WS-SALESMAN-NUMBER
                  " Name: " FUNCTION TRIM(WS-SALESMAN-NAME)
                  " Units: " WS-UNIT-SOLD
                  " Price: " FUNCTION TRIM(WS-UNIT-PRICE-ED)
                  " | Total Sales: "
                  FUNCTION TRIM(WS-TOTAL-SALES-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 6: Average ----------
       SEQUENCE-6.
           DISPLAY "Input Prelim: ".
           ACCEPT WS-PRELIM.

           DISPLAY "Input Midterm: ".
           ACCEPT WS-MIDTERM.

           DISPLAY "Input Finals: ".
           ACCEPT WS-FINALS.

           COMPUTE WS-AVERAGE =
               (WS-PRELIM + WS-MIDTERM + WS-FINALS) / 3.

           MOVE WS-AVERAGE TO WS-AVERAGE-ED.
           DISPLAY "Your Average: " FUNCTION TRIM(WS-AVERAGE-ED).

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 6 - Average | Prelim: " WS-PRELIM
                  " Midterm: " WS-MIDTERM
                  " Finals: " WS-FINALS
                  " | Average: " FUNCTION TRIM(WS-AVERAGE-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 7: Square and Cube ----------
       SEQUENCE-7.
           DISPLAY "Input Number: ".
           ACCEPT WS-NUM.

           COMPUTE WS-SQUARE = WS-NUM * WS-NUM.
           COMPUTE WS-CUBE = WS-NUM * WS-NUM * WS-NUM.

           MOVE WS-NUM TO WS-NUM-ED.
           MOVE WS-SQUARE TO WS-SQUARE-ED.
           MOVE WS-CUBE TO WS-CUBE-ED.

           DISPLAY "Square of " FUNCTION TRIM(WS-NUM-ED) " is: "
                   FUNCTION TRIM(WS-SQUARE-ED).
           DISPLAY "Cube of " FUNCTION TRIM(WS-NUM-ED) " is: "
                   FUNCTION TRIM(WS-CUBE-ED).

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 7 - Square and Cube | Number: "
                  FUNCTION TRIM(WS-NUM-ED)
                  " | Square: " FUNCTION TRIM(WS-SQUARE-ED)
                  " Cube: " FUNCTION TRIM(WS-CUBE-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 8: Length and Width ----------
       SEQUENCE-8.
           DISPLAY "Input length: ".
           ACCEPT WS-LENGTH.

           DISPLAY "Input width: ".
           ACCEPT WS-WIDTH.

           COMPUTE WS-RECT-AREA = WS-LENGTH * WS-WIDTH.
           COMPUTE WS-RECT-PERIMETER = 2 * (WS-LENGTH + WS-WIDTH).

           MOVE WS-RECT-AREA TO WS-RECT-AREA-ED.
           MOVE WS-RECT-PERIMETER TO WS-RECT-PERIM-ED.

           DISPLAY "The area is: " FUNCTION TRIM(WS-RECT-AREA-ED).
           DISPLAY "The perimeter is: "
                   FUNCTION TRIM(WS-RECT-PERIM-ED).

           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 8 - Length and Width | Length: "
                  WS-LENGTH
                  " Width: " WS-WIDTH
                  " | Area: " FUNCTION TRIM(WS-RECT-AREA-ED)
                  " Perimeter: " FUNCTION TRIM(WS-RECT-PERIM-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 9: Circle ----------
       SEQUENCE-9.
           DISPLAY "Input the diameter: ".
           ACCEPT WS-DIAMETER.

           COMPUTE WS-RADIUS = WS-DIAMETER / 2.
           COMPUTE WS-CIRCLE-AREA = 3.1416 * WS-RADIUS * WS-RADIUS.
           COMPUTE WS-CIRCUMFERENCE = 3.1416 * WS-DIAMETER.

           MOVE WS-CIRCLE-AREA TO WS-CIRCLE-AREA-ED.
           MOVE WS-CIRCUMFERENCE TO WS-CIRCUM-ED.

           DISPLAY "The area is: " FUNCTION TRIM(WS-CIRCLE-AREA-ED).
           DISPLAY "The circumference is: "
                   FUNCTION TRIM(WS-CIRCUM-ED).

           MOVE WS-DIAMETER TO WS-DIAMETER-ED.
           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 9 - Circle | Diameter: "
                  FUNCTION TRIM(WS-DIAMETER-ED)
                  " | Area: " FUNCTION TRIM(WS-CIRCLE-AREA-ED)
                  " Circumference: " FUNCTION TRIM(WS-CIRCUM-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.

      * ---------- Sequence 10: Triangle ----------
       SEQUENCE-10.
           DISPLAY "Input base: ".
           ACCEPT WS-BASE.

           DISPLAY "Input height: ".
           ACCEPT WS-HEIGHT.

           DISPLAY "Input side1: ".
           ACCEPT WS-SIDE1.

           DISPLAY "Input side2: ".
           ACCEPT WS-SIDE2.

           DISPLAY "Input side3: ".
           ACCEPT WS-SIDE3.

           COMPUTE WS-TRI-AREA = (WS-BASE * WS-HEIGHT) / 2.
           COMPUTE WS-TRI-PERIMETER = WS-SIDE1 + WS-SIDE2 + WS-SIDE3.

           MOVE WS-TRI-AREA TO WS-TRI-AREA-ED.
           MOVE WS-TRI-PERIMETER TO WS-TRI-PERIM-ED.

           DISPLAY "The area of triangle is: "
                   FUNCTION TRIM(WS-TRI-AREA-ED).
           DISPLAY "The perimeter of triangle is: "
                   FUNCTION TRIM(WS-TRI-PERIM-ED).

           MOVE WS-BASE TO WS-BASE-ED.
           MOVE WS-HEIGHT TO WS-HEIGHT-ED.
           MOVE WS-SIDE1 TO WS-SIDE1-ED.
           MOVE WS-SIDE2 TO WS-SIDE2-ED.
           MOVE WS-SIDE3 TO WS-SIDE3-ED.
           MOVE SPACES TO WS-LOG-LINE.
           STRING "Sequence 10 - Triangle | Base: "
                  FUNCTION TRIM(WS-BASE-ED)
                  " Height: " FUNCTION TRIM(WS-HEIGHT-ED)
                  " Side1: " FUNCTION TRIM(WS-SIDE1-ED)
                  " Side2: " FUNCTION TRIM(WS-SIDE2-ED)
                  " Side3: " FUNCTION TRIM(WS-SIDE3-ED)
                  " | Area: " FUNCTION TRIM(WS-TRI-AREA-ED)
                  " Perimeter: " FUNCTION TRIM(WS-TRI-PERIM-ED)
               DELIMITED BY SIZE INTO WS-LOG-LINE.
           PERFORM WRITE-LOG.
