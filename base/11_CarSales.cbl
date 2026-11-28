      *****************************************************************
      * Program name:    CARSALES
      * Purpose:         Demonstrate creating and using an indexed file
      *
      * The car ID is the primary key. The program can add a sale,
      * retrieve a sale by key, and list all sales in key order.
      *****************************************************************
       IDENTIFICATION DIVISION.
       PROGRAM-ID. CARSALES.
       AUTHOR. チョウ殿.

       ENVIRONMENT DIVISION.
       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
           SELECT CAR-SALES-FILE
               ASSIGN TO "data/CAR-SALES.DAT"
               ORGANIZATION IS LINE SEQUENTIAL.
           SELECT CARS-SALES-REPORT ASSIGN TO "report/CARS-SALES-REPORT".
           
       DATA DIVISION.
       FILE SECTION.
       FD CAR-SALES-FILE.
       01 SALES-DETAILS.
          88 END-OF-SALES-FILE            VALUE HIGH-VALUES.
       02 SALES-PERSON-NAME.
          05 LASTNAME           PIC X(15).
          05 FIRSTNAME          PIC X(15).
       02 NUMBER-OF-RECS.

       FD  CAR-SALES-REPORT.
       WORKING-STORAGE SECTION.
      
       PROCEDURE DIVISION.
       0100-OPENFILE.
           OPEN INPUT CAR-SALES-FILE.
           OPEN OUTPUT CAR-SALES-REPORT.
           WRITE PRINT-LINE FROM HEADING-LINE AFTER ADVANCING 1 LINE.

           READ CAR-SALES-FILE 
           AT END
              SET END-OF-SALES-FILE TO TRUE 
           END-READ.

           IF (END-OF-SALES-FILE)
              GO TO 0900-STOP-RUN.
           PERFORM 0200-PROCESS-SALES THRU 0210-READ-NEXT-RECORD
              UNTIL END-OF-SALES-FILE.
           PERFORM 0300-PROCESS-TOTALS.
           PERFORM 0900-STOP-RUN.
       
       0200-PROCESS-SALES.
           MOVE FIRSTNAME TO DET-FNAME.
           MOVE LASTNAME TO DET-LNAME.
           MOVE Q1-SALSE TO DET-Q1-SALES.
           MOVE Q2-SALSES TO DET-Q2-SALES.
