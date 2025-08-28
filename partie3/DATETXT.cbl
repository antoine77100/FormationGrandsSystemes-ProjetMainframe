       IDENTIFICATION DIVISION.
       PROGRAM-ID. DATETXT.
       DATA DIVISION.
       LINKAGE SECTION.
       01 IN-DATE     PIC X(10).   *> JJ/MM/AAAA
       01 OUT-TEXT    PIC X(40).
       PROCEDURE DIVISION USING IN-DATE OUT-TEXT.
       WORKING-STORAGE SECTION.
       01 YYYY  PIC 9(4).
       01 MM    PIC 9(2).
       01 DD    PIC 9(2).
       01 IDATE PIC 9(8).
       01 DOW   PIC 9.
       01 MTH   PIC X(9) OCCURS 12
            VALUE 'January  ','February ','March    ','April    ',
                  'May      ','June     ','July     ','August   ',
                  'September','October  ','November ','December '.
       01 DAYN  PIC X(9) OCCURS 7
            VALUE 'Sunday   ','Monday   ','Tuesday  ','Wednesday',
                  'Thursday ','Friday   ','Saturday '.
       PROCEDURE DIVISION.
           MOVE IN-DATE(7:4) TO YYYY
           MOVE IN-DATE(4:2) TO MM
           MOVE IN-DATE(1:2) TO DD
           COMPUTE IDATE = YYYY * 10000 + MM * 100 + DD
           COMPUTE DOW = FUNCTION DAY-OF-WEEK(FUNCTION INTEGER-OF-DATE(IDATE))
           MOVE SPACES TO OUT-TEXT
           STRING DAYN(DOW) ', ' MTH(MM) ' ' DD ', ' YYYY
             INTO OUT-TEXT END-STRING
           GOBACK.       