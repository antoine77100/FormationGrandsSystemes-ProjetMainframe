    IDENTIFICATION DIVISION.
       PROGRAM-ID. GENFACT.
       AUTHOR. GROUPE3.
      *****************************************************************
      * PROGRAMME : GENFACT                                           *
      * OBJECTIF  : LIRE LE FICHIER D'EXTRACTION PRODUIT PAR EXTRPROD *
      *              ET GENERER LES FACTURES AU FORMAT 132            *
      * ENTREE    : PROJET.EXTRACT.DATA (CSV)                         *
      * SORTIE    : PROJET.FACTURES.DATA                              *
      * PARAMETRE : SYSIN (ex : TAX=20.0)                             *
      *****************************************************************

       ENVIRONMENT DIVISION.
       CONFIGURATION SECTION.
       SPECIAL-NAMES. DECIMAL-POINT IS COMMA.

       INPUT-OUTPUT SECTION.
       FILE-CONTROL.
          SELECT EXTRACT-FILE ASSIGN TO FEXTRACT
             ORGANIZATION IS SEQUENTIAL
             FILE STATUS IS WS-EX-STAT.

          SELECT FACTURE-FILE ASSIGN TO FFACTURE
             ORGANIZATION IS SEQUENTIAL
             FILE STATUS IS WS-FA-STAT.

          SELECT SYSIN-FILE   ASSIGN TO SYSIN
             ORGANIZATION IS SEQUENTIAL
             FILE STATUS IS WS-SI-STAT.

       DATA DIVISION.
       FILE SECTION.
       FD EXTRACT-FILE.
       01 EXTRACT-REC                 PIC X(200).

       FD FACTURE-FILE.
       01 FACTURE-REC                 PIC X(132).

       FD SYSIN-FILE.
       01 SYSIN-REC                   PIC X(80).

       WORKING-STORAGE SECTION.
       77 WS-EX-STAT                  PIC XX.
       77 WS-FA-STAT                  PIC XX.
       77 WS-SI-STAT                  PIC XX.
       77 EOF                         PIC X VALUE 'N'.

      * TVA et commission
       77 WS-TAX-RATE                 PIC 99V9 VALUE 20,0.
       77 WS-COMM-RATE                PIC 99V9 VALUE 9,9.

      * Infos commande courante
       01 CUR-ORDER-NO                PIC 9(5) VALUE 0.
       01 CUR-ORDER-DATE              PIC X(10).
       01 CUR-CLIENT                  PIC X(30).
       01 CUR-EMP                     PIC X(30).

      * Totaux
       01 WS-SUBTOTAL                 PIC 9(9)V99 VALUE 0.
       01 WS-TAX                      PIC 9(9)V99 VALUE 0.
       01 WS-COMM                     PIC 9(9)V99 VALUE 0.
       01 WS-TOTAL                    PIC 9(9)V99 VALUE 0.

      * Champs parsés du CSV
       01 F-ORDER-NO                  PIC 9(5).
       01 F-DATE                      PIC X(10).
       01 F-CLIENT-NO                 PIC 9(5).
       01 F-CLIENT-NAME               PIC X(30).
       01 F-EMP-NO                    PIC 9(5).
       01 F-EMP-NAME                  PIC X(30).
       01 F-PROD-NO                   PIC X(5).
       01 F-PROD-DESC                 PIC X(30).
       01 F-UNIT-PRICE-A              PIC X(15).
       01 F-QTY-A                     PIC X(5).
       01 F-UNIT-PRICE                PIC 9(7)V99.
       01 F-QTY                       PIC 9(5).
       01 F-LINE-TOTAL                PIC 9(9)V99.

       01 WS-DATE-TEXT                PIC X(40).

       PROCEDURE DIVISION.
       MAIN.
           DISPLAY '== GENFACT START =='

      *--- Lire TVA éventuelle dans SYSIN
           OPEN INPUT SYSIN-FILE
           IF WS-SI-STAT = '00'
              READ SYSIN-FILE
                AT END CONTINUE
                NOT AT END
                  IF SYSIN-REC(1:4) = 'TAX='
                     MOVE FUNCTION NUMVAL-C(SYSIN-REC(5:10))
                       TO WS-TAX-RATE
                  END-IF
              END-READ
           END-IF
           CLOSE SYSIN-FILE

      *--- Ouvrir fichiers
           OPEN INPUT  EXTRACT-FILE
                OUTPUT FACTURE-FILE

      *--- Lire boucle
           PERFORM UNTIL EOF = 'Y'
              READ EXTRACT-FILE
                 AT END MOVE 'Y' TO EOF
                 NOT AT END
                    PERFORM PARSE-CSV
                    IF F-ORDER-NO NOT = CUR-ORDER-NO
                       IF CUR-ORDER-NO NOT = 0
                          PERFORM PRINT-TOTALS
                       END-IF
                       PERFORM START-NEW-INVOICE
                    END-IF
                    PERFORM PRINT-LINE
           END-PERFORM

      *--- Dernière commande
           IF CUR-ORDER-NO NOT = 0
              PERFORM PRINT-TOTALS
           END-IF

           CLOSE EXTRACT-FILE FACTURE-FILE
           DISPLAY '== GENFACT END =='
           GOBACK.

      *****************************************************************
      * PARSE-CSV : décompose une ligne du fichier CSV                *
      *****************************************************************
       PARSE-CSV.
           UNSTRING EXTRACT-REC DELIMITED BY ';'
             INTO F-ORDER-NO
                  F-DATE
                  F-CLIENT-NO
                  F-CLIENT-NAME
                  F-EMP-NO
                  F-EMP-NAME
                  F-PROD-NO
                  F-PROD-DESC
                  F-UNIT-PRICE-A
                  F-QTY-A
           END-UNSTRING
           MOVE FUNCTION NUMVAL-C(F-UNIT-PRICE-A) TO F-UNIT-PRICE
           MOVE FUNCTION NUMVAL-C(F-QTY-A)        TO F-QTY
           COMPUTE F-LINE-TOTAL = F-UNIT-PRICE * F-QTY
           ADD F-LINE-TOTAL TO WS-SUBTOTAL.

      *****************************************************************
      * START-NEW-INVOICE : imprime l'entête d'une nouvelle facture   *
      *****************************************************************
       START-NEW-INVOICE.
           MOVE F-ORDER-NO     TO CUR-ORDER-NO
           MOVE F-DATE         TO CUR-ORDER-DATE
           MOVE F-CLIENT-NAME  TO CUR-CLIENT
           MOVE F-EMP-NAME     TO CUR-EMP
           MOVE 0 TO WS-SUBTOTAL WS-TAX WS-COMM WS-TOTAL

      * Date en toutes lettres
           CALL 'DATETXT' USING CUR-ORDER-DATE WS-DATE-TEXT

      * En-tête facture
           MOVE ALL ' ' TO FACTURE-REC
           STRING 'COMPANY' INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'New York, ' WS-DATE-TEXT
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'O_NO: ' CUR-ORDER-NO '   O_DATE: ' CUR-ORDER-DATE
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'Your contact within the department : ' CUR-EMP
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

      * Ligne colonnes
           MOVE SPACES TO FACTURE-REC
           STRING 'P_NO  DESCRIPTION                      QTY   PRICE   LINE TOTAL'
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC.

      *****************************************************************
      * PRINT-LINE : imprime une ligne produit                        *
      *****************************************************************
       PRINT-LINE.
           MOVE SPACES TO FACTURE-REC
           STRING
             F-PROD-NO '  '
             F-PROD-DESC '   '
             F-QTY       '   '
             F-UNIT-PRICE '   '
             F-LINE-TOTAL
             INTO FACTURE-REC
           END-STRING
           WRITE FACTURE-REC.

      *****************************************************************
      * PRINT-TOTALS : imprime les totaux d'une facture               *
      *****************************************************************
       PRINT-TOTALS.
           COMPUTE WS-TAX  = WS-SUBTOTAL * WS-TAX-RATE  / 100
           COMPUTE WS-COMM = WS-SUBTOTAL * WS-COMM-RATE / 100
           COMPUTE WS-TOTAL = WS-SUBTOTAL + WS-TAX + WS-COMM

           MOVE SPACES TO FACTURE-REC
           STRING '-------------------------------------------------------------'
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'SUB TOTAL:' WS-SUBTOTAL
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'SALES TAX (' WS-TAX-RATE '%): ' WS-TAX
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'COMMISSION (9,9%): ' WS-COMM
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC

           MOVE SPACES TO FACTURE-REC
           STRING 'TOTAL: ' WS-TOTAL
             INTO FACTURE-REC END-STRING
           WRITE FACTURE-REC.