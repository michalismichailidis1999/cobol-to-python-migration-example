      *----------------------------------------------------------------*
      * PROGRAM: PAYPRC001                                             *
      * WRITTEN: 14/03/1987  J.KOWALSKI                                *
      * MODIFIED: 22/09/1994  D.VANHOOF  -- ADDED EC HANDLING          *
      * MODIFIED: 03/01/1999  UNKNOWN    -- Y2K FIX (PARTIAL?)         *
      * MODIFIED: 17/06/2003  M.LINDQVIST -- SWIFT CODES               *
      *----------------------------------------------------------------*
      * PROCESS DAILY PAYMENT TRANSACTIONS FROM PAYIN FILE             *
      * OUTPUT TO PAYOUT AND ERRFILE                                   *
      * *** DO NOT MODIFY WITHOUT APPROVAL FROM RISK COMMITTEE ***     *
      *----------------------------------------------------------------*
           IDENTIFICATION DIVISION.
           PROGRAM-ID. PAYPRC001.
           ENVIRONMENT DIVISION.
           INPUT-OUTPUT SECTION.
           FILE-CONTROL.
               SELECT PAYIN-FILE ASSIGN TO PAYINDD
                   ORGANIZATION IS SEQUENTIAL
                   ACCESS MODE IS SEQUENTIAL
                   FILE STATUS IS WS-PAYIN-STATUS.
               SELECT PAYOUT-FILE ASSIGN TO PAYOUTDD
                   ORGANIZATION IS SEQUENTIAL
                   ACCESS MODE IS SEQUENTIAL
                   FILE STATUS IS WS-PAYOUT-STATUS.
               SELECT ERR-FILE ASSIGN TO ERRDD
                   ORGANIZATION IS SEQUENTIAL
                   ACCESS MODE IS SEQUENTIAL
                   FILE STATUS IS WS-ERR-STATUS.
               SELECT ACCT-FILE ASSIGN TO ACCTDD
                   ORGANIZATION IS INDEXED
                   ACCESS MODE IS RANDOM
                   RECORD KEY IS ACCT-ID
                   FILE STATUS IS WS-ACCT-STATUS.
           DATA DIVISION.
           FILE SECTION.
           FD PAYIN-FILE
               RECORDING MODE IS F
               BLOCK CONTAINS 0 RECORDS
               RECORD CONTAINS 150 CHARACTERS.
           01 PAYIN-REC.
               05 PR-TRANS-ID        PIC X(12).
               05 PR-ACCT-FROM       PIC X(10).
               05 PR-ACCT-TO         PIC X(10).
               05 PR-AMOUNT          PIC 9(11)V99.
               05 PR-CURRENCY        PIC X(3).
               05 PR-TRANS-TYPE      PIC X(2).
               05 PR-TRANS-DATE      PIC X(8).
               05 PR-SWIFT-CODE      PIC X(11).
               05 PR-REF-NUM         PIC X(16).
               05 PR-PRIORITY        PIC 9(1).
               05 FILLER             PIC X(65).
           FD PAYOUT-FILE
               RECORDING MODE IS F
               BLOCK CONTAINS 0 RECORDS
               RECORD CONTAINS 200 CHARACTERS.
           01 PAYOUT-REC             PIC X(200).
           FD ERR-FILE
               RECORDING MODE IS F
               BLOCK CONTAINS 0 RECORDS
               RECORD CONTAINS 200 CHARACTERS.
           01 ERR-REC                PIC X(200).
           FD ACCT-FILE
               RECORD CONTAINS 80 CHARACTERS.
           01 ACCT-REC.
               05 ACCT-ID            PIC X(10).
               05 ACCT-BALANCE       PIC S9(13)V99 COMP-3.
               05 ACCT-STATUS        PIC X(2).
               05 ACCT-TYPE          PIC 9(2).
               05 ACCT-CURRENCY      PIC X(3).
               05 ACCT-LIMIT         PIC S9(13)V99 COMP-3.
               05 ACCT-COUNTRY       PIC X(2).
               05 FILLER             PIC X(28).
           WORKING-STORAGE SECTION.
      *    ----------------------------------------------------------------*
      *     FILE STATUS FIELDS                                              *
      *    ----------------------------------------------------------------*
           01 WS-PAYIN-STATUS        PIC X(2) VALUE SPACES.
           01 WS-PAYOUT-STATUS       PIC X(2) VALUE SPACES.
           01 WS-ERR-STATUS          PIC X(2) VALUE SPACES.
           01 WS-ACCT-STATUS         PIC X(2) VALUE SPACES.
      *    ----------------------------------------------------------------*
      *     FLAGS AND SWITCHES                                              *
      *    ----------------------------------------------------------------*
           01 WS-EOF                 PIC X VALUE 'N'.
           01 WS-VALID               PIC X VALUE 'Y'.
           01 WS-ERR-FLAG            PIC X VALUE 'N'.
           01 WS-SKIP                PIC X VALUE 'N'.
      *    ----------------------------------------------------------------*
      *     COUNTERS                                                        *
      *    ----------------------------------------------------------------*
           01 WS-CTR-READ            PIC 9(7) VALUE ZEROS.
           01 WS-CTR-OK              PIC 9(7) VALUE ZEROS.
           01 WS-CTR-ERR             PIC 9(7) VALUE ZEROS.
           01 WS-CTR-SKIP            PIC 9(7) VALUE ZEROS.
           01 WS-TOTAL-AMT           PIC S9(15)V99 COMP-3 VALUE ZEROS.
      *    ----------------------------------------------------------------*
      *     WORK FIELDS -- TEMP VARS ADDED OVER THE YEARS                  *
      *    ----------------------------------------------------------------*
           01 WS-TEMP1               PIC X(10) VALUE SPACES.
           01 WS-TEMP2               PIC X(10) VALUE SPACES.
           01 WS-TEMP3               PIC 9(13)V99 VALUE ZEROS.
           01 WS-TEMP4               PIC 9(13)V99 VALUE ZEROS.
           01 WS-TEMP5               PIC X(4)  VALUE SPACES.
           01 WS-AMOUNT-WRK          PIC S9(13)V99 COMP-3 VALUE ZEROS.
           01 WS-FX-RATE             PIC 9(5)V9(6) VALUE ZEROS.
           01 WS-FX-AMT              PIC S9(13)V99 COMP-3 VALUE ZEROS.
           01 WS-ERR-CODE            PIC X(4)  VALUE SPACES.
           01 WS-ERR-MSG             PIC X(80) VALUE SPACES.
           01 WS-DATE-WRK            PIC X(8)  VALUE SPACES.
           01 WS-TODAY               PIC X(8)  VALUE SPACES.
           01 WS-PROC-DATE           PIC X(8)  VALUE SPACES.
      *    ----------------------------------------------------------------*
      *     PRIORITY THRESHOLDS -- DO NOT CHANGE WITHOUT RISK SIGN-OFF     *
      *    ----------------------------------------------------------------*
           01 WS-HIGH-VAL            PIC 9(11)V99 VALUE 50000000.00.
           01 WS-MED-VAL             PIC 9(11)V99 VALUE 10000000.00.
           01 WS-LOW-VAL             PIC 9(11)V99 VALUE 100.00.
      *    ----------------------------------------------------------------*
      *     OUTPUT RECORD LAYOUTS                                           *
      *    ----------------------------------------------------------------*
           01 WS-OUT-REC.
               05 OR-TRANS-ID        PIC X(12).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-ACCT-FROM       PIC X(10).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-ACCT-TO         PIC X(10).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-AMOUNT          PIC Z(11).99.
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-CURRENCY        PIC X(3).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-STATUS          PIC X(4).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-PROC-DATE       PIC X(8).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-FX-AMT          PIC Z(11).99.
               05 FILLER             PIC X(1) VALUE SPACES.
               05 OR-ERR-CODE        PIC X(4).
               05 FILLER             PIC X(120) VALUE SPACES.
           01 WS-ERR-REC.
               05 ER-TRANS-ID        PIC X(12).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 ER-ACCT-FROM       PIC X(10).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 ER-ERR-CODE        PIC X(4).
               05 FILLER             PIC X(1) VALUE SPACES.
               05 ER-ERR-MSG         PIC X(80).
               05 FILLER             PIC X(91) VALUE SPACES.
      *    ----------------------------------------------------------------*
      *     FX RATE TABLE -- HARDCODED 2003 -- NEEDS REPLACING SOMEDAY     *
      *     CURRENCIES: EUR USD GBP CHF SEK DKK NOK PLN                    *
      *    ----------------------------------------------------------------*
           01 WS-FX-TABLE.
               05 WS-FX-EUR          PIC 9(5)V9(6) VALUE 1.000000.
               05 WS-FX-USD          PIC 9(5)V9(6) VALUE 0.921300.
               05 WS-FX-GBP          PIC 9(5)V9(6) VALUE 1.153400.
               05 WS-FX-CHF          PIC 9(5)V9(6) VALUE 1.042000.
               05 WS-FX-SEK          PIC 9(5)V9(6) VALUE 0.086500.
               05 WS-FX-DKK          PIC 9(5)V9(6) VALUE 0.134200.
               05 WS-FX-NOK          PIC 9(5)V9(6) VALUE 0.088100.
               05 WS-FX-PLN          PIC 9(5)V9(6) VALUE 0.221500.
      *    ----------------------------------------------------------------*
      *     VALID TRANSACTION TYPES                                         *
      *     CR=CREDIT DT=DEBIT TF=TRANSFER IN=INTERNAL RP=REPAYMENT        *
      *     NB: XB WAS REMOVED 2001 BUT RECORDS STILL ARRIVE -- SKIP THEM  *
      *    ----------------------------------------------------------------*
           01 WS-TRANS-TYPES.
               05 WS-TT-1            PIC X(2) VALUE 'CR'.
               05 WS-TT-2            PIC X(2) VALUE 'DT'.
               05 WS-TT-3            PIC X(2) VALUE 'TF'.
               05 WS-TT-4            PIC X(2) VALUE 'IN'.
               05 WS-TT-5            PIC X(2) VALUE 'RP'.
      *    ----------------------------------------------------------------*
      *     EC COUNTRIES ADDED 1994 -- USED FOR LIMIT OVERRIDE             *
      *    ----------------------------------------------------------------*
           01 WS-EC-TABLE.
               05 WS-EC-1            PIC X(2) VALUE 'DE'.
               05 WS-EC-2            PIC X(2) VALUE 'FR'.
               05 WS-EC-3            PIC X(2) VALUE 'NL'.
               05 WS-EC-4            PIC X(2) VALUE 'BE'.
               05 WS-EC-5            PIC X(2) VALUE 'IT'.
               05 WS-EC-6            PIC X(2) VALUE 'ES'.
               05 WS-EC-7            PIC X(2) VALUE 'PT'.
               05 WS-EC-8            PIC X(2) VALUE 'GR'.
               05 WS-EC-9            PIC X(2) VALUE 'AT'.
               05 WS-EC-10           PIC X(2) VALUE 'FI'.
               05 WS-EC-11           PIC X(2) VALUE 'SE'.
               05 WS-EC-12           PIC X(2) VALUE 'DK'.
           PROCEDURE DIVISION.
      *    ----------------------------------------------------------------*
           0000-MAIN.
               PERFORM 1000-INIT
               PERFORM 2000-PROCESS
                   UNTIL WS-EOF = 'Y'
               PERFORM 9000-WRAP-UP
               STOP RUN.
      *    ----------------------------------------------------------------*
           1000-INIT.
               OPEN INPUT  PAYIN-FILE
               OPEN OUTPUT PAYOUT-FILE
               OPEN OUTPUT ERR-FILE
               OPEN I-O    ACCT-FILE
               IF WS-PAYIN-STATUS NOT = '00'
                   DISPLAY 'PAYIN OPEN FAILED ' WS-PAYIN-STATUS
                   MOVE 16 TO RETURN-CODE
                   STOP RUN
               END-IF
               MOVE FUNCTION CURRENT-DATE(1:8) TO WS-TODAY
               MOVE WS-TODAY TO WS-PROC-DATE
               PERFORM 1100-READ-PAYIN.
      *    ----------------------------------------------------------------*
           1100-READ-PAYIN.
               READ PAYIN-FILE INTO PAYIN-REC
                   AT END MOVE 'Y' TO WS-EOF
               END-READ
               IF WS-PAYIN-STATUS NOT = '00'
                  AND WS-PAYIN-STATUS NOT = '10'
                   DISPLAY 'READ ERROR ' WS-PAYIN-STATUS
                   MOVE 12 TO RETURN-CODE
                   STOP RUN
               END-IF
               ADD 1 TO WS-CTR-READ.
      *    ----------------------------------------------------------------*
           2000-PROCESS.
               MOVE 'N' TO WS-VALID
               MOVE 'N' TO WS-ERR-FLAG
               MOVE 'N' TO WS-SKIP
               MOVE SPACES TO WS-ERR-CODE
               MOVE SPACES TO WS-ERR-MSG
      *        CHECK FOR DEAD TRANSACTION TYPE FIRST
               IF PR-TRANS-TYPE = 'XB'
                   MOVE 'Y' TO WS-SKIP
                   ADD 1 TO WS-CTR-SKIP
                   GO TO 2000-EXIT
               END-IF
               PERFORM 2100-VALIDATE-TRANS
               IF WS-ERR-FLAG = 'Y'
                   PERFORM 8000-WRITE-ERR
                   ADD 1 TO WS-CTR-ERR
                   GO TO 2000-EXIT
               END-IF
               PERFORM 2200-CHECK-ACCT-FROM
               IF WS-ERR-FLAG = 'Y'
                   PERFORM 8000-WRITE-ERR
                   ADD 1 TO WS-CTR-ERR
                   GO TO 2000-EXIT
               END-IF
               PERFORM 2300-APPLY-FX
               PERFORM 2400-CHECK-LIMITS
               IF WS-ERR-FLAG = 'Y'
                   PERFORM 8000-WRITE-ERR
                   ADD 1 TO WS-CTR-ERR
                   GO TO 2000-EXIT
               END-IF
               PERFORM 2500-UPDATE-ACCT
               PERFORM 8100-WRITE-OUT
               ADD 1 TO WS-CTR-OK
               ADD WS-AMOUNT-WRK TO WS-TOTAL-AMT
           2000-EXIT.
               PERFORM 1100-READ-PAYIN.
      *    ----------------------------------------------------------------*
           2100-VALIDATE-TRANS.
      *        TRANS ID MUST NOT BE BLANK
               IF PR-TRANS-ID = SPACES
                   MOVE 'E001' TO WS-ERR-CODE
                   MOVE 'TRANSACTION ID IS BLANK' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2100-EXIT
               END-IF
      *        AMOUNT MUST BE POSITIVE AND ABOVE MINIMUM
               IF PR-AMOUNT <= WS-LOW-VAL
                   MOVE 'E002' TO WS-ERR-CODE
                   MOVE 'AMOUNT BELOW MINIMUM THRESHOLD' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2100-EXIT
               END-IF
      *        VALIDATE TRANSACTION TYPE
               IF PR-TRANS-TYPE NOT = WS-TT-1
               AND PR-TRANS-TYPE NOT = WS-TT-2
               AND PR-TRANS-TYPE NOT = WS-TT-3
               AND PR-TRANS-TYPE NOT = WS-TT-4
               AND PR-TRANS-TYPE NOT = WS-TT-5
                   MOVE 'E003' TO WS-ERR-CODE
                   MOVE 'INVALID TRANSACTION TYPE' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2100-EXIT
               END-IF
      *        VALIDATE CURRENCY -- ONLY KNOWN CURRENCIES ACCEPTED
               IF PR-CURRENCY NOT = 'EUR'
               AND PR-CURRENCY NOT = 'USD'
               AND PR-CURRENCY NOT = 'GBP'
               AND PR-CURRENCY NOT = 'CHF'
               AND PR-CURRENCY NOT = 'SEK'
               AND PR-CURRENCY NOT = 'DKK'
               AND PR-CURRENCY NOT = 'NOK'
               AND PR-CURRENCY NOT = 'PLN'
                   MOVE 'E004' TO WS-ERR-CODE
                   MOVE 'UNSUPPORTED CURRENCY CODE' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2100-EXIT
               END-IF
      *        DATE CHECK -- Y2K FIX WAS APPLIED BUT ONLY PARTIALLY
      *        DATES BEFORE 19870101 ARE CONSIDERED CORRUPT
               MOVE PR-TRANS-DATE TO WS-DATE-WRK
               IF WS-DATE-WRK < '19870101'
                   MOVE 'E005' TO WS-ERR-CODE
                   MOVE 'TRANSACTION DATE OUT OF RANGE' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2100-EXIT
               END-IF
               MOVE 'Y' TO WS-VALID
           2100-EXIT.
               EXIT.
      *    ----------------------------------------------------------------*
           2200-CHECK-ACCT-FROM.
               MOVE PR-ACCT-FROM TO ACCT-ID
               READ ACCT-FILE
                   INVALID KEY
                       MOVE 'E010' TO WS-ERR-CODE
                       MOVE 'SOURCE ACCOUNT NOT FOUND' TO WS-ERR-MSG
                       MOVE 'Y' TO WS-ERR-FLAG
                       GO TO 2200-EXIT
               END-READ
      *        STATUS 02 = FROZEN 03 = CLOSED 01 = ACTIVE
      *        TYPE 7 = INTERNAL SETTLEMENT -- ALWAYS ALLOW
               IF ACCT-TYPE = 7
                   GO TO 2200-EXIT
               END-IF
               IF ACCT-STATUS = '03'
                   MOVE 'E011' TO WS-ERR-CODE
                   MOVE 'SOURCE ACCOUNT IS CLOSED' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2200-EXIT
               END-IF
               IF ACCT-STATUS = '02'
                   MOVE 'E012' TO WS-ERR-CODE
                   MOVE 'SOURCE ACCOUNT IS FROZEN' TO WS-ERR-MSG
                   MOVE 'Y' TO WS-ERR-FLAG
                   GO TO 2200-EXIT
               END-IF
           2200-EXIT.
               EXIT.
      *    ----------------------------------------------------------------*
           2300-APPLY-FX.
      *        CONVERT INCOMING AMOUNT TO EUR BASE FOR LIMIT CHECKING
      *        FX RATES ARE HARDCODED -- SEE TABLE ABOVE
      *        TODO: REPLACE WITH LIVE FEED SOMEDAY (D.VANHOOF 1994)
               MOVE PR-AMOUNT TO WS-AMOUNT-WRK
               IF PR-CURRENCY = 'EUR'
                   MOVE 1.000000 TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'USD'
                   MOVE WS-FX-USD TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'GBP'
                   MOVE WS-FX-GBP TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'CHF'
                   MOVE WS-FX-CHF TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'SEK'
                   MOVE WS-FX-SEK TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'DKK'
                   MOVE WS-FX-DKK TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'NOK'
                   MOVE WS-FX-NOK TO WS-FX-RATE
               END-IF
               IF PR-CURRENCY = 'PLN'
                   MOVE WS-FX-PLN TO WS-FX-RATE
               END-IF
               COMPUTE WS-FX-AMT ROUNDED =
                   WS-AMOUNT-WRK * WS-FX-RATE.
      *    ----------------------------------------------------------------*
           2400-CHECK-LIMITS.
      *        PRIORITY 1 = HIGH  2 = MEDIUM  3 = LOW  9 = OVERRIDE
      *        EC COUNTRIES GET 20% LIMIT UPLIFT (ADDED 1994)
      *        INTERNAL ACCOUNTS (TYPE 7) HAVE NO LIMIT
               IF ACCT-TYPE = 7
                   GO TO 2400-EXIT
               END-IF
               IF PR-PRIORITY = 9
                   GO TO 2400-EXIT
               END-IF
      *        CHECK IF EC COUNTRY FOR UPLIFT
               MOVE 'N' TO WS-TEMP5
               IF ACCT-COUNTRY = WS-EC-1 OR WS-EC-2 OR WS-EC-3
               OR ACCT-COUNTRY = WS-EC-4 OR WS-EC-5 OR WS-EC-6
               OR ACCT-COUNTRY = WS-EC-7 OR WS-EC-8 OR WS-EC-9
               OR ACCT-COUNTRY = WS-EC-10 OR WS-EC-11 OR WS-EC-12
                   MOVE 'ECOK' TO WS-TEMP5
               END-IF
      *        HIGH VALUE TRANSACTION CHECK
               IF WS-FX-AMT > WS-HIGH-VAL
                   IF WS-TEMP5 = 'ECOK'
                       COMPUTE WS-TEMP3 = WS-HIGH-VAL * 1.2
                       IF WS-FX-AMT > WS-TEMP3
                           MOVE 'E020' TO WS-ERR-CODE
                           MOVE 'AMOUNT EXCEEDS HIGH VALUE LIMIT' 
                               TO WS-ERR-MSG
                           MOVE 'Y' TO WS-ERR-FLAG
                           GO TO 2400-EXIT
                       END-IF
                   ELSE
                       MOVE 'E020' TO WS-ERR-CODE
                       MOVE 'AMOUNT EXCEEDS HIGH VALUE LIMIT' 
                           TO WS-ERR-MSG
                       MOVE 'Y' TO WS-ERR-FLAG
                       GO TO 2400-EXIT
                   END-IF
               END-IF
      *        CHECK ACCOUNT BALANCE FOR DEBIT TRANSACTIONS
               IF PR-TRANS-TYPE = 'DT' OR 'TF'
                   COMPUTE WS-TEMP4 =
                       ACCT-BALANCE - WS-AMOUNT-WRK
                   IF WS-TEMP4 < ACCT-LIMIT
                       IF ACCT-LIMIT < 0
                           MOVE 'E021' TO WS-ERR-CODE
                           MOVE 'INSUFFICIENT FUNDS' TO WS-ERR-MSG
                           MOVE 'Y' TO WS-ERR-FLAG
                           GO TO 2400-EXIT
                       END-IF
                   END-IF
               END-IF
           2400-EXIT.
               EXIT.
      *    ----------------------------------------------------------------*
           2500-UPDATE-ACCT.
      *        UPDATE SOURCE ACCOUNT BALANCE
      *        CR ADDS TO BALANCE  DT/TF SUBTRACTS  IN/RP ADDS
               IF PR-TRANS-TYPE = 'CR'
               OR PR-TRANS-TYPE = 'IN'
               OR PR-TRANS-TYPE = 'RP'
                   ADD WS-AMOUNT-WRK TO ACCT-BALANCE
               END-IF
               IF PR-TRANS-TYPE = 'DT'
               OR PR-TRANS-TYPE = 'TF'
                   SUBTRACT WS-AMOUNT-WRK FROM ACCT-BALANCE
               END-IF
               REWRITE ACCT-REC
               IF WS-ACCT-STATUS NOT = '00'
                   DISPLAY 'ACCT REWRITE FAILED ' ACCT-ID
                       ' STATUS ' WS-ACCT-STATUS
               END-IF.
      *    ----------------------------------------------------------------*
           8000-WRITE-ERR.
               MOVE SPACES TO WS-ERR-REC
               MOVE PR-TRANS-ID  TO ER-TRANS-ID
               MOVE PR-ACCT-FROM TO ER-ACCT-FROM
               MOVE WS-ERR-CODE  TO ER-ERR-CODE
               MOVE WS-ERR-MSG   TO ER-ERR-MSG
               WRITE ERR-REC FROM WS-ERR-REC
               IF WS-ERR-STATUS NOT = '00'
                   DISPLAY 'ERR FILE WRITE FAILED ' WS-ERR-STATUS
               END-IF.
      *    ----------------------------------------------------------------*
           8100-WRITE-OUT.
               MOVE SPACES       TO WS-OUT-REC
               MOVE PR-TRANS-ID  TO OR-TRANS-ID
               MOVE PR-ACCT-FROM TO OR-ACCT-FROM
               MOVE PR-ACCT-TO   TO OR-ACCT-TO
               MOVE WS-AMOUNT-WRK TO OR-AMOUNT
               MOVE PR-CURRENCY  TO OR-CURRENCY
               MOVE 'PROC'       TO OR-STATUS
               MOVE WS-PROC-DATE TO OR-PROC-DATE
               MOVE WS-FX-AMT    TO OR-FX-AMT
               MOVE WS-ERR-CODE  TO OR-ERR-CODE
               WRITE PAYOUT-REC FROM WS-OUT-REC
               IF WS-PAYOUT-STATUS NOT = '00'
                   DISPLAY 'OUT FILE WRITE FAILED ' WS-PAYOUT-STATUS
               END-IF.
      *    ----------------------------------------------------------------*
           9000-WRAP-UP.
               DISPLAY '*** PAYPRC001 PROCESSING COMPLETE ***'
               DISPLAY 'RECORDS READ    : ' WS-CTR-READ
               DISPLAY 'RECORDS OK      : ' WS-CTR-OK
               DISPLAY 'RECORDS ERROR   : ' WS-CTR-ERR
               DISPLAY 'RECORDS SKIPPED : ' WS-CTR-SKIP
               DISPLAY 'TOTAL AMOUNT    : ' WS-TOTAL-AMT
               CLOSE PAYIN-FILE
               CLOSE PAYOUT-FILE
               CLOSE ERR-FILE
               CLOSE ACCT-FILE
               IF WS-CTR-ERR > 0
                   MOVE 4 TO RETURN-CODE
               END-IF.