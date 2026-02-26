       IDENTIFICATION DIVISION.
       PROGRAM-ID. TAX1040.
      *> ============================================================
      *> IRS Form 1040 Tax Calculator — Tax Year 2025
      *> Translated from Python (b-k/py1040) to GnuCOBOL
      *> Covers: Form 1040, Schedules 1-3, EITC, CTC, Qualified
      *>         Dividends Worksheet, Student Loan Worksheet
      *> License: GPL-2.0 (derivative of py1040)
      *> ============================================================

       DATA DIVISION.
       WORKING-STORAGE SECTION.

      *> ---- Interview / Filing Status ----
       01 WS-FILING-STATUS     PIC 9 VALUE 0.
          88 WS-SINGLE         VALUE 1.
          88 WS-MFJ            VALUE 2.
          88 WS-MFS            VALUE 3.
          88 WS-HOH            VALUE 4.
       01 WS-OVER-65           PIC 9 VALUE 0.
       01 WS-SPOUSE-OVER-65    PIC 9 VALUE 0.
       01 WS-OVER-65-COUNT     PIC 9 VALUE 0.
       01 WS-KIDS              PIC 99 VALUE 0.
       01 WS-DEPENDENTS        PIC 99 VALUE 0.
       01 WS-HAS-SLOANS        PIC 9 VALUE 0.
       01 WS-HAS-CAP-GAINS     PIC 9 VALUE 0.
       01 WS-INPUT-BUF         PIC X(20).
       01 WS-INPUT-NUM         PIC S9(9)V99 VALUE 0.

      *> ---- Tax Bracket Cutoffs (4 statuses x 8 cutoffs) ----
       01 WS-BRACKET-DATA.
          05 WS-BD-SINGLE.
             10 FILLER PIC 9(7) VALUE 0000000.
             10 FILLER PIC 9(7) VALUE 0011925.
             10 FILLER PIC 9(7) VALUE 0048475.
             10 FILLER PIC 9(7) VALUE 0103350.
             10 FILLER PIC 9(7) VALUE 0197300.
             10 FILLER PIC 9(7) VALUE 0250525.
             10 FILLER PIC 9(7) VALUE 0626350.
             10 FILLER PIC 9(7) VALUE 9999999.
          05 WS-BD-MFJ.
             10 FILLER PIC 9(7) VALUE 0000000.
             10 FILLER PIC 9(7) VALUE 0023850.
             10 FILLER PIC 9(7) VALUE 0096950.
             10 FILLER PIC 9(7) VALUE 0206700.
             10 FILLER PIC 9(7) VALUE 0394600.
             10 FILLER PIC 9(7) VALUE 0501050.
             10 FILLER PIC 9(7) VALUE 0751600.
             10 FILLER PIC 9(7) VALUE 9999999.
          05 WS-BD-MFS.
             10 FILLER PIC 9(7) VALUE 0000000.
             10 FILLER PIC 9(7) VALUE 0011925.
             10 FILLER PIC 9(7) VALUE 0048475.
             10 FILLER PIC 9(7) VALUE 0103350.
             10 FILLER PIC 9(7) VALUE 0197300.
             10 FILLER PIC 9(7) VALUE 0250525.
             10 FILLER PIC 9(7) VALUE 0375800.
             10 FILLER PIC 9(7) VALUE 9999999.
          05 WS-BD-HOH.
             10 FILLER PIC 9(7) VALUE 0000000.
             10 FILLER PIC 9(7) VALUE 0017000.
             10 FILLER PIC 9(7) VALUE 0064850.
             10 FILLER PIC 9(7) VALUE 0103350.
             10 FILLER PIC 9(7) VALUE 0197300.
             10 FILLER PIC 9(7) VALUE 0250500.
             10 FILLER PIC 9(7) VALUE 0626350.
             10 FILLER PIC 9(7) VALUE 9999999.
       01 WS-BRACKET-TBL REDEFINES WS-BRACKET-DATA.
          05 WS-BT-STATUS OCCURS 4.
             10 WS-BT-CUT PIC 9(7) OCCURS 8.

       01 WS-RATE-DATA.
          05 FILLER PIC 9V99 VALUE 0.10.
          05 FILLER PIC 9V99 VALUE 0.12.
          05 FILLER PIC 9V99 VALUE 0.22.
          05 FILLER PIC 9V99 VALUE 0.24.
          05 FILLER PIC 9V99 VALUE 0.32.
          05 FILLER PIC 9V99 VALUE 0.35.
          05 FILLER PIC 9V99 VALUE 0.37.
       01 WS-RATE-TBL REDEFINES WS-RATE-DATA.
          05 WS-RATE PIC 9V99 OCCURS 7.

      *> ---- EITC Table (4 rows x 6 cols) ----
       01 WS-EITC-DATA.
          05 FILLER PIC 9(6) VALUE 008490.
          05 FILLER PIC 9(6) VALUE 000649.
          05 FILLER PIC 9(6) VALUE 010620.
          05 FILLER PIC 9(6) VALUE 019104.
          05 FILLER PIC 9(6) VALUE 017730.
          05 FILLER PIC 9(6) VALUE 026214.
          05 FILLER PIC 9(6) VALUE 012730.
          05 FILLER PIC 9(6) VALUE 004328.
          05 FILLER PIC 9(6) VALUE 023350.
          05 FILLER PIC 9(6) VALUE 050434.
          05 FILLER PIC 9(6) VALUE 030470.
          05 FILLER PIC 9(6) VALUE 057554.
          05 FILLER PIC 9(6) VALUE 017880.
          05 FILLER PIC 9(6) VALUE 007152.
          05 FILLER PIC 9(6) VALUE 023350.
          05 FILLER PIC 9(6) VALUE 057310.
          05 FILLER PIC 9(6) VALUE 030470.
          05 FILLER PIC 9(6) VALUE 064430.
          05 FILLER PIC 9(6) VALUE 017880.
          05 FILLER PIC 9(6) VALUE 008046.
          05 FILLER PIC 9(6) VALUE 023350.
          05 FILLER PIC 9(6) VALUE 061555.
          05 FILLER PIC 9(6) VALUE 030470.
          05 FILLER PIC 9(6) VALUE 068675.
       01 WS-EITC-TBL REDEFINES WS-EITC-DATA.
          05 WS-EITC-ROW OCCURS 4.
             10 WS-EITC-COL PIC 9(6) OCCURS 6.

      *> ---- Form 1040 Fields ----
       01 WS-F1040.
          05 WS-WAGES          PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-INTEREST       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QUAL-DIVS      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-DIVIDENDS      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-IRAS           PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-PENSIONS       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-SS-BENEFITS    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CAP-GAINS      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-MAGI           PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TOTAL-INCOME   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-AGI            PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-STD-DED        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-DEDUCTIONS     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QBI            PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TAXABLE-INC    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-BASE-TAX       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TAX-PLUS-S2    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CREDITS        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TAX-MINUS-CR   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-POSTCR-TAXES   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TOTAL-TAX      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-FED-WITHHELD   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-EITC-AMT       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-ACTC-AMT       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-OTHER-CR       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TOTAL-PAY      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-REFUND         PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-TAX-OWED       PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Schedule 1 ----
       01 WS-SCH1.
          05 WS-S1-STATE-REF   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-ALIMONY     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-SALE-BIZ    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-FARM        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-UNEMPLOY    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-OTHER-IN    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-MAGI-SUB    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-HSA-DED     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-IRA-DED     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-SLOAN-DED   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-OTHER-ADJ   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-SUB-WO-SL   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S1-SUBTRACTNS  PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Schedule 2 ----
       01 WS-SCH2.
          05 WS-S2-OTHER-TAX   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S2-TOTAL       PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Schedule 3 ----
       01 WS-SCH3.
          05 WS-S3-FTC         PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-DEP-CARE    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-RETIRE      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-ELDERLY     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-ALT-MOTOR   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-PLUGIN-MV   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-S3-NONREF-TOT  PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Student Loan Worksheet ----
       01 WS-SLOAN.
          05 WS-SL-INTEREST    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-SL-MAXED       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-SL-PHASE-PCT   PIC S9(9)V9(6) COMP-3 VALUE 0.
          05 WS-SL-PHASED-OUT  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-SL-CREDIT      PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- CTC Schedule 8812 Part I ----
       01 WS-CTC-I.
          05 WS-CTC-PER-CHILD  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-SUBTRACT   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-REMAINING  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-TAX-MIN-CR PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-NONREF     PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- CTC Schedule 8812 Part IIA ----
       01 WS-CTC-IIA.
          05 WS-CTC-UNUSED     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-17KIDS     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-LTD-UNUSED PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-SCALED-INC PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-SS-MED     PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-CTC-REFUNDABLE PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Qualified Dividends Worksheet ----
       01 WS-QDW.
          05 WS-QDW-QD-GAINS   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-INC-M-GAIN PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-LIMIT      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-LTD-INC    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-ALT-LTD    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-UNTAXED    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-MIN-DED    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-RELIMITED  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-INC-M-15   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-NONGN-TAX  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-TOTAL-TAX  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-QDW-20PCT-LIM  PIC S9(9)V99 COMP-3 VALUE 0.

      *> ---- Work / Temp Variables ----
       01 WS-WORK.
          05 WS-W-INCOME       PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-TAX-ACCUM    PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-BRACKET-AMT  PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-TAX-RESULT   PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-ROUNDED      PIC S9(7) COMP-3 VALUE 0.
          05 WS-W-REMAINDER    PIC S9(3) COMP-3 VALUE 0.
          05 WS-W-TEMP1        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-TEMP2        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-TEMP3        PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-CTC-DED      PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-DIFF         PIC S9(9)V99 COMP-3 VALUE 0.
          05 WS-W-CEIL-TEMP    PIC S9(9) COMP-3 VALUE 0.
          05 WS-W-CEIL-FRAC    PIC S9(9)V99 COMP-3 VALUE 0.
       01 WS-IDX               PIC 99 VALUE 0.
       01 WS-EITC-ROW-IDX      PIC 9 VALUE 0.
       01 WS-EITC-PO-START     PIC 9 VALUE 0.
       01 WS-EITC-PO-END       PIC 9 VALUE 0.

      *> ---- Display Formatting ----
       01 WS-DISP-AMT          PIC -(9)9.99.
       01 WS-DISP-LINE.
          05 WS-DL-NUM         PIC Z(3)9.
          05 FILLER            PIC X(3) VALUE " | ".
          05 WS-DL-TEXT        PIC X(50).
          05 FILLER            PIC X(3) VALUE " | ".
          05 WS-DL-AMT         PIC -(9)9.99.

       PROCEDURE DIVISION.
       0000-MAIN.
           PERFORM 0100-INTERVIEW
           PERFORM 0200-COLLECT-INCOME
           PERFORM 0210-COLLECT-SCH1
           PERFORM 0220-COLLECT-SCH3
           PERFORM 0230-COLLECT-CTC
           PERFORM 0300-SCHEDULE-1-CALC
           IF WS-HAS-SLOANS = 1
               PERFORM 0310-STUDENT-LOAN-WS
           END-IF
           PERFORM 0400-COMPUTE-AGI
           PERFORM 0500-STD-DEDUCTION-CALC
           PERFORM 0510-COMPUTE-DEDUCTIONS
           PERFORM 0600-QUAL-DIV-WS
           PERFORM 0620-TAX-CALC
           PERFORM 0630-BASE-TAX
           PERFORM 0700-SCHEDULE-2
           PERFORM 0800-SCHEDULE-3
           IF WS-KIDS > 0
               PERFORM 0900-CTC-PART-I
           END-IF
           PERFORM 1000-CREDITS-TAX
           PERFORM 1100-COLLECT-PAYMENTS
           PERFORM 1200-EITC-CALC
           IF WS-KIDS > 0
               PERFORM 1300-CTC-PART-IIA
           END-IF
           PERFORM 1400-FINAL-CALC
           PERFORM 9000-DISPLAY-RESULTS
           STOP RUN
           .

      *> ============================================================
      *> 0100 — INTERVIEW: Collect filing status and situation flags
      *> ============================================================
       0100-INTERVIEW.
           DISPLAY "========================================="
           DISPLAY "  IRS Form 1040 Tax Calculator (TY2025)"
           DISPLAY "  Translated from py1040 to COBOL"
           DISPLAY "========================================="
           DISPLAY SPACES

           DISPLAY "Filing status:"
           DISPLAY "  1 = Single"
           DISPLAY "  2 = Married Filing Jointly"
           DISPLAY "  3 = Married Filing Separately"
           DISPLAY "  4 = Head of Household"
           DISPLAY "Enter (1-4): " WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF) TO
               WS-FILING-STATUS
           IF WS-FILING-STATUS < 1 OR > 4
               MOVE 1 TO WS-FILING-STATUS
           END-IF

           DISPLAY "Are you over 65? (0=No, 1=Yes): "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF) TO WS-OVER-65

           IF WS-MFJ OR WS-MFS
               DISPLAY "Is spouse over 65? (0=No, 1=Yes): "
                   WITH NO ADVANCING
               ACCEPT WS-INPUT-BUF
               MOVE FUNCTION NUMVAL(WS-INPUT-BUF)
                   TO WS-SPOUSE-OVER-65
           END-IF

           COMPUTE WS-OVER-65-COUNT =
               WS-OVER-65 + WS-SPOUSE-OVER-65

           DISPLAY "Number of dependent children under 17: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF) TO WS-KIDS

           DISPLAY "Number of other dependents (17+): "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF) TO WS-DEPENDENTS

           IF WS-SINGLE AND (WS-KIDS + WS-DEPENDENTS) > 0
               DISPLAY "Single with dependents -> Head of Household"
               SET WS-HOH TO TRUE
           END-IF

           DISPLAY "Student loans or education expenses? "
               "(0=No, 1=Yes): " WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF) TO WS-HAS-SLOANS

           DISPLAY "Long-term cap gains or qualified "
               "dividends? (0=No, 1=Yes): "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           MOVE FUNCTION NUMVAL(WS-INPUT-BUF)
               TO WS-HAS-CAP-GAINS

           DISPLAY SPACES
           .

      *> ============================================================
      *> 0200 — Collect Form 1040 income lines
      *> ============================================================
       0200-COLLECT-INCOME.
           DISPLAY "--- Form 1040: Income ---"

           DISPLAY "Line 1  - Wages (W-2): " WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-WAGES = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Line 2b - Taxable interest: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-INTEREST = FUNCTION NUMVAL(WS-INPUT-BUF)

           IF WS-HAS-CAP-GAINS = 1
               DISPLAY "Line 3a - Qualified dividends: "
                   WITH NO ADVANCING
               ACCEPT WS-INPUT-BUF
               COMPUTE WS-QUAL-DIVS =
                   FUNCTION NUMVAL(WS-INPUT-BUF)
           END-IF

           DISPLAY "Line 3b - All dividends: " WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-DIVIDENDS = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Line 4b - Taxable IRA distributions: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-IRAS = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Line 5b - Taxable pensions: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-PENSIONS = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Line 6b - Taxable Social Security: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-SS-BENEFITS =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           IF WS-HAS-CAP-GAINS = 1
               DISPLAY "Line 7  - Capital gains: "
                   WITH NO ADVANCING
               ACCEPT WS-INPUT-BUF
               COMPUTE WS-CAP-GAINS =
                   FUNCTION NUMVAL(WS-INPUT-BUF)
           END-IF

           DISPLAY "Line 13 - QBI deduction: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-QBI = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY SPACES
           .

      *> ============================================================
      *> 0210 — Collect Schedule 1 inputs
      *> ============================================================
       0210-COLLECT-SCH1.
           DISPLAY "--- Schedule 1: Additional Income ---"

           DISPLAY "Sch1 L1  - Taxable state refunds: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-STATE-REF =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L2  - Alimony received: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-ALIMONY =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L4  - Sale of business property: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-SALE-BIZ =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L6  - Farm income: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-FARM = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L7  - Unemployment: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-UNEMPLOY =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L8  - Other income: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-OTHER-IN =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "--- Schedule 1: Adjustments ---"

           DISPLAY "Sch1 L13 - HSA deduction: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-HSA-DED =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch1 L20 - IRA deduction: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-IRA-DED =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           IF WS-HAS-SLOANS = 1
               DISPLAY "Student loan interest paid: "
                   WITH NO ADVANCING
               ACCEPT WS-INPUT-BUF
               COMPUTE WS-SL-INTEREST =
                   FUNCTION NUMVAL(WS-INPUT-BUF)
           END-IF

           DISPLAY "Sch1 L25 - Other adjustments: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S1-OTHER-ADJ =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY SPACES
           .

      *> ============================================================
      *> 0220 — Collect Schedule 3 inputs
      *> ============================================================
       0220-COLLECT-SCH3.
           DISPLAY "--- Schedule 3: Credits ---"

           DISPLAY "Sch3 L1  - Foreign tax credit: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S3-FTC = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch3 L2  - Dependent care expenses: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S3-DEP-CARE =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Sch3 L4  - Retirement savings credit: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-S3-RETIRE =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY SPACES
           .

      *> ============================================================
      *> 0230 — Collect CTC inputs
      *> ============================================================
       0230-COLLECT-CTC.
           IF WS-KIDS > 0
               DISPLAY "--- CTC: Child Tax Credit ---"
               DISPLAY "SS/Medicare withheld (W-2 lines 4+6): "
                   WITH NO ADVANCING
               ACCEPT WS-INPUT-BUF
               COMPUTE WS-CTC-SS-MED =
                   FUNCTION NUMVAL(WS-INPUT-BUF)
           END-IF
           .

      *> ============================================================
      *> 0300 — Schedule 1 Calculations
      *> ============================================================
       0300-SCHEDULE-1-CALC.
           COMPUTE WS-S1-MAGI-SUB =
               WS-S1-STATE-REF + WS-S1-ALIMONY
               + WS-S1-SALE-BIZ + WS-S1-FARM
               + WS-S1-UNEMPLOY + WS-S1-OTHER-IN

           COMPUTE WS-S1-SUB-WO-SL =
               WS-S1-HSA-DED + WS-S1-IRA-DED
               + WS-S1-OTHER-ADJ

           COMPUTE WS-S1-SUBTRACTNS =
               WS-S1-SUB-WO-SL + WS-S1-SLOAN-DED
           .

      *> ============================================================
      *> 0310 — Student Loan Interest Deduction Worksheet
      *> ============================================================
       0310-STUDENT-LOAN-WS.
           COMPUTE WS-SL-MAXED =
               FUNCTION MIN(WS-SL-INTEREST, 2500)

           IF WS-MFJ
               COMPUTE WS-W-TEMP1 =
                   WS-TOTAL-INCOME
                   - WS-S1-SUB-WO-SL - 170000
               COMPUTE WS-SL-PHASE-PCT =
                   FUNCTION MIN(1,
                   FUNCTION MAX(WS-W-TEMP1, 0) / 30000)
           ELSE
               COMPUTE WS-W-TEMP1 =
                   WS-TOTAL-INCOME
                   - WS-S1-SUB-WO-SL - 85000
               COMPUTE WS-SL-PHASE-PCT =
                   FUNCTION MIN(1,
                   FUNCTION MAX(WS-W-TEMP1, 0) / 15000)
           END-IF

           COMPUTE WS-SL-PHASED-OUT =
               WS-SL-MAXED * WS-SL-PHASE-PCT / 15000

           COMPUTE WS-SL-CREDIT =
               FUNCTION MAX(WS-SL-MAXED - WS-SL-PHASED-OUT
               , 0)

           MOVE WS-SL-CREDIT TO WS-S1-SLOAN-DED

           COMPUTE WS-S1-SUBTRACTNS =
               WS-S1-SUB-WO-SL + WS-S1-SLOAN-DED
           .

      *> ============================================================
      *> 0400 — Compute MAGI, Total Income, AGI
      *> ============================================================
       0400-COMPUTE-AGI.
           COMPUTE WS-MAGI =
               WS-S1-MAGI-SUB + WS-WAGES + WS-INTEREST
               + WS-DIVIDENDS + WS-IRAS + WS-PENSIONS
               + WS-SS-BENEFITS + WS-CAP-GAINS

           COMPUTE WS-TOTAL-INCOME = WS-MAGI

           COMPUTE WS-AGI =
               FUNCTION MAX(WS-TOTAL-INCOME
                            - WS-S1-SUBTRACTNS, 0)
           .

      *> ============================================================
      *> 0500 — Standard Deduction Calculation
      *> Matches py1040 std_ded_fn() exactly
      *> ============================================================
       0500-STD-DEDUCTION-CALC.
           EVALUATE TRUE
               WHEN WS-SINGLE
                   COMPUTE WS-STD-DED =
                       15750 + 2000 * WS-OVER-65-COUNT
               WHEN WS-MFJ
                   EVALUATE WS-OVER-65-COUNT
                       WHEN 0 MOVE 31500 TO WS-STD-DED
                       WHEN 1 MOVE 33100 TO WS-STD-DED
                       WHEN 2 MOVE 34700 TO WS-STD-DED
                       WHEN 3 MOVE 36300 TO WS-STD-DED
                       WHEN OTHER MOVE 37900 TO WS-STD-DED
                   END-EVALUATE
               WHEN WS-MFS
                   EVALUATE WS-OVER-65-COUNT
                       WHEN 0 MOVE 15750 TO WS-STD-DED
                       WHEN 1 MOVE 17350 TO WS-STD-DED
                       WHEN 2 MOVE 18950 TO WS-STD-DED
                       WHEN 3 MOVE 20550 TO WS-STD-DED
                       WHEN OTHER MOVE 22150 TO WS-STD-DED
                   END-EVALUATE
               WHEN WS-HOH
                   COMPUTE WS-STD-DED =
                       23625 + WS-OVER-65-COUNT * 2000
           END-EVALUATE
           .

      *> ============================================================
      *> 0510 — Deductions and Taxable Income
      *> ============================================================
       0510-COMPUTE-DEDUCTIONS.
           MOVE WS-STD-DED TO WS-DEDUCTIONS

           COMPUTE WS-TAXABLE-INC =
               FUNCTION MAX(WS-AGI - WS-DEDUCTIONS
                            - WS-QBI, 0)
           .

      *> ============================================================
      *> 0600 — Qualified Dividends Worksheet
      *> Always computed; naturally handles cap_gains=0 case
      *> ============================================================
       0600-QUAL-DIV-WS.
           COMPUTE WS-QDW-QD-GAINS =
               WS-QUAL-DIVS + WS-CAP-GAINS

           COMPUTE WS-QDW-INC-M-GAIN =
               WS-TAXABLE-INC - WS-QDW-QD-GAINS

           EVALUATE TRUE
               WHEN WS-HOH
                   MOVE 64750 TO WS-QDW-LIMIT
               WHEN WS-MFJ
                   MOVE 96700 TO WS-QDW-LIMIT
               WHEN OTHER
                   MOVE 48350 TO WS-QDW-LIMIT
           END-EVALUATE

           COMPUTE WS-QDW-LTD-INC =
               FUNCTION MIN(WS-TAXABLE-INC, WS-QDW-LIMIT)

           COMPUTE WS-QDW-ALT-LTD =
               FUNCTION MIN(WS-QDW-LTD-INC,
                            WS-QDW-INC-M-GAIN)

           COMPUTE WS-QDW-UNTAXED =
               WS-QDW-LTD-INC - WS-QDW-ALT-LTD

           COMPUTE WS-QDW-MIN-DED =
               FUNCTION MIN(WS-TAXABLE-INC,
                            WS-QDW-INC-M-GAIN)
               - WS-QDW-UNTAXED

      *>   20% rate limit by filing status
           EVALUATE TRUE
               WHEN WS-SINGLE
                   MOVE 533400 TO WS-QDW-20PCT-LIM
               WHEN WS-MFS
                   MOVE 300000 TO WS-QDW-20PCT-LIM
               WHEN WS-MFJ
                   MOVE 600050 TO WS-QDW-20PCT-LIM
               WHEN WS-HOH
                   MOVE 566700 TO WS-QDW-20PCT-LIM
           END-EVALUATE

           COMPUTE WS-W-TEMP1 =
               FUNCTION MIN(WS-QDW-20PCT-LIM,
                            WS-TAXABLE-INC)
               - (WS-QDW-INC-M-GAIN + WS-QDW-UNTAXED)

           COMPUTE WS-W-TEMP1 =
               FUNCTION MAX(WS-W-TEMP1, 0)

           COMPUTE WS-QDW-RELIMITED =
               FUNCTION MIN(WS-QDW-MIN-DED, WS-W-TEMP1)

           COMPUTE WS-QDW-INC-M-15 =
               FUNCTION MIN(WS-TAXABLE-INC,
                            WS-QDW-QD-GAINS)
               - (WS-QDW-UNTAXED + WS-QDW-RELIMITED)

      *>   Tax on non-gains income (must use tax_calc with rounding)
           MOVE WS-QDW-INC-M-GAIN TO WS-W-INCOME
           PERFORM 0615-TAX-CALC-ON-W-INCOME
           MOVE WS-W-TAX-RESULT TO WS-QDW-NONGN-TAX

           COMPUTE WS-QDW-TOTAL-TAX =
               WS-QDW-RELIMITED * 0.15
               + WS-QDW-INC-M-15 * 0.20
               + WS-QDW-NONGN-TAX
           .

      *> ============================================================
      *> 0610 — Tax Table: progressive bracket calculation
      *> Input: WS-W-INCOME   Output: WS-W-TAX-RESULT
      *> ============================================================
       0610-TAX-TABLE-CALC.
           MOVE 0 TO WS-W-TAX-ACCUM
           IF WS-W-INCOME <= 0
               MOVE 0 TO WS-W-TAX-RESULT
           ELSE
               PERFORM VARYING WS-IDX FROM 1 BY 1
                   UNTIL WS-IDX > 7
                   OR WS-W-INCOME <
                      WS-BT-CUT(WS-FILING-STATUS, WS-IDX)
                   CONTINUE
               END-PERFORM

               SUBTRACT 1 FROM WS-IDX
               IF WS-IDX < 1
                   MOVE 0 TO WS-W-TAX-RESULT
               ELSE
                   MOVE 0 TO WS-W-TAX-ACCUM
                   PERFORM VARYING WS-IDX FROM 1 BY 1
                       UNTIL WS-IDX > 7
                       OR WS-BT-CUT(WS-FILING-STATUS,
                          WS-IDX) >= WS-W-INCOME

                       COMPUTE WS-W-BRACKET-AMT =
                           FUNCTION MIN(WS-W-INCOME,
                           WS-BT-CUT(WS-FILING-STATUS,
                              WS-IDX + 1))
                           - WS-BT-CUT(WS-FILING-STATUS,
                              WS-IDX)

                       COMPUTE WS-W-TAX-ACCUM =
                           WS-W-TAX-ACCUM
                           + WS-W-BRACKET-AMT
                             * WS-RATE(WS-IDX)
                   END-PERFORM

                   MOVE WS-W-TAX-ACCUM TO WS-W-TAX-RESULT
               END-IF
           END-IF
           .

      *> ============================================================
      *> 0615 — Tax Calc on WS-W-INCOME (reusable for worksheets)
      *> Input/Output: WS-W-INCOME → WS-W-TAX-RESULT
      *> ============================================================
       0615-TAX-CALC-ON-W-INCOME.
           IF WS-W-INCOME = 0
               MOVE 0 TO WS-W-TAX-RESULT
           ELSE IF WS-W-INCOME >= 100000
               PERFORM 0610-TAX-TABLE-CALC
           ELSE
               DIVIDE WS-W-INCOME BY 50
                   GIVING WS-W-ROUNDED
                   REMAINDER WS-W-REMAINDER
               COMPUTE WS-W-INCOME =
                   WS-W-ROUNDED * 50 + 25
               PERFORM 0610-TAX-TABLE-CALC
           END-IF
           .

      *> ============================================================
      *> 0620 — Tax Calc on taxable income
      *> ============================================================
       0620-TAX-CALC.
           MOVE WS-TAXABLE-INC TO WS-W-INCOME
           PERFORM 0615-TAX-CALC-ON-W-INCOME
           .

      *> ============================================================
      *> 0630 — Base Tax = min(tax_calc, qualified_div_ws)
      *> ============================================================
       0630-BASE-TAX.
           COMPUTE WS-BASE-TAX =
               FUNCTION MIN(WS-W-TAX-RESULT,
                            WS-QDW-TOTAL-TAX)
           .

      *> ============================================================
      *> 0700 — Schedule 2: Additional Taxes (simplified)
      *> ============================================================
       0700-SCHEDULE-2.
           MOVE WS-S2-OTHER-TAX TO WS-S2-TOTAL
           .

      *> ============================================================
      *> 0800 — Schedule 3: Nonrefundable Credits
      *> ============================================================
       0800-SCHEDULE-3.
           COMPUTE WS-S3-NONREF-TOT =
               WS-S3-FTC + WS-S3-DEP-CARE
               + WS-S3-RETIRE + WS-S3-ELDERLY
               + WS-S3-ALT-MOTOR + WS-S3-PLUGIN-MV
           .

      *> ============================================================
      *> 0900 — CTC Schedule 8812 Part I (Nonrefundable)
      *> ============================================================
       0900-CTC-PART-I.
           COMPUTE WS-CTC-PER-CHILD =
               WS-KIDS * 2200 + WS-DEPENDENTS * 500

      *>   ctc_status: phase-out calculation
           IF WS-MFJ
               MOVE 400000 TO WS-W-CTC-DED
           ELSE
               MOVE 200000 TO WS-W-CTC-DED
           END-IF

           COMPUTE WS-W-DIFF =
               FUNCTION MAX(WS-AGI - WS-W-CTC-DED, 0)

      *>   ceil(diff/1000) * 1000 * 0.05
           IF WS-W-DIFF > 0
               COMPUTE WS-W-CEIL-FRAC = WS-W-DIFF / 1000
               MOVE WS-W-CEIL-FRAC TO WS-W-CEIL-TEMP
               IF WS-W-CEIL-TEMP < WS-W-CEIL-FRAC
                   ADD 1 TO WS-W-CEIL-TEMP
               END-IF
               COMPUTE WS-CTC-SUBTRACT =
                   WS-W-CEIL-TEMP * 1000 * 0.05
           ELSE
               MOVE 0 TO WS-CTC-SUBTRACT
           END-IF

           COMPUTE WS-CTC-REMAINING =
               FUNCTION MAX(WS-CTC-PER-CHILD
                            - WS-CTC-SUBTRACT, 0)

      *>   Tax minus some credits (Credit Limit Worksheet A)
           COMPUTE WS-CTC-TAX-MIN-CR =
               WS-BASE-TAX
               - WS-S3-FTC - WS-S3-DEP-CARE
               - WS-S3-RETIRE - WS-S3-ELDERLY
               - WS-S3-ALT-MOTOR - WS-S3-PLUGIN-MV

           COMPUTE WS-CTC-NONREF =
               FUNCTION MIN(WS-CTC-TAX-MIN-CR,
                            WS-CTC-REMAINING)
           IF WS-CTC-NONREF < 0
               MOVE 0 TO WS-CTC-NONREF
           END-IF
           .

      *> ============================================================
      *> 1000 — Credits, Tax Minus Credits, Total Tax
      *> ============================================================
       1000-CREDITS-TAX.
           COMPUTE WS-CREDITS =
               WS-S3-NONREF-TOT + WS-CTC-NONREF

           COMPUTE WS-TAX-PLUS-S2 =
               WS-BASE-TAX + WS-S2-TOTAL

           COMPUTE WS-TAX-MINUS-CR =
               FUNCTION MAX(WS-TAX-PLUS-S2
                            - WS-CREDITS, 0)

           COMPUTE WS-POSTCR-TAXES = WS-S2-OTHER-TAX

           COMPUTE WS-TOTAL-TAX =
               WS-TAX-MINUS-CR + WS-POSTCR-TAXES
           .

      *> ============================================================
      *> 1100 — Collect Payment Inputs
      *> ============================================================
       1100-COLLECT-PAYMENTS.
           DISPLAY "--- Payments ---"

           DISPLAY "Line 25 - Federal tax withheld (W-2): "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-FED-WITHHELD =
               FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY "Line 31 - Other credits: "
               WITH NO ADVANCING
           ACCEPT WS-INPUT-BUF
           COMPUTE WS-OTHER-CR = FUNCTION NUMVAL(WS-INPUT-BUF)

           DISPLAY SPACES
           .

      *> ============================================================
      *> 1200 — EITC Calculation
      *> Matches py1040 eitc() exactly
      *> ============================================================
       1200-EITC-CALC.
           MOVE 0 TO WS-EITC-AMT

           IF WS-MFS
               MOVE 0 TO WS-EITC-AMT
           ELSE
      *>       Determine row (kids capped at 3)
               IF WS-KIDS >= 3
                   MOVE 4 TO WS-EITC-ROW-IDX
               ELSE
                   COMPUTE WS-EITC-ROW-IDX = WS-KIDS + 1
               END-IF

      *>       Determine phaseout columns by filing status
               IF WS-MFJ
                   MOVE 5 TO WS-EITC-PO-START
                   MOVE 6 TO WS-EITC-PO-END
               ELSE
                   MOVE 3 TO WS-EITC-PO-START
                   MOVE 4 TO WS-EITC-PO-END
               END-IF

      *>       Check if above phaseout end → $0
               IF WS-AGI >= WS-EITC-COL(WS-EITC-ROW-IDX,
                   WS-EITC-PO-END)
                   MOVE 0 TO WS-EITC-AMT
      *>       Phase-out region
               ELSE IF WS-AGI >=
                   WS-EITC-COL(WS-EITC-ROW-IDX,
                   WS-EITC-PO-START)

                   COMPUTE WS-W-TEMP1 =
                       WS-AGI
                       - WS-EITC-COL(WS-EITC-ROW-IDX,
                         WS-EITC-PO-START)
                   COMPUTE WS-W-TEMP2 =
                       WS-EITC-COL(WS-EITC-ROW-IDX,
                         WS-EITC-PO-END)
                       - WS-EITC-COL(WS-EITC-ROW-IDX,
                         WS-EITC-PO-START)
                   COMPUTE WS-W-TEMP3 =
                       1 - (WS-W-TEMP1 / WS-W-TEMP2)
                   COMPUTE WS-EITC-AMT ROUNDED =
                       WS-EITC-COL(WS-EITC-ROW-IDX, 2)
                       * WS-W-TEMP3
      *>       Phase-in region (below plateau start)
               ELSE IF WS-AGI <=
                   WS-EITC-COL(WS-EITC-ROW-IDX, 1)

                   COMPUTE WS-EITC-AMT ROUNDED =
                       WS-AGI
                       * WS-EITC-COL(WS-EITC-ROW-IDX, 2)
                       / WS-EITC-COL(WS-EITC-ROW-IDX, 1)
      *>       Plateau region
               ELSE
                   COMPUTE WS-EITC-AMT =
                       WS-EITC-COL(WS-EITC-ROW-IDX, 2)
               END-IF
           END-IF
           .

      *> ============================================================
      *> 1300 — CTC Schedule 8812 Part IIA (Refundable)
      *> ============================================================
       1300-CTC-PART-IIA.
           COMPUTE WS-CTC-UNUSED =
               FUNCTION MAX(0, WS-CTC-REMAINING
                               - WS-CTC-NONREF)

           COMPUTE WS-CTC-17KIDS = WS-KIDS * 1700

           COMPUTE WS-CTC-LTD-UNUSED =
               FUNCTION MIN(WS-CTC-UNUSED, WS-CTC-17KIDS)

           COMPUTE WS-CTC-SCALED-INC =
               FUNCTION MAX(0,
                   0.15 * (WS-WAGES - 2500))

      *>   actc() logic
           PERFORM 1310-ACTC-CALC
           .

      *> ============================================================
      *> 1310 — ACTC Calculation (matches py1040 actc())
      *> ============================================================
       1310-ACTC-CALC.
           IF WS-KIDS >= 3
               IF WS-CTC-SCALED-INC = 0
                   MOVE 0 TO WS-CTC-REFUNDABLE
               ELSE
                   COMPUTE WS-CTC-REFUNDABLE =
                       FUNCTION MIN(WS-CTC-LTD-UNUSED,
                                    WS-CTC-SCALED-INC)
               END-IF
           ELSE
               IF WS-CTC-LTD-UNUSED <= WS-CTC-SCALED-INC
                   COMPUTE WS-CTC-REFUNDABLE =
                       FUNCTION MIN(WS-CTC-LTD-UNUSED,
                                    WS-CTC-SCALED-INC)
               ELSE
                   COMPUTE WS-W-TEMP1 =
                       WS-CTC-SS-MED - WS-EITC-AMT
                   COMPUTE WS-W-TEMP2 =
                       FUNCTION MAX(WS-W-TEMP1,
                                    WS-CTC-SCALED-INC)
                   COMPUTE WS-CTC-REFUNDABLE =
                       FUNCTION MIN(WS-W-TEMP2,
                                    WS-CTC-LTD-UNUSED)
               END-IF
           END-IF

           MOVE WS-CTC-REFUNDABLE TO WS-ACTC-AMT
           .

      *> ============================================================
      *> 1400 — Final: Total Payments, Refund, Tax Owed
      *> ============================================================
       1400-FINAL-CALC.
           COMPUTE WS-TOTAL-PAY =
               WS-FED-WITHHELD + WS-EITC-AMT
               + WS-ACTC-AMT + WS-OTHER-CR

           COMPUTE WS-REFUND =
               FUNCTION MAX(WS-TOTAL-PAY
                            - WS-TOTAL-TAX, 0)

           COMPUTE WS-TAX-OWED =
               FUNCTION MAX(WS-TOTAL-TAX
                            - WS-TOTAL-PAY, 0)
           .

      *> ============================================================
      *> 9000 — Display Results
      *> ============================================================
       9000-DISPLAY-RESULTS.
           DISPLAY SPACES
           DISPLAY ">>>>>>>>>> Form 1040 <<<<<<<<<<"

           MOVE 1 TO WS-DL-NUM
           MOVE "Wages, salaries, tips" TO WS-DL-TEXT
           MOVE WS-WAGES TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 2 TO WS-DL-NUM
           MOVE "Taxable interest" TO WS-DL-TEXT
           MOVE WS-INTEREST TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           IF WS-HAS-CAP-GAINS = 1
               MOVE 3 TO WS-DL-NUM
               MOVE "Qualified dividends" TO WS-DL-TEXT
               MOVE WS-QUAL-DIVS TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           MOVE 3 TO WS-DL-NUM
           MOVE "All dividends" TO WS-DL-TEXT
           MOVE WS-DIVIDENDS TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 4 TO WS-DL-NUM
           MOVE "Taxable IRA distributions" TO WS-DL-TEXT
           MOVE WS-IRAS TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 5 TO WS-DL-NUM
           MOVE "Taxable pensions" TO WS-DL-TEXT
           MOVE WS-PENSIONS TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 6 TO WS-DL-NUM
           MOVE "Taxable Social Security" TO WS-DL-TEXT
           MOVE WS-SS-BENEFITS TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           IF WS-HAS-CAP-GAINS = 1
               MOVE 7 TO WS-DL-NUM
               MOVE "Capital gains" TO WS-DL-TEXT
               MOVE WS-CAP-GAINS TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           MOVE 9 TO WS-DL-NUM
           MOVE "Total income" TO WS-DL-TEXT
           MOVE WS-TOTAL-INCOME TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 11 TO WS-DL-NUM
           MOVE "Adjusted gross income" TO WS-DL-TEXT
           MOVE WS-AGI TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 12 TO WS-DL-NUM
           MOVE "Standard deduction" TO WS-DL-TEXT
           MOVE WS-STD-DED TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 15 TO WS-DL-NUM
           MOVE "Taxable income" TO WS-DL-TEXT
           MOVE WS-TAXABLE-INC TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 16 TO WS-DL-NUM
           MOVE "Tax" TO WS-DL-TEXT
           MOVE WS-BASE-TAX TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 19 TO WS-DL-NUM
           MOVE "Credits" TO WS-DL-TEXT
           MOVE WS-CREDITS TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 22 TO WS-DL-NUM
           MOVE "Tax minus credits" TO WS-DL-TEXT
           MOVE WS-TAX-MINUS-CR TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 24 TO WS-DL-NUM
           MOVE "Total tax" TO WS-DL-TEXT
           MOVE WS-TOTAL-TAX TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           MOVE 25 TO WS-DL-NUM
           MOVE "Federal tax withheld" TO WS-DL-TEXT
           MOVE WS-FED-WITHHELD TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           IF WS-EITC-AMT > 0
               MOVE 27 TO WS-DL-NUM
               MOVE "Earned income credit (EIC)" TO WS-DL-TEXT
               MOVE WS-EITC-AMT TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           IF WS-ACTC-AMT > 0
               MOVE 28 TO WS-DL-NUM
               MOVE "Refundable child tax credit"
                   TO WS-DL-TEXT
               MOVE WS-ACTC-AMT TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           MOVE 33 TO WS-DL-NUM
           MOVE "Total payments" TO WS-DL-TEXT
           MOVE WS-TOTAL-PAY TO WS-DL-AMT
           DISPLAY WS-DISP-LINE

           DISPLAY SPACES

           IF WS-REFUND > 0
               MOVE 34 TO WS-DL-NUM
               MOVE "*** REFUND ***" TO WS-DL-TEXT
               MOVE WS-REFUND TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           IF WS-TAX-OWED > 0
               MOVE 37 TO WS-DL-NUM
               MOVE "*** TAX OWED ***" TO WS-DL-TEXT
               MOVE WS-TAX-OWED TO WS-DL-AMT
               DISPLAY WS-DISP-LINE
           END-IF

           DISPLAY SPACES
           .
