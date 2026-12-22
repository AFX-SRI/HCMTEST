       IDENTIFICATION DIVISION.

       PROGRAM-ID. FGPSFUPD.

       ENVIRONMENT DIVISION.

      ******************************************************************
      *                                                                *
      *                                                                *
      *                                                                *
      *                                                                *
      * This software and related documentation are provided under a   *
      * license agreement containing restrictions on use and           *
      * disclosure and are protected by intellectual property          *
      * laws. Except as expressly permitted in your license agreement  *
      * or allowed by law, you may not use, copy, reproduce,           *
      * translate, broadcast, modify, license, transmit, distribute,   *
      * exhibit, perform, publish or display any part, in any form or  *
      * by any means. Reverse engineering, disassembly, or             *
      * decompilation of this software, unless required by law for     *
      * interoperability, is prohibited.                               *
      * The information contained herein is subject to change without  *
      * notice and is not warranted to be error-free. If you find any  *
      * errors, please report them to us in writing.                   *
      *                                                                *
      *                                                                *
      * Copyright (C) 1988, 2013, Oracle and/or its affiliates.        *
      * All Rights Reserved.                                           *
      ******************************************************************
      *                                                                *
      *          $Date:  2013/01/17:16:14:28                           *
      *       $Release:  HR92                                          *
      *      $Revision:  101                                           *
      *                                                                *
      ******************************************************************

      ******************************************************************
      *                                                                *
      *                   PROGRAM DESCRIPTION:                         *
      *                                                                *
      * UPDATE EARNINGS BALANCES.                                      *
      *                                                                *
      ******************************************************************

      ******************************************************************
      * NEW FEDERAL MODULE                                             *
      * FED0009    SF-113G PROCESSING                                  *
      ******************************************************************

       DATA DIVISION.


       WORKING-STORAGE SECTION.




       01  W-DEFINITIONS.
           02  FULL-PART-TIME-SW       PIC X.
               88  FULL-TIME                       VALUE 'F'.
               88  PART-TIME                       VALUE 'P'.

           02  REG-TEMP-SW             PIC X.
               88  REGULAR                         VALUE 'R'.
               88  TEMPORARY                       VALUE 'T'.

           02  GVT-WORK-SCHED-SW       PIC X.
               88  FULL-TIME-SCHED                 VALUE 'F'.
               88  PART-TIME-SCHED                 VALUE 'P', 'Q'.
               88  INTERMITTENT                    VALUE 'I', 'J'.

           02  GVT-TYPE-OF-APPT-SW     PIC XX.
               88  PERMANENT                       VALUE '10', '15',
                                                         '30', '32',
                                                         '34', '36',
                                                         '50', '55'.
               88  NON-PERMANENT                   VALUE '20', '40',
                                                         '42', '44',
                                                         '46', '48',
                                                         '60', '65'.

           02  EMPL-STATUS-MATCH       PIC X.
               88  EMPL-STATUS-MATCH-NO            VALUE 'N'.
               88  EMPL-STATUS-MATCH-YES           VALUE 'Y'.


      /*****************************************************************
      *            JOB SQL BUFFER AND STMT                             *
      ******************************************************************
       01  S-JOB.
           02  SQL-STMT                PIC X(18)   VALUE
                                                   'FGPSFUPD_S_JOB'.
           02  SQL-CURSOR              PIC 9999    VALUE ZERO  COMP.
           02  BIND-SETUP.
               03  FILLER              PIC X(11)   VALUE ALL 'C'.
               03  FILLER              PIC X(10)   VALUE ALL 'H'.
               03  FILLER              PIC X(10)   VALUE ALL 'D'.
               03  FILLER              PIC X       VALUE 'Z'.

           02  BIND-DATA.
               03  EMPLID              PIC X(11).
               03  COMPANY             PIC X(10).
               03  EFFDT               PIC X(10).
               03  FILLER              PIC X       VALUE 'Z'.

           02  SELECT-SETUP.
               03  FILLER              PIC X       VALUE ALL 'C'.
               03  FILLER              PIC X       VALUE ALL 'H'.
               03  FILLER              PIC X       VALUE ALL 'C'.
               03  FILLER              PIC XX      VALUE ALL 'H'.
               03  FILLER              PIC X       VALUE ALL 'C'.
               03  FILLER              PIC X       VALUE ALL 'H'.
               03  FILLER              PIC X       VALUE 'Z'.

           02  SELECT-DATA.
               03  FULL-PART-TIME      PIC X.
               03  REG-TEMP            PIC X.
               03  GVT-WORK-SCHED      PIC X.
               03  GVT-TYPE-OF-APPT    PIC XX.
               03  GVT-S113G-CEILING   PIC X.
               03  EMPL-STATUS         PIC X.
               03  FILLER              PIC X       VALUE 'Z'.

      /*****************************************************************
      *            ADDITIONAL LIBRARY FUNCTION PARAMETERS              *
      ******************************************************************
       01  LIBWK.                      COPY PTCLIBWK.


      /*****************************************************************
      *                                                                *
       LINKAGE SECTION.


      /*****************************************************************
      *            SQL COMMUNICATION                                   *
      ******************************************************************
       01  SQLRT.                      COPY PTCSQLRT.


      /*****************************************************************
      *            CHECK3G TOTALS ARRAY                                *
      ******************************************************************
       01  CHECK.                      COPY PSCCHECK.


      /*****************************************************************
      *            EARNINGS ARRAY                                      *
      ******************************************************************
       01  EARRY.                      COPY PSCEARRY.


      /*****************************************************************
      *            SF-113G TOTALS ARRAY                                *
      ******************************************************************
       01  FARRY.                      COPY FGCFARRY.


      /*****************************************************************
      *            PAY GROUP                                           *
      ******************************************************************
       01  PYGRP.                      COPY PSCPYGRP.


      /*****************************************************************
      *            PAYROLL SELECTION                                   *
      ******************************************************************
       01  PSLCT.                      COPY PSCPSLCT.


      /*****************************************************************
      *                                                                *
       PROCEDURE DIVISION USING    SQLRT
                                   CHECK
                                   EARRY
                                   FARRY
                                   PYGRP
                                   PSLCT
                                   .
      *                                                                *
      ******************************************************************
      *                                                                *
       AA000-MAIN SECTION.
       AA000.
      *                                                                *
      ******************************************************************

           COPY PTCLIBFX.

           PERFORM BA000-SELECT-JOB

           CALL 'PTPSQLRT' USING   ACTION-FETCH OF SQLRT
                                   SQLRT
                                   SQL-CURSOR OF S-JOB

           IF RTNCD-ERROR OF SQLRT

               MOVE 'FETCH-JOB (FGPSFUPD)' TO  ERR-SECTION OF SQLRT
               PERFORM ZZ000-SQL-ERROR
           END-IF

           MOVE EMPL-STATUS OF S-JOB TO EMPL-STATUS OF CHECK

           SET EMPL-STATUS-MATCH-NO TO TRUE

           IF EMPL-STATUS-ACTIVE

                MOVE FULL-PART-TIME   OF SELECT-DATA TO
                     FULL-PART-TIME-SW
                MOVE REG-TEMP         OF SELECT-DATA TO REG-TEMP-SW
                MOVE GVT-WORK-SCHED   OF SELECT-DATA TO
                     GVT-WORK-SCHED-SW
                MOVE GVT-TYPE-OF-APPT OF SELECT-DATA TO
                     GVT-TYPE-OF-APPT-SW

                IF FULL-TIME AND REGULAR AND
                   FULL-TIME-SCHED AND PERMANENT
                     SET FARRY-IDX TO 1
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF
                IF PART-TIME AND PART-TIME-SCHED AND PERMANENT
                     SET FARRY-IDX TO 2
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF
                IF PART-TIME AND TEMPORARY AND PART-TIME-SCHED AND
                   NON-PERMANENT
                     SET FARRY-IDX TO 3
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF
                IF FULL-TIME AND TEMPORARY AND PART-TIME-SCHED AND
                   NON-PERMANENT
                     SET FARRY-IDX TO 4
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF
                IF INTERMITTENT
                     SET FARRY-IDX TO 5
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF
                IF GVT-S113G-CEILING NOT = 'Y'
                     SET FARRY-IDX TO 6
                     SET EMPL-STATUS-MATCH-YES TO TRUE
                END-IF

                IF EMPL-STATUS-MATCH-NO
                    CONTINUE
                ELSE
                    ADD 1 TO GVT-EMP-COUNT (FARRY-IDX)

                    PERFORM VARYING EARRY-IDX FROM 1 BY 1
                            UNTIL EARRY-IDX > EARNINGS-COUNT

                    IF ERN-OT (EARRY-IDX)
                       ADD HRS (EARRY-IDX) TO GVT-OVT-HRS (FARRY-IDX)
                    ELSE
                       ADD HRS (EARRY-IDX) TO GVT-REG-HRS (FARRY-IDX)
                    END-IF

                    END-PERFORM
                END-IF

           END-IF

           CALL 'PTPSQLRT' USING   ACTION-DISCONNECT OF SQLRT
                                   SQLRT
                                   SQL-CURSOR OF S-JOB

           IF RTNCD-ERROR OF SQLRT

               MOVE 'FETCH-JOB-DIS(FGPSFUPD)' TO  ERR-SECTION OF SQLRT
               PERFORM ZZ000-SQL-ERROR
           END-IF

           SET RTNCD-OK TO TRUE

           .
       MAIN-EXIT.
           EXIT PROGRAM.


      /*****************************************************************
      *                                                                *
       BA000-SELECT-JOB SECTION.
       BA000.
      *                                                                *
      ******************************************************************

           MOVE EMPLID     OF CHECK TO EMPLID  OF BIND-DATA
           MOVE COMPANY    OF PSLCT TO COMPANY OF BIND-DATA
           MOVE PAY-END-DT OF PSLCT TO EFFDT   OF BIND-DATA

           CALL 'PTPSQLRT' USING   ACTION-SELECT OF SQLRT
                                   SQLRT
                                   SQL-CURSOR OF S-JOB
                                   SQL-STMT OF S-JOB
                                   BIND-SETUP OF S-JOB
                                   BIND-DATA OF S-JOB
                                   SELECT-SETUP OF S-JOB
                                   SELECT-DATA OF S-JOB
           IF RTNCD-ERROR OF SQLRT

               MOVE 'SELECT-JOB'       TO  ERR-SECTION OF SQLRT
               PERFORM ZZ000-SQL-ERROR
           END-IF

           .
       SELECT-JOB-EXIT.


      /*****************************************************************
      *                                                                *
       ZZ000-SQL-ERROR SECTION.
       ZZ000.
      *                                                                *
      * SQL ERROR PROCESSING                                           *
      *                                                                *
      ******************************************************************

           CALL 'PTPSQLRT' USING   ACTION-ERROR OF SQLRT
                                   SQLRT

           .
       SQL-ERROR-EXIT.
           EXIT PROGRAM.
