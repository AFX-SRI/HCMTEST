     Tesing the staging
     ******************************************************************
      *                                                                *
      * FGCFARRY - SF-113G REPORTING ARRAY                             *
      *                                                                *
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
      *          $Date:  2013/01/17:16:14:01                           *
      *       $Release:  HR92                                          *
      *      $Revision:  101                                           *
      *                                                                *
      ******************************************************************
      *                                                                *
      * THIS IS THE ARRAY OF SF-113G REPORTING DATA FOR AND ENTIRE     *
      * PAY GROUP.  IT IS FILLED WITH DATA FROM THE CHECK DATA DURING  *
      * THE CONFIRM PROCESS.  THE PROGRAM PSPPYUPD MAINTAINS THIS FILE *
      * THE PROGRAM FGPSFUPD PERFORMS THE ADDITION TO THE ARRAY.       *
      *                                                                *
      ******************************************************************

      ******************************************************************
      * NEW FEDERAL MODULE                                             *
      * FED0009    SF-113G PROCESSING                                  *
      ******************************************************************

           02  SF-113G-SPEC-COUNT-MAX      PIC 99 COMP VALUE 6.
           02  SF-113G-SPEC-DATA                       OCCURS 6
                                                       INDEXED BY
                                                       FARRY-IDX.
               03  GVT-EMP-COUNT       PIC 9(8)      COMP.
               03  GVT-REG-HRS         PIC S9(10)V99 COMP-3.
               03  GVT-OVT-HRS         PIC S9(10)V99 COMP-3.
NOCBGN     02  DATE-OUT.
               03  DATE-OUT-YY         PIC XX      VALUE SPACE.
               03  DATE-OUT-MM         PIC XX      VALUE SPACE.
NOCEND         03  DATE-OUT-DD         PIC XX      VALUE SPACE.
           02  DATE-OUT-FORMAT.
               03  DATE-OUT-CC         PIC XX      VALUE SPACE.
               03  DATE-OUT-YY         PIC XX      VALUE SPACE.
               03  FILLER              PIC X       VALUE '-'.
               03  DATE-OUT-MM         PIC XX      VALUE SPACE.
               03  FILLER              PIC X       VALUE '-'.
               03  DATE-OUT-DD         PIC XX      VALUE SPACE.

