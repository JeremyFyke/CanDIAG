      PROGRAM RSPLIT
C     PROGRAM RSPLIT (IN,       OUT1,...,       OUT88,      OUTPUT,     )      B2
C    1          TAPE1=IN,TAPE11=OUT1,...,TAPE98=OUT88,TAPE6=OUTPUT)
C     -------------------------------------------------------------             B2
C                                                                               B2
C     JUL 10/22 - Y. JIAO   ADD LOOP TO PROCESS MULTI-LEVELS DATA               B2
C     JAN 21/09 - S. KHARIN (FIX A BUG IN SKIPPING SUPERLABELS.                 B2
C                            INCREASE NUMBER OF FILES FROM 60 TO 88).           B2
C                                                                               B2
CRSPLIT  - SPLITS INPUT FILE IN UP TO 88 FILES, RECORD BY RECORD.       1 88    B1
C                                                                               B3
CAUTHOR  - S. KHARIN                                                            B3
C                                                                               B3
CPURPOSE - SPLITS INPUT FILE IN UP TO 88 FILES, RECORD BY RECORD.               B3
C          SUPERLABELS/CHAR ARE IGNORED.                                        B3
C                                                                               B3
CINPUT FILE...                                                                  B3
C                                                                               B3
C     IN = INPUT FILE.                                                          B3
C                                                                               B3
COUTPUT FILES...                                                                B3
C                                                                               B3
C   OUT1 = IN(1), IN(N+1), IN(2N+1), ...                                        B3
C   OUT2 = IN(2), IN(N+2), IN(2N+2), ...                                        B3
C     ...                                                                       B3
C   OUTN = IN(N), IN(2N),  IN(3N), ...                                          B3
C          WHERE N IS THE NUMBER OF OUTPUT FILES.                               B3
C
C--------------------------------------------------------------------------
C
      use diag_sizes, only : SIZES_BLONP1xBLATxNWORDIO

      LOGICAL OK
C
      COMMON/ICOM/IBUF(8),IDAT(SIZES_BLONP1xBLATxNWORDIO)
      COMMON/BLANCK/F(SIZES_BLONP1xBLATxNWORDIO)
C
      DATA LA/SIZES_BLONP1xBLATxNWORDIO/
C---------------------------------------------------------------------
      NF=90
      CALL JCLPNT(NF,1,11,12,13,14,15,16,17,18,19,20,
     1                 21,22,23,24,25,26,27,28,29,30,
     2                 31,32,33,34,35,36,37,38,39,40,
     3                 41,42,43,44,45,46,47,48,49,50,
     4                 51,52,53,54,55,56,57,58,59,60,
     5                 61,62,63,64,65,66,67,68,69,70,
     6                 71,72,73,74,75,76,77,78,79,80,
     7                 81,82,83,84,85,86,87,88,89,90,
     8                 91,92,93,94,95,96,97,98,6)
      NF=NF-2
      WRITE(6,6010) NF
      IF(NF.LT.1)CALL                              XIT('RSPLIT',-1)
      REWIND 1
      DO N=1,NF
        REWIND 10+N
      ENDDO

      CALL GETSET2(1,F,LEV,NLEV,IBUF,LA,OK)
      REWIND 1
C
      NREC=0
      NSET=0
 100  CONTINUE
      DO N=1,NF
        DO L=1,NLEV
 110    CALL RECGET(1,-1,-1,-1,-1,IBUF,LA,OK)
        IF (.NOT.OK) THEN
          WRITE(6,6020) NREC,NSET
C
C         * ABORT IF INPUT FILE IS NOT A MULTIPLE OF THE NUMBER OF OUTPUT FILES
C
          IF(NSET.EQ.0.OR.N.NE.1) CALL             XIT('RSPLIT',-2)
          CALL PRTLAB(IBUF)
          CALL                                     XIT('RSPLIT',0)
        ENDIF
C
C       * SKIP SUPERLABELS/CHAR
C
        IF(IBUF(1).EQ.NC4TO8("LABL").OR.
     +     IBUF(1).EQ.NC4TO8("CHAR"))GOTO 110
        NREC=NREC+1
        IF(NREC.EQ.1) CALL PRTLAB(IBUF)
C
C       * SAVE RECORD
C
        CALL RECPUT(10+N,IBUF)
        ENDDO
      ENDDO
      NSET=NSET+NLEV
      GO TO 100
C-----------------------------------------------------------------------------
 6010 FORMAT(' SPLIT INPUT FILE INTO ',I5,' FILES, RECORD BY RECORD.')
 6020 FORMAT(' PROCESSED RECORDS FROM INPUT FILE :',I10/
     1       '     SAVED RECORDS IN  OUTPUT FILES:',I10)
      END
