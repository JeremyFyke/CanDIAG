      PROGRAM COSPLEV
C-----------------------------------------------------------------------
CCOSPLEV - INSERT COSP LEVELS INTO A CCCMA FORMATTED FILE
C  https://gitlab.science.gc.ca/CanESM/CanAM/-/issues/199#note_1053531
C
CAUTHOR  - Y.JIAO :  OCT 15, 2024
C
CINPUT FILE...
C
C      FIN  = FILE OF (MULTI-LEVEL) SETS
C
COUTPUT FILE...
C
C      FOUT = COPY OF FIN WITH COSP LEVELS.
C-----------------------------------------------------------------------
C

      use diag_sizes, only : SIZES_BLONP1xBLATxNWORDIO,
     &                       SIZES_MAXLEVxBLONP1xBLAT, 
     &                       SIZES_MAXLEV

      IMPLICIT REAL (A-H,O-Z),
     +INTEGER (I-N)

      PARAMETER(MAXLEV=2*SIZES_MAXLEV)
      PARAMETER(MAXLL=SIZES_MAXLEVxBLONP1xBLAT)
      REAL, ALLOCATABLE, DIMENSION(:) :: F
C
      LOGICAL OK,SPEC
      INTEGER LEV(SIZES_MAXLEV),LES(SIZES_MAXLEV), LEVCOSP(40)
      REAL RLEV(SIZES_MAXLEV),TMP
      COMMON/ICOM/ IBUF(8),IDAT(SIZES_BLONP1xBLATxNWORDIO)
      DATA LEVCOSP / 
     +  240  , 720  , 1200 , 1680 , 2160 , 2640 , 3120 , 3600 , 
     +  4080 , 4560 , 5040 , 5520 , 6000 , 6480 , 6960 , 7440 , 
     +  7920 , 8400 , 8880 , 9360 , 9840 , 10320, 10800, 11280, 
     +  11760, 12240, 12720, 13200, 13680, 14160, 14640, 15120, 
     +  15600, 16080, 16560, 17040, 17520, 18000, 18480, 18960/

C-----------------------------------------------------------------------
      NFF=3
      CALL JCLPNT(NFF,1,2,6)
      REWIND 1
      REWIND 2
C
C     * GET THE NEXT GRID SET FROM FILE 1
C
      ALLOCATE(F(MAXLL))
      NSETS=0
  140 CALL GETSET2(1,F,LEV,NLEV,IBUF,MAXLL,OK)
      IF(.NOT.OK)THEN
        IF(NSETS.EQ.0) CALL                        XIT('COSPLEV',-1)
        WRITE(6,6030) NSETS
        CALL                                       XIT('COSPLEV', 0)
      ENDIF
      IF((NLEV.LT.1).OR.(NLEV.GT.MAXLEV)) CALL     XIT('COSPLEV',-2)
      IF(NLEV.NE.40)                      CALL     XIT('COSPLEV',-3)
      IF(NSETS.EQ.0) CALL PRTLAB (IBUF)
C
C     * WRITE THE FIELDS IN SORTED ORDER TO FILE 2
C
      SPEC=(IBUF(1).EQ.NC4TO8("SPEC").OR.IBUF(1).EQ.NC4TO8("FOUR"))
      NWDS=IBUF(5)*IBUF(6)
      IF(SPEC) NWDS=NWDS*2

      DO I = 1, NLEV
        N=(I-1)*NWDS+1
        IBUF(4)=LEVCOSP(I)
        CALL PUTFLD2(2,F(N),IBUF,MAXLL)
      ENDDO

      NSETS=NSETS+1
      GO TO 140
C-----------------------------------------------------------------------
 6030 FORMAT(' ',I6,' SETS READ')
      END

