      PROGRAM BOXL2HR2
C     PROGRAM BOXL2HR2 (LOWRES,       HIRES,       INPUT,       OUTPUT,  )      I2
C    1           TAPE1=LOWRES, TAPE2=HIRES, TAPE5=INPUT, TAPE6=OUTPUT)
C     ----------------------------------------------------------------          I2
C
C     APR 16/2024 - M. LAZARE. LIKE "BOXL2HR" BUT HIGH-RES IS 0.05 DEGREE.      I2
C                              WE ACTUALLY NOW CALCULATE THE "DENSITY" SINCE    I2
C                              ARE DOING IT FOR SOIL COLOUR INDEX WHICH IS      I2
C                              AT HIGHER RESOLUTION THAN PREVIOUS 1X1.          I2          
C                                                                               I2
CBOXL2HR - CREATES AN "N-TIMES" HIRES FIELD FROM A LOWRES FIELD         1  1 C  I1
C                                                                               I3
CAUTHOR  - M.LAZARE                                                             I3
C                                                                               I3
CPURPOSE - CREATES A "N-TIMES" HIGHER RESOLUTION FIELD FROM AN EXISTING         I3
C          LOWER RESOLUTION FIELD, BY SIMPLY PROPOGATING EACH LOW-RES           I3
C          GRID VALUE INTO "N X N" SURROUNDING HIGH-RES VALUES.                 I3
C                                                                               I3
C          NOTE - THE LOW-RES FIELD MUST BE THE USUAL OFFSET TYPE.              I3
C               - THIS PROGRAM WILL CREATE UP TO A 1/20 X 1/20 DEGREE           I3
C                 GRID.                                                         I3
C                                                                               I3
CINPUT FILE...                                                                  I3
C                                                                               I3
C      LOWRES = OFFSET LAT-LON FIELD.                                           I3
C                                                                               I3
COUTPUT FILE...                                                                 I3
C                                                                               I3
C      HIRES  = OFFSET LAT-LON FIELD AT N*N THE SIZE OF LOWRES FIELD.           I3
C
C------------------------------------------------------------------------
C
      IMPLICIT REAL (A-H,O-Z),
     +INTEGER (I-N)
      PARAMETER (NLG=360*20,     NLAT=180*20,
     1           NHIMAX=NLG*NLAT, IJB=NHIMAX)
C
      REAL GL(NHIMAX)
      REAL GH(NHIMAX)

      LOGICAL OK
C
      INTEGER IBUF(8),IDAT(IJB)
      COMMON/ICOM/IBUF,IDAT
c
      DATA MAXX,NPGG/IJB,+1/
C---------------------------------------------------------------------
      NFF=4
      CALL JCLPNT(NFF,1,2,5,6)
      REWIND 1
C--------------------------------------------------------------------
C     * LOOP OVER ALL RECORDS.
C
      NR=0
  100 CALL GETFLD2(1,GL, -1 ,0,0,0,IBUF,MAXX,OK)
      IF (IBUF(1).EQ.NC4TO8("LABL"))   GO TO 100
      IF(.NOT.OK)        THEN
        IF(NR.EQ.0) CALL                           XIT('BOXL2HR2',-1)
        WRITE(6,6010) NR
        CALL                                       XIT('BOXL2HR2',0)
      ENDIF
      IF(NR.EQ.0) WRITE(6,6025) IBUF
      LONLR=IBUF(5)
      LATLR=IBUF(6)
C      
      IF(NR.EQ.0) THEN      
C
C       * FOR FIRST RECORD (ONLY), CALCULATE "DENSITY" OF INPUT GRID
C       * IN RELATION TO TARGET GRID, WHICH IS INVERSE OF 0.05 DEGREE RESOLUTION.
C
        LONHR=NLG
        LATHR=NLAT
        NX=NLG/LONLR
        NY=NLAT/LATLR
        IF(MOD(NLG,LONLR).NE.0)  CALL              XIT('BOXL2HR2',-2)
        IF(MOD(NLAT,LATLR).NE.0) CALL              XIT('BOXL2HR2',-3)
        PRINT *, '0LONHR,LATHR,LONLR,LATLR,NX,NY = ',
     1             LONHR,LATHR,LONLR,LATLR,NX,NY
        IF(NX.NE.NY) CALL                          XIT('BOXL2HR2',-4)              
        N=NX
      ENDIF   
C
C     * ABORT IF THIS IS NOT AN OFFSET GRID.
C
      IF(MOD(LONLR,2).NE.0) CALL                   XIT('BOXL2HR2',-5)
C
C     * IF THIS IS THE FIRST RECORD IN, STORE THESE VALUES TO COMPARE
C     * AGAINST SUBSEQUENT SIZES. IN THEORY, ONE SHOULD BE OPERATING
C     * ON GRIDS WHICH ARE ALL OF THE SAME SIZE.
C
      IF(NR.EQ.0) THEN
        LONLR0=LONLR
        LATLR0=LATLR
      ENDIF
      IF(LONLR.NE.LONLR0.OR.LATLR.NE.LATLR0) CALL  XIT('BOXL2HR2',-6)
C
C     * PROPOGATE LOW-RES VALUE TO ALL HIGH-RES POINTS IN ITS DOMAIN.
C
      DO J=1,LATLR
      DO I=1,LONLR
        IJ=(J-1)*LONLR+I
        DO JJ=1,N
          JHR=(J-1)*N+JJ
          DO II=1,N
            IHR=(I-1)*N+II
            IJHR=(JHR-1)*LONHR+IHR
            GH(IJHR)=GL(IJ)
          ENDDO
        ENDDO
      ENDDO
      ENDDO
C
C     * SAVE THE RESULT.
C
      IBUF(5)=LONHR
      IBUF(6)=LATHR
      CALL PUTFLD2(2,GH,IBUF,MAXX)
      IF(NR.EQ.0) WRITE(6,6025) IBUF
      NR=NR+1
      GO TO 100
  900 CALL                                         XIT('BOXL2HR2',-7)
C---------------------------------------------------------------------
 6010 FORMAT('0',I6,'  PAIRS OF RECORDS PROCESSED')
 6025 FORMAT(' ',A4,I10,2X,A4,I10,4I10)
      END
