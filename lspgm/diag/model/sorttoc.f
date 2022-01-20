      PROGRAM SORTTOC
C     PROGRAM SORTTOC (XIN,       XOUT,       OUTPUT,                 )
C    1          TAPE1=XIN, TAPE2=XOUT, TAPE6=OUTPUT)

C     AUTHOR  - Y.JIAO
C---------------------------------------------------------------------------
C
c     IMPLICIT NONE
      PARAMETER(LON=3, LAT=1000, MAXLL=LON*LAT)
      COMMON/BLANCK/ZTOC(LON,LAT)
C
      INTEGER IP1(LAT)
      REAL ETA(LAT)
      COMMON/ICOM/IBUF(8)
C---------------------------------------------------------------------
      NFF=3
      CALL JCLPNT(NFF,1,2,6)
C
C     * READ ZTOC FROM FILE XIN.
      CALL GETFLD2(1,ZTOC,-1,0,0,0,IBUF,MAXLL,OK)
      NK=IBUF(6)

      OPEN(16,FILE='ztoc.txt',FORM='FORMATTED')
      K1=NK+1
      K2=NK*2-3

      DO K=K1,K2
        READ(16,*)IP1(K),ETA(K),ZTOC(2,K),ZTOC(3,K)
      ENDDO

C     CODE ETA INTO CCCMA STYLE, AND SAVE IN IP1
      CALL LVCODE(  IP1(  K1:K2),ETA(K1:K2),NK-3)

C     DECODE IP1 INTO ZTOC AND OUTPUT
      IBUF(6)=K2
      CALL LVDCODE(ZTOC(1,K1:K2),IP1(K1:K2),NK-3)
      CALL PUTFLD2(2,ZTOC,IBUF,MAXLL)
      END

