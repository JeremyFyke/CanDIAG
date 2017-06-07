      PROGRAM GGDLON                                                                                                                
C     PROGRAM GGDLON (GGIN,       GGOUT,       OUTPUT,                  )       D2                                                  
C    1          TAPE1=GGIN, TAPE2=GGOUT, TAPE6=OUTPUT)                                                                              
C     ------------------------------------------------                          D2                                                  
C                                                                               D2                                                  
C     JUL 03/03 - A.IRWIN,F.MAJAESS (REVISED FOR F90 AND LINUX PLATFORMS)       D2                                                  
C     JUL 13/92 - E. CHAN  (DIMENSION SELECTED VARIABLES AS REAL*8)                                                                 
C     JAN 29/92 - E. CHAN  (CONVERT HOLLERITH LITERALS TO ASCII)                                                                    
C     MAY 11/83 - R.LAPRISE.                                                                                                        
C     NOV 07/80 - J.D.HENDERSON                                                                                                     
C                                                                               D2                                                  
CGGDLON  - LONGITUDE DERIVATIVE OF A GRID SET                           1  1   GD1                                                  
C                                                                               D3                                                  
CAUTHOR  - J.D.HENDERSON                                                        D3                                                  
C                                                                               D3                                                  
CPURPOSE - COMPUTES LONGITUDE DERIVATIVE OF GLOBAL GAUSSIAN GRIDS               D3                                                  
C          IN FILE GGIN USING FINITE DIFFERENCES AND STORES THE                 D3                                                  
C          RESULT ON FILE GGOUT.                                                D3                                                  
C          THE VALUE COMPUTED IS 1./COS(LAT) * D(GG)/D(LON).                    D3                                                  
C                                                                               D3                                                  
CINPUT FILE...                                                                  D3                                                  
C                                                                               D3                                                  
C      GGIN  = GLOBAL GAUSSIAN GRIDS.                                           D3                                                  
C                                                                               D3                                                  
COUTPUT FILE...                                                                 D3                                                  
C                                                                               D3                                                  
C      GGOUT = LONGITUDE DERIVATIVES.                                           D3                                                  
C----------------------------------------------------------------------                                                             
C                                                                                                                                   
      IMPLICIT REAL (A-H,O-Z),                                                                                                      
     +INTEGER (I-N)                                                                                                                 
      COMMON/BLANCK/D(18528),DLAT(18528)                                                                                            
C                                                                                                                                   
      LOGICAL OK                                                                                                                    
      REAL*8 SL(96),CL(96),WL(96),WOSSL(96),RAD(96)                                                                                 
      COMMON/ICOM/ IBUF(8),IDAT(18528)                                                                                              
      DATA MAXX/18528/                                                                                                              
C---------------------------------------------------------------------                                                              
      NFF=3                                                                                                                         
      CALL JCLPNT(NFF,1,2,6)                                                                                                        
      REWIND 1                                                                                                                      
      REWIND 2                                                                                                                      
C                                                                                                                                   
C     * READ THE NEXT GRID FROM FILE GGIN.                                                                                          
C                                                                                                                                   
      NR=0                                                                                                                          
  140 CALL GETFLD2(1,D,NC4TO8("GRID"),-1,-1,-1,IBUF,MAXX,OK)                                                                        
      IF(.NOT.OK)THEN                                                                                                               
        IF(NR.EQ.0)THEN                                                                                                             
          CALL                                     XIT('GGDLON',-1)                                                                 
        ELSE                                                                                                                        
          WRITE(6,6010) NR                                                                                                          
          CALL                                     XIT('GGDLON',0)                                                                  
        ENDIF                                                                                                                       
      ENDIF                                                                                                                         
      IF(NR.EQ.0) WRITE(6,6025) IBUF                                                                                                
C - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - --                                                              
C     * FIRST RECORD ONLY...                                                                                                        
C     * GAUSSG COMPUTES GAUSSIAN LATITUDES, COSINES, ETC.(HEMISPHERIC).                                                             
C     * TRIGL CONVERTS THESE VECTORS TO GLOBAL (S TO N).                                                                            
C                                                                                                                                   
      IF(NR.GT.0) GO TO 190                                                                                                         
      NLON=IBUF(5)                                                                                                                  
      NLAT=IBUF(6)                                                                                                                  
      ILATH=NLAT/2                                                                                                                  
      CALL GAUSSG(ILATH,SL,WL,CL,RAD,WOSSL)                                                                                         
      CALL  TRIGL(ILATH,SL,WL,CL,RAD,WOSSL)                                                                                         
C - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - - --                                                              
C     * COMPUTE THE LONGITUDE DERIVATIVES.                                                                                          
C     * SAVE ON FILE GGOUT.                                                                                                         
C                                                                                                                                   
  190 IF(IBUF(5).NE.NLON) CALL                     XIT('GGDLON',-2)                                                                 
      IF(IBUF(6).NE.NLAT) CALL                     XIT('GGDLON',-3)                                                                 
      CALL GGDX2(DLAT,D,NLON,NLAT,RAD,CL)                                                                                           
C                                                                                                                                   
      CALL PUTFLD2(2,DLAT,IBUF,MAXX)                                                                                                
      IF(NR.EQ.0) WRITE(6,6025) IBUF                                                                                                
      NR=NR+1                                                                                                                       
      GO TO 140                                                                                                                     
C---------------------------------------------------------------------                                                              
 6010 FORMAT(' ',I6,' RECORDS READ')                                                                                                
 6025 FORMAT(' ',A4,I10,2X,A4,I10,4I6)                                                                                              
      END                                                                                                                           
