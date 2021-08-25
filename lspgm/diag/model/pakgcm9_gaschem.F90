      PROGRAM PAKGCM9
!     PROGRAM PAKGCM9 (OUTGCM,       NPAKSS,       NPAKGS,       NPAKEN,     
!    1                                                           OUTPUT,)    
!    2           TAPE1=OUTGCM,TAPE21=NPAKSS,TAPE22=NPAKGS,TAPE23=NPAKEN,     
!    3                                                     TAPE6=OUTPUT)     
!     ------------------------------------------------------------------     
!                                                                           
!     NOV 11/18 - S.KHARIN (DO NO PRINT IBUF IF NO RECORDS ARE FOUND).       
!     JUL 24/13 - K.VONSALZEN (USE npack = 1 FOR "PLA" VARIABLES, AND CHANGE   
!                              DEFAULT NPACK=4 TO npack = 2)                   
!     JUL 24/13 - K.VONSALZEN PREVIOUS VERSION PAKGCM8.
!                                                                            
!PAKGCM9 - SAVES SPECTRAL, GRID AND ENERGY OUTPUT FROM THE HYBRID GCM   1  3 
!                                                                            
!AUTHOR  - R. LAPRISE                                                        
!                                                                            
!PURPOSE - SEPARATES AND PACKS THE THREE KINDS OF HYBRID GCM RUN OUTPUT     
!          DATA (SPECTRAL, GRID, ENERGY) INTO THEIR RESPECTIVE HISTORY FILES.
!                                                                            
!          NOTE - SPECTRAL AND GRID FIELDS ARE PACKED, ENERGIES ARE NOT PACKED.
!                 "NPAKEN" FILE IS GENERATED ONLY IF THE CORRESPONDING FILE   
!                 FOR IT IS SPECIFIED ON THE PROGRAM CALL.                   
!                 GRID FIELDS ARE CONVERTED FROM MODEL INTERNAL CHAINED     
!                 S-N ALTERNATING QUARTETS TO REGULAR (S-N) ORDERING PRIOR 
!                 TO BEING WRITTEN.                                       
!                 SIMILARILY, SPEC FIELDS ARE CONVERTED FROM HIGH-LOW    
!                 ZONAL WAVENUMBER PAIRS INTO USUAL TRIANGULAR ORDER.   
!                                                                      
!INPUT FILE(S)...                                                     
!                                                                    
!      OUTGCM       = FILE CONTAINING ALL FIELDS SAVED BY THE LAST JOB OF THE
!                     HYBRID GCM.                                           
!                                                                          
!OUTPUT FILES...                                                          
!                                                                        
!      NPAKSS,GS,EN = PACKED HISTORY FILES OF SPECTRAL, GRID AND ENERGY WITH
!                     LATEST COMPUTED HYBRID GCM RUN FIELDS APPROPRIATELY  
!                     SEPARATED INTO THEM.                                
!                     (IF NOT EMPTY, ANY EXISTING RECORDS WILL GET OVERWRITTEN)
!-------------------------------------------------------------------------    

      use diag_sizes, only : SIZES_LMTP1,
     &                       SIZES_LONP1,
     &                       SIZES_MAXLEV,
     &                       SIZES_NTRAC,
     &                       SIZES_NWORDIO

      IMPLICIT REAL (A-H,O-Z),
     +INTEGER (I-N)
      integer, parameter :: MAXX =
     & (SIZES_LONP1+1)*SIZES_MAXLEV*(4+SIZES_NTRAC)*SIZES_NWORDIO

      INTEGER LSR(2,SIZES_LMTP1+1)
      LOGICAL OK                 

      INTEGER KT(3),NREC(3),NPAK(3),IBUFS(8,3)

      COMMON/BLANCK/ F((SIZES_LONP1+1)*SIZES_MAXLEV*(4+SIZES_NTRAC)),
     & G((SIZES_LONP1+1)*SIZES_MAXLEV*(4+SIZES_NTRAC))
      COMMON/BUFCOM/ IBUF(8),IDAT(MAXX)
!----------------------------------------------------------------------

      KT(1)=NC4TO8("SPEC")
      KT(2)=NC4TO8("GRID")
      KT(3)=NC4TO8("ENRG")

      NFIL=5
      CALL JCLPNT (NFIL,1,21,22,23,6)
                                    

!     * RETURNED BY "JCLPNT", THEN ADJUST "NKIND" VARIABLE ACCORDINGLY.                                                             
      if ( NFIL.LT.4) CALL XIT('PAKGCM9',-1)

      if ( NFIL.LT.5) THEN
        NKIND=2
      ELSE
        NKIND=3
      ENDIF
!
!     * SETUP FOR EACH "KIND" AND ITS RESPECTIVE OUTPUT FILE.

      DO 100 N=1,NKIND
       NREC(N)= 0
       NPAK(N)= 20+N
       REWIND   NPAK(N)
  100 CONTINUE

!     * PROCESS THE INPUT DATA RECORDS.

      REWIND 1
      NRECS = 0
      NSP=0
 
!     * PROCESS INPUT FIELDS AND WRITE SELECTED ONES TO THE APPROPRIATE
!     * OUTPUT FILE.

  210 CALL RECGET(1,-1,-1,-1,-1,IBUF,MAXX,OK)
      if(.NOT.OK) GO TO 400
      NRECS=NRECS+1

!     ****************************
!     * SKIP "DATA" NAMED RECORDS.
!     ****************************

      if(IBUF(3).EQ.NC4TO8("DATA")) GO TO 210
 
!     ********************************************************
!     * CHECK "ENRG" KIND RECORDS AND PROCESS IF REQUESTED ...
!     ********************************************************

  if(IBUF(1).EQ.KT(3)) THEN
    N=3
    if(NKIND.LT.3) THEN

!         * SKIP IF "ENRG" IS NOT ASKED FOR...

      GO TO 210
    ELSE
      NREC(N)=NREC(N)+1

!     * SET DEFAULT PACKING DENSITY FOR MATCHING RECORDS.
      npack = 1
 
!     * UNPACK THE FIELD ONLY IF THE PACKING DENSITY IS CHANGED,
!     * OTHERWISE WRITE THE READ DATA OUT WITHOUT INVOKING THE PACKER ROUTINES.
      if(IBUF(8).NE.NPACK) THEN

!     * "UNPACK" THE FIELD...
        CALL RECUP2(F,IBUF)
        IBUF(8)=NPACK
        GO TO 270

      ELSE
!     * PRESERVE THE LABEL OF THE FIRST MATCHING RECORD
!     * TO BE DISPLAYED AT THE END TO THE STANDARD OUTPUT FILE.
        if(NREC(N).EQ.1 ) THEN
          DO I=1,8
            IBUFS(I,N)=IBUF(I)
          ENDDO
        ENDIF
 
        CALL RECPUT(NPAK(N),IBUF)
        GO TO 210
      ENDIF
    ENDIF
  ENDIF
 
!     ************************
!     * "SPEC" KIND RECORDS...
!     ************************

  if(IBUF(1).EQ.KT(1)) THEN
    N=1
    NREC(N)=NREC(N)+1

!   * SET DEFAULT PACKING DENSITY FOR MATCHING RECORDS. CALCULATE SPECTRAL 
!   * TRIANGLE INFORMATION (INVARIANT SO ONLY NEED TO DO THIS ONCE).
    npack = 2
    if(NSP.EQ.0) CALL DIMGT(LSR,LA,LR,LM,KTR,IBUF(7))
    NSP=1

!   * CONVERT ORDERED LOW-HIGH ZONAL WAVENUMBER PAIRS TO USUAL
!   * SPECTRAL TRIANGLE ORDER, IE (1,LM,2,LM-1...) -> (1,2,...LM-1,LM).
    CALL RECUP2(G,IBUF)
    IBUF(8)=NPACK
    CALL REC2TRI (F,G,LA,LSR,LM)

    if(IBUF(3).EQ.NC4TO8("LNSP")) THEN
!     * CONVERT LOG OF SURFACE PRESSURE LNSP FROM PA TO MB.
      IBUF(4)=1
      F(1)=F(1)-LOG(100.E0)*SQRT(2.E0)
    ENDIF
    GO TO 270
  ENDIF
 
! *********************************************************
! * OTHER RECORDS, INCLUDING "GRID" KIND, NOT MATCHING ANY
! * OF THE ABOVE TYPES.
! *********************************************************
  N=2
  NREC(N)=NREC(N)+1

! * SET DEFAULT PACKING DENSITY FOR MATCHING RECORDS.
  npack = 2
  NAME=IBUF(3)

  if (name==nc4to8("PVEG") .or. name==nc4to8("SVEG") .or.
      name==nc4to8("SOIL") .or. name==nc4to8("PBLT") .or.
      name==nc4to8("  GC") .or. name==nc4to8(" TCV") .or.
      name==nc4to8("WTAB") .or. name==nc4to8("SUNL")) npack = 1

  if (name==nc4to8("CF01") .or. name==nc4to8("CF02") .or.
      name==nc4to8("CF03") .or. name==nc4to8("CF04")) npack = 1

  if (name==nc4to8("OT01") .or. name==nc4to8("OT02") .or.
     1   name==nc4to8("OT03") .or. name==nc4to8("OT04") .or.
     2   name==nc4to8("OT05") .or. name==nc4to8("OT06") .or.
     3   name==nc4to8("OT07") .or. name==nc4to8("OT08") .or.
     4   name==nc4to8("OT09") .or. name==nc4to8("OT10") .or.
     5   name==nc4to8("OT11") .or. name==nc4to8("OT12") .or.
     6   name==nc4to8("OT13") .or. name==nc4to8("OT14") .or.
     7   name==nc4to8("OT15") .or. name==nc4to8("OT16") .or.
     8   name==nc4to8("OT17") .or. name==nc4to8("OT18") .or.
     9   name==nc4to8("OT19") .or. name==nc4to8("OT20")) npack = 1
      if(name==nc4to8("OT21") .or. name==nc4to8("OT22") .or.
     1   name==nc4to8("OT23") .or. name==nc4to8("OT24") .or.
     2   name==nc4to8("OT25") .or. name==nc4to8("OT26") .or.
     3   name==nc4to8("OT27") .or. name==nc4to8("OT28") .or.
     4   name==nc4to8("OT29") .or. name==nc4to8("OT30") .or.
     5   name==nc4to8("OT31") .or. name==nc4to8("OT32") .or.
     6   name==nc4to8("OT33") .or. name==nc4to8("OT34") .or.
     7   name==nc4to8("OT35") .or. name==nc4to8("OT36") .or.
     8   name==nc4to8("OT37") .or. name==nc4to8("OT38") .or.
     9   name==nc4to8("OT39") .or. name==nc4to8("OT40")) npack = 1
      if(name==nc4to8("OT41") .or. name==nc4to8("OT42") .or.
     1   name==nc4to8("OT43") .or. name==nc4to8("OT44") .or.
     2   name==nc4to8("OT45") .or. name==nc4to8("OT46") .or.
     3   name==nc4to8("OT47") .or. name==nc4to8("OT48") .or.
     4                               name==nc4to8("OT49")) npack = 1

      if(name==nc4to8(" PCP") .or. name==nc4to8("  GT") .or.
     1   name==nc4to8(" SIC") .or. name==nc4to8(" SNO") .or.
     2   name==nc4to8(" HFS") .or. name==nc4to8(" QFS") .or.
     3   name==nc4to8(" UFS") .or. name==nc4to8("OUFS") .or.
     4   name==nc4to8(" VFS") .or. name==nc4to8("OVFS") .or.
     5   name==nc4to8(" BEG") .or. name==nc4to8("OBEG") .or.
     6   name==nc4to8(" BWG") .or. name==nc4to8("OBWG") .or.
     7   name==nc4to8("  FN") .or. name==nc4to8("  ZN")) npack = 2

      if(name==nc4to8("VOAE") .or. name==nc4to8("VBCE") .or.
     1   name==nc4to8("VASE") .or. name==nc4to8("VMDE") .or.
     2   name==nc4to8("VSSE") .or. name==nc4to8("VOAW") .or.
     3   name==nc4to8("VBCW") .or. name==nc4to8("VASW") .or.
     4   name==nc4to8("VMDW") .or. name==nc4to8("VSSW") .or.
     5   name==nc4to8("VOAD") .or. name==nc4to8("VBCD") .or.
     6   name==nc4to8("VASD") .or. name==nc4to8("VMDD") .or.
     7   name==nc4to8("VSSD") .or. name==nc4to8("VOAG") .or.
     8   name==nc4to8("VBCG") .or. name==nc4to8("VASG") .or.
     9   name==nc4to8("VMDG") .or. name==nc4to8("VSSG") .or.
     1   name==nc4to8("VOAC") .or. name==nc4to8("VBCC") .or.
     2   name==nc4to8("VASC") .or. name==nc4to8("VMDC") .or.
     3   name==nc4to8("VSSC") .or. name==nc4to8("VASI") .or.
     4   name==nc4to8("VAS1") .or. name==nc4to8("VAS2") .or.
     5   name==nc4to8("VAS3")) npack = 1

! Additional fields for gas-phase chemistry.
! Chemical concentration fields:
  if (name==nc4to8("  O3") .or. name==nc4to8("O3SF") .or.  &
      name==nc4to8("  HH") .or. name==nc4to8("  O1") .or.  &
      name==nc4to8("  OO") .or. name==nc4to8("  H1") .or.  &
      name==nc4to8("  H2") .or. name==nc4to8("  M2") .or.  &
      name==nc4to8("SHNO") .or. name==nc4to8("SH2O")) npack = 2

  if (name==nc4to8("  N1") .or. name==nc4to8("  N2")) npack = 1

! Vertically integrated 2-D fields of chemical diagnostics.
  if (name==nc4to8("LT01") .or. name==nc4to8("LT02") .or.
      name==nc4to8("LT03") .or. name==nc4to8("LT04") .or.
      name==nc4to8("LT05") .or. name==nc4to8("LT06") .or.
      name==nc4to8("LT07") .or. name==nc4to8("LT08") .or.
      name==nc4to8("LT09") .or. name==nc4to8("LT10") .or.
      name==nc4to8("LT11") .or. name==nc4to8("LT12") .or.
      name==nc4to8("LT13") .or. name==nc4to8("LT14") .or.
      name==nc4to8("LT15") .or. name==nc4to8("LT16") .or.
      name==nc4to8("LT17") .or. name==nc4to8("LT18") .or.
      name==nc4to8("LT19") .or. name==nc4to8("LT20")) npack = 1

  if (name==nc4to8("LT21") .or. name==nc4to8("LT22") .or.
      name==nc4to8("LT23") .or. name==nc4to8("LT24") .or.
      name==nc4to8("LT25") .or. name==nc4to8("LT26") .or.
      name==nc4to8("LT27") .or. name==nc4to8("LT28") .or.
      name==nc4to8("LT29") .or. name==nc4to8("LT30") .or.
      name==nc4to8("LT31") .or. name==nc4to8("LT32")) npack = 1

  if (name==nc4to8("LS01") .or. name==nc4to8("LS02") .or.
      name==nc4to8("LS03") .or. name==nc4to8("LS04") .or.
      name==nc4to8("LS05") .or. name==nc4to8("LS06") .or.
      name==nc4to8("LS07") .or. name==nc4to8("LS08") .or.
      name==nc4to8("LS09") .or. name==nc4to8("LS10") .or.
      name==nc4to8("LS11") .or. name==nc4to8("LS12") .or.
      name==nc4to8("LS13") .or. name==nc4to8("LS14") .or.
      name==nc4to8("LS15") .or. name==nc4to8("LS16") .or.
      name==nc4to8("LS17") .or. name==nc4to8("LS18") .or.
      name==nc4to8("LS19") .or. name==nc4to8("LS20")) npack = 1

  if (name==nc4to8("LS21") .or. name==nc4to8("LS22") .or.
      name==nc4to8("LS23") .or. name==nc4to8("LS24") .or.
      name==nc4to8("LS25") .or. name==nc4to8("LS26")) npack = 1

! Lightning diagnostics (2-D)
  if (name==nc4to8("ELNI") .or. name==nc4to8("ELCG") .or.
      name==nc4to8("ELCC")) npack = 1

! 2-D accumulated flux diagnostics
  if (name==nc4to8("WF01") .or. name==nc4to8("WF02") .or.
      name==nc4to8("WF03") .or. name==nc4to8("WF04") .or.
      name==nc4to8("WF05") .or. name==nc4to8("WF06")) npack = 1

! 3-D accumulated chemical diagnostics
  if (name==nc4to8("CH01") .or. name==nc4to8("CH02") .or.
      name==nc4to8("CH03") .or. name==nc4to8("CH04") .or.
      name==nc4to8("CH05") .or. name==nc4to8("CH06") .or.
      name==nc4to8("CH07") .or. name==nc4to8("CH08") .or.
      name==nc4to8("CH09") .or. name==nc4to8("CH10") .or.
      name==nc4to8("CH11") .or. name==nc4to8("CH12") .or.
      name==nc4to8("CH13")) npack = 2

!     * "UNPACK" THE FIELD...
      CALL RECUP2(G,IBUF)

!     * CONVERT FROM MODEL INTERNAL FORMAT TO "REGULAR" GRID.
!     * NOTE THAT NO GRID CONVERSION IS DONE IF IBUF(7).NE.0 SINCE THIS
!     * SPECIAL FLAG IS SET ONLY FOR S/L FIELDS OR RCM.
!     * RESET IBUF(7) TO ZERO IF S/L FIELD SO THAT DIAGNOSTICS WILL WORK
!     * (FOR INSTANCE, "CMPLBL" OF TRANSFORMED TEMPERATURE FROM SPECTRAL
!     * VERSUS S/L MOISTURE). THIS IS NOT DONE FOR THE RCM CASES.

      if(IBUF(7).EQ.0)
        CALL CGTORG (F,G,IBUF(5),IBUF(6))
      ELSE
        DO I=1,IBUF(5)*IBUF(6)
          F(I)=G(I)
        ENDDO
        if(IBUF(7).EQ.10) IBUF(7)=0
      ENDIF
      IBUF(8)=NPACK
  270 CONTINUE
                                                      
!     * PRESERVE THE LABEL OF THE FIRST MATCHING RECORD
!     * TO BE DISPLAYED AT THE END TO THE STANDARD OUTPUT FILE.

      if(NREC(N).EQ.1 ) THEN
        DO I=1,8
          IBUFS(I,N)=IBUF(I)
        ENDDO
      ENDIF
 
      CALL PUTFLD2 (NPAK(N),F,IBUF,MAXX)
      GO TO 210
 
  400 CONTINUE
 
!     * ABORT ON EMPTY INPUT FILE.
 
      if(NRECS.EQ.0) THEN
        WRITE(6,6000)
        CALL XIT('PAKGCM9',-2)
      ENDIF

!     *********************************************************
!     * FOR EACH KIND; DISPLAY THE LABEL OF THE FIRST PROCESSED
!     *                RECORD AND THE NUMBER OF RECORDS ADDED.
!     *********************************************************
 
      WRITE(6,6010) NRECS
      write(6,*) "MARKER: found file pakgcm9_gaschem"
      DO N=1,NKIND
        if(NREC(N).GT.0)WRITE(6,6030) (IBUFS(I,N),I=1,8)
        WRITE(6,6020) KT(N),NREC(N)
      ENDDO
      CALL XIT('PAKGCM9',0)
!--------------------------------------------------------------------                                                              
 6000 FORMAT (' EMPTY INPUT FILE ...')
 6010 FORMAT (' PROCESSED A TOTAL OF ',I9,' INPUT RECORDS,',
     1        ' AND WROTE:',/)
 6020 FORMAT (' ',A4,' RECORDS =',I9)
 6030 FORMAT (' ',50X,A4,I10,1X,A4,I10,4I6)
      END
