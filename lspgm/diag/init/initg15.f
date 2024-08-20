      PROGRAM INITG15                                                   
C     PROGRAM INITG15 (ICTL,   FWAT,   FLKU,    FLKR,   SOIL_DATA,              I2
C    1                 VEG,    GLACF,  OROGWD,  SOCI,   LLPHYS, SOIL_START,     I2
C    2                 FWATN,  GGPHYS,                                          I2
C    3                 INPUT,  OUTPUT                                   )       I2                                                  
C    * INPUT:
C    4        TAPE99=ICTL,      TAPE88=FWAT,   TAPE77=FLKU,  TAPE66=FLKR,                                                               
C    5        TAPE55=SOIL_DATA, TAPE44=VEG, TAPE33=GLACF, TAPE22=OROGWD,
C    6        TAPE11=SOCI,      TAPE10=LLPHYS,  TAPE9=SOIL_START,
C    * OUTPUT:
C    7        TAPE1=FWATN,      TAPE2=GGPHYS,      
C    8        TAPE5=INPUT, TAPE6=OUTPUT)                                                             
C     ----------------------------------------------------------------          I2                                                  
C
C     APR 19/2024 - M.LAZARE.  NEW VERSION FOR CLASSIC:                         I2
C                              - References to unused {ALSW,ALLW} removed.      I2      
C                              - Calling order revised in association with      I2
C                                changes to `inphys20`.                         I2      
C                              - High-res mask is obtained from high-res        I2
C                                soil_data and glacier fields, rather than      I2      
C                                read-in as input from results of `lpcrev2.f`.  I2
C                              - This is used to area-average soil-related      I2
C                                fields.                                        I2      
C                              - Another high-res mask, MASKW, is defined       I2
C                                as a true "land/water" mask which includes     I2
C                                glaciers as land. This is used to area-average I2
C                                initial fields {GT,SNO,SICN,SIC}.              I2
C                              - Unresolved and resolved lake SICN and SIC are  I2
C                                initialized to zero.                           I2      
C                              - CLASSIC 20-level soil info used, taken from    I2
C                                `psizes_19.F90` in `glue`.                     I2 
C                              - Only low-res SAND field has integer flags.     I2
C                              - SICN and SIC set to zero if lake fraction      I2
C                                (resolved or non-resolved) is non-zero.        I2                              
C                              - Simplify reduction for {SAND,CLAY,ORGM}.       I2
C                              - Read in "orgm_threshold" to set the "-2" flag  I2
C                                for organic matter. Also "dpth_max" to control I2
C                                maximum depth of soil for use in CLASSIC.      I2      
C                                Also "glac_lowbnd" for onset fraction for glac.I2
C                              - Use new grid slice fields for {SAND,CLAY,ORGM} I2
C                                to write-out, in a new separate do-loop over   I2
C                                levels, after being used to modify DPTH, so    I2
C                                that order read-in in `getgg14.F90` is kept.   I2      
C                                NOTE THAT "NTLDX=1" IS USED FOR THE NUMBER OF  I2
C                                TILES IN THE GRID SIZE, AND ROUTINE ABORTS IF  I2
C                                "NTLD" READ-IN IS GREATER THAN THIS.           I2      
C                              - Use new ICHOICE=5 option for CLASSIC fields    I2
C                                with missing (SPVAL=1.e38) values (not GICN!). I2
C     FEB 15/20 - M. LAZARE.   - POST CMIP6 REVISED VERSION.                    I2
C                              - MODIFIED WATER FRATION WRITTEN OUT ("FWATN").  I2
C                              - REMOVED MONTHLY {GT,SICN,SIC} (NOW DONE IN     I2
C                                COUPLER).                                      I2
C                              - ADD IN CAPABILITY OF REDEFINING LAND POINTS    I2      
C                                AS ROCK FOR ISLANDS NOT IN GLC2000 DATASET.    I2
C                              - GETS "NLPTS" FROM GGFILL->HRTOLR5 AND USES     I2
C                                THIS INSTEAD OF "NBADPTS".                     I2
C                              - HRTOLR4->HRTOLR5 WITH EXTRA ARGUMENTS.         I2
C                              - {LONBAD,LATBAD} REMOVED.                       I2
C     NOV 29/16 - M. LAZARE. - NEW VERSION FOR GCM19:                           I2
C                              - READS IN INLAND LAKE INFORMATION FROM FILE     I2
C                                "FLKU" (UNIT 55) AND "FLKR" (UNIT 44).         I2
C                                THIS INCLUDES ZERO (FOR NOW) FIELDS OF         I2
C                                "LLAK" AND "BLAK" FOR DIANA'S LAKE MODEL.      I2
C                              - READS IN (OPTIONALLY) NEMO FRACTIONAL          I2
C                                OCEAN MASK (IBUF(3)="SRCF") AND INCORPORATE    I2
C                                THIS INTO USUAL METHODOLOGY.                   I2
C                                NEW LO-RES ARRAY "FWAT" ADDED.                 I2
C                              - FUDGE-IN SOIL DATA FOR POINTS WHICH AREN'T     I2
C                                ABLE TO BE INITIALIZED IN THE USUAL FASHION,   I2
C                                FOR NOW.                                       I2
C                              - SET MASK=2 WHEN FLKR.NE.0.                     I2
C                              - PREVIOUS REFERENCES TO "LICN" CHANGED TO       I2
C                                "GICN", SINCE "LICN" NOW USED FOR LAKE ICE     I2
C                                CONCENTRATION.                                 I2
C                              - ADD "LIC" AND "LICN" NEW FIELDS TO OUTPUT      I2
C                                FILE. THESE ARE DONE LIKE THEIR SEA-ICE        I2
C                                COUNTERPARTS, EXCEPT THAT THE LAKE MASK IS     I2
C                                USED.                                          I2
C     MAY 26/14 - M. LAZARE. - PREVIOUS VERSION INITG13 FOR GCM18:              I2                                                  
C                              - REMOVE CALCULATION AND WRITING-OUT OF          I2                                                  
C                                FAREPAT (NOW DONE IN INIT12 COMMON DECK).      I2                                                  
C                              - PROCESSES NEW SOIL COLOUR INDEX FILE (SOCI).   I2                                                  
C                                THIS IS DONE AT THE BEGINNING BECAUSE THE      I2                                                  
C                                RESOLUTION IS DIFFERENT FROM THE OTHERS.       I2                                                  
C                              - READS IN {NTLD,NTLK,NTWT,IFLM} FROM            I2                                                  
C                                CONTROL FILE (FROM NEW VERSION ICNTRLD)        I2                                                  
C                                AND USES THESE TO DEFINE NECESSARY FIELDS      I2                                                  
C                                TO SUPPORT GENERALIZED TILING AND FRACTIONAL   I2                                                  
C                                LAND MASK.                                     I2                                                  
C                              - READ IN NEW FIELDS "FLAK" AND "LICN"           I2                                                  
C                                FROM NEW "LPCREV2", CONVERT TO FRACTION        I2                                                  
C                                ("FLAK" AND "LICN", RESPECTIVELY, AND          I2                                                  
C                                OUTPUT TO AN FILE.                             I2                                                  
C                              - ALSO OUTPUT FRACTION OF LAND FROM HIGH-RES     I2                                                  
C                                LAND MASK ("FLND").                            I2                                                  
C                              - "GICN" FIELD USED TO SET GLACIER FLAGS         I2                                                  
C                                (IE FROM GLC2000) INSTEAD OF SOILS DATA FLAG.  I2                                                  
C                              - "FLKU" AND "FLKR" SET TO ZERO IF NTLK=0.       I2                                                  
C                              - ENSURE FRACTIONAL LAKE AND WATER DO NOT        I2                                                  
C                                CO-EXIST, SO THAT THERE IS NO ISSUE WITH       I2                                                  
C                                DEFINING FRACTIONAL ICE IF IT EXISTS.          I2                                                  
C                                IN THAT CASE, THE FRACTIONAL LAKE IS           I2                                                  
C                                ASSIGNED TO OCEAN.                             I2                                                  
C     MAR 24/09 - M. LAZARE.   PREVIOUS VERSION INITG12 FOR GCM15G+                                                                 
C                              - ADDED "PHIS" FIELD PROCESSING.                                                                     
C                              - USE "-1" FOR IBUF(1-4) IN READING "MASK" RECORDS.                                                  
C                              - HIGHER INPUT RESOLUTION UP TO 1/12X1/12.                                                           
C                              - UNUSED FIELDS REMOVED: PHIS,ENV.                                                                   
C                              - SINCE INPUT VEG FIELD DOESN'T HAVE                                                                 
C                                VALUES OVER ANTARCTICA (WE WERE ABLE TO                                                            
C                                FUDGE IN VALUES USING SCRIPPS TOPGORAPHY                                                           
C                                PREVIOUSLY AT 1X1), THE ROUTINE HRTOLR4                                                            
C                                IS TRICKED WITH A TEMPORARY LOW-RES LAND                                                           
C                                MASK WHICH HAS NO LAND THERE; REPRESENTATIVE                                                       
C                                VALUES FOR EACH FIELD ARE PUT BACK THERE                                                           
C                                SUBSEQUENTLY.                                                                                      
C                              - CALLS NEW HRTOLR4, REMOVING IGRID AND                                                              
C                                PASSING IN ADDED WORK ARRAYS: LONM,LONP,                                                           
C                                LATM, LATP, TO CORRECT AREA-AVERAGING AROUND                                                       
C                                EDGES OF LOW-RES GRID SQUARE.                                                                      
C     FEB 20/06 - M. LAZARE. - PREVIOUS VERSION INITG11.                                                                            
C     MAY 14/04 - M. LAZARE. - PREVIOUS VERSION INITG10.                                                                            
C                                                                               I2                                                  
CINITG14 - GRID PHYSICS INITIALIZATION PROGRAM FOR GCM18+               2  1 C  I1                                                  
C                                                                               I3                                                  
CAUTHOR  - M.LAZARE                                                             I3                                                  
C                                                                               I3                                                  
CPURPOSE - CONVERTS HIGH-RESOLUTION LAT-LONG SURFACE PHYSICS GRIDS TO           I3                                                  
C          GAUSSIAN GRIDS.                                                      I3                                                  
C          NOTE - ALL INITIAL SURFACE FIELDS ARE AT 0.05x0.05 DEGREE OFFSET     I3                                                  
C                 RESOLUTION. 
C                                                                               I3                                                  
C                 INITIAL FIELDS AT HIGH DEGREE RESOLUTION ARE EITHER           I3                                                  
C                 AREA-AVERAGED (CONTINUOUS) OR THEIR MOST-FREQUENTLY           I3                                                  
C                 OCCURRING VALUE IN THE MODEL-RESOLUTION GRID SQUARE           I3                                                  
C                 CHOSEN (DISCRETE-VALUED) USING THE SUBROUTINE HRTOLR5.        I3                                                  
C                                                                               I3                                                  
CINPUT FILES...                                                                 I3                                                  
C                                                                               I3                                                  
C      ICTL   = CONTAINS GLOBAL LAT-LONG GRIDS WHICH ARE READ AND               I3                                                  
C               HORIZONTALLY SMOOTHED TO GLOBAL GAUSSIAN GRIDS. THE LAT-        I3                                                  
C               LONG GRIDS MAY BE IN ANY ORDER ON THIS FILE.                    I3                                                  
C                                                                               I3                                                  
C      FWAT   = NEMO FRACTIONAL MASK.                                           I3
C      SOIL_DATA = SOIL INVARIANT DATA {SAND,CLAY,ORGM,DPTH}.                   I3
C      SOIL_START = SOIL STARTING DATA {TG,THLQ,THIC}.                          I3        
C                                                                               I3
C      VEG    = GLC2000 DATASET.                                                I3                                                  
C      GLACF  = GLACIER FRACTION.                                               I3
C                                                                               I3
C      OROGWD = CONTAINS THE 6 FIELDS (SD,GAM,PSI,ALPH,DELT,SIGX) DIRECTLY AT    I3                                                  
C               THE MODEL RESOLUTION IN SUPPORT OF NEW OROGRAPHIC GWD SCHEME.   I3                                                  
C                                                                               I3                                                  
C      SOCI   = SOIL COLOUR INDEX FILE AND ASSOCIATED MASK AT 0.05 DEGREE.      I3                                                  
C                                                                               I3
C      FLKU   = UNRESOLVED INLAND LAKE INFORMATION FILE.                        I3       
C      FLKR   = RESOLVED   INLAND LAKE INFORMATION FILE.                        I3
C                                                                               I3                                                  
C      LLPHYS = OFFSET LAT-LONG PHYSICS GRIDS FOR DAY 1 (GT,SNO,SIC,SICN).      I3                                                  
C                                                                               I3                                                  
C      NOTE THAT IN THE FOLLOWING, A "*" IN COLUMN 4 INDICATES THAT THE         I3                                                  
C      FIELD CONTAINS "ICAN" GRIDS, I.E. ONE FOR EACH VEGETATION TYPE.          I3                                                  
C      TWO ADJACENT STARS INDICATE THAT THE FIELD CONTAINS "ICANP1" =           I3                                                  
C      ICAN+1 GRIDS, I.E. AN EXTRA ONE FOR URBAN. CURRENTLY, ICAN=4.            I3                                                  
C      IN ADDITION, THREE ADJACENT STARTS INDICATE THAT THE FIELD               I3                                                  
C      CONTAINS "IGND" GRIDS, I.E. ONE FOR EACH SOIL LAYER.                     I3                                                  
C      THESE DEFINE THE FOLLOWING CANOPY TYPES:                                 I3                                                  
C                                                                               I3                                                  
C           CLASS 1: TALL CONIFEROUS.                                           I3                                                  
C           CLASS 2: TALL BROADLEAF.                                            I3                                                  
C           CLASS 3: ARABLE AND CROPS.                                          I3                                                  
C           CLASS 4: GRASS, SWAMP AND TUNDRA (I.E. OTHER).                      I3                                                  
C           CLASS 5: URBAN (ONLY FOR FCAN,LNZ0,AVW,AIW).                        I3                                                  
C                                                                               I3                                                  
C      FINALLY, A "T" IN THE OUTPUT VARIABLES INDICATES THAT THE FIELD          I3                                                  
C      HAS MULTIPLE TILES. LAND-ONLY FIELDS HAVE "NTLD" TILES,                  I3                                                  
C      LAKE-ONLY FIELDS HAVE "NTLK" TILES AND WATER/ICE FIELDS HAVE             I3                                                  
C      "NTWT" TILES. THE FIELDS {GT,SNO} EXIST ACROSS ALL TILES AND             I3                                                  
C      THEREFORE HAVE (NLTD+NTLK+NTWT) TILES.                                   I3                                                  
C                                                                               I3                                                  
C      NAME            VARIABLE                   UNITS                         I3                                                  
C      ----            --------                   -----                         I3                                                  
C                                                                               I3                                                  
C  **   AIW   WEIGHTED NEAR-IR CANOPY ALBEDO    PERCENTAGE                      I3                                                  
C  **   AVW   WEIGHTED VISIBLE CANOPY ALBEDO    PERCENTAGE                      I3                                                  
C      BLAK   EXTINCTION COEFFICIENT OF LAKE    M-1                             I3                                                  
C  *** CLAY   PERCENTAGE OF CLAY IN SOIL LAYER  PERCENTAGE                      I3                                                  
C  *   CMAS   CANOPY MASS                       KG/M**2                         I3                                                  
C      DPTH   DEPTH OF SOIL                     METRES                          I3                                                  
C  **  FCAN   AREAL FRACTION OF CANOPY TYPE     FRACTION                        I3                                                  
C      FLKU   UNRESOLVED INLAND LAKE FRACTION   FRACTION                        I3                                                  
C      FLKR   RESOLVED   INLAND LAKE FRACTION   FRACTION                        I3
C        GT   GROUND TEMPERATURE (IDAY ONLY)    DEG K                           I3                                                  
C  *   LAMN   MINIMUM LEAF AREA INDEX               -                           I3                                                  
C  *   LAMX   MAXIMUM LEAF AREA INDEX               -                           I3                                                  
C      LDPT   DEPTH OF INLAND LAKE              METRES                          I3                                                  
C      LLAK   LENGTH OF INLAND LAKE             METRES                          I3                                                  
C  **  LNZ0   LN OF SURFACE ROUGHNESS LENGTH        -                           I3                                                  
C      GICN   PORTION OF LAND ICE (GLACIER)     FRACTION                        I3                                                  
C  *** ORGM   PERCENTAGE OR ORGM IN LAYER       PERCENTAGE                      I3
C  *   ROOT   CANOPY ROOTING DEPTH              METRES                          I3                                                  
C  *** SAND   PERCENTAGE OF SAND IN SOIL LAYER  PERCENTAGE                      I3                                                  
C       SIC   SEA ICE AMOUNT                    KG/M**2                         I3                                                  
C      SICN   AMIP2 SEA ICE CONCENTRATION       PERCENT                         I3                                                  
C       SNO   SNOW DEPTH (IDAY ONLY)            KG/M**2 = MM WATER DEPTH        I3                                                  
C      SOCI   SOIL COLOUR INDEX                                                 I3                                                  
C       SST   AMIP2 SEA-SURFACE TEMPERATURE     DEGK                            I3                                                  
C  ***   TG   SOIL TEMPERATURE  (IDAY ONLY)     DEGK                            I3                                                  
C  *** THIC   SOIL FROZEN WATER (IDAY ONLY)     FRACTION OF TOTAL VOLUME        I3                                                  
C  *** THLQ   SOIL LIQUID WATER (IDAY ONLY)     FRACTION OF TOTAL VOLUME        I3                                                  
C                                                                               I3                                                  
COUTPUT FILE...                                                                 I3                                                  
C                                                                               I3                                                  
C      GGPHYS = GAUSSIAN GRID SURFACE PHYSICS FIELDS:                           I3                                                  
C                                                                               I3                                                  
C      NAME            VARIABLE                   UNITS                         I3                                                  
C      ----            --------                   -----                         I3                                                  
C                                                                               I3                                                  
C  **   AIW T WEIGHTED NEAR-IR CANOPY ALBEDO    FRACTION                        I3                                                  
C  **   AVW T WEIGHTED VISIBLE CANOPY ALBEDO    FRACTION                        I3                                                  
C      BLAK   EXTINCTION COEFFICIENT OF LAKE    M-1                             I3                                                  
C  *** CLAY T PERCENTAGE OF CLAY IN SOIL LAYER  PERCENTAGE                      I3                                                  
C  *   CMAS T CANOPY MASS                       KG/M**2                         I3                                                  
C      DPTH T DEPTH OF SOIL                     METRES                          I3                                                  
C      FARE   AREAL FRACTION OF TILE            FRACTION                        I3                                                  
C  **  FCAN T AREAL FRACTION OF CANOPY TYPE     FRACTION                        I3                                                  
C      FLKU   UNRESOLVED INLAND LAKE FRACTION   FRACTION                        I3                                                  
C      FLKR   RESOLVED   INLAND LAKE FRACTION   FRACTION                        I3
C      FLND   AREAL FRACTION OF LAND            FRACTION                        I3                                                  
C      GICN   AREA FRACTION OF LAND GLACIER     FRACTION                        I3                                                  
C        GT   GROUND TEMPERATURE (IDAY ONLY)    DEG K                           I3                                                  
C  *   LAMN T MINIMUM LEAF AREA INDEX               -                           I3                                                  
C  *   LAMX T MAXIMUM LEAF AREA INDEX               -                           I3                                                  
C      LDPT   DEPTH OF INLAND LAKE              METRES                          I3                                                  
C       LIC   LAKE ICE AMOUNT                   KG/M**2                         I3                                                  
C      LICN   AMIP2 LAKE ICE CONCENTRATION      FRACTION                        I3                                                  
C      LLAK   LENGTH OF INLAND LAKE             METRES                          I3                                                  
C  **  LNZ0 T LN OF SURFACE ROUGHNESS LENGTH        -                           I3                                                  
C  *** ORGM T PERCENTAGE OF ORGM IN SOIL LAYER  PERCENTAGE                      I3                                                  
C      PHIS   SFC GEOPOTENTIAL ON MODEL GRID    GPM                             I3                                                  
C  *   ROOT T CANOPY ROOTING DEPTH              METRES                          I3                                                  
C  *** SAND T FRACTION OF SAND IN SOIL LAYER    PERCENTAGE                      I3                                                  
C       SIC   SEA ICE AMOUNT                    KG/M**2                         I3                                                  
C      SICN   AMIP2 SEA ICE CONCENTRATION       FRACTION                        I3                                                  
C       SNO   SNOW DEPTH (IDAY ONLY)            KG/M**2 = MM WATER DEPTH        I3                                                  
C  *** TBAR T SOIL TEMPERATURE  (IDAY ONLY)     DEGK                            I3                                                  
C  *** THIC T SOIL FROZEN WATER (IDAY ONLY)     FRACTION OF TOTAL VOLUME        I3                                                  
C  *** THLQ T SOIL LIQUID WATER (IDAY ONLY)     FRACTION OF TOTAL VOLUME        I3                                                  
C        ZS   SURFACE HEIGHT ON ANALYSIS GRID   METRES                          I3                                                  
C                                                                               I3
CINPUT PARAMETERS...                                                            I5                                                    
C                                                                               I5                                                  
C      FLAK_BND    = VALUE BELOW WHICH LAKE FRACTION IS CONSIDERED TOO SMALL    I5
C                    TO BE CONSIDERED RELEVANT AND THUS FRACTION SET TO ZERO    I5
C      ORGM_THRESHOLD = VALUE ABOVE WHICH FLAG FOR SAND IS SET TO -2.           I5      
C      DPTH_MAX    = MAX VALUE FOR DEPTH OF SOIL USED IN MODEL (LIMIT APPLIED). I5
C-----------------------------------------------------------------------------
C     * IF NO HIGH-RESOLUTION POINTS ARE FOUND WITHIN A PARTICULAR LOW-                                                             
C     * RESOLUTION GRID SQUARE, EVEN AFTER CONSIDERING INFORMATION FROM                                                             
C     * NEAREST-NEIGHBOUR POINTS ON THE GAUSSIAN GRID, AN ABORT CONDITION                                                           
C     * IS GENERATED.                                                                                                               
                                                                        
C     * HRMASK  IS THE HIGH-RESOLUTION OFFSET GLC2000 LAND MASK (LAND=-1.,ELSE 0.)                                                  
C     * HRMASKS IS THE HIGH-RESOLUTION OFFSET SOIL COLOUR LAND MASK (1/0).                                                         
C                                                                                                                                   
C     * "FWAT" IS THE NEMO FRACTIONAL WATER FIELD.
C     * DIFFERENT PROCESSING IS DONE ON IT TO PRODUCE THE "MASK" FIELD, DEPENDING
C     * ON WHETHER THE INPUT FILE IS THE OLD BINARY LAND MASK OR THE NEMO FRACTIONAL
C     * AREA OF WATER..
C                                                                                                                                   
C     * FLND IS THE FRACTIONAL LAND MASK FIELD OBTAINED BY DOING A STRAIGHTFORWARD                                                  
C     * AVERAGE OF THE HIGH-RESOLUTION LAND MASK. IT IS USED TO "EXTEND" THE                                                        
C     * NORMAL SPECIFIED LOW-RESOLUTION MASK TO ACCOUNT FOR PARTIAL LAND, 
C     * UNRESOLVED LAKE, RESOLVED LAKE AND WATER.                                                                                                                      
C     * MASKL, MASKKU, MASKKR AND MASKW, RESPECTIVELY, ARE THE RESULTING MASKS WHICH ARE                                                     
C     * USED TO DO THE AREA AVERAGE.                                                                                                
C                                                                                                                                   
C     * GH IS GENERALLY THE RESULTING OUTPUT FIELD ARRAY FOR ALL FIELDS.                                                            
                                                                        
C     * GWL IS ALSO USED TO STORE THE AREAL FRACTIONS OF EACH CANOPY                                                                
C     * CLASS, SINCE THESE ARE REQUIRED TO CALCULATE THE AVERAGED                                                                   
C     * VISIBLE AND NEAR-IR ALBEDOES OF EACH CANOPY TYPE.                                                                           
                                                                        
C     * GT IS A LOW-RESOLUTION WORK FIELD USED FOR INTERIM STORAGE OF                                                               
C     * THE TEMPERATURE OF THE FIRST SOIL LAYER.                                                                                    
C                                                                                                                                   
      IMPLICIT REAL (A-H,O-Z),                                          
     +INTEGER (I-N)                                                     
      PARAMETER (NLGX=360*20,NLATX=180*20,IGND=20,NTLDX=1,
     1           NLOMAX=64980,NHIMAX=NLGX*NLATX,IJB=NHIMAX)             
      INTEGER BI,BJ                                                     
      PARAMETER ( BI=360, BJ=181)                                       
C                                                                                                                                   
      REAL GLL(NHIMAX),HRMASK(NHIMAX),HRMASKS(NHIMAX),                  
     1     GWH(NHIMAX),GWA(NHIMAX),GHR(NHIMAX)          

      REAL, ALLOCATABLE, DIMENSION(:,:,:) :: SAND, CLAY, ORGM
      REAL, ALLOCATABLE, DIMENSION(:,:)   :: DLAY
      REAL, ALLOCATABLE, DIMENSION(:)     :: DPTH, SOCI
      
      REAL GH(NLOMAX),GL(NLOMAX),GWL(NLOMAX),                
     1     GT(NLOMAX),MASK(NLOMAX),GLR(NLOMAX),
     2     MASKL(NLOMAX),MASKW(NLOMAX)       
      REAL FLND(NLOMAX),FWAT(NLOMAX),FLKU(NLOMAX),LDPT(NLOMAX),
     1     LLAK(NLOMAX),BLAK(NLOMAX),FLKR(NLOMAX),GICN(NLOMAX)          
C      REAL FTIL(NLOMAX),FARE(NLOMAX)                       
C
      REAL DLAT(BJ), DLON(BI)                                           
      REAL LONM(BI), LONP(BI), LATM(BJ), LATP(BJ)                       
      REAL*8 SL(BJ), CL(BJ), WL(BJ), WOSSL(BJ), RAD(BJ)

      REAL FLAK_BND, ORGM_THRESHOLD, DPTH_MAX
                                                                        
      LOGICAL OK                                                        
                                                                        
C     * WORK ARRAYS FOR SUBROUTINE GGFILL CALLED IN HRTOLR5.                                                                        
                                                                        
      INTEGER LONB(NLOMAX), LATB(NLOMAX)

C     * WORK ARRAYS FOR WATER-SURROUNDED LAND POINTS WHICH ARE
C     * TO BE "TURNED INTO ROCK". "ZERO_ROCK" IS USED FOR
C     * WATER/LAKE CASES.      

      REAL MASK_ROCK(NLOMAX), ZERO_ROCK(NLOMAX)
C                                                                                                                                   
C     * WORK ARRAYS FOR SUBROUTINE HRTOLR5.                                                                                         
C     * NOTE THAT THE SIZES OF ARRAYS VAL,DIST,LOCAT,IVAL,LOCFST AND                                                                
C     * NMAX REALLY REPRESENT THE NUMBER OF HIGH-RESOLUTION GRID                                                                    
C     * POINTS WITHIN A LOW-RESOLUTION GRID SQUARE. FOR CONVENIENCE                                                                 
C     * SAKE, THEY ARE DIMENSIONED WITH SIZE "NLGX" AND AN ABORT                                                                    
C     * CONDITION IS GENERATED WITHIN THE SUBROUTINE.                                                                               
C                                                                                                                                   
      REAL GCHRTMP(NLGX,NLATX)                                          
      REAL RLON(NLGX), RLAT(NLATX)                                      
                                                                        
      REAL GCLRTMP(361,181)                                             
      INTEGER LATL(181), LATH(181), LONL(361), LONH(361)                
                                                                        
      REAL VAL(NLGX), DIST(NLGX)                                        
      INTEGER LOCAT(NLGX), IVAL(NLGX), LOCFST(NLGX), NMAX(NLGX)         
C                                                                                                                                   
      INTEGER IBUF(8),IDAT(IJB)
      COMMON/ICOM/IBUF,IDAT
C
C     * number of soil layers in classic
C
      real, target, dimension(ignd) :: delz =
     1   (/0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1,
     2     0.2, 0.4, 0.6, 0.8, 1.0, 3.0, 5.0, 10.0, 20.0, 20.0/)
      real, target, dimension(ignd) :: zbot =
     1     (/0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0,
     2       1.2, 1.6, 2.2, 3.0, 4.0, 7.0, 12.0, 22.0, 42.0, 62.0/)
C      
      DATA MAXX,NPGG/IJB,+1/                                            
      DATA RLIM /1.E-8/
C---------------------------------------------------------------------                                                              
      NFF=15                                                             
      CALL JCLPNT(NFF,99,88,77,66,55,44,33,22,11,10,9,1,2,5,6)
C
      NLG=NLGX
      NLAT=NLATX
      LLL=NLG*NLAT
                                                                        
      REWIND 2                                                          
      INTERP=1                             
C                                                                                                                                    
C     * READ INPUT PARAMETERS.
C                                                                                                                                    
      READ(5,5010,END=905) FLAK_BND,GLAC_LOWBND,ORGM_THRESHOLD,DPTH_MAX         I4
      print *, "0flak_bnd,glac_lowbnd,orgm_threshold,dpth_max = ",
     1           flak_bnd,glac_lowbnd,orgm_threshold,dpth_max
C     
C     * READ DAY OF THE YEAR, GAUSSIAN GRID SIZE AND LAND SURFACE SCHEME                                                            
C     * CODE FROM CONTROL FILE.                                                                                                     
                                                                        
      REWIND 99                                                         
      READ(99,END=910) LABL                                             
      READ(99,END=911) LABL,IXX,IXX,ILG,ILAT,IXX,IDAY,IXX,IXX,          
     1                      NTLD,NTLK,NTWT
      ILG1  = ILG+1                                                     
      ILATH = ILAT/2                                                    
      LGG   = ILG1*ILAT                                                 
      WRITE(6,6010) IDAY,ILG1,ILAT                                      
      WRITE(6,6011) NTLD,NTLK,NTWT
C
C     * ABORT IN NUMBER OF LAND TILES IS GREATER THAN THAT ASSUMED FOR THE SIZE.
C
      IF(NTLD.GT.NTLDX ) CALL                         XIT('INITG15',-90)  
                                                                        
C     * GAUSSG COMPUTES THE VALUE OF THE GAUSSIAN LATITUDES AND THEIR                                                               
C     * SINES AND COSINES. TRIGL MAKES THEM GLOBAL (S TO N).                                                                        
                                                                        
      CALL GAUSSG(ILATH,SL,WL,CL,RAD,WOSSL)                             
      CALL  TRIGL(ILATH,SL,WL,CL,RAD,WOSSL)                             
                                                                        
      DO 100 I=1,ILAT                                                   
          DLAT(I) = RAD(I)*180.E0/3.14159E0                             
  100 CONTINUE                                                          
                                                                        
C     * DEFINE LONGITUDE VECTOR FOR GAUSSIAN GRID.                                                                                  
                                                                        
      DGX=360.E0/(REAL(ILG))                                           
      DO 120 I=1,ILG1                                                   
          DLON(I)=DGX*REAL(I-1)                                        
  120 CONTINUE                                                          
                                                                        
      NDAY=0                                                            
C                                                                                                                                   
C     * READ-IN THE NEMO FRACTIONAL WATER ON THE MODEL GAUSSIAN GRID.                                                                  
C                                                                                                                                   
      CALL GETFLD2(88,MASK,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                                XIT('INITG15',-1)   
      WRITE(6,6025) IBUF                                                
C
      IF(IBUF(3).EQ.NC4TO8("SRCF")) THEN
        IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT) CALL XIT('INITG15',-2) 
      ELSE
        CALL                                          XIT('INITG15',-3)
      ENDIF      
C---------------------------------------------------------------------
C
C     * RENAME MASK TO FWAT, SINCE MASK WILL BE SUBSEQUENTLY
C     * REDEFINED. VALUES VERY CLOSE TO UNITY OR ZERO ARE SET TO THESE
C     * TO AVOID SMALL LAND OR WATER FRACTIONS BEING DONE IN THE MODEL.
C
      FLIMIT=0.01
      DO I=1,LGG
        IF(MASK(I).GE.(1.-FLIMIT)) THEN
          FWAT(I)=1.
        ELSE IF(MASK(I).LE.FLIMIT) THEN
          FWAT(I)=0.
        ELSE
          FWAT(I)=MASK(I)
        ENDIF
      ENDDO
C---------------------------------------------------------------------                                                              
C     * FRACTION OF LAKE (BOTH RESOLVED AND UNRESOLVED).                                                                                                 
C     * SET FRACTION TO ZERO IF NO LAKE TILES.
C
      REWIND 77
      CALL GETFLD2(77,FLKU,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                              XIT('INITG15',-4)   
      WRITE(6,6025) IBUF                                                
C
      REWIND 66
      CALL GETFLD2(66,FLKR,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                              XIT('INITG15',-5)   
      WRITE(6,6025) IBUF  
C                                              
      IF(NTLK.EQ.0) THEN
        DO I=1,LGG
          FLKU(I)=0.
          FLKR(I)=0.                                        
        ENDDO
      ENDIF
C
C     * CONSTRAINTS AND CONSISTENCIES!
C     * THEN OBTAIN FLND.
C
      DO I=1,LGG
        FWAT(I)=MIN(1., MAX(FWAT(I),0.) )
        FLKU(I)=MIN(1., MAX(FLKU(I),0.) )
        FLKR(I)=MIN(1., MAX(FLKR(I),0.) )
        IF(FLKU(I).LT.FLAK_BND)   FLKU(I)=0.
        IF(FLKR(I).LT.FLAK_BND)   FLKR(I)=0.
        FNOL=FLKU(I)+FLKR(I)+FWAT(I)
        IF(FNOL.GT.1.) THEN
          EXCESS=FNOL-1.
          FLKUR=FLKU(I)+FLKR(I)
          FNOLO=FNOL
          FWATO=FWAT(I)
          FLKUO=FLKU(I)
          FLKRO=FLKR(I)
          IF(FLKU(I).GT.0. .AND. FLKR(I).GT.0.) THEN
            FLKR(I)=FLKR(I)*(1.-EXCESS/FLKUR)
            FLKU(I)=FLKU(I)*(1.-EXCESS/FLKUR)
          ELSE IF(FLKU(I).GT.0. .AND. FLKR(I).EQ.0.) THEN
            FLKU(I)=FLKU(I)-EXCESS
          ELSE IF(FLKR(I).GT.0. .AND. FLKU(I).EQ.0.) THEN
            FLKR(I)=FLKR(I)-EXCESS
          ENDIF
          FNOL=FLKU(I)+FLKR(I)+FWAT(I)
          IF(FNOL.GT.1) THEN
            PRINT *, 'FNOLO,FWATO,FLKUO,FLKRO,FNOL,FWAT,FLKU,FLKR = ',
     1                FNOLO,FWATO,FLKUO,FLKRO,FNOL,
     2                FWAT(I),FLKU(I),FLKR(I)
            CALL                                    XIT('INITG15',-6) 
          ENDIF
        ENDIF
        FLND(I)=MAX(0., MIN(1.-FNOL,1.))
      ENDDO
C---------------------------------------------------------------------                                                              
C     * DEPTH,LENGTH AND EXTINCTION COEFFICIENT OF LAKE.                                                                                                 
C
      CALL GETFLD2(77,LDPT,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                              XIT('INITG15',-7)   
      WRITE(6,6025) IBUF                                                
C
      CALL GETFLD2(77,LLAK,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                              XIT('INITG15',-8)   
      WRITE(6,6025) IBUF                                                
C
      CALL GETFLD2(77,BLAK,-1,-1,-1,-1,IBUF,MAXX,OK)                  
      IF(.NOT.OK) CALL                              XIT('INITG15',-9)   
      WRITE(6,6025) IBUF                                                
C
C     * SET THESE TO ZERO IF NO UNRESOLVED LAKE FRACTION.
C
      DO I=1,LGG
        IF(FLKU(I).EQ.0.)   THEN
          LDPT(I)=0.
          LLAK(I)=0.
          BLAK(I)=0.
        ENDIF 
      ENDDO
C---------------------------------------------------------------------
C     * OUTPUT THE OCEAN FRACTION FOR USE.
C     * THIS IS NECESSARY BECAUSE IT LIKELY HAS BEEN REVISED FOR TOLERANCE
C     * LIMITS.      
C
      IBUF(2)=0                                                         
      IBUF(3)=NC4TO8("SRCF")                                            
      IBUF(4)=1                                                         
      IBUF(5)=ILG1
      IBUF(6)=ILAT
      IBUF(8)=1                                                         
      CALL PUTFLD2(1,FWAT,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                                                      
C---------------------------------------------------------------------  
C     * "FRACLMT" IS THE VALUE BELOW WHICH FRACTIONAL COVER IS IGNORED,                                                              
C     * DUE TO PROBLEMS WITH MIS-MATCHED LAND/OCEAN HIGH-RES MASKS                                                                  
C     * (IE AMIP BC AND IMPLICIT SOILS MASK).                                                                                       
C                                                                                                                                   
      FRACLMT=0.
      DO I=1,LGG                                                      
        IF(FLND(I).GT.FRACLMT) THEN                                   
          MASKL(I)=-1.                                                
        ELSE                                                          
          MASKL(I)=0.                                                 
        ENDIF                                                         
C                                                                                                                                   
        IF(FWAT(I).GT.FRACLMT) THEN                              
          MASKW(I)=0.                                                 
        ELSE                                                          
          MASKW(I)=-1.                                                
        ENDIF                                                         
      ENDDO
C---------------------------------------------------------------------
      CALL GETFLD2(-55,GWA,NC4TO8("GRID"),-1,NC4TO8("SAND"),1,            
     +                                         IBUF,MAXX,OK)            
      WRITE(6,6025) IBUF                                                
      IF(.NOT.OK) CALL                               XIT('INITG15',-10)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT)  CALL  XIT('INITG15',-11)  
C                                                             
C     * CALCULATE FRACTION OF GLACIER.                                                                                              
C                                                                                                                                   
      CALL GETFLD2(-33,GLL,NC4TO8("GRID"),-1,NC4TO8("GICN"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                              XIT('INITG15',-12)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL  XIT('INITG15',-13)  
      WRITE(6,6025) IBUF
C
C     * DEFINE LAND/WATER MASK (HRMASK) BASED ON SOIL AND GLACIER DATA.
C     * NOTE THAT SOIL DATA HAS MISSING VALUES = 1.E38) OVER WATER AND GLACIER ICE.
C
      DO I=1,LLL   
         IF (GWA(I).GT.1000. .AND. GLL(I).EQ.0.) THEN
            HRMASK(I)=0.
         ELSE
            HRMASK(I)=-1.
         ENDIF
      ENDDO         
c
c     * initialize array for land grid points which are 
c     * surrounded by water and which will be "turned into rock" are
c     * initialized to be subsequently filled.
c      
      do i=1,lgg
        mask_rock(i)=0.
        zero_rock(i)=0.
      enddo
C
C     * FIRST CALL TO HRTOLR5 HERE IS USED TO GET THE "MASK_ROCK"
C     * ARRAY DEFINED, IF SUCH POINTS EXIST. A DUMMY VALUE FOR
C     * "ROCK_SPVAL" IS USED.
C
      IOPTION=1
      ICHOICE=1
      ROCK_SPVAL=0.
      CALL HRTOLR5(GICN,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1             LONM,LONP,LATM,LATP,                                 
     2             GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                 
     3             OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c     
c     * impose rock values for land points which were turned to rock.
c     * abort if there are other trouble points.            
c      
      if(nbadpts.gt.0)                              then
        nbadrock=0
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          ij=(j-1)*ilg1+i
          if(maskl(ij).eq.-1.) then
            nbadrock=nbadrock+1
            mask_rock(ij)=1.
            gicn(ij)=0.
            print *, '0land turned to rock: lon,lat = ',i,j
          else
            write(6,6030) i,j
            CALL                                     XIT('INITG15',-14)  
          endif
        enddo
        if(nbadrock.gt.0) print *,nbadrock, ' land pts turned to rock'
      endif  
c      
c     * add in cyclic longitude. This would have been done in
c     * hrtolr5 if it had completed successfully.
c     * we need to do it here regardless if gll has changed (ie
c     * nbadrock.gt.0).
c
      do j=1,ilat
        jstart=(j-1)*ilg1+1
        jend  = j*ilg1
        gicn(jend)=gicn(jstart)
        mask_rock(jend)=mask_rock(jstart)
        zero_rock(jend)=zero_rock(jstart)
      enddo
C=====================================================================                                                              
C     * SOIL COLOUR INDEX AND MASK.                                                                                                 
C
      ALLOCATE(SOCI(NLOMAX))
      CALL GETFLD2(-11,HRMASKS,NC4TO8("GRID"),1,NC4TO8("LNDM"),1,       
     +                                              IBUF,MAXX,OK)       
      IF(.NOT.OK) CALL                               XIT('INITG15',-15)  
      WRITE(6,6025) IBUF                                                
      CALL GETFLD2(11, GLL,    NC4TO8("GRID"),1,NC4TO8("SOCI"),1,       
     +                                              IBUF,MAXX,OK)       
      IF(.NOT.OK) CALL                               XIT('INITG15',-16)  
      WRITE(6,6025) IBUF                                                
C                                                                                                                                   
C     * CONVERT TO USUAL MASK DEFINITION.                                                                                           
C                                                                                                                                   
      MLG=IBUF(5)                                                       
      MLAT=IBUF(6)                                                      
      LLLS=MLG*MLAT                                                     
      DO I=1,LLLS                                                       
        HRMASKS(I)=-1.*HRMASKS(I)                                       
      ENDDO                                                             
C
      IOPTION=3                                                         
      ICHOICE=1
      ROCK_SPVAL=0.
      CALL HRTOLR5(SOCI,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1             LONM,LONP,LATM,LATP,                                 
     2             GLL,HRMASKS,MLG,MLAT,IOPTION,ICHOICE,                
     3             OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c     * abort if there are other trouble points.      
c
      if(.not.ok)                     then
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          write(6,6030) i,j
        enddo  
        CALL                                        XIT('INITG15',-17)  
      endif
C=====================================================================                                                              
C     * FIELDS FOR IDAY:                                                                                                            
C---------------------------------------------------------------------                                                              
C                                                                                                                                   
C     * SEA-ICE CONCENTRATION (IDAY ONLY).                                                                                          
                                                                        
      CALL GETFLD2(-10,GWH,NC4TO8("GRID"),IDAY,NC4TO8("SICN"),1,         
     +                                            IBUF,MAXX,OK)         
      IF(.NOT.OK) CALL                              XIT('INITG15',-18)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL  XIT('INITG15',-19)  
      WRITE(6,6025) IBUF                                                
C                                                                                                                                   
      DO 256 I=1,LLL                                                    
        GWH(I)=MAX(0.0E0,GWH(I))                                        
        IF(HRMASK(I).EQ.-1.E0) GWH(I)=0.E0
  256 CONTINUE                                                          
C                                                                                                                                   
      IOPTION=2                                                         
      ICHOICE=1                                                         
      CALL HRTOLR5(GH,MASKW,ILG1,ILAT,DLON,DLAT,ILG,                    
     1             LONM,LONP,LATM,LATP,                                 
     2             GWH,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                 
     3             OK,NBADPTS,ZERO_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)           
C                                                                                                                                   
c
c     * abort if there are other trouble points.
c      
      if(.not.ok)                     then
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          write(6,6030) i,j
        enddo  
        CALL                                         XIT('INITG15',-20)  
      endif
C                                                                                                                                   
      DO 257 I=1,LGG                                                    
        GH(I) = MAX (MIN (GH(I), 1.0E0), 0.0E0)                         
        GH(I) = MERGE(0.E0, GH(I), MASKW(I).EQ.-1.E0)
        IF(FLKU(I).GT.0. .OR. FLKU(I).GT.0.) GH(I)=0.
  257 CONTINUE                                                          
                                                                        
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("SICN"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * SEA-ICE MASS (IDAY ONLY).                                                                                                   
                                                                        
      CALL GETFLD2(-10,GWH,NC4TO8("GRID"),IDAY,NC4TO8(" SIC"),           
     +                                        1,IBUF,MAXX,OK)           
      IF(.NOT.OK) CALL                              XIT('INITG15',-21)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL  XIT('INITG15',-22)  
      WRITE(6,6025) IBUF                                                
C                                                                                                                                   
      DO 258 I=1,LLL                                                    
        GWH(I)=MAX(0.0E0,GWH(I))                                        
        IF(HRMASK(I).EQ.-1.E0) GWH(I)=0.E0
  258 CONTINUE                                                          
C                                                                                                                                   
      IOPTION=2                                                         
      ICHOICE=1                                                         
      CALL HRTOLR5(GH,MASKW,ILG1,ILAT,DLON,DLAT,ILG,                    
     1             LONM,LONP,LATM,LATP,                                 
     2             GWH,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                 
     3             OK,NBADPTS,ZERO_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)           
C                                                                                                                                   
c
c     * abort if there are other trouble points.
c      
      if(.not.ok)                     then
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          write(6,6030) i,j
        enddo  
        CALL                                         XIT('INITG15',-23)  
      endif
C                                                                                                                                   
      DO 259 I=1,LGG                                                    
        GH(I) = MERGE(0.E0, MAX(0.E0,GH(I)), MASKW(I).EQ.-1.E0)
        IF(FLKU(I).GT.0. .OR. FLKU(I).GT.0.) GH(I)=0. 
  259 CONTINUE                                                          
                                                                        
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8(" SIC"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C-----------------------------------------------------------------------
C     * UNRESOLVED LAKE-ICE CONCENTRATION/MASS (IDAY ONLY).                                                                                          
C                                                                                                                                   
      DO I=1,LGG                                                    
        GH(I) = 0.
      ENDDO
C                                                                                                                                   
      DO I=1,LGG
        GL(I) = 0. 
      ENDDO
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("LUIN"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("LUIM"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GL,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                              
C-----------------------------------------------------------------------
C     * RESOLVED LAKE-ICE CONCENTRATION/MASS (IDAY ONLY).                                                                                          
C                                                                        
      DO I=1,LGG                                                    
        GH(I) = 0.
      ENDDO
C
C     * RESOLVED LAKE-ICE MASS (IDAY ONLY).                                                                                                   
C                                                                        
      DO I=1,LGG
        GL(I) = 0. 
      ENDDO
C                       
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("LRIN"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("LRIM"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GL,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C-----------------------------------------------------------------------
C     * GROUND TEMPERATURE (IDAY ONLY).                                                                                             
C                                                                                                                                   
      CALL GETFLD2(-10,GWH,NC4TO8("GRID"),IDAY,NC4TO8("  GT"),1,         
     +                                            IBUF,MAXX,OK)         
      IF(.NOT.OK) CALL                              XIT('INITG15',-24)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL  XIT('INITG15',-25)  
      WRITE(6,6025) IBUF
C                                                                                                                                   
      IOPTION=1                                                         
      ICHOICE=1
      ROCK_SPVAL=273.16
      CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                    
     1             LONM,LONP,LATM,LATP,                                 
     2             GWH,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                 
     3             OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)           
c
c     * abort if there are other trouble points.
c      
      if(.not.ok)                     then
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          write(6,6030) i,j
        enddo  
        CALL                                        XIT('INITG15',-26)  
      endif
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("  GT"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * SNOW DEPTH (KG/M**2 WATER EQUIVALENT = MM SNOW).                                                                            
C     * MAKE SURE SNOW IS NOT NEGATIVE.                                                                                             
C     * IDAY ONLY.                                                                                                                  
                                                                        
      CALL GETFLD2(-10,GLL,NC4TO8("GRID"),IDAY,NC4TO8(" SNO"),1,         
     +                                            IBUF,MAXX,OK)         
      IF(.NOT.OK) CALL                              XIT('INITG15',-27)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL  XIT('INITG15',-28)  
      WRITE(6,6025) IBUF                                                
C                                                                                                                                   
      DO 261 I=1,LLL                                                    
        GLL(I)=MAX(0.0E0,GLL(I))                                        
 261  CONTINUE
C                                                                                                                                   
      IOPTION=1                                                         
      ICHOICE=1
      ROCK_SPVAL=0.
      CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                    
     1             LONM,LONP,LATM,LATP,                                 
     2             GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                 
     3             OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)           
c
c     * abort if there are other trouble points.
c      
      if(.not.ok)                     then
        do n=1,nbadpts
          i=lonb(n)
          j=latb(n)
          write(6,6030) i,j
        enddo  
        CALL                                         XIT('INITG15',-29)  
      endif
C                                                                                                                                   
      DO 262 I=1,LGG                                                    
        GH(I)=MAX(0.0E0,GH(I))                                          
  262 CONTINUE                                                          
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8(" SNO"),1,            
     +                                     ILG1,ILAT,0,NPGG)            
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * SOIL TEMPERATURES, LIQUID AND FROZEN WATER CONTENTS (IDAY ONLY).                                                            
C     * ZERO OUT THESE OVER NON-LAND POINTS, SINCE FIELD NOT                                                                        
C     * RELEVANT OTHERWISE. NOTE FIELDS ARE UNPACKED (NPGG=1)                                                                       
C     * SO THAT PACKING IS NOT A CONCERN.                                                                                           
C                                                                                                                                   
      DO 269 L=1,IGND                                                   
          CALL GETFLD2(-9,GHR,NC4TO8("GRID"),-1,NC4TO8("  TG"),       
     +                                            L,IBUF,MAXX,OK)       
          IF(.NOT.OK) CALL                           XIT('INITG15',-30)  
          IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL XIT('INITG15',-31) 
          WRITE(6,6025) IBUF
C
C         * SET MISSING DATA VALUES TO ZERO.          
C                                                                                                                                   
          DO 265 I=1,LLL                                                
            GHR(I)=MAX(0.0E0,GHR(I))                                    
            IF(HRMASK(I).NE.-1.E0) GHR(I)=273.16
  265     CONTINUE
C                                                                                                                                   
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=273.16
          CALL HRTOLR5(GT,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                
     1                 LONM,LONP,LATM,LATP,                             
     2                 GHR,HRMASK,NLG,NLAT,IOPTION,ICHOICE,             
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)       
c
c         * abort if there are other trouble points.      
c          
          if(.not.ok)                     then
            do n=1,nbadpts
              i=lonb(n)
              j=latb(n)
              write(6,6030) i,j
            enddo  
            CALL                                     XIT('INITG15',-32)  
          endif
C                                                                                                                                   
          CALL GETFLD2(9,GWH,NC4TO8("GRID"),-1,NC4TO8("THLQ"),       
     +                                            L,IBUF,MAXX,OK)       
          IF(.NOT.OK) CALL                           XIT('INITG15',-33)  
          IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL XIT('INITG15',-34) 
          WRITE(6,6025) IBUF                                            
C                                                                                                                                   
          DO 266 I=1,LLL                                                
            GWH(I)=MAX(0.0E0,GWH(I))                                    
            IF(HRMASK(I).NE.-1.E0) GWH(I)=0.E0                          
  266     CONTINUE
C                                                                                                                                   
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=0.
          CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                
     1                 LONM,LONP,LATM,LATP,                             
     2                 GWH,HRMASK,NLG,NLAT,IOPTION,ICHOICE,             
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)       
c
c         * abort if there are other trouble points.      
c
          if(.not.ok)                     then
            do n=1,nbadpts
              i=lonb(n)
              j=latb(n)
              write(6,6030) i,j
            enddo  
            CALL                                     XIT('INITG15',-35)  
          endif
C                                                                                                                                   
          CALL GETFLD2(9,GWA,NC4TO8("GRID"),-1,NC4TO8("THIC"),       
     +                                            L,IBUF,MAXX,OK)       
          IF(.NOT.OK) CALL                           XIT('INITG15',-36)  
          IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL XIT('INITG15',-37) 
          WRITE(6,6025) IBUF                                            
C                                                                                                                                   
          DO 267 I=1,LLL                                                
            GWA(I)=MAX(0.0E0,GWA(I))                                    
            IF(HRMASK(I).NE.-1.E0) GWA(I)=0.E0                          
 267      CONTINUE
C                                                                                                                                   
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=0.
          CALL HRTOLR5(GL,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                
     1                 LONM,LONP,LATM,LATP,                             
     2                 GWA,HRMASK,NLG,NLAT,IOPTION,ICHOICE,             
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)       
c
c         * abort if there are other trouble points.
c          
          if(.not.ok)                     then
            do n=1,nbadpts
              i=lonb(n)
              j=latb(n)
              write(6,6030) i,j
            enddo  
            CALL                                    XIT('INITG15',-38)  
          endif
C                                                                                                                                   
          THLMIN=0.04E0                                                 
          DO 268 I=1,LGG                                                
              IF(MASKL(I).GT.-1.E0) THEN                                
                GT(I)=0.E0                                              
                GH(I)=0.E0                                              
                GL(I)=0.E0                                              
             ELSE
                GT(I)=MAX(GT(I),273.16)
                GH(I)=MAX(GH(I),THLMIN)                                 
                GL(I)=MAX(GL(I),THLMIN)                                 
              ENDIF                                                     
  268     CONTINUE                                                      
C                                                                                                                                   
          DO N=1,NTLD                                                   
            IBUF4=1000*L + N                                            
            CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("TBAR"),IBUF4,  
     +                                           ILG1,ILAT,0,NPGG)      
            CALL PUTFLD2(2,GT,IBUF,MAXX)                                
            WRITE(6,6026) IBUF                                          
C                                                                                                                                   
            CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("THLQ"),IBUF4,  
     +                                           ILG1,ILAT,0,NPGG)      
            CALL PUTFLD2(2,GH,IBUF,MAXX)                                
            WRITE(6,6026) IBUF                                          
C                                                                                                                                   
            CALL SETLAB(IBUF,NC4TO8("GRID"),IDAY,NC4TO8("THIC"),IBUF4,  
     +                                           ILG1,ILAT,0,NPGG)      
            CALL PUTFLD2(2,GL,IBUF,MAXX)                                
            WRITE(6,6026) IBUF                                          
         ENDDO                                                          
  269 CONTINUE                                                          
C---------------------------------------------------------------------                                                              
C     * INVARIANT FIELDS:                                                                                                           
C     * JUST READ IN PARAMETERS FOR SUB-GRID TOPOG DIRECTLY                                                                         
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8("  SD"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-39)  
      IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT)  CALL XIT('INITG15',-40)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("  SD"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8(" GAM"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-41)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8(" GAM"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8(" PSI"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-42)  
      IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT) CALL  XIT('INITG15',-43)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8(" PSI"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8("ALPH"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-44)  
      IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT) CALL  XIT('INITG15',-45)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("ALPH"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8("DELT"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-46)  
      IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT) CALL  XIT('INITG15',-47)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("DELT"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
                                                                        
      CALL GETFLD2(-22,GH,NC4TO8("GRID"),0,NC4TO8("SIGX"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-48)  
      IF(IBUF(5).NE.ILG1 .OR. IBUF(6).NE.ILAT) CALL  XIT('INITG15',-49)  
      WRITE(6,6025) IBUF                                                
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("SIGX"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GH,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * SOIL DEPTH (METRES).                                                                            
C
      ALLOCATE(DPTH(NLOMAX))
C     * STORE BACK RESULTING LOW-RESOLUTION DEPTH INTO ARRAY "DPTH".                                                                 
                                                                        
      CALL GETFLD2(-55,GLL,NC4TO8("GRID"),-1,NC4TO8("DPTH"),1,            
     +                                         IBUF,MAXX,OK)            
      IF(.NOT.OK) CALL                               XIT('INITG15',-50)  
      IF(IBUF(5).NE.NLG .OR. IBUF(6).NE.NLAT) CALL   XIT('INITG15',-51)  
      WRITE(6,6025) IBUF
C                                                                                                                                   
      IOPTION=1                                                         
      ICHOICE=5
      ROCK_SPVAL=0.
      CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                      
     1             LONM,LONP,LATM,LATP,                                 
     2             GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                    
     3             OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                    
     4             GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,       
     5             VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)           
C
C     * REMOVE VERY THIN SOIL LAYERS.
C      
      DO 570 I=1,LGG                                                    
         GH(I)  = MAX (GH(I), 0.E0)
         DO K=1,IGND
           IF(GH(I)-ZBOT(K) .GE. 0.E0 .AND. GH(I)-ZBOT(K) .LT.RLIM) THEN    
             GH(I)=ZBOT(K)
           ENDIF
         ENDDO   
         DPTH(I)=GH(I)                                                   
  570 CONTINUE             
C                                                                                                                                   
C     * STORE THE DEPTHS OF THE SOIL LAYERS INTO DLAY AND REDUCE                                                                    
C     * TO THE GAUSSIAN GRID FOR SUBSEQUENT USE IN DETERMINING                                                                      
C
      ALLOCATE(DLAY(NHIMAX,IGND))
      DO I=1,LLL
         IF(GLL(I).GT.1000.) GLL(I)=0.
C
C        * FIRST INITIALIZE TO ZERO.
C
         DO L=1,IGND
            DLAY(I,L)=0.
         ENDDO
C
C        * TOP AND BOTTOM CONDITIONS.
C
         IF (GLL(I).GE.0.E0 .AND. GLL(I).LT.ZBOT(1) ) THEN                      
            DLAY(I,1)=GLL(I)
C
         ELSE IF(GLL(I).GE.ZBOT(IGND-1)) THEN
            DLAY(I,IGND)=GLL(I)-ZBOT(IGND-1)
            DO M=1,IGND-1
               DLAY(I,M)=DELZ(M)
            ENDDO
         ELSE
C      
C           * NOW THE REST OF THE INTERIOR.
C         
            DO L=IGND-1,2,-1   
               IF (GLL(I).GE.ZBOT(L-1).AND.
     1             GLL(I).LT.ZBOT(L) ) THEN           
                  DLAY(I,L)=GLL(I)-ZBOT(L-1)
                  DO M=1,L-1
                     DLAY(I,M)=DELZ(M)
                  ENDDO
               ENDIF
            ENDDO
         ENDIF   
      ENDDO
C---------------------------------------------------------------------                                                              
C     * SOIL: SAND, CLAY AND ORGANIC MATTER.                                                                                        
C                                                                                                                                   
C     * LOOP OVER "IGND" SOIL LAYERS. USE GLL/GH FOR SAND, GWH/GWL                                                               
C     * FOR CLAY AND GWA/GL FOR ORGANIC MATTER.                                                                                             
C     * STORE BACK IN LOW-RESOLUTION FLAGS AT END.                                                                
C
      ALLOCATE(SAND(NLOMAX,NTLDX,IGND), 
     1         CLAY(NLOMAX,NTLDX,IGND), 
     2         ORGM(NLOMAX,NTLDX,IGND))
      DO 620 K = 1,IGND                                                 
C                                                                                                                                   
C         * FIRST AREA-AVERAGE THE SOIL DEPTH FOR THE LAYER.                                                                        
C
          IOPTION=1                                                     
          ICHOICE=1
          ROCK_SPVAL=0.
          CALL HRTOLR5(GT,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1                 LONM,LONP,LATM,LATP,                             
     2                 DLAY(1,K),HRMASK,NLG,NLAT,IOPTION,ICHOICE,          
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)       
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                      XIT('INITG15',-52)  
        endif
C                                                                                                                                   
C         * NOW GET HIGH-RES FIELDS.                                                                                              
C                                                                                                                                   
          CALL GETFLD2(-55,GLL,NC4TO8("GRID"),-1,NC4TO8("SAND"),K,        
     +                                             IBUF,MAXX,OK)        
          IF(.NOT.OK) CALL                           XIT('INITG15',-53)  
          IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL XIT('INITG15',-54)  
          WRITE(6,6025) IBUF                                            
                                                                        
          CALL GETFLD2(-55,GWH,NC4TO8("GRID"),-1,NC4TO8("CLAY"),K,        
     +                                             IBUF,MAXX,OK)        
          IF(.NOT.OK) CALL                           XIT('INITG15',-55)  
          WRITE(6,6025) IBUF
                                                                        
          CALL GETFLD2(-55,GWA,NC4TO8("GRID"),-1,NC4TO8("ORGM"),K,        
     +                                             IBUF,MAXX,OK)        
          IF(.NOT.OK) CALL                           XIT('INITG15',-56)  
          WRITE(6,6025) IBUF                                                      
C                                                                                                                                   
          DO 585 I=1,LLL
             GLL(I)=MAX(GLL(I),0.E0)                                    
             GWH(I)=MAX(GWH(I),0.E0)
             GWA(I)=MAX(GWA(I),0.E0)
  585     CONTINUE                                                      
C                                                                                                                                   
C         * DO THE AREA-AVERAGING.                                                                                                  
C
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=0.
          CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1                 LONM,LONP,LATM,LATP,                             
     2                 GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                      XIT('INITG15',-57)  
        endif
C
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=0.
          CALL HRTOLR5(GWL,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                 
     1                 LONM,LONP,LATM,LATP,                             
     2                 GWH,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                      XIT('INITG15',-58)  
        endif
C         
          IOPTION=1                                                     
          ICHOICE=5
          ROCK_SPVAL=0.
          CALL HRTOLR5(GL,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1                 LONM,LONP,LATM,LATP,                             
     2                 GWA,HRMASK,NLG,NLAT,IOPTION,ICHOICE,                
     3                 OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                
     4                 GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,   
     5                 VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                      XIT('INITG15',-59)  
        endif
C                                                                                                                                   
C       * INSERT BACK IN FLAGS FOR ICE/ORGM/ROCK INTO SANDINESS FIELD.
C                                                                                                                                   
          DO 595 I=1,LGG
             IF(GICN(I).gt.glac_lowbnd) THEN
               GH (I)=-4.
             ELSE IF(MASKL(I).EQ.-1. .AND. ZBOT(K).GT.dpth_max) THEN
               GH (I)=-3.   
             ELSE IF(MASKL(I).EQ.-1. .AND. GT(I).GT.0.) THEN                                     
               IF(GL(I).GT.orgm_threshold) GH(I)=-2.
             ENDIF                                                      
  595     CONTINUE                                                      
C                                                                                                                                   
          DO N=1,NTLD
          DO I=1,LGG   
            SAND(I,N,K)=GH(I)
            CLAY(I,N,K)=GWL(I)
            ORGM(I,N,K)=GL(I)
          ENDDO
          ENDDO
 620   ENDDO
C
C      * MODIFY "DPTH" FIELD FOR SPECIAL CASES APPLY UPPER BOUND.
C
       DO I=1,LGG
        if(maskl(i).eq.-1. .and. gicn(i).eq.0. .and. dpth(i).eq.0.) then
          dpth(i)=zbot(1)
          print *, '0inconsistent zero dpth modified to ',i,dpth(i)
        endif
        DPTH(I)=MIN(DPTH(I),dpth_max)
       ENDDO   
C
C     * NOW SAVE FIELDS IN USUAL REQUIRED ORDER FOR `GETGG14.F90`.
C
      DO N=1,NTLD                                                       
        CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("DPTH"),N,             
     +                                    ILG1,ILAT,0,NPGG)             
        CALL PUTFLD2(2,DPTH,IBUF,MAXX)                                    
        WRITE(6,6026) IBUF
C        
C       * DEFINE A "DRAINAGE" FIELD. NOT REALLY USED ANYMORE.
C
        DO I=1,LGG
          IF(DPTH(I).LT.4.1E0) THEN
            GWL(I)=0.E0
          ELSE
            GWL(I)=1.E0
          ENDIF
        ENDDO
C
        IBUF(3)=NC4TO8(" DRN")
        CALL PUTFLD2(2,GWL,IBUF,MAXX)
        WRITE(6,6026) IBUF
C                                              
        IBUF(3)=NC4TO8("SOCI")                                          
        CALL PUTFLD2(2,SOCI,IBUF,MAXX)
        WRITE(6,6026) IBUF
      ENDDO                       
C      
      DO K=1,IGND
          DO N=1,NTLD                                                   
            IBUF4=1000*K + N                                            
            CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("SAND"),IBUF4,     
     +                                        ILG1,ILAT,0,NPGG)         
            CALL PUTFLD2(2,SAND(1,N,K),IBUF,MAXX)                                
            WRITE(6,6026) IBUF                                          
          ENDDO                                                         
C                                                                                                                                   
          DO N=1,NTLD                                                   
            IBUF4=1000*K + N                                            
            CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("CLAY"),IBUF4,     
     +                                        ILG1,ILAT,0,NPGG)         
            CALL PUTFLD2(2,CLAY(1,N,K),IBUF,MAXX)                               
            WRITE(6,6026) IBUF                                          
          ENDDO
C                                                                                                                                   
          DO N=1,NTLD                                                   
            IBUF4=1000*K + N                                            
            CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("ORGM"),IBUF4,     
     +                                        ILG1,ILAT,0,NPGG)         
            CALL PUTFLD2(2,ORGM(1,N,K),IBUF,MAXX)                               
            WRITE(6,6026) IBUF                                          
          ENDDO                                                                  
      ENDDO
      DEALLOCATE(SAND,CLAY,ORGM,DPTH,DLAY,SOCI)
C*********************************************************************                                                              
C     * LOOP OVER VEGETATION TYPES FOR FOLLOWING FIELDS:                                                                            
C                                                                                                                                   
      ICAN=4                                                            
      ICANP1=ICAN+1                                                     
      DO 780 IC=1,ICANP1                                                
                                                                        
C---------------------------------------------------------------------                                                              
C       * AREAL FRACTION OF EACH CANOPY TYPE.                                                                                       
C       * ENSURE CONSISTENCY WITH PRIMARY VEGETATION FIELD OVER GLACIER                                                             
C       * ICE AND WITH GROUND COVER OVER OTHER NON-LAND POINTS.                                                                     
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("FCAN"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-60)  
        IF(IBUF(5).NE.NLG .OR.IBUF(6).NE.NLAT) CALL  XIT('INITG15',-61)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GWL,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                 
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-62)  
        endif
C                                                                                                                                   
C       * SET CANOPY FRACTIONS TO ZERO OVER ROCK AND GLACIER, AS                                                                    
C       * WELL AS OPEN WATER.                                                                                                       
C                                                                                                                                   
        DO 730 I=1,LGG                                                  
            IF(GL(I).EQ.-3.E0 .AND. GWL(I).NE.0.E0) THEN                
              PRINT *, '0IN LOOP 730, INCONSISTENCY: I,MASK,GL,GWL = ', 
     1                  I,MASKL(I),GL(I),GWL(I)                         
            ENDIF                                                       
            IF(GL(I).LE.-3.E0 .OR. MASKL(I).GT.-0.5E0) GWL(I)= 0.E0     
  730   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("FCAN"),IBUF4,       
     +                                      ILG1,ILAT,0,1)              
          CALL PUTFLD2(2,GWL,IBUF,MAXX)                                 
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C---------------------------------------------------------------------                                                              
C       * VISIBLE ALBEDO OF EACH CANOPY TYPE.                                                                                       
C       * CONVERT FROM PERCENT TO FRACTION AND COMPLETE WEIGHTING                                                                   
C       * CALCULATION OVER CANOPY TYPES.                                                                                            
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8(" AVW"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-63)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-64)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                      XIT('INITG15',-65)  
        endif
C                                                                                                                                   
        DO 735 I=1,LGG                                                  
            IF(GWL(I).GT.0.0E0) THEN                                    
                GH(I) = 0.01E0*GH(I)/GWL(I)                             
            ELSE                                                        
                GH(I)=0.0E0                                             
            ENDIF                                                       
  735   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),-1,NC4TO8("ALVC"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C---------------------------------------------------------------------                                                              
C       * NEAR-IR ALBEDO OF EACH CANOPY TYPE.                                                                                       
C       * CONVERT FROM PERCENT TO FRACTION AND COMPLETE WEIGHTING                                                                   
C       * CALCULATION OVER CANOPY TYPES.                                                                                            
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8(" AIW"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-66)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-67)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-68)  
        endif
C                                                                                                                                   
        DO 740 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = 0.01E0*GH(I)/GWL(I)                                 
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  740   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("ALIC"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C---------------------------------------------------------------------                                                              
C       * LN OF ROUGHNESS LENGTH OF EACH CANOPY TYPE.                                                                               
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("LNZ0"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-69)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-70)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c     
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-71)  
        endif
C                                                                                                                                   
        DO 745 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = GH(I)/GWL(I)                                        
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  745   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("LNZ0"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C                                                                                                                                   
C       * FOLLOWING FIELDS IN VEGETATION CLASS LOOP NOT DEFINED FOR                                                                 
C       * URBAN CLASS (IC=ICAN+1).                                                                                                  
C                                                                                                                                   
        IF(IC.EQ.ICANP1) GO TO 780                                      
C-----------------------------------------------------------------------                                                            
C       * MAXIMUM LEAF AREA INDEX OF EACH CANOPY TYPE.                                                                              
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("LAMX"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-72)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-73)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)         
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-74)  
        endif
C                                                                                                                                   
        DO 750 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = GH(I)/GWL(I)                                        
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  750   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),-1,NC4TO8("LAMX"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C-----------------------------------------------------------------------                                                            
C       * MINIMUM LEAF AREA INDEX OF EACH CANOPY TYPE.                                                                              
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("LAMN"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-75)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-76)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-77)  
        endif      
C                                                                                                                                   
        DO 755 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = GH(I)/GWL(I)                                        
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  755   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("LAMN"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C-----------------------------------------------------------------------                                                            
C       * CANOPY MASS OF EACH CANOPY TYPE.                                                                                          
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("CMAS"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-78)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-79)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                       XIT('INITG15',-80)  
        endif
C                                                                                                                                   
        DO 760 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = GH(I)/GWL(I)                                        
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  760   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("CMAS"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
C-----------------------------------------------------------------------                                                            
C       * ROOTING DEPTH OF EACH CANOPY TYPE.                                                                                        
                                                                        
        CALL GETFLD2(-44,GLL,NC4TO8("GRID"),-1,NC4TO8("ROOT"),IC,         
     +                                            IBUF,MAXX,OK)         
        IF(.NOT.OK) CALL                             XIT('INITG15',-81)  
        IF(IBUF(5).NE.NLG.OR.IBUF(6).NE.NLAT) CALL   XIT('INITG15',-82)  
        WRITE(6,6025) IBUF
C                                                                                                                                   
        IOPTION=1                                                       
        ICHOICE=5
        ROCK_SPVAL=0.
        CALL HRTOLR5(GH,MASKL,ILG1,ILAT,DLON,DLAT,ILG,                  
     1               LONM,LONP,LATM,LATP,                               
     2               GLL,HRMASK,NLG,NLAT,IOPTION,ICHOICE,               
     3               OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,                                  
     4               GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,     
     5               VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,NLOMAX,NMAX)
c
c       * abort if there are other trouble points.
c      
        if(.not.ok)                     then
          do n=1,nbadpts
            i=lonb(n)
            j=latb(n)
            write(6,6030) i,j
          enddo  
          CALL                                        XIT('INITG15',-83)  
        endif
C                                                                                                                                   
        DO 765 I=1,LGG                                                  
          IF(GWL(I).GT.0.0E0) THEN                                      
            GH(I) = GH(I)/GWL(I)                                        
          ELSE                                                          
            GH(I)=0.0E0                                                 
          ENDIF                                                         
  765   CONTINUE                                                        
C                                                                                                                                   
        DO N=1,NTLD                                                     
          IBUF4=1000*IC + N                                             
          CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("ROOT"),IBUF4,       
     +                                      ILG1,ILAT,0,NPGG)           
          CALL PUTFLD2(2,GH,IBUF,MAXX)                                  
          WRITE(6,6026) IBUF                                            
        ENDDO                                                           
  780 CONTINUE                                                          
C---------------------------------------------------------------------                                                              
C     * GLACIER FRACTION.                                                                                                           
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("GICN"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,GICN,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * LAND FRACTION.                                                                                                              
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("FLND"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,FLND,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------                                                              
C     * UNRESOLVED LAKE INFORMATION.
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("FLKU"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,FLKU,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                                                
C
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("LDEP"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,LDPT,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                   
C
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("LLAK"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,LLAK,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF            
C
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("BLAK"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,BLAK,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF            
C---------------------------------------------------------------------                                                              
C     * RESOLVED LAKE FRACTION AND DEPTH.                                                                                                     
C                                                                                                                                   
      CALL SETLAB(IBUF,NC4TO8("GRID"),0,NC4TO8("FLKR"),1,               
     +                                  ILG1,ILAT,0,NPGG)               
      CALL PUTFLD2(2,FLKR,IBUF,MAXX)                                    
      WRITE(6,6026) IBUF                            
C---------------------------------------------------------------------                                                              
C     * SURFACE GEOPOTENTIAL ON MODEL GRID (FROM CONTROL FILE).
      
      CALL GETFLD2(99,GL,NC4TO8("GRID"),0,NC4TO8("PHIM"),1,IBUF,MAXX,OK)
      IF(.NOT.OK) CALL                              XIT('INITG15',-84)  
      IBUF(3)=NC4TO8("PHIS")                                            
      CALL PUTFLD2(2,GL,IBUF,MAXX)                                      
      WRITE(6,6026) IBUF                                                
C---------------------------------------------------------------------
C     * ALL DONE...                                                                                                                 
C                                                                        
      CALL                                          XIT('INITG15',0)    
C                                                                                                                                    
C     * E.O.F. ENCOUNTERED WHILE READING INPUT.                                                                                     
C                                                                                                                                    
  905 CALL                                          XIT('INITG15',-85)                                                                 
C                                                                        
C     * E.O.F. ON FILE ICTL.                                                                                                        
C                                                                        
  910 CALL                                          XIT('INITG15',-86)  
  911 CALL                                          XIT('INITG15',-87)  
C---------------------------------------------------------------------                                                    
 5010 FORMAT(10X,F10.2,3(1X,F5.1))                                              I4                                                            
 6010 FORMAT('0IDAY,ILG1,ILAT =',3I6)                                   
 6011 FORMAT('0NTLD,NTLK,NTWT = ',3I5)                             
 6025 FORMAT(' ',A4,I10,1X,A4,5I6)                                      
 6026 FORMAT(' ',60X,A4,I10,1X,A4,5I6)                                  
 6030 FORMAT('0EXITING PROGRAM; NO POINTS FOUND WITHIN GRID SQUARE',    
     1       ' CENTRED AT (',I3,',',I3,')')                             
 6040 FORMAT('0MISMATCH BETWEEN "TRUE" AND SOIL DATA MASKS:   I,LON,LAT,
     1MASK,GLR,GL=',3I5,3(1X,F3.0))                                     
 6045 FORMAT('0SURFACE ORGANIC POINT:  I,LON,LAT,MASK,GL = ',3I5,       
     1        2(1X,F3.0))                                               
 6050 FORMAT('0SURFACE ROCK    POINT:  I,LON,LAT,MASK,GL = ',3I5,       
     1        2(1X,F3.0))                                               
      END                                                               

      SUBROUTINE HRTOLR5(GLR,GCLR,ILG1,ILAT,DLON,DLAT,ILG,
     1                   LONM,LONP,LATM,LATP,
     2                   GHR,GCHR,NLG,NLAT,IOPTION,ICHOICE,
     3                   OK,NBADPTS,MASK_ROCK,ROCK_SPVAL,
     4                   GCLRTMP,GCHRTMP,RLON,RLAT,LATL,LATH,LONL,LONH,
     5                   VAL,DIST,LOCAT,IVAL,LOCFST,LONB,LATB,
     6                   NLOMAX,NMAX)

C     * MAY 13/24 - M.LAZARE.  ADD "IOPTION=5" FOR FIELDS WITH MISSING VALUE.
C     * FEB 16/20 - M.LAZARE.  NEW ROUTINE REPLACING HRTOLR4 WITH:
C     *                        - LONB AND LATB INITIALIZED INSIDE NOW.      
C     *                        - NBADPTS,MASK_ROCK,ROCK_SPVAL ADDED TO CALL.
C     *                        - NLOMAX PASSED IN AND USED TO EXPLICITLY
C     *                          DIMENSION {LONB,LATB}.
C     *                        - LONBAD,LATBAD REMOVED.      
C     * SEP 30/14 - M. LAZARE. ADD NEW IOPTION=3 FOR PROCESSING SOIL
C     *                        COLOUR INDEX FIELD (UPWARDLY COMPATIBLE).
C     * FEB 06/08 - M. LAZARE. NEW VERSION FOR USE WITH INITG12/INCHEM3
C     *                        AND SUBSEQUENT VERSIONS:
C     *                        - ONLY IGRID=0 SUPPORTED; THUS IGRID REMOVED.
C     *                        - LONM,LONP,LATM,LATP PROMOTED TO ARRAYS
C     *                          AND USED TO CORRECT ERROR IN PREVIOUS
C     *                          VERSIONS FOR CONTRIBUTIONS OF HIGH-RES
C     *                          BOXES AT EDGES OF LOW-RES GRID SQUARE
C     *                          TO AREA-WEIGHTED AVERAGE. THUS, THEY
C     *                          MUST BE PASSED IN FROM CALLING PROGRAMS
C     *                          AND THESE (INITG12,INCHEM3) MUST ALSO
C     *                          BE REVISED ACCORDINGLY.   
C     * APR 26/07 - X. MA.     PREVIOUS FINAL VERSION FOR HRTOLR3.
C     *                        ADD ICHOICE=4 FOR VOLCANIC HEIGHT
C     * MAY 14/04 - M. LAZARE. CHANGE THE DIMENSION OF "LONB(ILG), 
C     *                        LATB(ILAT)" TO "*".
C     * DEC 29/98 - M. LAZARE. ADD IOPTION.EQ.2.
C     * OCT 10/96 - M. LAZARE. ADD CALL TO NEW SUBROUTINE "GGFILL" AT
C     *                         THE END, TO ATTEMPT TO BORROW FROM
C     *                         NEAREST NEIGHBOURS IF NO HIGH-RES
C     *                         POINTS OF THE APPROPRIATE LAND TYPE
C     *                         ARE AVAILABLE (FIRST N/S/E/W, THEN, IFF
C     *                         NECESSARY, NE/SE/NW/SW). 
C     * APR 26/96 - M. LAZARE. PREVIOUS VERSION HRTOLR2.
C 
C     * TRANSFORMS DATA FROM AN OFFSET HIGH RESOLUTION GRID(NLG X NLAT)
C     * TO A LOWER RESOLUTION GRID(ILG X ILAT), BY TAKING INTO ACCOUNT 
C     * ALL THE HIGH-RESOLUTION GRID POINTS IN EACH LOWER-RESOLUTION
C     * GRID SQUARE.
C 
C     * THE LONGITUDES AND LATITUDES OF THE HIGH-RESOLUTION FIELD GHR ARE 
C     * CONTAINED IN THE ARRAYS RLON AND RLAT RESPECTIVELY, WHILE THOSE OF THE
C     * LOW-RESOLUTION FIELD GLR ARE CONTAINED IN DLON AND DLAT RESPECTIVELY. 
C 
C     * IF IOPTION.EQ.1: ONLY THOSE HIGH-RESOLUTION POINTS WITH LAND MASK 
C     *              IS THE SAME AS THE LOW-RESOLUTION MASK ARE PROCESSED
C     *              (LIKE FORMER ROUTINE HRALR).
C     * IF IOPTION.EQ.0: THE RESPECTIVE LAND MASKS ARE NOT TAKEN INTO 
C     *              ACCOUNT (LIKE FORMER ROUTINE HRTOLR).
C     * IF IOPTION.EQ.2: THE RESPECTIVE LAND MASKS ARE NOT TAKEN INTO 
C     *              ACCOUNT FOR LOW-RES LAND POINTS BUT ARE FOR LOW-RES
C     *              WATER/ICE POINTS. THIS IS USED TO PROCESS AMIP2
C     *              HIGH-RES DATA FOR OCEANS WHERE LAND VALUES ARE
C     *              NOT CRITICAL FOR {GT,SICN,SIC} BUT UNUSUAL
C     *              HIGH-RES AMIP2 LAND MASK CAUSES PROBLEMS OVER
C     *              LAND IN REDUCING TO THE MODEL GAUSSIAN GRID.     
C     * IF IOPTION.EQ.3: THE RESPECTIVE LAND MASKS ARE NOT TAKEN INTO
C     *              ACCOUNT FOR LOW-RES WATER POINTS BUT ARE FOR LOW-RES
C     *              LAND POINTS. THIS IS USED TO PROCESS THE SOIL COLOUR
C     *              INDEX FIELD WHERE PROBLEMS AROSE FOR BIG INLAND LAKES
C     *              DEFINED IN OUR MASK DATASET BUT NOT IN THE INPUT DATASET.
C
C     * IF ICHOICE.EQ.0: THE MOST FREQUENT VALUE IN THE SQUARE IS RETURNED. IF
C     *              THERE IS A TIE, THE VALUE OF THE POINT CLOSEST TO THE
C     *              LOW-RESOLUTION GRID POINT IS RETURNED. 
C     * IF ICHOICE.EQ.1: THE PARTIAL BOX AREA-AVERAGED VALUE IS RETURNED. 
C     * IF ICHOICE.EQ.2: THE FIELD BEING SMOOTHED IS THE GROUND COVER FIELD.
C     *              THIS IS HANDLED AS IN ICHOICE=0, EXCEPT THAT A DECISION
C     *              IS MADE FIRST ON THE MOST FREQUENT VALUE BEING LAND OR 
C     *              WATER (FROZEN OR OPEN). FOR RESULTING NON-LAND POINTS, 
C     *              A FINAL DECISION IS MADE ON WHETHER THE MOST FREQUENT
C     *              VALUE IS WATER OR SEA-ICE. 
C     * IF ICHOICE.EQ.3: THE SIMPLE SUM OF THE CONTRIBUTIONS FROM EACH OF 
C     *              THE HIGH-RESOLUTION VALUES WITHIN THE LOW-RESOLUTION
C     *              GRID SQUARE IS RETURNED.
C     * IF ICHOICE.EQ.4: AREA-AVERAGED ONLY FOR NON-ZEROES (FOR VOLCANIC HEIGHTS).
C     * IF ICHOICE.EQ.5: AREA-AVERAGED ONLY FOR POINTS WITHOUT SPVAL=1.E38.
C     
C     * IF NO HIGH-RESOLUTION POINTS ARE FOUND WITHIN THE LOW-RESOLUTION GRID 
C     * SQUARE, THE SUBROUTINE RETURNS WITH OK=.FALSE. AND PASSES BACK THE
C     * LOCATION OF THE BAD POINT IN (I,J) COORDINATES.
C------------------------------------------------------------------------------ 
      IMPLICIT REAL (A-H,O-Z),
     +INTEGER (I-N)
      REAL GLR(ILG1,ILAT),GHR(NLG,NLAT),GCLR(ILG1,ILAT),GCHR(NLG,NLAT)
      REAL LONM(ILG),LONP(ILG),LATM(ILAT),LATP(ILAT)
      REAL DLON(ILG),DLAT(ILAT)
      REAL MASK_ROCK(ILG1,ILAT)
C
C     * OUTPUT ARRAYS FOR SUBROUTINE GGFILL.
C
      INTEGER LONB(NLOMAX), LATB(NLOMAX)
C
C     * WORK ARRAYS FOR SUBROUTINE GGFILL.
C
      INTEGER LONBX(NLOMAX), LATBX(NLOMAX)      
C
C     * WORK ARRAYS FOR SUBROUTINE HRTOLR5.
C     * NOTE THAT THE SIZES OF ARRAYS VAL,DIST,LOCAT,IVAL,LOCFST AND
C     * NMAX REALLY REPRESENT THE NUMBER OF HIGH-RESOLUTION GRID 
C     * POINTS WITHIN A LOW-RESOLUTION GRID SQUARE. FOR CONVENIENCE
C     * SAKE, THEY ARE DIMENSIONED WITH SIZE "NLG" AND AN ABORT 
C     * CONDITION IS GENERATED WITHIN THE SUBROUTINE.
C
      REAL GCHRTMP(NLG,NLAT)
      REAL RLON(NLG), RLAT(NLAT)

      REAL GCLRTMP(ILG,ILAT)
      INTEGER LATL(ILAT), LATH(ILAT), LONL(ILG), LONH(ILG)

      REAL VAL(NLG), DIST(NLG) 
      INTEGER LOCAT(NLG), IVAL(NLG), LOCFST(NLG), NMAX(NLG)       

C 
      LOGICAL OK
C 
      DATA PI/3.1415926535898E0/
      DATA SPVAL/1.E38/
C-------------------------------------------------------------------------------
      OK=.TRUE. 
C    
C     * ABORT IF NUMBER OF HIGH-RESOLUTION POINTS WITHIN LOW-RESOLUTION
C     * GRID SQUARE EXCEEDS THAT DIMENSIONED IN MAIN PROGRAM ("NLG").
C
      NPOINTS=(NLG*NLAT)/(ILG*ILAT)
      IF(NPOINTS.GT.NLG)                     CALL XIT('HRTOLR5',-1)
C
C     * DISALLOWED COMBINATION OF OPTIONS:
C
      IF(IOPTION.GE.1 .AND. ICHOICE.EQ.2)    CALL XIT('HRTOLR5',-2)
      IF(IOPTION.LT.0 .OR.  IOPTION.GT.3)    CALL XIT('HRTOLR5',-3)
      IF(ICHOICE.LT.0 .OR.  ICHOICE.GT.5)    CALL XIT('HRTOLR5',-4)
C 
C     * DEFINE LONGITUDE AND LATITUDE VECTORS FOR HIGH-RESOLUTION GRID. 
C 
      DEGHX=360.E0/(FLOAT(NLG)) 
      DEGHY=180.E0/(FLOAT(NLAT)) 
      DEGHXST=DEGHX*0.5E0
      DEGHYST=DEGHY*0.5E0
C 
      DO  10 I=1,NLG  
   10 RLON(I)=DEGHXST+DEGHX*FLOAT(I-1) 
      DO  20 J=1,NLAT 
   20 RLAT(J)=(-90.E0+DEGHYST)+DEGHY*FLOAT(J-1)
C 
C     * FIND HIGH-RESOLUTION GRID POINTS WITHIN EACH LOW-RESOLUTION GRID SQUARE.
C     * THIS REQUIRES SPECIAL HANDLING OF POINTS NEAR THE POLES OR AT THE 
C     * GREENWICH MERIDIAN. 
C
      DO 40 J=1,ILAT
        IF(J.EQ.ILAT) THEN
          LATP(J)=90.E0
        ELSE
          LATP(J)=0.5E0*(DLAT(J+1)+DLAT(J))
        ENDIF 
        IF(J.EQ.1) THEN 
          LATM(J)=-90.E0 
        ELSE
          LATM(J)=0.5E0*(DLAT(J-1)+DLAT(J))
        ENDIF 
        DO 30 JJ=1,NLAT 
          IF(JJ.NE.1) THEN
            IF(RLAT(JJ-1).LT.LATM(J).AND.RLAT(JJ).GE.LATM(J)) LATL(J)=JJ
          ELSE
            IF(RLAT(JJ).GE.LATM(J)) LATL(J)=JJ 
          ENDIF 
          IF(JJ.NE.NLAT) THEN 
            IF(RLAT(JJ).LE.LATP(J).AND.RLAT(JJ+1).GT.LATP(J)) LATH(J)=JJ
          ELSE
            IF(RLAT(JJ).LE.LATP(J)) LATH(J)=JJ 
          ENDIF 
   30   CONTINUE
   40 CONTINUE
C 
      DO 75 I=1,ILG 
        IF(I.EQ.ILG) THEN
          LONP(I)=0.5E0*(360.E0+DLON(ILG))
        ELSE
          LONP(I)=0.5E0*(DLON(I+1)+DLON(I))
        ENDIF
        IF(I.EQ.1) THEN 
          LONM(I)=0.5E0*(360.E0+DLON(ILG))
        ELSE
          LONM(I)=0.5E0*(DLON(I-1)+DLON(I))
        ENDIF 
        DO 50 II=1,NLG
          IF(II.NE.1) THEN
            IF(RLON(II-1).LT.LONM(I).AND.RLON(II).GE.LONM(I)) LONL(I)=II
          ELSE
            IF(RLON(II).GE.LONM(I)) LONL(I)=II 
          ENDIF 
          IF(II.NE.NLG) THEN
            IF(RLON(II).LE.LONP(I).AND.RLON(II+1).GT.LONP(I)) LONH(I)=II
          ELSE
            IF(RLON(II).LE.LONP(I)) LONH(I)=II         
          ENDIF
   50   CONTINUE
        IF(LONL(I).GT.LONH(I))       LONH(I)=LONH(I)+NLG
   75 CONTINUE
C
C     * DEFINE WORK ARRAYS FOR POSSIBLE SUBSEQUENT USE OF LAND MASK
C     * INFORMATION TO DO "REDUCING". IF IOPTION.EQ.0, THIS INFO IS
C     * NOT USED AND THIS IS DONE TRANSPARENTLY BY SETTING BOTH THE
C     * LOW AND HIGH RESOLUTION TEMPORARY MASKS TO ZERO, IN THAT
C     * THESE WILL AGREE FOR ALL POINTS REGARDLESS OF THEIR VALUE.
C     * IF IOPTION.EQ.{1,2,3}, THESE TEMPORARY ARRAYS WILL CONTAIN THE
C     * NECESSARY LAND MASK INFORMATION TO PROPERLY "REDUCE".
C
      DO 85 J=1,ILAT
        DO 80 I=1,ILG
          IF(IOPTION.EQ.0) THEN
            GCLRTMP(I,J)=0.E0 
          ELSE
            GCLRTMP(I,J)=GCLR(I,J)
          ENDIF
   80   CONTINUE
   85 CONTINUE     
C
      DO 95 JJ=1,NLAT
        DO 90 II=1,NLG
          IF(IOPTION.EQ.0) THEN
            GCHRTMP(II,JJ)=0.E0 
          ELSE
            GCHRTMP(II,JJ)=GCHR(II,JJ)
          ENDIF
   90   CONTINUE
   95 CONTINUE     
C  
C     * LOOP OVER POINTS IN THE LOW-RESOLUTION FIELD, KEEPING TRACK OF ALL
C     * HIGH-RESOLUTION POINTS WITHIN EACH LOW-RESOLUTION GRID SQUARE 
C     * HAVING THE SAME GROUND COVER AS THE LOW-RESOLUTION GRID SQUARE. 
C
      NBADPTSX=0
      DO I=1,NLOMAX
        LONBX(I)=0
        LATBX(I)=0
      ENDDO
      
C      
      DO 900 J=1,ILAT 
        FACTL=(COS(DLAT(J)*PI/180.E0))**2 
        DO 800 I=1,ILG
          NLPTS=0 
          IF(ICHOICE.EQ.1 .OR. ICHOICE.GE.4) THEN 
C 
C           * FOR CONTINUOUS FIELDS, AREA-AVERAGE THESE POINTS, IF ICHOICE.EQ.1. 
C           * AREA-AVERAGE THOSE NON-ZERO POINTS ONLY, IF ICHOICE.EQ.4.
C           * AREA-AVERAGE THOSE POINTS WITHOUT "SPVAL", IF ICHOICE.EQ.5.             
C 
            BIGAREA=0.E0
            SUM=0.E0
            DO 200 JJ=LATL(J),LATH(J) 
              IF(JJ.EQ.NLAT) THEN 
                SLATP=90.E0 
              ELSE IF(JJ.EQ.LATH(J)) THEN
                SLATP=LATP(J)
              ELSE
                SLATP=0.5E0*(RLAT(JJ+1)+RLAT(JJ)) 
              ENDIF 
              IF(JJ.EQ.1) THEN
                SLATM=-90.E0
              ELSE IF(JJ.EQ.LATL(J)) THEN
                SLATM=LATM(J)
              ELSE
                SLATM=0.5E0*(RLAT(JJ-1)+RLAT(JJ)) 
              ENDIF 
              FACTLAT=(COS(RLAT(JJ)*PI/180.E0))*(SLATP-SLATM)*PI/180.E0 
              DO 100 LL=LONL(I),LONH(I) 
                IF(LL.GT.(NLG+1))THEN
                  II=LL-NLG
                  IIP1=II+1
                  IIM1=II-1
                  SLONP=0.5E0*(RLON(IIP1)+RLON(II))
                  SLONM=0.5E0*(RLON(IIM1)+RLON(II))
                ELSE IF(LL.EQ.(NLG+1) .OR. LL.EQ.1)THEN
                  II=1
                  IIP1=2
                  SLONP=0.5E0*(RLON(IIP1)+RLON(II))
                  SLONM=0.E0
                ELSE IF(LL.EQ.NLG)THEN
                  II=LL
                  IIM1=II-1
                  SLONP=360.E0
                  SLONM=0.5E0*(RLON(IIM1)+RLON(II))
                ELSE 
                  II=LL
                  IIP1=II+1
                  IIM1=II-1
                  SLONP=0.5E0*(RLON(IIP1)+RLON(II))
                  SLONM=0.5E0*(RLON(IIM1)+RLON(II))
                ENDIF
                IF(LL.EQ.LONL(I))                           THEN
                  SLONM=LONM(I)
                ENDIF
                IF(LL.EQ.LONH(I))                           THEN
                  SLONP=LONP(I)
                  IF(SLONM.GT.SLONP) SLONP=SLONP+360.
                ENDIF
C
                IF(GCHRTMP(II,JJ).EQ.GCLRTMP(I,J)
     1        .OR. (IOPTION.EQ.2 .AND. GCLRTMP(I,J).EQ.-1.E0)
     2        .OR. (IOPTION.EQ.3 .AND. GCLRTMP(I,J).EQ.0.)) THEN

                 IF(ICHOICE.EQ.5) THEN
                  IF(GHR(II,JJ).LT.1.e10) THEN
                     if(ghr(ii,jj).gt.1.E6) then  
                        print *, '0ii,jj,ghr = ',ii,jj,ghr(ii,jj)
                     endif   
                   NLPTS=NLPTS+1
                   AREA=FACTLAT*((SLONP-SLONM)*PI/180.E0)
                   SUM=SUM+AREA*GHR(II,JJ) 
                   BIGAREA=BIGAREA+AREA
                  ENDIF 
                 ELSE IF(ICHOICE.EQ.4) THEN
                  IF(GHR(II,JJ).GT.0.) THEN
                   NLPTS=NLPTS+1
                   AREA=FACTLAT*((SLONP-SLONM)*PI/180.E0)
                   SUM=SUM+AREA*GHR(II,JJ) 
                   BIGAREA=BIGAREA+AREA
                  ENDIF
                 ELSE
                   NLPTS=NLPTS+1
                   AREA=FACTLAT*((SLONP-SLONM)*PI/180.E0)
                   SUM=SUM+AREA*GHR(II,JJ)
                   BIGAREA=BIGAREA+AREA
                 ENDIF
                ENDIF
  100         CONTINUE
  200       CONTINUE
            IF(NLPTS.NE.0) THEN 
              GLR(I,J)=SUM/BIGAREA
            ELSE
             IF(ICHOICE.EQ.4 .OR. ICHOICE.EQ.5) THEN
              GLR(I,J)=0.
             ENDIF
            ENDIF
C
            IF(ICHOICE.EQ.5) THEN
             IF(GCLR(I,J).NE.-1.) GLR(I,J)=0.
            ENDIF   
C
          ELSE IF(ICHOICE.EQ.3) THEN
C
C         * RETURN THE SIMPLE SUM OF ALL CONTRIBUTIONS OF HIGH-
C         * RESOLUTION GRID POINTS WITHIN LOW-RESOLUTION GRID
C         * SQUARE.
C
            SUM=0.E0
            DO 275 JJ=LATL(J),LATH(J) 
              DO 250 LL=LONL(I),LONH(I) 
                IF(LL.GT.NLG) THEN
                  II=LL-NLG 
                ELSE
                  II=LL 
                ENDIF 
                IF(GCHRTMP(II,JJ).EQ.GCLRTMP(I,J)
     1        .OR. (IOPTION.EQ.2 .AND. GCLRTMP(I,J).EQ.-1.E0)
     2        .OR. (IOPTION.EQ.3 .AND. GCLRTMP(I,J).EQ.0.)) THEN
                  NLPTS=NLPTS+1
                  SUM=SUM+GHR(II,JJ) 
                ENDIF
 250          CONTINUE
 275        CONTINUE   
            IF(NLPTS.NE.0) THEN 
              GLR(I,J)=SUM
            ENDIF 
C
          ELSE
C 
C           * FOR DISCRETE-VALUED FIELDS, KEEP TRACK OF EACH QUALIFYING HIGH- 
C           * RESOLUTION POINT VALUE IN ARRAY VAL, AND THEIR DISTANCE FROM THE
C           * LOW-RESOLUTION GRID POINT IN ARRAY DIST.
C 
            DO 400 JJ=LATL(J),LATH(J) 
              DISTLAT=DLAT(J)-RLAT(JJ)
              DO 300 LL=LONL(I),LONH(I) 
                IF(LL.GT.NLG) THEN
                  II=LL-NLG 
                ELSE
                  II=LL 
                ENDIF 
                IF(GCHRTMP(II,JJ).EQ.GCLRTMP(I,J) 
     1        .OR. (IOPTION.EQ.2 .AND. GCLRTMP(I,J).EQ.-1.E0)
     2        .OR. (IOPTION.EQ.3 .AND. GCLRTMP(I,J).EQ.0.)) THEN
                  NLPTS=NLPTS+1
                  VAL(NLPTS)=GHR(II,JJ) 
                  DISTRY=ABS(DLON(I)-RLON(II))
                  DISTLON=MIN(DISTRY,(360.E0-DISTRY)) 
                  DIST(NLPTS)=(FACTL*(DISTLON**2)+DISTLAT**2)*
     1                        ((PI/180.E0)**2)
                ENDIF
  300         CONTINUE
  400       CONTINUE
          ENDIF
C 
C         * SKIP TO "GGFILL" SUBROUTINE IF NO HIGH-RESOLUTION POINTS IN
C         * LOW-RESOLUTION GRID SQUARE DEFINED BY (I,J).
C 
          IF(NLPTS.EQ.0 .AND. ICHOICE.LT.4) THEN
            IF(MASK_ROCK(I,J).EQ.1.)                         THEN
C
C             * THIS IS A LAND POINT TURNED TO ROCK, SO USE 
C             * SPECIAL VALUE.
C
              GLR(I,J)=ROCK_SPVAL
            ELSE   
              PRINT *, '0NO HIGH-RESOLUTION INFORMATION FOR:'
              PRINT *, ' I,J,GCLR = ',I,J,GCLRTMP(I,J)
              PRINT *, ' LATL,LATH,LONL,LONH = ',LATL(J),LATH(J),
     1                   LONL(I),LONH(I)
              DO 475 JJ=LATL(J),LATH(J) 
                DO 450 LL=LONL(I),LONH(I) 
                  IF(LL.GT.NLG) THEN
                    II=LL-NLG 
                  ELSE
                    II=LL 
                  ENDIF 
                  PRINT *, ' II,JJ,GCHR = ',II,JJ,GCHRTMP(II,JJ)
  450           CONTINUE
  475         CONTINUE   
              NBADPTSX=NBADPTSX+1
              LONBX(NBADPTSX)=I
              LATBX(NBADPTSX)=J
              GLR(I,J)=SPVAL
              GO TO 800
            ENDIF  
          ENDIF 
C 
C         * THE REST OF DO-LOOP 800 IS CONCERNED WITH THE MOST FREQUENTLY-
C         * OCCURRING CASES.
C 
          IF(ICHOICE.EQ.0 .OR. ICHOICE.EQ.2) THEN
            IF(NLPTS.EQ.1) THEN
C
C             * IF ONLY ONE HIGH-RESOLUTION GRID POINT EXISTS, RETURN ITS VALUE.
C
              GLR(I,J)=VAL(1) 
            ELSE
C 
C             * CALCULATE NUMBER OF DISTINCT-VALUED POINTS (DEFINED BY NT), THEIR 
C             * FIRST-OCCURRING LOCATION (DEFINED BY ARRAY LOCFST) AND THE
C             * ASSOCIATED LOCATIONS WHERE THEY OCCUR IN ARRAY VAL (DEFINED BY
C             * ARRAY NMAX).
C 
              NEWMAX=0
              IF(ICHOICE.EQ.2) THEN 
C 
C               * THE FIELD BEING SMOOTHED IS GROUND COVER AND REQUIRES SPECIAL 
C               * TREATMENT FOR LOW-RESOLUTION GRID SQUARES HAVING ALL THREE TYPES
C               * OF GROUND COVER. IF THE MOST FREQUENTLY-OCCURRING VALUE IS LAND 
C               * BUT THERE ARE MORE (WATER+ICE) POINTS THAN LAND, THE RESULTING
C               * LOW-RESOLUTION POINT SHOULD BE RETURNED AS THE MORE FREQUENT
C               * VALUE OF WATER VERSUS ICE.
C 
                NT=0
                CALL WHENEQ(NLPTS,VAL,1, 0.E0,IVAL,NVALW) 
                IF(NVALW.NE.0) THEN 
                  NT=NT+1 
                  NMAX(NT)=NVALW
                  LOCFST(NT)=IVAL(1)
                ENDIF 
                CALL WHENEQ(NLPTS,VAL,1,+1.E0,IVAL,NVALI) 
                IF(NVALI.NE.0) THEN 
                  NT=NT+1 
                  NMAX(NT)=NVALI
                  LOCFST(NT)=IVAL(1)
                ENDIF 
                CALL WHENEQ(NLPTS,VAL,1,-1.E0,IVAL,NVALL) 
                IF(NVALL.NE.0) THEN 
                  NT=NT+1 
                  NMAX(NT)=NVALL
                  LOCFST(NT)=IVAL(1)
                ENDIF 
                MAXINT=MAX(NVALL,NVALW)
                NEWMAX=MAX(MAXINT,NVALI) 
                IF(NT.EQ.3.AND.(NVALL.LT.(NVALW+NVALI)).AND.NVALL.EQ. 
     1             NEWMAX) THEN 
                  NT=2
                  NEWMAX=MAX(NVALW,NVALI)
                ELSE IF(NT.EQ.3.AND.(NVALL.EQ.(NVALW+NVALI)).AND.
     1             NVALL.EQ.NEWMAX) THEN 
                  NT=3
                  NMAX(1)=NVALL 
                  NMAX(2)=NVALL 
                  NMAX(3)=NVALL 
                ENDIF 
              ELSE  
C 
C               * DO THE GENERAL CALCULATION. 
C 
                DO 500 N=1,NLPTS
                  IF(N.EQ.1) THEN 
                    NT=0
                    NUM=0 
                  ELSE
                    CALL WHENEQ(N-1,VAL,1,VAL(N),IVAL,NUM)
                  ENDIF 
                  IF(NUM.EQ.0) THEN 
                    NT=NT+1 
                    CALL WHENEQ(NLPTS,VAL,1,VAL(N),IVAL,NVAL) 
                    LOCFST(NT)=N
                    NMAX(NT)=NVAL 
                    IF(NVAL.GT.NEWMAX) NEWMAX=NVAL
                  ENDIF 
  500           CONTINUE
              ENDIF 
C 
C             * IF ONLY ONE VALUE EXISTS IN THE LOW-RESOLUTION GRID SQUARE, 
C             * RETURN ITS VALUE. 
C 
              IF(NT.EQ.1) THEN
                GLR(I,J)=VAL(LOCFST(1)) 
              ELSE
C 
C               * IF ONLY ONE UNIQUE-VALUED POINT HAS THE MOST FREQUENT OCCURRENCE
C               * NEWMAX, RETURN ITS VALUE. 
C 
                CALL WHENEQI(NT,NMAX,1,NEWMAX,IVAL,NVAL) 
                IF(NVAL.EQ.1) THEN
                  GLR(I,J)=VAL(LOCFST(IVAL(1))) 
                ELSE
C 
C                 * OTHERWISE, SEARCH THROUGH THE UNIQUE-VALUED POINTS TO 
C                 * DETERMINE THE VALUES HAVING THE MOST FREQUENT OCCURRENCE AS 
C                 * NEWMAX AND THEIR LOCATION IN ARRAY VAL (DEFINED BY ARRAY
C                 * LOCAT). 
C 
                  NPP=0 
                  DO 600 N=1,NT 
                    IF(NMAX(N).EQ.NEWMAX) THEN
                      TEMP=VAL(LOCFST(N)) 
                      CALL WHENEQ(NLPTS,VAL,1,TEMP,IVAL,NVAL) 
                      DO 550 IJK=1,NVAL 
                        NPP=NPP+1 
                        LOCAT(NPP)=IVAL(IJK)
  550                 CONTINUE
                    ENDIF 
  600             CONTINUE
C 
C                 * CHOOSE THE CLOSEST POINT TO THE TARGET HAVING THAT MAXIMUM- 
C                 * OCCURRING VALUE.
C 
                  DISTMIN=1.E20 
                  DO 700 N=1,NPP
                    IF(DIST(LOCAT(N)).LT.DISTMIN) THEN
                      DISTMIN=DIST(LOCAT(N))
                      NCHOICE=LOCAT(N)
                    ENDIF 
  700             CONTINUE
                  GLR(I,J)=VAL(NCHOICE) 
                ENDIF 
              ENDIF 
            ENDIF
          ENDIF
  800   CONTINUE
 900  CONTINUE
C
C     * FOR TROUBLE POINTS WITH NO HIGH-RES CONTRIBUTION, TRY
C     * USING NEAREST-NEIGHBOUR INFORMATION.
C
      NBADPTS=0
      DO I=1,NLOMAX
         LONB(I)=0.
         LATB(I)=0.
      ENDDO    
      IF(NBADPTSX.NE.0)                                 THEN
         CALL  GGFILL(GLR,GCLR,DLON,DLAT,LONB,LATB,LONBX,LATBX,
     1                ILG,ILG1,ILAT,NBADPTS,NBADPTSX,
     2                NLOMAX,ICHOICE,PI,SPVAL,OK)
      ENDIF
C
C     * REPEAT GREENWICH MERIDIAN AS EXTRA CYCLIC LONGITUDE.
C
      DO 950 J=1,ILAT
        GLR(ILG+1,J)=GLR(1,J)
  950 CONTINUE
C
      RETURN
      END
      SUBROUTINE GGFILL(GLR,MASK,DLON,DLAT,LONB,LATB,LONBX,LATBX,
     1                  ILG,ILG1,ILAT,NBADPTS,NBADPTSX,
     2                  NLOMAX,ICHOICE,PI,SPVAL,OK)
c      
C     * FEB 18/20 - M.LAZARE. PASS IN/OUT NBADPTSX,LONBX,LATBX,NLOMAX ALSO.
C     * MAR 07/08 - M.LAZARE. (MODIFIED TO ADD IF/ENDIF ON NLPTS.GT.0
C     *                        WHEN ICHOICE=0, ELSE GETS MEMORY FAULT).
C     * SEP 18/06 - F.MAJAESS (MODIFIED FOR TOLERANCE IN SPVAL)
C     * MAY 28/04 - M. LAZARE. BUGFIX TO INITIALIZE NEWMAX TO ZERO BEFORE
C     *                        LOOP 150.
C     * MAY 14/04 - M. LAZARE. CHANGE THE DIMENSION OF "LONB(1),
C     *                        LATB(1)" TO "*".
C     * OCT 30/97 - M. LAZARE.

C     * SUBROUTINE TO TRY AND "BORROW" INFORMATION FROM SURROUNDING LOW-
C     * RESOLUTION GRID POINTS TO DEFINE INITIAL FIELDS AT POINTS WHERE
C     * THERE IS NO HIGH-RESOLUTION INFORMATION AVAILABLE. 
C
C     * COMPASS DIRECTIONS N,NE,E,SE,S,SW,W,NW ARE CONSIDERED (NDIR=8).
C     * ANY OF THESE POINTS WHOSE LAND MASK MATCHES THAT OF THE POINT
C     * IN QUESTION ARE USED IN AN AREA-AVERAGED SENSE. THE SUBROUTINE
C     * ABORTS IF THIS IS NOT AN AREA-AVERAGING CASE (ICHOICE=1).
C
C     * NOTE THAT IF THE VALUE OF THE SURROUNDING POINT FIELD IS "SPVAL"
C     * THIS POINT IS NOT USED IN THE CALCULATION, SINCE THIS SPECIAL
C     * VALUE IS THE ONE INITIALLY STORED IN THE FIRST PASS THROUGH
C     * THE DATA, I.E. IT HAS NOT BEEN PROCESSED YET (I.E. NORTH AND/OR
C     * EAST OF THE CURRENT PROBLEM POINT).
C
C     * IF THIS IS STILL NOT SUCCESSFUL, THE ROUTINE PASSES "OK=.FALSE."
C     * BACK UP THROUGH "HRTOLR3" TO THE PHYSICS INITIALIZATION
C     * PROGRAM, WHICH SUBSEQUENTLY ABORTS.

      IMPLICIT REAL (A-H,O-Z),
     +INTEGER (I-N)
      PARAMETER (NDIR=8)
C
C     * INPUT/OUTPUT FIELDS:
C
      REAL GLR(ILG1,ILAT), MASK(ILG1,ILAT)
      REAL DLON(ILG), DLAT(ILAT)
      INTEGER LONB (NLOMAX), LATB (NLOMAX)
      INTEGER LONBX(NLOMAX), LATBX(NLOMAX)
C
C     * INTERNAL ARRAYS:
C
      REAL VAL(NDIR), DIST(NDIR)
      INTEGER NMAX(NDIR), LOCFST(NDIR), IVAL(NDIR), LOCAT(NDIR)
      INTEGER LON(NDIR), LAT(NDIR) 
C
      LOGICAL OK
C===========================================================================
C     * FIRST ABORT IF NOT AREA-AVERAGING.
C
      IF(ICHOICE.NE.0 .AND. ICHOICE.NE.1)     CALL XIT('GGFILL',-1)

C     * SETUP IN "SPVALT" THE TOLERANCE TO CHECK "SPVAL" AGAINST.

      SPVALT=1.E-6*SPVAL
C
C     * LOOP OVER BAD POINTS.
C
      OK=.TRUE.
      DO 300 NN=1,NBADPTSX
          I=LONBX(NN)
          J=LATBX(NN)
C
C         * DEFINE LAT/LON INDICES OF SURROUNDING POINTS IN A CLOCKWISE
C         * SENSE (NORTH=1,NE=2,EAST=3,...NW=8).
C
          IF(J.EQ.1)            THEN
              NPTS=5   
              LAT(1)=2
              LAT(2)=2
              LAT(3)=1
              LAT(4)=1
              LAT(5)=2    
              LON(1)=I 
              IF(I.EQ.1)               THEN   
                  LON(2)=2
                  LON(3)=2   
                  LON(4)=ILG1-1
                  LON(5)=ILG1-1     
              ELSE IF(I.EQ.ILG1-1)     THEN  
                  LON(2)=1
                  LON(3)=1   
                  LON(4)=ILG1-2
                  LON(5)=ILG1-2     
              ELSE
                  LON(2)=I+1
                  LON(3)=I+1   
                  LON(4)=I-1
                  LON(5)=I-1     
              ENDIF
          ELSE IF(J.EQ.ILAT)    THEN
              NPTS=5
              LAT(1)=ILAT
              LAT(2)=ILAT-1
              LAT(3)=ILAT-1
              LAT(4)=ILAT-1
              LAT(5)=ILAT
              LON(3)=I 
              IF(I.EQ.1)               THEN   
                  LON(1)=2
                  LON(2)=2   
                  LON(4)=ILG
                  LON(5)=ILG     
              ELSE IF(I.EQ.ILG)     THEN  
                  LON(1)=1
                  LON(2)=1   
                  LON(4)=ILG-1
                  LON(5)=ILG-1     
              ELSE
                  LON(1)=I+1
                  LON(2)=I+1   
                  LON(4)=I-1
                  LON(5)=I-1     
              ENDIF
          ELSE      
              NPTS=8
              LAT(1)=J+1
              LAT(2)=J+1
              LAT(3)=J
              LAT(4)=J-1
              LAT(5)=J-1
              LAT(6)=J-1
              LAT(7)=J
              LAT(8)=J+1          
              LON(1)=I 
              LON(5)=I 
              IF(I.EQ.1)               THEN   
                  LON(2)=2
                  LON(3)=2   
                  LON(4)=2
                  LON(6)=ILG
                  LON(7)=ILG     
                  LON(8)=ILG
              ELSE IF(I.EQ.ILG)     THEN  
                  LON(2)=1
                  LON(3)=1   
                  LON(4)=1
                  LON(6)=ILG-1
                  LON(7)=ILG-1     
                  LON(8)=ILG-1 
              ELSE
                  LON(2)=I+1
                  LON(3)=I+1   
                  LON(4)=I+1
                  LON(6)=I-1     
                  LON(7)=I-1
                  LON(8)=I-1
              ENDIF     
          ENDIF
C   
          IF(ICHOICE.EQ.0 )                                   THEN
C
C 
C           * FOR DISCRETE-VALUED FIELDS, KEEP TRACK OF EACH QUALIFYING HIGH- 
C           * RESOLUTION POINT VALUE IN ARRAY VAL, AND THEIR DISTANCE FROM THE
C           * LOW-RESOLUTION GRID POINT IN ARRAY DIST.
C 
            NLPTS=0
            DO 100 ID=1,NPTS
              II=LON(ID)
              JJ=LAT(ID)
              DISTLAT=DLAT(J)-DLAT(JJ)
              FACTL=(COS(DLAT(J)*PI/180.E0))**2 
              IF(MASK(II,JJ).EQ.MASK(I,J) .AND. 
     1              ABS(GLR(II,JJ)-SPVAL).GT.SPVALT)THEN
                NLPTS=NLPTS+1
                VAL(NLPTS)=GLR(II,JJ) 
                DISTRY=ABS(DLON(I)-DLON(II))
                DISTLON=MIN(DISTRY,(360.E0-DISTRY)) 
                DIST(NLPTS)=(FACTL*(DISTLON**2)+DISTLAT**2)*
     1                      ((PI/180.E0)**2)
              ENDIF
  100       CONTINUE
C
C           * NOW DO THE REMAINING CALCULATION. 
C 
            IF(NLPTS.GT.0)                              THEN
             NEWMAX=0
             DO 150 N=1,NLPTS
              IF(N.EQ.1) THEN 
                NT=0
                NUM=0 
              ELSE
                CALL WHENEQ(N-1,VAL,1,VAL(N),IVAL,NUM)
              ENDIF 
              IF(NUM.EQ.0) THEN 
                NT=NT+1 
                CALL WHENEQ(NLPTS,VAL,1,VAL(N),IVAL,NVAL) 
                LOCFST(NT)=N
                NMAX(NT)=NVAL 
                IF(NVAL.GT.NEWMAX) NEWMAX=NVAL
              ENDIF 
  150        CONTINUE
C 
C            * IF ONLY ONE VALUE EXISTS IN THE LOW-RESOLUTION GRID SQUARE, 
C            * RETURN ITS VALUE. 
C 
             IF(NT.EQ.1) THEN
              GLR(I,J)=VAL(LOCFST(1)) 
             ELSE
C 
C             * IF ONLY ONE UNIQUE-VALUED POINT HAS THE MOST FREQUENT 
C             * OCCURRENCE (NEWMAX), RETURN ITS VALUE. 
C 
              CALL WHENEQI(NT,NMAX,1,NEWMAX,IVAL,NVAL) 
              IF(NVAL.EQ.1) THEN
                GLR(I,J)=VAL(LOCFST(IVAL(1))) 
              ELSE
C 
C               * OTHERWISE, SEARCH THROUGH THE UNIQUE-VALUED POINTS TO 
C               * DETERMINE THE VALUES HAVING THE MOST FREQUENT OCCURRENCE AS 
C               * NEWMAX AND THEIR LOCATION IN ARRAY VAL (DEFINED BY ARRAY
C               * LOCAT). 
C 
                NPP=0 
                DO 175 N=1,NT 
                  IF(NMAX(N).EQ.NEWMAX) THEN
                    TEMP=VAL(LOCFST(N)) 
                    CALL WHENEQ(NLPTS,VAL,1,TEMP,IVAL,NVAL) 
                    DO 170 IJK=1,NVAL 
                      NPP=NPP+1 
                      LOCAT(NPP)=IVAL(IJK)
  170               CONTINUE
                  ENDIF 
  175           CONTINUE
C 
C               * CHOOSE THE CLOSEST POINT TO THE TARGET HAVING THAT MAXIMUM- 
C               * OCCURRING VALUE.
C 
                DISTMIN=1.E20 
                DO 180 N=1,NPP
                  IF(DIST(LOCAT(N)).LT.DISTMIN) THEN
                    DISTMIN=DIST(LOCAT(N))
                    NCHOICE=LOCAT(N)
                  ENDIF 
  180           CONTINUE
                GLR(I,J)=VAL(NCHOICE) 
              ENDIF 
             ENDIF 
            ENDIF

          ELSE
C 
C           * FOR CONTINUOUS FIELDS, AREA-AVERAGE THESE POINTS. 
C 
            BIGAREA=0.E0
            SUM=0.E0
            NLPTS=0     
C
            DO 200 ID=1,NPTS
              II=LON(ID)
              JJ=LAT(ID)
C
              IF(JJ.EQ.ILAT) THEN 
                  SLATP=90.E0 
              ELSE
                  SLATP=0.5E0*(DLAT(JJ+1)+DLAT(JJ)) 
              ENDIF 
              IF(JJ.EQ.1) THEN
                  SLATM=-90.E0
              ELSE
                  SLATM=0.5E0*(DLAT(JJ-1)+DLAT(JJ)) 
              ENDIF 
              FACTLAT=(COS(DLAT(JJ)*PI/180.E0))*(SLATP-SLATM)*PI/180.E0 
C
              IF(II.EQ.ILG)     THEN
                  IIM1=II-1
                  SLONP=0.5E0*(DLON(II)+360.E0)
                  SLONM=0.5E0*(0.E0-DLON(ILG))
              ELSE IF(II.EQ.1)THEN
                  IIP1=II+1
                  SLONP=0.5E0*(DLON(IIP1)+DLON(II))
                  SLONM=0.5E0*(DLON(II)+0.E0)
              ELSE 
                  IIP1=II+1
                  IIM1=II-1
                  SLONP=0.5E0*(DLON(IIP1)+DLON(II))
                  SLONM=0.5E0*(DLON(IIM1)+DLON(II))
              ENDIF
C
              IF(MASK(II,JJ).EQ.MASK(I,J) .AND. 
     1              ABS(GLR(II,JJ)-SPVAL).GT.SPVALT)THEN
                  NLPTS=NLPTS+1
                  AREA=FACTLAT*((SLONP-SLONM)*PI/180.E0)
                  SUM=SUM+AREA*GLR(II,JJ) 
                  BIGAREA=BIGAREA+AREA
              ENDIF
  200       CONTINUE     
C
            IF(NLPTS.NE.0) THEN 
              GLR(I,J)=SUM/BIGAREA
            ENDIF
          ENDIF
C
C         * FINALLY, PRINT OUT RESULTS OF CALCULATION OR WARNING
C         * MESSAGE.
C
          IF(NLPTS.NE.0) THEN
              PRINT *, '0SUCCESSFUL FILL! I,J,MASK,GLR = ',I,J,
     1                   MASK(I,J),GLR(I,J)
              PRINT *, ' SURROUNDING POINTS USED WERE:'
              DO 250 ID=1,NPTS
                  II=LON(ID)
                  JJ=LAT(ID) 
                  IF(MASK(II,JJ).EQ.MASK(I,J) .AND. 
     1              ABS(GLR(II,JJ)-SPVAL).GT.SPVALT)THEN
                      PRINT *, ' I,J,MASK,GLR = ',II,JJ,
     1                           MASK(II,JJ),GLR(II,JJ)
                  ENDIF
  250         CONTINUE
          ELSE
              OK=.FALSE.
              NBADPTS=NBADPTS+1
              LONB(NBADPTS)=I
              LATB(NBADPTS)=J
              PRINT *, '0UNSUCCESSFUL FILL! NO VALID SURROUNDING PTS!'
              PRINT *, ' NO POINTS FOUND WITHIN GRID SQUARE CENTRED AT',
     1                 ' I,J = ',I,J
           ENDIF
  300 CONTINUE
C
      RETURN
      END
