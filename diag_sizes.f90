# include "cppdef_sizes.h"
module diag_sizes
    implicit none

    !==================
    ! CPP Replacements
    !==================
    ! number of model levels
    integer, parameter :: SIZES_ILEV = _PAR_ILEV

    ! number of grid longitudes 
    integer, parameter :: SIZES_LON = _PAR_LON    ! I = SIZES_LON+1

    ! number of grid latitudes
    integer, parameter :: SIZES_LAT = _PAR_LAT    ! J 

    ! n spectral truncation wave number
    integer, parameter :: SIZES_LRT = _PAR_LRT    ! N=LRT+1 (lrt -> lrlmt -> dimgt -> LR=lrt+1)

    ! m spectral truncation wave number
    integer, parameter :: SIZES_LMT = _PAR_LMT    ! M=LMT+1 (lmt -> lrlmt -> dimgt -> LM=lmt+1)
    
    ! spectral truncation type (0 = rhomboidal, 2 = triangular)
    integer, parameter :: SIZES_TYP = _PAR_TYP

    ! total number of complex elements in the spectral triangle
    ! CSS NOTE: this depends on LRT, LMT, and TYP, so we may want to calculate it in the code
    !           - See dimgt.f to determine how this is calculated, along with setting LRT, and LMT
    integer, parameter :: SIZES_LA = _PAR_LA 

    ! number of pressure levels
    integer, parameter :: SIZES_PLEV = _PAR_PLEV

    ! number of lons/lat for a subset of the program lib which 
    !   handle large record fields (1x1 grid) 
    integer, parameter :: SIZES_BLON = _PAR_BLON
    integer, parameter :: SIZES_BLAT = _PAR_BLAT   ! includes equator

    ! max time series length
    integer, parameter :: SIZES_TSL = _PAR_TSL

    ! machine integer switch
    integer, parameter :: SIZES_MACH = _PAR_MACH

    !=================
    ! Constant Values (set in pgmparm)
    !=================
    ! number of tracers
    !   CSS NOTE: this should be set via cpp keys, no?
    integer, parameter :: NTRAC = 10

    ! PLID minimum value
    real, parameter :: PTMIN = 1.E-10

    !===================
    ! Derived Variables
    !===================
    ! CSS NOTE: try to replace all variables that have _NUMBER
    !   - These are mostly taken directly from calculations done in pgmparm and dimgt

    ! SET VARS TO MATCH THOSE SEEN IN PGMPARM - TRY TO CHANGE THESE
    integer, parameter :: SIZES_MAXLEV 	= max(SIZES_ILEV, SIZES_PLEV)
    integer, parameter :: SIZES_LONP1  	= SIZES_LON + 1
    integer, parameter :: SIZES_LMTP1  	= SIZES_LMT + 1
    integer, parameter :: SIZES_LRTP1  	= SIZES_LRT + 1
    integer, parameter :: SIZES_NLM    	= 3*(SIZES_LMTP1 - 1) + SIZES_LMTP1 ! only used in 1 plotting program.. it gets calculated there too
    integer, parameter :: SIZES_BLONP1 	= SIZES_BLON + 1

    integer, parameter :: SIZES_LONP2	= SIZES_LON + 2
    integer, parameter :: x64IP1    = 64*SIZES_LONP2
    integer, parameter :: x64IP1P1  = x64IP1 + 1
    integer, parameter :: LIP3      = SIZES_MAXLEV*(SIZES_LONP1+3)
    integer, parameter :: x2LIP3    = 2*LIP3
    integer, parameter :: x13LHI    = 13*SIZES_MAXLEV*int(0.5e0*(SIZES_LONP1+1))
    integer, parameter :: x17LHI    = 17*SIZES_MAXLEV*int(0.5e0*(SIZES_LONP1+1))
    integer, parameter :: LREC      = (SIZES_LONP1+1)*SIZES_MAXLEV*(4+NTRAC)
    
    integer, parameter :: IJ        = SIZES_LONP1*SIZES_LAT
    integer, parameter :: x2IJ      = 2*IJ
    integer, parameter :: x26IJ     = 26*IJ
    integer, parameter :: x40IJ     = 40*IJ
    integer, parameter :: HIJ       = int((IJ + 1)/2.e0)
    integer, parameter :: IJP10     = IJ + 10
    integer, parameter :: LIJ       = SIZES_MAXLEV*IJ
    integer, parameter :: LP1IJ     = (SIZES_MAXLEV + 1)*IJ
    integer, parameter :: PLIJ      = SIZES_PLEV*IJ
    
    integer, parameter :: XIJ       = MAX(SIZES_LONP1,SIZES_LAT)
    integer, parameter :: x26XIJ    = 26*XIJ
    integer, parameter :: XIP1J     = MAX(SIZES_LONP1+1,SIZES_LAT) 
    integer, parameter :: X100J     = MAX(100,SIZES_LAT) 
    integer, parameter :: JX100J    = SIZES_LAT*X100J
    integer, parameter :: LXIJ      = SIZES_MAXLEV*XIJ
    integer, parameter :: LXIP1J    = SIZES_MAXLEV*XIP1J

    integer, parameter :: JLP2LP2   = SIZES_LAT*(SIZES_MAXLEV+2)*(SIZES_MAXLEV+2)

    integer, parameter :: BIP3      = SIZES_BLONP1+3
    integer, parameter :: x2BIP3    = 2*BIP3
    integer, parameter :: x3BIP3    = 3*BIP3
    integer, parameter :: x3HBIP3   = 3*INT((SIZES_BLONP1+4)/2.E0)
    integer, parameter :: BIP5      = SIZES_BLONP1+5
    integer, parameter :: HBIHBJ    = (INT((SIZES_BLONP1+1)/2.E0)-1)*INT((SIZES_BLAT+1)/2.E0)
    integer, parameter :: HBJ       = INT((SIZES_BLAT+1)/2.E0)
    integer, parameter :: BIJ       = SIZES_BLONP1*SIZES_BLAT
    integer, parameter :: XBIBJ     = MAX(SIZES_BLONP1,SIZES_BLAT)
    integer, parameter :: BIJP10    = BIJ+10
    integer, parameter :: LBJ       = SIZES_MAXLEV*SIZES_BLAT
    integer, parameter :: LBIJ      = SIZES_MAXLEV*BIJ
    integer, parameter :: LXBIBJ    = SIZES_MAXLEV*XBIBJ
    integer, parameter :: L2RAIP1J  = SIZES_MAXLEV*(2*(SIZES_LA+SIZES_LMTP1)+(SIZES_LONP1+1)*SIZES_LAT)

    integer, parameter :: LP1       = SIZES_MAXLEV+1
    integer, parameter :: LM1       = SIZES_MAXLEV-1
    integer, parameter :: LP2       = SIZES_MAXLEV+2
    integer, parameter :: LM3       = SIZES_MAXLEV-3
    integer, parameter :: x8L       = 8*SIZES_MAXLEV  
    integer, parameter :: x4LP3     = 4*SIZES_MAXLEV+3
    integer, parameter :: LL        = SIZES_MAXLEV*SIZES_MAXLEV
    integer, parameter :: X33L      = MAX(33,SIZES_MAXLEV)
    integer, parameter :: X50L      = MAX(50,SIZES_MAXLEV)

    integer, parameter :: PLP1      = SIZES_PLEV+1

    integer, parameter :: MAXC      = MAX((SIZES_LMTP1+1)*SIZES_LAT,(SIZES_LA+SIZES_LMTP1))
    integer, parameter :: x2MAXC    = 2*MAX((SIZES_LMTP1+1)*SIZES_LAT,(SIZES_LA+SIZES_LMTP1))

    integer, parameter :: x2MM      = 2*SIZES_LMTP1*SIZES_LMTP1
    integer, parameter :: MP1       = SIZES_LMTP1+1 
    integer, parameter :: x2MP1     = 2*(SIZES_LMTP1+1)
    integer, parameter :: NLMNLM    = SIZES_NLM*SIZES_NLM
    integer, parameter :: x6MP1     = 6*(SIZES_LMTP1+1)

    integer, parameter :: MP1J      = (SIZES_LMTP1+1)*SIZES_LAT
    integer, parameter :: x2MP1J    = 2*MP1J

    integer, parameter :: MP1JL     = (SIZES_LMTP1+1)*SIZES_LAT*SIZES_MAXLEV
    integer, parameter :: NPM       = SIZES_LRTP1+SIZES_LMTP1

    integer, parameter :: x2R       = 2*SIZES_LA
    integer, parameter :: RPM       = SIZES_LA+SIZES_LMTP1 
    integer, parameter :: x2RPM     = 2*RPM

    integer, parameter :: x2RPM2MP1 = min(2*(SIZES_LA+SIZES_LMTP1)*2*(SIZES_LMTP1+1), 6000000)
    integer, parameter :: RP2M      = SIZES_LA+(2*SIZES_LMTP1)
    integer, parameter :: RP2MP1    = RP2M+1

    integer, parameter :: RL        =  SIZES_LA*SIZES_MAXLEV 
    integer, parameter :: x2RL      = 2*RL
    integer, parameter :: R2LP1     = SIZES_LA*(2*SIZES_MAXLEV+1)
    integer, parameter :: RLP1      = SIZES_LA*(SIZES_MAXLEV+1)
    integer, parameter :: x6RPML    = 6*(SIZES_LA+SIZES_LMTP1)*SIZES_MAXLEV 

    integer, parameter :: TSLP1     = SIZES_TSL+1
    integer, parameter :: HTSL      = int(TSLP1/2.E0)
    integer, parameter :: x2TSLP1   = 2*SIZES_TSL+1
    integer, parameter :: x6TSL     = 6*SIZES_TSL
    integer, parameter :: x6TSLP1   = 6*SIZES_TSL+ 1
    integer, parameter :: x6TSLP18  = 6*SIZES_TSL+18
    integer, parameter :: x7TSL     = 7*SIZES_TSL
    integer, parameter :: x7TSLP1   = 7*SIZES_TSL+1
    integer, parameter :: x12TSL    = 12*SIZES_TSL
    integer, parameter :: x1025TSL  = min(1025*SIZES_TSL,max(13*SIZES_TSL,1025*10241))

    ! work array size
    integer, parameter :: WRKS      = max((SIZES_LONP1+3)*SIZES_MAXLEV+64*(SIZES_LONP1+1),2*SIZES_LA)

    ! I/O buffers
    integer, parameter :: JV        = SIZES_LAT*SIZES_MACH
    integer, parameter :: IJV       = SIZES_LONP1*JV
    integer, parameter :: XIJV      = max(SIZES_LONP1,SIZES_LAT)*SIZES_MACH 
    integer, parameter :: JLP2LP2V  = SIZES_LAT*(SIZES_MAXLEV+2)*(SIZES_MAXLEV+2)*SIZES_MACH 
    integer, parameter :: BJV       = SIZES_BLAT*SIZES_MACH
    integer, parameter :: BIV       = SIZES_BLONP1*SIZES_MACH
    integer, parameter :: BIJV      = SIZES_BLONP1*SIZES_BLAT*SIZES_MACH 
    integer, parameter :: BIJP10V   = 10+SIZES_BLONP1*SIZES_BLAT*SIZES_MACH 
    integer, parameter :: x2RPMV    = 2*(SIZES_LA+SIZES_LMTP1)*SIZES_MACH 
    integer, parameter :: x2MAXCV   = 2*MAX((SIZES_LMTP1+1)*SIZES_LAT,(SIZES_LA+SIZES_LMTP1))*SIZES_MACH 
    integer, parameter :: x2RV      = 2*SIZES_LA*SIZES_MACH 
    integer, parameter :: x2MP1JV   = 2*(SIZES_LMTP1+1)*SIZES_LAT*SIZES_MACH 
    integer, parameter :: NPMV      = (SIZES_LRTP1+SIZES_LMTP1)*SIZES_MACH 
    integer, parameter :: TSLV      = SIZES_TSL*SIZES_MACH
    integer, parameter :: LRECV     = (SIZES_LONP1+1)*SIZES_MAXLEV*(4+NTRAC)*SIZES_MACH
    integer, parameter :: XBIBJV    = max(SIZES_BLONP1,SIZES_BLAT)*SIZES_MACH
    integer, parameter :: LXBIBJV   = SIZES_MAXLEV*max(SIZES_BLONP1,SIZES_BLAT)*SIZES_MACH

    ! ocean params -> PROBABLY NOT NEEDED
    !   - WE SHOULD DELETE ALL THE FILES THAT NEED THESE
    integer, parameter :: OI        = 769
    integer, parameter :: OJ        = 384
    integer, parameter :: OL        = 200
    integer, parameter :: OIJ       = OI*OJ
    integer, parameter :: OIJV      = OI*OJ*SIZES_MACH
    integer, parameter :: OIP2      = OI+2
    integer, parameter :: OJP2      = OJ+2
    integer, parameter :: OIP2JP2   = (OI+2)*(OJ+2)
    integer, parameter :: OIP2JP2V  = (OI+2)*(OJ+2)*SIZES_MACH

end module
