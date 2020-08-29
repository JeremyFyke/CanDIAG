# include "cppdef_sizes.h"
module diag_sizes
    implicit none

    !==================
    ! CPP Replacements
    !==================
    ! number of model levels
    integer, parameter :: ILEV = _PAR_ILEV  ! L

    ! number of grid longitudes 
    integer, parameter :: LON = _PAR_LON    ! I = LON+1

    ! number of grid latitudes
    integer, parameter :: LAT = _PAR_LAT    ! J 

    ! n spectral truncation wave number
    integer, parameter :: LRT = _PAR_LRT    ! N=LRT+1 (lrt -> lrlmt -> dimgt -> LR=lrt+1)

    ! m spectral truncation wave number
    integer, parameter :: LMT = _PAR_LMT    ! M=LMT+1 (lmt -> lrlmt -> dimgt -> LM=lmt+1)
    
    ! spectral truncation type (0 = rhomboidal, 2 = triangular)
    integer, parameter :: TYP = _PAR_TYP

    ! total number of complex elements in the spectral triangle
    ! CSS NOTE: this depends on LRT, LMT, and TYP, so we may want to calculate it in the code
    !           - See dimgt.f to determine how this is calculated, along with setting LRT, and LMT
    integer, parameter :: LA = _PAR_LA 

    ! number of pressure levels
    integer, parameter :: PLV = _PAR_PLV

    ! number of lons/lat for a subset of the program lib which 
    !   handle large record fields (1x1 grid) 
    integer, parameter :: BLON = _PAR_BLN
    integer, parameter :: BLAT = _PAR_BLT   ! includes equator

    ! max time series length
    integer, parameter :: TSL = _PAR_TSL

    ! machine integer switch
    integer, parameter :: MACH = _PAR_MACH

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
    !   - These are mostly taken directly from calculations done in pgmparm

    ! SET VARS TO MATCH THOSE SEEN IN PGMPARM - TRY TO CHANGE THESE
    integer, parameter :: L         = ILEV      ! look at replacing altogether
    integer, parameter :: I         = LON + 1
    integer, parameter :: J         = LAT
    integer, parameter :: PL        = PLV
    integer, parameter :: M         = LMT + 1   ! check this - see dimgt.f
    integer, parameter :: N         = LRT + 1   ! check this - see dimgt.f
    integer, parameter :: R         = LA
    integer, parameter :: NLM       = 3*(M - 1) + M 
    integer, parameter :: L         = max(L,PL)
    integer, parameter :: BI        = BLN + 1
    integer, parameter :: BJ        = BLT
    integer, parameter :: V         = MACH

    integer, parameter :: IM1       = LON       ! look at replacing altogether
    integer, parameter :: IP1       = I + 1
    integer, parameter :: _64IP1    = 64*IP1
    integer, parameter :: _64IP1P1  = _64PIP1 + 1
    integer, parameter :: LIP3      = L*(I+3)
    integer, parameter :: _2LIP3    = 2*LIP3
    integer, parameter :: _13LHI    = 13*L*int(0.5e0*(I+1))
    integer, parameter :: _17LHI    = 17*L*int(0.5e0*(I+1))
    integer, parameter :: LREC      = (I+1)*L*(4+NTRAC)
    
    integer, parameter :: IJ        = I*J
    integer, parameter :: _2IJ      = 2*IJ
    integer, parameter :: _26IJ     = 26*IJ
    integer, parameter :: _40IJ     = 40*IJ
    integer, parameter :: HIJ       = int((IJ + 1)/2.e0)
    integer, parameter :: IJP10     = IJ + 10
    integer, parameter :: LIJ       = L*IJ
    integer, parameter :: LP1IJ     = (L + 1)*IJ
    integer, parameter :: PLIJ      = PL*IJ
    
    integer, parameter :: XIJ       = MAX(I,J)
    integer, parameter :: _26XIJ    = 26*XIJ
    integer, parameter :: XIP1J     = MAX(I+1,J) 
    integer, parameter :: X100J     = MAX(100,J) 
    integer, parameter :: JX100J    = J*X100J
    integer, parameter :: LXIJ      = L*XIJ
    integer, parameter :: LXIP1J    = L*XIP1J

    integer, parameter :: JLP2LP2   = J*(L+2)*(L+2)

    integer, parameter :: BIP3      = BI+3
    integer, parameter :: _2BIP3    = 2*BIP3
    integer, parameter :: _3BIP3    = 3*BIP3
    integer, parameter :: _3HBIP3   = 3*INT((BI+4)/2.E0)
    integer, parameter :: BIP5      = BI+5
    integer, parameter :: HBIHBJ    = (INT((BI+1)/2.E0)-1)*INT((BJ+1)/2.E0)
    integer, parameter :: HBJ       = INT((BJ+1)/2.E0)
    integer, parameter :: BIJ       = BI*BJ
    integer, parameter :: XBIBJ     = MAX(BI,BJ)
    integer, parameter :: BIJP10    = BIJ+10
    integer, parameter :: LBJ       = L*BJ
    integer, parameter :: LBIJ      = L*BIJ
    integer, parameter :: LXBIBJ    = L*XBIBJ
    integer, parameter :: L2RAIP1J  = L*(2*(R+M)+(I+1)*J)

    integer, parameter :: LP1       = L+1
    integer, parameter :: LM1       = L-1
    integer, parameter :: LP2       = L+2
    integer, parameter :: LM3       = L-3
    integer, parameter :: 8L        = 8*L  
    integer, parameter :: 4LP3      = 4*L+3
    integer, parameter :: LL        = L*L
    integer, parameter :: X33L      = MAX(33,L)
    integer, parameter :: X50L      = MAX(50,L)

    integer, parameter :: PLP1      = PL+1

    integer, parameter :: MAXC      = MAX((M+1)*J,(R+M))
    integer, parameter :: _2MAXC    = 2*MAX((M+1)*J,(R+M))

    integer, parameter :: _2MM      = 2*M*M
    integer, parameter :: MP1       = M+1 
    integer, parameter :: _2MP1     = 2*(M+1)
    integer, parameter :: NLMNLM    = NLM*NLM
    integer, parameter :: _6MP1     = 6*(M+1)

    integer, parameter :: MP1J      = (M+1)*J
    integer, parameter :: _2MP1J    = 2*MP1J

    integer, parameter :: MP1JL     = (M+1)*J*L
    integer, parameter :: NPM       = N+M

    integer, parameter :: _2R       = 2*R
    integer, parameter :: RPM       = R+M 
    integer, parameter :: _2RPM     = 2*RPM

    integer, parameter :: _2RPM2MP1 = min(2*(R+M)*2*(M+1), 6000000)
    integer, parameter :: RP2M      = R+(2*M)
    integer, parameter :: RP2MP1    = RP2M+1

    integer, parameter :: RL        =  R*L 
    integer, parameter :: _2RL      = 2*RL
    integer, parameter :: R2LP1     = R*(2*L+1)
    integer, parameter :: RLP1      = R*(L+1)
    integer, parameter :: _6RPML    = 6*(R+M)*L 

    integer, parameter :: TSLP1     = TSL+1
    integer, parameter :: HTSL      = int(TSLP1/2.E0)
    integer, parameter :: _2TSLP1   = 2*TSL+1
    integer, parameter :: _6TSL     = 6*TSL
    integer, parameter :: _6TSLP1   = 6*TSL+ 1
    integer, parameter :: _6TSLP18  = 6*TSL+18
    integer, parameter :: _7TSL     = 7*TSL
    integer, parameter :: _7TSLP1   = 7*TSL+1
    integer, parameter :: _12TSL    = 12*TSL
    integer, parameter :: _1025TSL  = min(1025*TSL,max(13*TSL,1025*10241))

    ! work array size
    integer, parameter :: WRKS      = max((I+3)*L+64*(I+1),2*R)

    ! I/O buffers
    integer, parameter :: JV        = J*V
    integer, parameter :: IJV       = I*JV
    integer, parameter :: XIJV      = max(I,J)*V 
    integer, parameter :: JLP2LP2V  = J*(L+2)*(L+2)*V 
    integer, parameter :: BJV       = BJ*V
    integer, parameter :: BIV       = BI*V
    integer, parameter :: BIJV      = BI*BJ*V 
    integer, parameter :: BIJP10V   = 10+BI*BJ*V 
    integer, parameter :: _2RPMV    = 2*(R+M)*V 
    integer, parameter :: _2MAXCV   = 2*MAX((M+1)*J,(R+M))*V 
    integer, parameter :: _2RV      = 2*R*V 
    integer, parameter :: _2MP1JV   = 2*(M+1)*J*V 
    integer, parameter :: NPMV      = (N+M)*V 
    integer, parameter :: TSLV      = TSL*V
    integer, parameter :: LRECV     = (I+1)*L*(4+NTRAC)*V
    integer, parameter :: XBIBJV    = max(BI,BJ)*V
    integer, parameter :: LXBIBJV   = L*max(BI,BJ)*V

    ! ocean params -> PROBABLY NOT NEEDED
    !   - WE SHOULD DELETE ALL THE FILES THAT NEED THESE
    integer, parameter :: OI        = 769
    integer, parameter :: OJ        = 384
    integer, parameter :: OL        = 200
    integer, parameter :: OIJ       = OI*OJ
    integer, parameter :: OIJV      = OI*OJ*V
    integer, parameter :: OIP2      = OI+2
    integer, parameter :: OJP2      = OJ+2
    integer, parameter :: OIP2JP2   = (OI+2)*(OJ+2)
    integer, parameter :: OIP2JP2V  = (OI+2)*(OJ+2)*V

end module
