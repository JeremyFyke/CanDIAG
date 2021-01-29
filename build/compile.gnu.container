# Make variables for GFORTRAN on Cedar (singularity)
#====================================================

# Fortran settings
FC = gfortran
FFLAGS_OPT = -O2
FFLAGS_DEBUG = -O0 -g -traceback
FFLAGS_32BIT = -fPIC -fconvert=big-endian -fno-range-check  -L/usr/lib -lnetcdf -lnetcdff -I/usr/include
FFLAGS_64BIT = $(FFLAGS_32BIT) -fdefault-real-8 -fdefault-integer-8
MOD_FLAG = -J
CPP_FLAG=-cpp

# C settings
CC = cc
CFLAGS = 

# link flags for plotting programs
#	! CURRENTLY NOT SUPPORTED ON XC50s !
PLT_LDFLAGS = 
