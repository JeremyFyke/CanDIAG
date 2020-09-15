# TODO:
#	- mess with the module flag.. I'm not sure I'm using it the best
#	- try to remove the reliance on VPATH, as it slows things down due to the searching

FC = ftn
LD = ftn
FFLAGS_OPT = -02
FFLAGS_DEBUG = -O0 -g

FFLAGS = -fpic

LIB_DIR = ./lib
BIN_DIR = ./bin
BUILD_DIR = .

# define directories to search for source files
VPATH = $(shell find ../lssub -type d)

# find all Fortran subroutine files in ../lssub and define object targets in the LIB_DIR
LIB_SOURCE = $(shell find ../lssub/ -type f -name '*.f')
LIB_OBJECT = $(patsubst %.f, $(LIB_DIR)/%.o, $(notdir $(LIB_SOURCE)))

# find all Fortran program files in ../lspgm
DIAG_BIN_SOURCE = $(shell find ../lspgm/ -path ../lspgm/plots -prune -false -o -type f -name '*.f')
PLOT_BIN_SOURCE = $(shell find ../lspgm/plots -type f -name '*.f')
DIAG_BIN_TARGETS= $(addprefix bin/, $(notdir $(basename $(DIAG_BIN_SOURCE))))

.PHONY: clean dummy all_64bit all_32bit

# define function to create rules for each binary
define BIN_RULE
bin/$(1): $(2) $(LIB_DIR)/libcandiag.a $(LIB_DIR)/diag_sizes.o
	mkdir -p $(BIN_DIR)
	$(FC) $(FFLAGS) -o $(BIN_DIR)/$(1) $(2) $(LIB_DIR)/libcandiag.a $(LIB_DIR)/diag_sizes.o -module $(LIB_DIR)
endef
$(foreach bin_source,$(DIAG_BIN_SOURCE),$(eval $(call BIN_RULE,$(notdir $(basename $(bin_source))),$(bin_source))))

# generic lib object rule (for subroutines)
$(LIB_DIR)/%.o : $(notdir %.f)
	mkdir -p $(dir $@)
	$(FC) $(FFLAGS) -c $< -o $@

# subroutine library
$(LIB_DIR)/libcandiag.a: $(LIB_OBJECT)
	mkdir -p $(LIB_DIR)
	ar rc $@ $(LIB_OBJECT)

# sizes module
$(LIB_DIR)/diag_sizes.o: ../diag_sizes.f90
	$(FC) $(FFLAGS) -fpp -c $< -o $(LIB_DIR)/diag_sizes.o -module $(LIB_DIR)

# All binaries
all: $(DIAG_BIN_TARGETS)

all_64bit: \
		bin/add          \
		bin/beta         \
		bin/bin2txt      \
		bin/bins         \
		bin/binsml       \
		bin/chabin       \
		bin/cofagg       \
		bin/cwinds       \
		bin/delhat       \
		bin/div          \
		bin/epflux_cmip6 \
		bin/expone       \
		bin/fmask        \
		bin/fmskplt      \
		bin/frall        \
		bin/gadd         \
		bin/gdiv         \
		bin/ggacof       \
		bin/ggstat       \
		bin/globavg      \
		bin/globavl      \
		bin/globavw      \
		bin/gmlt         \
		bin/gpxstat      \
		bin/gsapl        \
		bin/gsapl_lnsp   \
		bin/gsaplt       \
		bin/gsapres      \
		bin/gshumh       \
		bin/gsmslph      \
		bin/gstracx      \
		bin/gsub         \
		bin/gwtqd        \
		bin/joinup       \
		bin/mag2d        \
		bin/mkwght       \
		bin/mlt          \
		bin/mstrfcn      \
		bin/newnam       \
		bin/rcopy        \
		bin/relabl       \
		bin/rmax         \
		bin/rmerge       \
		bin/rmin         \
		bin/rsplit       \
		bin/rzonavg      \
		bin/select       \
		bin/sellev       \
		bin/separmc      \
		bin/spltall      \
		bin/spltslb      \
		bin/sqroot       \
		bin/square       \
		bin/statsav      \
		bin/sub          \
		bin/taphi        \
		bin/timavg       \
		bin/timmax       \
		bin/timmin       \
		bin/tstep        \
		bin/window       \
		bin/xfind        \
		bin/xjoin        \
		bin/xlin         \
		bin/xsave        \
		bin/xylin        \
		bin/zonavg				\

all_32bit: \
		bin/gcmrcpy       \
		bin/ggstat        \
		bin/joinpio       \
		bin/joinup        \
		bin/murge         \
		bin/newnam        \
		bin/pakgcm9       \
		bin/pakrs2        \
		bin/paktnd        \
		bin/perturb       \
		bin/perturb_winds \
		bin/rcopy         \
		bin/rstime        \
		bin/select        \
		bin/separmc       \
		bin/sub           \
		bin/unpakrs

not_working_64bit:  recmax	\
					recmin

clean:
	rm -rf lib bin

dummy: 
	echo $(DIAG_BIN_SOURCE)

