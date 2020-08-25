FC = ftn
LD = ftn
FFLAGS_OPT = -02
FFLAGS_DEBUG = -O0 -g

FFLAGS = -fpic

LIB_DIR = ./lib
BIN_DIR = ./bin
BUILD_DIR = ./build

LIB_SOURCE = $(shell find lssub/ -type f -name '*.f')
LIB_OBJECT = $(LIB_SOURCE:%.f=$(BUILD_DIR)/%.o)

DIAG_BIN_SOURCE = $(shell find lspgm/f_r8i8_linux/ -type f -name '*.f')
DIAG_BIN_SOURCE += $(shell find lspgm/asis/ -type f -name '*.f')
DIAG_BIN_NAMES = $(notdir $(basename $(DIAG_BIN_SOURCE)))

define BIN_RULE
bin/$(1): $(2) libcandiag
	$(FC) $(FFLAGS) -o $(BIN_DIR)/$(1) $(2) lib/libcandiag.a
endef
$(foreach bin_source,$(DIAG_BIN_SOURCE),$(eval $(call BIN_RULE,$(notdir $(basename $(bin_source))),$(bin_source))))

$(BUILD_DIR)/%.o : %.f
	mkdir -p $(dir $@)
	$(FC) $(FFLAGS) -c $< -o $@

libcandiag: $(LIB_OBJECT)
	ar rc $(LIB_DIR)/$@.a $(LIB_OBJECT)

clean:
	rm -f lib/libcandiag.a $(LIB_OBJECT)

dummy:
	echo $(DIAG_BIN_NAMES)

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

not_working_64bit:  recmax			\
					 					recmin