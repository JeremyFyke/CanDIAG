# TODO:
#	- mess with the module flag.. I'm not sure I'm using it the best
#	- try to remove the reliance on VPATH, as it slows things down due to the searching
#	- remove use of '-module'

FC = ftn
LD = ftn
FFLAGS_OPT = -02
FFLAGS_DEBUG = -O0 -g

FFLAGS = -fpic

LIB_DIR = lib
BIN_DIR = bin
BUILD_DIR = .

# define directories to search for source files
VPATH = $(shell find ../lssub -type d)

# find all Fortran subroutine files in ../lssub and define object targets in the LIB_DIR
LIB_SOURCE = $(shell find ../lssub/ -type f -name '*.f')
LIB_OBJECT = $(patsubst %.f, $(LIB_DIR)/%.o, $(notdir $(LIB_SOURCE)))

# find all Fortran program files in ../lspgm
DIAG_BIN_SOURCE = $(shell find ../lspgm/ -path ../lspgm/plots -prune -false -o -type f -name '*.f')
PLOT_BIN_SOURCE = $(shell find ../lspgm/plots -type f -name '*.f')

# filter out special cases
FILTERED_DIAG_BIN_SOURCE = $(filter-out %/bin2txt.f, $(DIAG_BIN_SOURCE)) 

# create target list
DIAG_BIN_TARGETS = $(addprefix $(BIN_DIR)/, $(notdir $(basename $(DIAG_BIN_SOURCE))))

.PHONY: clean dummy all_64bit all_32bit

# define function to create rules for each binary
define BIN_RULE
$(BIN_DIR)/$(1): $(2) $(LIB_DIR)/libcandiag.a $(LIB_DIR)/diag_sizes.o
	mkdir -p $(BIN_DIR)
	$(FC) $(FFLAGS) -o $(BIN_DIR)/$(1) $(2) $(LIB_DIR)/libcandiag.a $(LIB_DIR)/diag_sizes.o -module $(LIB_DIR)
endef
$(foreach bin_source,$(FILTERED_DIAG_BIN_SOURCE),$(eval $(call BIN_RULE,$(notdir $(basename $(bin_source))),$(bin_source))))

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

# bin2txt, which must be in 64bit
$(BIN_DIR)/bin2txt: $(filter %/bin2txt.f, $(DIAG_BIN_SOURCE)) $(LIB_DIR)/libcandiag.a $(LIB_DIR)/diag_sizes.o
	mkdir -p $(BIN_DIR)
	$(FC) $(FFLAGS) -r8 -i8 -o $@ $^ -module $(LIB_DIR)

# All binaries
all: $(DIAG_BIN_TARGETS)

clean:
	rm -rf lib bin

dummy: 
	@echo $(FILTERED_DIAG_BIN_SOURCE)

