# TODO:
#	- try to remove the reliance on VPATH, as it slows things down due to the searching
COMPILER_TEMPLATE 	?= compile.ifort

# define compiler
FC = ftn

# bring in compiler specific flags
include $(COMPILER_TEMPLATE)

# define specific CPP directives
CPPDEFS = 
CPPDEFS_32BIT =$(CPPDEFS) -D_PAR_NWORDIO=2
CPPDEFS_64BIT =$(CPPDEFS) -D_PAR_NWORDIO=1

# define pertinent directories
LIB64_DIR = lib64
LIB32_DIR = lib32
BIN_DIR = bin
BUILD_DIR = .

# define directories to search for source files
VPATH = $(shell find ../lssub -type d)

# find all Fortran subroutine files in ../lssub, ignoring the lssub/plots directory except two
#	routines that must be included in the libraries
LIB_SOURCE =  $(shell find ../lssub/ -path ../lssub/plots -prune -false -o -type f -name '*.f')
LIB_SOURCE += $(shell find ../lssub -regex '.*\(readpltinfo.f\|writepltinfo.f\)') 

# create object files
LIB_64BIT_OBJECTS = $(patsubst %.f, $(LIB64_DIR)/%.o, $(notdir $(LIB_SOURCE)))
LIB_32BIT_OBJECTS = $(patsubst %.f, $(LIB32_DIR)/%.o, $(notdir $(LIB_SOURCE)))

# find all Fortran program files in ../lspgm
DIAG_BIN_SOURCE = $(shell find ../lspgm/ -path ../lspgm/plots -prune -false -o -type f -name '*.f')
PLOT_BIN_SOURCE = $(shell find ../lspgm/plots -type f -name '*.f')

# define target/source lists for 64bit programs
DIAG_64BIT_BIN_SOURCE  = $(DIAG_BIN_SOURCE)
DIAG_64BIT_BIN_TARGETS = $(addprefix $(BIN_DIR)/, $(notdir $(basename $(DIAG_64BIT_BIN_SOURCE))))

# create 32bit target list
PGMS_32BIT = "unpakrs rcopy newnam murge pakrs pakgcm9 perturb select separmc rstime joinup pakgcm8 pakrs2 joinpio sub paktnd perturb_winds ggstat gcmrcpy"
TMP_DIAG_32BIT_BIN_SOURCE = $(addsuffix .f, $(PGMS_32BIT))
DIAG_32BIT_BIN_SOURCE = $(filter $(addprefix %/, $(TMP_DIAG_32BIT_BIN_SOURCE)), $(DIAG_BIN_SOURCE))
DIAG_32BIT_BIN_TARGETS = $(addprefix $(BIN_DIR)/, $(addsuffix _float1, $(notdir $(basename $(DIAG_32BIT_BIN_SOURCE)))))

.PHONY: folders clean dummy 

# create function to create rules
#	arg1 : target name
#	arg2 : program source file
#	arg3 : compilation flags
#	arg4 : lib directory
#
# Note: -Wl,rpath is used to store the path to the shared object file, within the executable
define BIN_RULE
$(BIN_DIR)/$(1): $(2) $(4)/libcandiag.so $(4)/diag_sizes.o
	$(FC) $(3) -o $(BIN_DIR)/$(1) $(2) $(4)/diag_sizes.o $(MOD_FLAG) $(4) -L$(4) -lcandiag -dynamic -Wl,-rpath,$(shell pwd)/$(4)
endef

# create folders
folders:
	mkdir -p $(BIN_DIR)
	mkdir -p $(LIB64_DIR)
	mkdir -p $(LIB32_DIR)

#================
# 64 Bit targets
#================
# generic lib object rule (for subroutines)
$(LIB64_DIR)/%.o : $(notdir %.f)
	$(FC) $(FFLAGS_64BIT) -c $< -o $@

# subroutine library
$(LIB64_DIR)/libcandiag.so: $(LIB_64BIT_OBJECTS)
	$(FC) -shared -o $@ $(LIB_64BIT_OBJECTS)

# sizes module
$(LIB64_DIR)/diag_sizes.o: ../diag_sizes.f90 folders
	$(FC) $(FFLAGS_64BIT) $(CPPDEFS_64BIT) -fpp -c $< -o $(LIB64_DIR)/diag_sizes.o $(MOD_FLAG) $(LIB64_DIR)

$(foreach bin_source,$(DIAG_64BIT_BIN_SOURCE),$(eval $(call BIN_RULE,$(notdir $(basename $(bin_source))),$(bin_source),$(FFLAGS_64BIT),$(LIB64_DIR))))

#================
# 32 Bit targets
#================
# generic lib object rule (for subroutines)
$(LIB32_DIR)/%.o : $(notdir %.f)
	$(FC) $(FFLAGS_32BIT) -c $< -o $@

# subroutine library
$(LIB32_DIR)/libcandiag.so: $(LIB_32BIT_OBJECTS)
	$(FC) -shared -o $@ $(LIB_32BIT_OBJECTS)

# sizes module
$(LIB32_DIR)/diag_sizes.o: ../diag_sizes.f90 folders
	$(FC) $(FFLAGS_32BIT) $(CPPDEFS_32BIT) -fpp -c $< -o $(LIB32_DIR)/diag_sizes.o $(MOD_FLAG) $(LIB32_DIR)

$(foreach bin_source,$(DIAG_32BIT_BIN_SOURCE),$(eval $(call BIN_RULE,$(notdir $(basename $(bin_source)))_float1,$(bin_source),$(FFLAGS_32BIT),$(LIB32_DIR))))

# All binaries
all: folders $(DIAG_64BIT_BIN_TARGETS) $(DIAG_32BIT_BIN_TARGETS)

clean:
	rm -rf lib* bin

dummy: 
	@echo $(DIAG_32BIT_BIN_TARGETS)

