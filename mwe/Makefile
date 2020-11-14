
FC=ftn
FFLAGS=-fpic -mp1 -fp-model strict -O3 -g -traceback -openmp

LIB32_DIR=../build/lib32

%.o : %.f90 $(LIB32_DIR)/diag_sizes.o
	$(FC) -c $< -o $@ $(FFLAGS) -module $(LIB32_DIR)

candiag_mwe.exe: candiag_mwe.o $(LIB32_DIR)/diag_sizes.o rebuild.o stats.o operations.o transforms.o ccc_data.o
	$(FC) -o $@ candiag_mwe.o $(LIB32_DIR)/diag_sizes.o rebuild.o stats.o operations.o transforms.o ccc_data.o $(LIB32_DIR)/libcandiag.a $(FFLAGS)

clean:
	rm -f candiag_mwe.exe candiag_mwe.o rebuild.o stats.o operations.o transforms.o ccc_data.o 
