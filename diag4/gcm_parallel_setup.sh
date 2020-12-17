#!/bin/bash
set -x
# gcm_parallel_setup
# 
#   - Setup environment
#   - create agcm/coupler script 
#   - create prunsc script (which launches the model)

# define default thread counts for each component
nproc_a=${nproc_a:=1}
nproc_o=${nproc_o:=1}
nnode_a=${nnode_a:=0}
nnode_o=${nnode_o:=0}
nnode_c=${nnode_c:=0}
nproc_c=${nproc_c:=0}

# Determine highest thread count
if (( nproc_a >= nproc_o )) && (( nproc_a >= nproc_c )); then
    nthreads_max=$nproc_a
elif (( nproc_o >= nproc_a )) && (( nproc_o >= nproc_c )); then
    nthreads_max=$nproc_o
elif (( nproc_c >= nproc_a )) && (( nproc_c >= nproc_o )); then
    nthreads_max=$nproc_c
fi

# Determine total number of mpi tasks
# THIS IS MPI TASKS, NOT NODES
#   - rename these variables
ntask_total=$(( nnode_a + nnode_c + nnode_o ))

# create list of stnrd out/err files for all mpi tasks
if (( ntask_total > 1 )) ; then
    final_oe_file_suffix=$(( ntask_total - 1 )) # start at 0th index
    final_oe_file_suffix=$( echo $final_oe_file_suffix | awk '{ printf "%5.5d\n",$1 ;}')   # pad with leading zeros
    oeList=$(seq -s ' oe' -w 00000 $final_oe_file_suffix )                 
    oeList=$(echo oeList | sed -e 's/^00000 /oe00000 /') # add 'oe' prefix to first entry
fi

#==================
# Setup environment
#==================
export OMP_NUM_THREADS=$nthreads_max 

HOSTIDf=$(echo $HOSTID | sed -e 's/eccc.*-ppp/cs/g' -e 's/^ppp/cs/g' | cut -c 1-3) 
export HOSTIDf

#### === ESSENTIAL
# -- "big endian format conversion"
export F_UFMTENDIAN='big'
# -- likely for stack size per thread
export OMP_STACKSIZE=1G
# -- Increase stack size limit
ulimit -all
ulimit -s unlimited || :

#### === ADVANTAGEOUS
# -- enable "ifort" buffered I/O
export FORT_BUFFERED=TRUE # "-assume buffered_stdout"
export BUFFERED=yes #  "-assume buffered_io"
# -- beneficial with "-cc depth" use in "aprun" command
export KMP_AFFINITY=disabled 

#### === DESIRABLE
# -- Recipe to separate output by task_id:
export PMI_NO_FORK=1
export ALPS_STDOUTERR_SPEC=$(pwd)

# -- abort with core dump upon internal MPI-related error encounter
# export MPICH_ABORT_ON_ERROR=1 

# -- Potential workaround for hang in MPI_Init
export PMI_MMAP_SYNC_WAIT_TIME=180
export PMI_CONNECT_RETRIES=100

# export PMI_DEBUG=1

#### === USEFUL
# -- MPI Info 
export MPICH_VERSION_DISPLAY=1
export MPICH_ENV_DISPLAY=1
export MPICH_CPUMASK_DISPLAY=1
export MPICH_RANK_REORDER_DISPLAY=1

#### === MAY BE USEFUL; needs to be tested
# module load cray-mpich || : # activate if need be
# Controls the threshold for switching from eager to rendezvous protocols for inter-node messaging.
# export MPICH_GNI_MAX_EAGER_MSG_SIZE=65536
  export MPICH_GNI_MAX_EAGER_MSG_SIZE=131072
# -- Hold off on using these 2 unless they're needed:
# export APRUN_XFER_LIMITS=1 # for propagating "rlimit" settings to compute nodes
# export APRUN_XFER_STACK_LIMIT=1 # for propagating "limit" settings to compute nodes
# -- For improved performance
# module load craype-hugepages4M
# export HUGETLB_DEFAULT_PAGE_SIZE=4M
# -- Better to load "craype-hugepages" than these 2:
# export HUGETLB_FORCE_ELFMAP=yes
# export HUGETLB_MORECORE=yes

# CSS NOTES:
#   - we never have all these vars populated anymore
if [ -n "$nnodex"  -a -n "$nprocx" -a -n "$phys_nodex" ] ; then
 if [ ! -s ./prunsc ] ; then
  if [ -z "$cmd_runx" ] ; then
   npnodx=`expr $nnodex / $phys_nodex ` # MPI tasks per node
   npnumx=`expr $npnodx / 2 `           # MPI tasks per NUMA node
   jnod=1
   cmd_runx="/usr/bin/time aprun -j $jnod -n $nnodex -N $npnodx -S $npnumx -d $nprocx env OMP_NUM_THREADS=$nprocx PBIN"
  fi
  echo "$cmd_runx" > prunsc
 fi
# CSS NOTES:
#   - this hardly seems like a good else condition...
#   - nevertheless, I'm nearly certain this is the branch we always end up in
elif [ "$ntask_total" -gt 1 ] ; then
 if [ -z "$cmd_runx" -a -n "$cmd_runp1" ] ; then
  # CSS NOTES:
  #     - we definitely just use this from `canesm.cfg`
  cmd_runx="$cmd_runp1 $cmd_runp2 $cmd_runp3"
 fi
 if [ ! -s ./gcmcpl_script ] ; then
  # CSS NOTES:
  #     - is this branching necessary?
  echo '#!/bin/bash' > ./gcmcpl_script
  echo "if [ \$ALPS_APP_PE -eq $nnode_a ] ; then" >> ./gcmcpl_script
  echo ' exec ./cpl_main' >> ./gcmcpl_script
  echo 'else' >> ./gcmcpl_script
  echo 'exec ./GCM' >> ./gcmcpl_script
  echo 'fi' >> ./gcmcpl_script
  chmod a+rx ./gcmcpl_script
 fi
 if [ "$coupled" = on ] ; then
  ## MP_PGMMODEL=mpmd
  if [ ! -s ./prunsc ] ; then
   if [ "$openmp" = 'on' ] ; then
    if [ "$nproc_a" -le 0 -o "$nproc_o" -le 0 ] ; then
     echo "Invalid setting of nproc_a=$nproc_a and/or nproc_o=$nproc_o !"
     touch haltit
     echo "Invalid setting of nproc_a=$nproc_a and/or nproc_o=$nproc_o !" >> haltit
     exit 1
    fi
    if [ -z "$cmd_runx" ] ; then
     set +e
     phys_node_o=${phys_node_o:=1}
     phys_node_a=${phys_node_a:=`expr $phys_node - $phys_node_o`}
     npnod_a=`expr $nnode_a / $phys_node_a`
     npnum_a=`expr $npnod_a / 2` ; [ "$npnum_a" -le 0 ] && npnum_a=1 || :
     jnod_a=1
     npnod_o=`expr $nnode_o / $phys_node_o`
     npnum_o=`expr $npnod_o / 2` ; [ "$npnum_o" -le 0 ] && npnum_o=1 || :
     jnod_o=1
     cmd_runx="/usr/bin/time aprun -j $jnod_a -n $nnode_a -N $npnod_a -S $npnum_a -d $nproc_a -cc depth env OMP_NUM_THREADS=$nproc_a GCM : -j $jnod_o -n $nnode_o -N $npnod_o -d $nproc_o -cc none env OMP_NUM_THREADS=$nproc_o env OMP_STACKSIZE=1G OGCM"
     set -e
    fi
    echo "$cmd_runx" > prunsc || :
   else
    # CSS NOTES: 
    #  - we set this variable explicitly above
    if [ -z "$cmd_runx" ] ; then
     [ "$nnode_a" -gt 0 ] && nnode_a_t="$nnode_a" || nnode_a_t=1
     [ "$nnode_o" -gt 0 ] && nnode_o_t="$nnode_o" || nnode_o_t=1
     cmd_runx="/usr/bin/time aprun -j 1 -n $nnode_a_t -N $nnode_a_t -d $nproc_a env OMP_NUM_THREADS=$nproc_a GCM : -j 1 $-n $nnode_o_t -N $npnod_o_t -d $nproc_o env OMP_NUM_THREADS=$nproc_o OGCM"
    fi
    echo "$cmd_runx" > prunsc || :
   fi
  fi 
 else
  ## MP_PGMMODEL=spmd
  if [ ! -s ./prunsc ] ; then
   if [ "$openmp" = 'on' ] ; then
    if [ "$nproc_a" -le 0 ] ; then
     echo "Invalid setting of nproc_a=$nproc_a !"
     touch haltit
     echo "Invalid setting of nproc_a=$nproc_a !" >> haltit
     exit 1
    fi
    # export OMP_NUM_THREADS=${nproc_a}
    if [ -z "$cmd_runx" ] ; then
     # CSS NOTES: 
     #  - we set this variable explicitly above
     [ -z $phys_node_a ] && phys_node_a=${phys_node:=1} || :
     npnod_a=`expr $nnode_a / $phys_node_a`
     npnum_a=`expr $npnod_a / 2` ; [ "$npnum_a" -le 0 ] && npnum_a=1 || :
     jnod_a=1
       cmd_runx="/usr/bin/time aprun -j $jnod_a -n $nnode_a -N $npnod_a -S $npnum_a -d $nproc_a -cc depth env OMP_NUM_THREADS=$nproc_a env OMP_STACKSIZE=1G GCM < modl.dat"
    fi
    echo "$cmd_runx" > prunsc || :
   else
    if [ -z "$cmd_runx" ] ; then
     [ "$nnode_a" -gt 0 ] && nnode_a_t="$nnode_a" || nnode_a_t=1
     [ -z $phys_node_a ] && phys_node_a=${phys_node:=1} || :
     npnod_a=`expr $nnode_a_t / $phys_node_a`
     npnum_a=`expr $npnod_a / 2` ; [ "$npnum_a" -le 0 ] && npnum_a=1 || :
     jnod_a=1 
     cmd_runx="/usr/bin/time aprun -j $jnod_a -n $nnode_a_t -N $npnod_a -S $npnum_a -d $nproc_a env OMP_NUM_THREADS=$nproc_a GCM < modl.dat"
    fi
    echo "$cmd_runx" > prunsc || :
   fi
  fi 
   
 fi
else
 if [ ! -s ./prunsc ] ; then
  if [ -z "$cmd_runx" ] ; then
   nproc_a=${nproc_a:=1}
   [ "$nnode_a" -gt 0 ] && nnode_a_t="$nnode_a" || nnode_a_t=1
   [ -z $phys_node_a ] && phys_node_a=${phys_node:=1} || :
   npnod_a=`expr $nnode_a_t / $phys_node_a`
   npnum_a=`expr $npnod_a / 2` ; [ "$npnum_a" -le 0 ] && npnum_a=1 || :
   jnod_a=1 
   cmd_runx="/usr/bin/time aprun -j $jnod_a -n $nnode_a_t -N $npnod_a -S $npnum_a -d $nproc_a env OMP_NUM_THREADS=$nproc_a GCM < modl.dat"
  fi
  echo "$cmd_runx" > prunsc || :
 fi 

fi
chmod u+x prunsc
#  ...........................................................gcm_parallel_setup
