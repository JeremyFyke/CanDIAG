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
    oe_file_list=$(seq -s ' oe' -w 00000 $final_oe_file_suffix )
    oe_file_list=$(echo $oe_file_list | sed -e 's/^00000 /oe00000 /') # add 'oe' prefix to first entry
fi

# Setup environment
cp ${WRK_DIR}/config/runtime_environment . 
source runtime_environment
export OMP_NUM_THREADS=$nthreads_max 
export nemo_exec agcm_exec coupler_exec
export nnode_a nnode_c nnode_o
export nproc_a nproc_c nproc_o

# create run command script
if [[ -z "$cmd_runp1" ]] ; then
    echo "Parallel Setup: The user must define a run command via 'cmd_runp1' and potentially 'cmd_runp2/3'!"
    echo "Bailing...."
    exit 1
else
    cmd_run="$cmd_runp1"
    [[ -n "$cmd_runp2" ]] && cmd_run="$cmd_run $cmd_runp2"
    [[ -n "$cmd_runp3" ]] && cmd_run="$cmd_run $cmd_runp3"
    echo "$cmd_run" > prunsc
    chmod u+x prunsc
fi

# create gcm/cplr executable script to allow coupler and AGCM to run on the same node
echo '#!/bin/bash' > ./gcmcpl_script
echo "if [ \$ALPS_APP_PE -eq $nnode_a ] ; then" >> ./gcmcpl_script
echo ' exec ./${coupler_exec}' >> ./gcmcpl_script
echo 'else' >> ./gcmcpl_script
echo 'exec ./${agcm_exec}' >> ./gcmcpl_script
echo 'fi' >> ./gcmcpl_script
chmod a+rx ./gcmcpl_script
