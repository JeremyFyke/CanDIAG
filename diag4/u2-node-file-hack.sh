#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Recipe specific to U2/ord_soumet ESM runs
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# On U2, since we are using maestro, and thus ord_soumet
#   we are unable to request different OMP THREADS/MPI PROCS
#   combinations on each node, and as such we need to hack
#   the PBS_NODEFILE such that we efficiently spread MPI tasks
#   across nodes, leaving space for OMP_THREADS where needed
#
#   NOTE:
#       - here we use the following legacy names:
#           nnode_* : refers to the number of mpi tasks used for the given component
#           nproc_* : refers to the number of omp threads
#         (These should be renamed to rational/correct names)
#       - we assume (can be revisited later)
#           - that we want the coupler to run alongside the atmosphere
#           - that the coupler uses a single process
#           - the ocean isn't using OMP threads

# Make sure we have what we need
[[ -z $nnode_a ]]               && { echo "u2-node-file-hack.sh: nnode_a must be defined!"; exit 1; }
[[ -z $nproc_a ]]               && { echo "u2-node-file-hack.sh: nproc_a must be defined!"; exit 1; }
[[ -z $nnode_c ]]               && { echo "u2-node-file-hack.sh: nnode_c must be defined!"; exit 1; }
[[ -z $nproc_c ]]               && { echo "u2-node-file-hack.sh: nproc_c must be defined!"; exit 1; }
[[ -z $nnode_o ]]               && { echo "u2-node-file-hack.sh: nnode_o must be defined!"; exit 1; }
[[ -z $nproc_o ]]               && { echo "u2-node-file-hack.sh: nproc_o must be defined!"; exit 1; }
[[ -z $phys_node ]]             && { echo "u2-node-file-hack.sh: phys_node must be defined!"; exit 1; }
[[ -z $BACKEND_PROC_PER_NODE ]] && { echo "u2-node-file-hack.sh: BACKEND_PROC_PER_NODE must be defined!"; exit 1; }
[[ -z $PBS_NODEFILE ]]          && { echo "u2-node-file-hack.sh: PBS_NODEFILE must be defined!"; exit 1; }
[[ -z $PBS_JOBID ]]             && { echo "u2-node-file-hack.sh: PBS_JOBID must be defined!"; exit 1; }

# Determine how many processes we need for each component
_num_procs_agcm=$(( nnode_a * nproc_a ))
_num_procs_cpl=$(( nnode_c * nproc_c ))
_num_procs_ocn=$(( nnode_o * nproc_o ))

# determine how many nodes we need for the AGCM and OCN
_nodes_for_agcm=$(( _num_procs_agcm / BACKEND_PROC_PER_NODE ))
if (( ( _num_procs_agcm % BACKEND_PROC_PER_NODE ) != 0 )); then
    _nodes_for_agcm=$(( _nodes_for_agcm + 1 ))
fi
_nodes_for_ocn=$(( _num_procs_ocn / BACKEND_PROC_PER_NODE ))
if (( ( _num_procs_ocn % BACKEND_PROC_PER_NODE ) != 0 )); then
    _nodes_for_ocn=$(( _nodes_for_ocn + 1 ))
fi

# make sure we have enough resources to properly split according to our assumptions
if (( ( _nodes_for_agcm + _nodes_for_ocn ) > phys_node )); then
    # we don't have enough nodes
    echo "u2-node-file-hack.sh: you've requested too many resources for us to split the ocean and atmosphere!"
    exit 1
fi
if (( ( _num_procs_agcm % BACKEND_PROC_PER_NODE ) == 0 )); then
    # this means we don't have any space on the agcm nodes to fit the coupler
    echo "u2-node-file-hack.sh: we're unable to fit the coupler on the same node as the agcm!"
    exit 1
fi

# how many mpi processes are we gonna put on each node
_agcm_mpi_procs_per_node=$(( nnode_a / _nodes_for_agcm ))

# now remove entries from the PBS_NODEFILE (by producing a new one)
#   that correspond to the atmosphere/coupler nodes so the ocean doesn't run
#   on the unused mpi-threads, and leaves space for OMP threads
_node_count=1
for _node in $(sort -u $PBS_NODEFILE); do
    if (( _node_count <= _nodes_for_agcm )); then
        # AGCM/CPL nodes
        for i in $(seq $_agcm_mpi_procs_per_node); do
            echo $_node >> $PWD/pbs_nodefile.$PBS_JOBID
        done

        if (( _node_count == _nodes_for_agcm )); then
            # add an extra process to run the coupler
            echo $_node >> $PWD/pbs_nodefile.$PBS_JOBID
        fi
    else
        # OCN node
        for i in $(seq $BACKEND_PROC_PER_NODE); do
            echo $_node >> $PWD/pbs_nodefile.$PBS_JOBID
        done
    fi
    _node_count=$(( _node_count + 1 ))
done

# make it so the updated node file is used
export PBS_NODEFILE=$PWD/pbs_nodefile.$PBS_JOBID
echo "Updated PBS_NODEFILE=$PBS_NODEFILE"
cat $PBS_NODEFILE
