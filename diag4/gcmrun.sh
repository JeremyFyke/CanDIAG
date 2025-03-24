#!/bin/bash
# TODO: put update counter calls into the respective preludes so we can consistently check for variables
set -ex

#~~~~~~~~~~~~~~~~~
# Set Environment
#~~~~~~~~~~~~~~~~~
# set chunk dates
# TODO: assess if we really need internal chunking.. if we don't, we can just use the job_stop/start_* vars
chunk_start_date=$job_start_date
chunk_start_year=$job_start_year
chunk_start_month=$job_start_month
chunk_start_day=$job_start_day
chunk_stop_date=$job_stop_date
chunk_stop_year=$job_stop_year
chunk_stop_month=$job_stop_month
chunk_stop_day=$job_stop_day

# set some downstream date containing vars
model=$( printf "${uxxx}_${runid}_%04d_m%02d_" $chunk_start_year $chunk_start_month )
model_rs=$( printf "${uxxx}_${runid}_%04d_m%02d_" $chunk_stop_year $chunk_stop_month ) # used to define the restarts we will PRODUCE
input_rs_date_string=$( printf "%04d_m%02d" $job_restart_year $job_restart_month )        # used to define the restarts we NEED
current_year=$job_start_year                                                      # TODO: replace this in nemo_prelude to avoid this duplication

if (( CODE_CHECKS == 1 )); then
    [[ $PRODUCTION -eq 1 ]] && flgs="" || flgs="-d"   # use 'development' mode if production is off
    strict_check $flgs $runid model-run-${chunk_start_date}
    [[ $? -ne 0 ]] && exit 1
fi

#~~~~~~~~~~~~~~~~~~~~~
# setup directories
#~~~~~~~~~~~~~~~~~~~~~
tmp_rundir=$(pwd)/..    # above the "work" directory created by maestro
local_bin_dir=${tmp_rundir}/bin
tmp_workspace=${tmp_rundir}/work
mkdir -p $local_bin_dir
cd $tmp_workspace

#~~~~~~~~~~~
# GEM SETUP
#~~~~~~~~~~~
if (( USE_ATM == 1 )); then
  if (( agcm_init == 1 )) && [[ $job_start_date == $run_start_date ]]; then
     phys_from_rest=.true.
  else
     phys_from_rest=.false.
  fi
  source ${CANESM_SRC_ROOT}/CanAM/scripts/agcm_prelude
  update_gem_counters start_date=$chunk_start_date \
                    stop_date=$chunk_stop_date \
                    namelist_file=$gem_config_dir/model_settings.nml \
                    output_settings_file=$gem_config_dir/output_settings \
                    phys_from_rest_switch=$phys_from_rest \
                    prefinal_output_step_offset=$((issp / 3600))
fi

#~~~~~~~~~~~
# CPL SETUP
#~~~~~~~~~~~
if (( USE_CANCPL == 1 )); then
    source ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_prelude
    update_coupler_counters start_date=$chunk_start_date \
                            stop_date=$chunk_stop_date \
                            namelist_file=nl_coupler_par \
                            runid=$runid
fi

#~~~~~~~~~~~
# OCN SETUP
#~~~~~~~~~~~
if (( USE_OCN == 1 || USE_SAS == 1 )); then
    source ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_prelude
    update_nemo_counters start_date=$chunk_start_date \
                         stop_date=$chunk_stop_date \
                         nemo_timestep=$nemo_rn_rdt \
                         namelist_file=namelist_cfg \
                         ref_date=${run_start_date}
fi

#~~~~~~~~~
# Launch!
#~~~~~~~~~
# setup the runtime environment
source $RUNTIME_ENV_FILE

# create rank files so others can read them by default (mpirun always makes them read protected..)
total_mpi_tasks=$(( CANAMGEM_MPI_TASKS + CPL_MPI_TASKS + OCN_MPI_TASKS ))
for i in $(seq 0 $((total_mpi_tasks - 1))); do
    touch rank.${i}.oe
    chmod a+r rank.${i}.oe
done

# define the run command
run_command="mpirun -outfile-pattern rank.%r.oe -errfile-pattern rank.%r.oe" 
if (( USE_ATM == 1 )); then
    run_command+=" -n $CANAMGEM_MPI_TASKS -env OMP_NUM_THREADS $GEM_OMP_THREADS ./${GEM_EXEC} "
    (( USE_CANCPL == 1 )) && run_command+=" : "  # add the double point to link with ${coupler_exec} only if USE_CANCPL == 1 
    agcm_rank_range=0:$(( CANAMGEM_MPI_TASKS - 1 ))
    components="agcm"
fi
if (( USE_CANCPL == 1 )); then
    run_command+=" -n $CPL_MPI_TASKS -env OMP_NUM_THREADS $CPL_OMP_THREADS ./${coupler_exec} "
    (( USE_OCN == 1 || USE_SAS == 1 )) && run_command+=" : "  # add the double point to link with ${nemo_exec} only if USE_OCN == 1 
    cpl_rank_range=${CANAMGEM_MPI_TASKS}:$(( CANAMGEM_MPI_TASKS + CPL_MPI_TASKS - 1 ))
    components="$components cpl"
fi
if (( USE_OCN == 1 || USE_SAS == 1 )); then
    run_command+=" -n $OCN_MPI_TASKS -env OMP_NUM_THREADS $OCN_OMP_THREADS ./${nemo_exec} "
    ocn_rank_range=$(( CANAMGEM_MPI_TASKS + CPL_MPI_TASKS )):$(( CANAMGEM_MPI_TASKS + CPL_MPI_TASKS + OCN_MPI_TASKS - 1 ))
    components="$components ocn"
fi
if (( USE_SAS == 1 )); then # the SAS model use with different filenames
    ln -s  namelist_cfg namelist_sas_cfg && ln -s namelist_ref namelist_sas_ref
    ln -s time_sas.step time.step && ln -s sas.output ocean.output && ln -s timing_sas.output timing.output 
fi
echo "Executing:"
echo "  $run_command"
export FOR_DUMP_CORE_FILE=1

# run the model!
time $run_command && model_status=$? || model_status=$?

# store outputs by active component
for component in $components; do
    range_var=${component}_rank_range
    component_output_file=${model_rs}${component}_stdout_stderr
    touch $component_output_file
    for rank in $(seq ${!range_var//:/ }); do
        echo "========== ${component} mpi rank ${rank} =============" >> $component_output_file
        rank_id=$(printf "mpi rank %4s:" $rank)
        sed -e "s/^/$rank_id/" rank.${rank}.oe >> $component_output_file
    done

    # save for diagnostic/debuggin purposes
    save ${component_output_file} ${component_output_file}
done

if (( model_status != 0 )); then
    >&2 echo "The model exited with a non-zero exit status!"
    >&2 echo " See saved ${model_rs}*_stdout_stderr files or rank specific files at $(pwd)!"
    exit 1
fi

#~~~~~~~~~~~~~~~
# GEM TEARDOWN
#~~~~~~~~~~~~~~~
if (( USE_ATM == 1 )); then
  source ${CANESM_SRC_ROOT}/CanAM/scripts/agcm_postlude
fi

#~~~~~~~~~~~~~~~
# CPL TEARDOWN
#~~~~~~~~~~~~~~~
if (( USE_CANCPL == 1 )); then
    source ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_postlude
fi

#~~~~~~~~~~~~~~
# OCN TEARDOWN
#~~~~~~~~~~~~~~
if (( USE_OCN == 1 || USE_SAS == 1 )); then
    source ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_postlude
fi
