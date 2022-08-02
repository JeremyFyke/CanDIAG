#!/bin/bash

# Get useful CanESM shell functions
source ${CANESM_SRC_ROOT}/CCCma_tools/tools/CanESM_shell_functions.sh

# ---------------------------------- Perform code checks
if (( CODE_CHECKS == 1 )); then
    event_year=$(echo $year | awk '{printf "%04d",$1}')
    event_mon=$(echo $mon | awk '{printf "%02d",$1}')
    (( production == 1 )) && flgs="-tx" || flgs="-tdx"   # use 'development' mode if production is off
    strict_check $flgs $runid model-run-${event_year}m${event_mon}
fi

#----------------------------------- Setup needed variables.

pakrs=${pakrs:='pakrs2'}
if [[ $float1 == on ]] ; then       # decide if we need to use 'float1' version of CanDIAG utilities (32bit)
    FLTEXTNSN='_float1'
else
    FLTEXTNSN=' '
fi

#  ----------------------------------- Setup to run in parallel mode.
source gcm_parallel_setup.sh

#  ----------------------------------- Determine initial chunk dates and if we're using internal chunking
#                                       Noting that _if_ job_stop_date is before the calculated chunk_stop_date
#                                       then it is assumed the model is to shut down earlier 
months_run=${months_run:-1}
months_sofar=$months_run
chunk_start_year=$(strip_leading_zeros $year)
chunk_start_month=$(strip_leading_zeros $mon)
chunk_start_date=$( printf "%04d-%02d-%02d" $chunk_start_year $chunk_start_month 1 )
chunk_stop_date=$( calc_chunk_stop_date $chunk_start_date $months_run )

if date_precedes $job_stop_date $chunk_stop_date; then
    # TODO: this is pretty hacky.. we should refactor this script to allow for this is
    #           a clearer manner
    #
    # override the stop date to shut the model down early (for short integration tests)
    chunk_stop_date=$job_stop_date
    number_of_internal_chunks=1
else
    # following the chunking behaviour defined by months/months_run
    number_of_internal_chunks=$(( ( months - 1 )/months_run + 1 ))
fi

# get chunk stop year/month in integer values (no leading zeros)
chunk_stop_date_array=( ${chunk_stop_date//-/ } )
chunk_stop_year=$( strip_leading_zeros ${chunk_stop_date_array[0]} )
chunk_stop_month=$( strip_leading_zeros ${chunk_stop_date_array[1]} )
chunk_stop_day=$( strip_leading_zeros ${chunk_stop_date_array[2]} )

# derive the date string for the input restart (if being used)
if (( chunk_start_month == 1 )); then
  input_rs_mon=12
  input_rs_year=$(( chunk_start_year - 1 ))
else
  input_rs_mon=$(( chunk_start_month - 1 ))
  input_rs_year=$chunk_start_year
fi
input_rs_date_string=$( printf "%04d_m%02d" $input_rs_year $input_rs_mon )

#  ----------------------------------- Get/Setup AGCM inputs
source agcm_prelude

#  ----------------------------------- Loop over internal chunks, if needed
for chunk_counter in $(seq $number_of_internal_chunks -1 1) ; do # count DOWN
  if (( chunk_counter == 1 )); then
    final_internal_chunk=1
  fi

  echo chunk_start_year=$chunk_start_year chunk_start_month=$chunk_start_month
  echo chunk_stop_year=$chunk_stop_year chunk_stop_month=$chunk_stop_month

  # model/restart names
  model=$( printf "%s_%04d_m%02d_" $prefix $chunk_start_year $chunk_start_month )
  model_rs=$( printf "%s_%04d_m%02d_" $prefix $chunk_stop_year $chunk_stop_month )
  echo model=$model
  echo model_rs=$model_rs

  # update AGCM counters and output modl.dat for logging
  update_agcm_counters start_date=$chunk_start_date \
                       stop_date=$chunk_stop_date \
                       agcm_timestep=$( trim_whitespace $delt) \
                       namelist_file=modl.dat
  cat modl.dat

  #  ----------------------------------- CanCPL setup

  if [[ $use_cancpl == on ]]; then
    source ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_prelude
    update_coupler_counters start_date=$chunk_start_date \
                            stop_date=$chunk_stop_date \
                            namelist_file=nl_coupler_par \
                            runid=$runid
  fi

  #  ----------------------------------- NEMO setup

  if [[ $use_nemo == on ]]; then
    source ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_prelude
    update_nemo_counters start_date=$chunk_start_date \
                         stop_date=$chunk_stop_date \
                         nemo_timestep=$nemo_rn_rdt \
                         namelist_file=namelist
  fi

  #  ------------------------------- Run the model.
  cat prunsc
  launch_message="\n\nModel launching!\n"
  launch_message+=" \tTo see model stdout/stderr as it progresses, go to work dir at\n"
  launch_message+=" \t\t$(pwd)\n"
  launch_message+=" \tand see the ${RANK_OUTPUT_PRFX}.\$RANK.${RANK_OUTPUT_SFX} files\n"
  launch_message+=" \tAGCM ranks = $agcm_rank_range\n"
  launch_message+=" \tCPL  ranks = $cpl_rank_range\n"
  if [[ $use_nemo == on ]]; then
    launch_message+="\tOCN  ranks = $ocn_rank_range\n"
  fi
  printf "$launch_message\n\n"
  ./prunsc && model_status=$? || model_status=$?
  printf "Model run completed!\n\t model_status=$model_status\n"

  #  ------------------------------- Exit if model is aborted.
  if (( model_status != 0 )) ; then
    # concatenate the stdout/stderr files and link to work directory for inspection
    # NOTE: this isn't DRY..
    failure_id=model_failure_${chunk_start_date}_${chunk_stop_date}
    if is_defined $agcm_rank_range; then
        touch ${failure_id}_agcm.oe
        for rank in $(seq ${agcm_rank_range//:/ }); do
            rank_id=$(printf "mpi rank %4s:" $rank)
            sed -e "s/^/$rank_id/" ${RANK_OUTPUT_PRFX}.${rank}.${RANK_OUTPUT_SFX} >> ${failure_id}_agcm.oe
        done
        ln -s $(pwd)/${failure_id}_agcm.oe ${WRK_DIR}/${failure_id}_agcm.oe
    fi
    if is_defined $cpl_rank_range; then
        touch ${failure_id}_cpl.oe
        for rank in $(seq ${cpl_rank_range//:/ }); do
            rank_id=$(printf "mpi rank %4s:" $rank)
            sed -e "s/^/$rank_id/" ${RANK_OUTPUT_PRFX}.${rank}.${RANK_OUTPUT_SFX} >> ${failure_id}_cpl.oe
        done
        ln -s $(pwd)/${failure_id}_cpl.oe ${WRK_DIR}/${failure_id}_cpl.oe
    fi
    if is_defined $ocn_rank_range; then
        touch ${failure_id}_ocn.oe
        for rank in $(seq ${ocn_rank_range//:/ }); do
            rank_id=$(printf "mpi rank %4s:" $rank)
            sed -e "s/^/$rank_id/" ${RANK_OUTPUT_PRFX}.${rank}.${RANK_OUTPUT_SFX} >> ${failure_id}_ocn.oe
        done
        ln -s $(pwd)/${failure_id}_ocn.oe ${WRK_DIR}/${failure_id}_ocn.oe
    fi

    bail_message="The model existed with a non-zero exit status!"
    bail_message+=" See the ${failure_id} links in the run setup directory!"
    bail "$bail_message"
  fi

  #  ----------------------------------- CanAM postlude
  source agcm_postlude

  #  ----------------------------------- CanCPL postlude

  if [[ $use_cancpl == on ]]; then
    source ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_postlude
  fi

  #  ----------------------------------- CanNEMO postlude

  if [[ $use_nemo == on ]]; then
    source ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_postlude
  fi

  # ------------------------------------ Determine start/stop times next internal chunk (if needed)
  if (( final_internal_chunk != 1 )); then
      # Determine start time
      if (( chunk_stop_month < 12 )); then
          chunk_start_year=$chunk_stop_year
          chunk_start_month=$(( chunk_stop_month + 1 ))
      else
          # at a year boundary, roll over
          chunk_start_year=$(( chunk_stop_year + 1 ))
          chunk_start_month=1
      fi
      chunk_start_date=$( printf "%04d-%02d-%02d" $chunk_start_year $chunk_start_month 1 )

      # Determine stop time - make sure we don't exceed job total (defined by months)
      if (( months_sofar + months_run > months )); then
          # running for months_run would exceed the total number of months we want for this job
          #  so we instead only go the remainder
          last_chunk=$(( months_sofar + months_run - months ))
          chunk_stop_date=$( calc_chunk_stop_date $chunk_start_date $last_chunk )
          months_sofar=$(( months_sofar + last_chunk ))
      else
          # we can do another clean chunk
          chunk_stop_date=$( calc_chunk_stop_date $chunk_start_date $months_run )
          months_sofar=$(( months_sofar + months_run ))
      fi
      chunk_stop_date_array=( ${chunk_stop_date//-/ } )
      chunk_stop_year=$( strip_leading_zeros ${chunk_stop_date_array[0]} )
      chunk_stop_month=$( strip_leading_zeros ${chunk_stop_date_array[1]} )
      chunk_stop_day=$( strip_leading_zeros ${chunk_stop_date_array[2]} )

      # update restart date string
      if (( chunk_start_month == 1 )); then
        input_rs_mon=12
        input_rs_year=$(( chunk_start_year - 1 ))
      else
        input_rs_mon=$(( chunk_start_month - 1 ))
        input_rs_year=$chunk_start_year
      fi
      input_rs_date_string=$( printf "%04d_m%02d" $input_rs_year $input_rs_mon )
  fi
  # ---------------------------------- End of loop.
done

# save environment
env > ${model_rs}env
save ${model_rs}env ${model_rs}env
