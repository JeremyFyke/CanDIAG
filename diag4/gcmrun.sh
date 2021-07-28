#!/bin/bash

# Get useful CanESM shell functions
source ${CANESM_SRC_ROOT}/CCCma_tools/tools/CanESM_shell_functions.sh

# ---------------------------------- Perform code checks

event_year=$(echo $year | awk '{printf "%04d",$1}')
event_mon=$(echo $mon | awk '{printf "%02d",$1}')
(( production == 1 )) && flgs="-tx" || flgs="-tdx"   # use 'development' mode if production is off
strict_check $flgs $runid model-run-${event_year}m${event_mon}

#----------------------------------- Setup needed variables.

pakrs=${pakrs:='pakrs2'}
XCPRFX='aprun -n 1 -cc none '       # SYSTEM SPECIFIC - this should be defined in platform config files
if [[ $float1 == on ]] ; then       # decide if we need to use 'float1' version of CanDIAG utilities (32bit)
    FLTEXTNSN='_float1'
else
    FLTEXTNSN=' '
fi

#  --------------------------------- Create initial conditions files
#                                    conditional on proper setting of
#                                    start/model/initsp env. variables.
if [[ $initsp == on ]] ; then
. gcminit.cdk
fi

# Copy in AGCM exec
cp $CCRNSRC/executables/mc_${runid}_ab GCM

access PAR ${start}par nocp=off

# get namelist files for this run - we can likely think of a better way to retrieve namelists
#   - we could group namelists under config/namelists in separate sub-dirs for each component
#     or adopt a naming convention. 
#   - config-canesm already only pulls the namelists that this run needs, so we don't need
#     to do additional configuration checks here (in theory)
for f in modl.dat INLINE_DIAG_NL PHYS_PARM RF_RTP; do
    cp ${WRK_DIR}/config/namelists/${f} .
done

#  --------------------------------- Access restart files
access OLDRS ${start}rs_nmf na
if [ ! -s OLDRS ] ; then
  #  ------------------------------- unpack, if needed
  access RS ${start}rs
  $XCPRFX unpakrs${FLTEXTNSN} RS OLDRS
fi

access OLDTS ${start}ts_nmf na
if [ ! -s OLDTS ] ; then
  #  ------------------------------- unpack, if needed
  access TS ${start}ts na
  if [ -s TS ] ; then
    $XCPRFX unpakrs${FLTEXTNSN} TS OLDTS
  fi
fi

#  ----------------------------------- Access multi-year boundary condition
#                                      files through the coupler.

# individual netcdf files for GT/SICN/SIC
if [ "${coupler_specified_bc_file_gt}" != "" ] ; then
  access coupler_specified_bc_file_gt.nc ${coupler_specified_bc_file_gt}.nc
elif [ "${coupler_specified_bc_file}" != "" ] ; then
  access coupler_specified_bc_file_gt.nc ${coupler_specified_bc_file}_gt.nc
fi
if [ "${coupler_specified_bc_file_sicn}" != "" ] ; then
  access coupler_specified_bc_file_sicn.nc ${coupler_specified_bc_file_sicn}.nc
elif [ "${coupler_specified_bc_file}" != "" ] ; then
  access coupler_specified_bc_file_sicn.nc ${coupler_specified_bc_file}_sicn.nc
fi
if [ "${coupler_specified_bc_file_sic}" != "" ] ; then
  access coupler_specified_bc_file_sic.nc ${coupler_specified_bc_file_sic}.nc
elif [ "${coupler_specified_bc_file}" != "" ] ; then
  access coupler_specified_bc_file_sic.nc ${coupler_specified_bc_file}_sic.nc
fi
# GT/SICN/SIC climatologies in one file
if [ "${coupler_specified_bc_file_clim}" != "" ] ; then
  access coupler_specified_bc_file.nc ${coupler_specified_bc_file_clim}.nc
fi
# additional GT anomaly
if [ "${coupler_specified_bc_file_gtano}" != "" ] ; then
  access coupler_specified_bc_file_gtano.nc ${coupler_specified_bc_file_gtano}.nc
fi

if [ ! -s LAKES  ] ; then
  access LAKES  $lakes  na
fi
if [ ! -s TARGET ] ; then
  access TARGET $target na
fi

#  ----------------------------------- Access extra GCM input files.

. $gcm_inpfls_extra.cdk
. gcm_access_extra.cdk
. cgcm_access_extra.cdk

if [ -n "$spfilt" -a ! -f "SPFILT" ] ; then
  access SPFILT $spfilt
fi

#  ----------------------------------- AGCM nudging

if [[ $relax == on ]] ; then
  . agcm_nudging.cdk
fi # $relax = on

#  ----------------------------------- Setup to run in parallel mode.

source gcm_parallel_setup.sh

#  ----------------------------------- Determine job stop date and initial chunk dates
chunk_start_year=$(pad_integer $year 4)
chunk_start_month=$(pad_integer $mon 2)
chunk_stop_date=$( calc_chunk_stop_date ${chunk_start_year}-${chunk_start_month}-01 $months_run )
job_stop_date=$( calc_chunk_stop_date ${chunk_start_year}-${chunk_start_month}-01 $months )

# split resulting YYYY-MM-DD strings
chunk_stop_date_array=( ${chunk_stop_date//-/ } )
chunk_stop_year=${chunk_stop_date_array[0]}
chunk_stop_month=${chunk_stop_date_array[1]}
job_stop_date_array=( ${job_stop_date//-/ } )
job_stop_year=${job_stop_date_array[0]}
job_stop_month=${job_stop_date_array[1]}

#  ----------------------------------- Loop over month chunks (within the job)
months_run=${months_run:-1}
number_of_internal_chunks=$(( ( months - 1 )/months_run + 1 ))
months_sofar=$months_run

run_prfx=$(echo ${model} | sed -n -e 's/\(.*_\)[0-9]*_m[0-9][0-9][ _]*$/\1/p')
tail_suffix=$(echo ${model} | sed -n -e 's/^.*_$/_/p')
for chunk_counter in $(seq $number_of_internal_chunks -1 1) ; do # count DOWN 
  if (( chunk_counter == 1 )); then
    final_internal_chunk=1
  fi

  echo chunk_start_year=$chunk_start_year chunk_start_month=$chunk_start_month
  echo chunk_stop_year=$chunk_stop_year chunk_stop_month=$chunk_stop_month

  # model/restart names
  model="${run_prfx}${chunk_start_year}_m${chunk_start_month}${tail_suffix}"
  model_rs="${run_prfx}${chunk_stop_year}_m${chunk_stop_month}${tail_suffix}"
  echo model=$model
  echo model_rs=$model_rs

  # output modl.dat for logging purposes
  cat modl.dat

  #  ----------------------------------- CanCPL setup

  if [[ $use_cancpl == on ]]; then
    . ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_prelude
  fi

  #  ----------------------------------- NEMO setup

  if [[ $use_nemo == on ]]; then
    . ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_prelude
  fi

  #  ------------------------------- Run the model.
  # first create output files for each process
  if [[ -n "$oe_file_list" ]]; then
    touch $oe_file_list
    chmod a+r $oe_file_list
  fi
  cat prunsc
  ./prunsc && model_status=$? || model_status=$?
  echo model_status=$model_status

  #  ------------------------------- print output
  #
  for oe_file in $oe_file_list ; do
    cat $oe_file | sed -e "s/^/$oe_file - /"
  done
  if [[ $debug != on ]] ; then
    rm $oe_file_list
  fi

  #  ------------------------------- Exit if model is aborted.
  if (( model_status != 0 )) ; then
    bail "Model exited with non-zero exit status!"
  fi

  #  ------------------------------- Save model files

  . gcmpak.cdk

  #  ------------------------------- Save par file
  cp PAR  PARSAVE
  save    PARSAVE ${model_rs}par
  release PARSAVE

  #  ------------------------------- Rename necessary restart files for next chunk

  release  OLDRS
  mv NEWRS OLDRS
  if ! is_zero_sized NEWTS ; then
    release  OLDTS
    mv NEWTS OLDTS
  fi

  #  ----------------------------------- CanCPL postlude

  if [[ $use_cancpl == on ]]; then
    . ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_postlude
  fi

  #  ----------------------------------- CanNEMO postlude

  if [[ $use_nemo == on ]]; then
    . ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_postlude
  fi

  # ------------------------------------ Determine start/stop times for next chunk
  # Determine start time
  if (( chunk_stop_month < 12 )); then
      chunk_start_year=$chunk_stop_year
      chunk_start_month=$(( chunk_stop_month + 1 ))
  else
      # at a year boundary, roll over
      chunk_start_year=$(( chunk_stop_year + 1 ))
      chunk_start_month=1
  fi
  chunk_start_year=$(pad_integer $chunk_start_year 4)
  chunk_start_month=$(pad_integer $chunk_start_month 2)
  chunk_start_date=${chunk_start_year}-${chunk_start_month}-01

  # Determine stop time
  if (( final_internal_chunk == 1 )); then
      # updating counters for next job
      chunk_stop_date=$( calc_chunk_stop_date $chunk_start_date $months_run )
  else
      # need to update counters for another internal chunk - make sure we don't exceed job total (defined by months)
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
  fi
  chunk_stop_date_array=( ${chunk_stop_date//-/ } )
  chunk_stop_year=${chunk_stop_date_array[0]}
  chunk_stop_month=${chunk_stop_date_array[1]}

  # update counters
  args=( start_date=$chunk_start_date stop_date=$chunk_stop_date agcm_timestep=$( trim_whitespace $delt) namelist_file=modl.dat )
  update_agcm_counters "${args[@]}"
  if [[ $use_cancpl == "on" ]]; then
    args=( start_date=$chunk_start_date stop_date=$chunk_stop_date namelist_file=nl_coupler_par runid=$runid )
    update_coupler_counters "${args[@]}"
  fi
  if [[ $use_nemo == "on" ]]; then
    args=( start_date=$chunk_start_date stop_date=$chunk_stop_date nemo_timestep=$nemo_rn_rdt namelist_file=namelist )
    update_nemo_counters "${args[@]}"
  fi

  # ---------------------------------- Bundle and save agcm restart
  mkdir ${model_rs}${agcm_restart_identifier}
  for f in $agcm_restart_files; do
     cp $f ${model_rs}${agcm_restart_identifier}/${agcm_restart_identifier}_${f}
  done
  save ${model_rs}${agcm_restart_identifier} ${model_rs}${agcm_restart_identifier}
  release ${model_rs}${agcm_restart_identifier}

  # ---------------------------------- End of loop.
done

# store updated namelist files in config directory
#   - we should probably store the names of these files
#     in a variable/variables
for f in modl.dat nl_coupler_par namelist; do 
    cp -f $f ${WRK_DIR}/config/namelists/
done

# create/save exec subdir for archiving
stored_exe_dir=${model_rs}exes
mkdir $stored_exe_dir
[[ -e nemo.exe ]] && cp nemo.exe $stored_exe_dir
cp GCM $stored_exe_dir
cp cpl_main $stored_exe_dir
save $stored_exe_dir $stored_exe_dir

# save environment and jobstring
cp $HOME/.queue/.crawork/${crawork}_string ${model_rs}jobstring
env > ${model_rs}env
save ${model_rs}jobstring ${model_rs}jobstring
save ${model_rs}env ${model_rs}env

##############################################################
# create and submit diagnostic job to frontend every 12 months,
# or at the end of the run
if (( with_post_processing == 1 )) ; then
  
  if (( run_start_month == 1 )) ; then
    diag_end_month=12
  else
    diag_end_month=$(echo $run_start_month | awk '{printf "%02d",$1-1}')
  fi
  
  echo job_stop_month=$job_stop_month diag_end_month=$diag_end_month
  echo current_YYYYMM=$job_stop_year$job_stop_month run_stop_YYYYMM=$run_stop_year$run_stop_month
  
  if (( job_stop_month == diag_end_month )) || [[ $job_stop_year$job_stop_month == $run_stop_year$run_stop_month ]] ; then
  
    diag_start_year=$job_stop_year
    if [ $diag_start_year$run_start_month -gt $job_stop_year$job_stop_month ] ; then
      diag_start_year=`expr $job_stop_year - 1`
    fi
    
    echo "make_diag_job_${runid}_${diag_start_year}m${run_start_month}_${job_stop_year}m${job_stop_month}"
    
    cd $WRK_DIR
    
    finp=make_diag_job_${runid}
    fout=make_diag_job_${runid}_${diag_start_year}m${run_start_month}_${job_stop_year}m${job_stop_month}
    diagjob_sfx=diagjob_`echo ${CMCFEDEST} | cut -f2 -d'-'`_${DIAGJOB_SFX}
    
    # modify some parameters in make_diag_job_${runid}
    rm -f $fout
    cat $finp | sed \
     -e "s/^start\=[0-9:]\+/start\=$diag_start_year:$run_start_month/" \
     -e "s/^stop\=[0-9:]\+/stop\=$job_stop_year:$job_stop_month/" \
     -e "s/crawork\=.\+/crawork\=${runid}_${diagjob_sfx}/" \
    > $fout
    
    # create diag string to be run on front end
    chmod +x $fout
    ./$fout
    
    # the resulting diag job is saved in
    fdiag="${runid}_${diag_start_year}m${run_start_month}_${job_stop_year}m${job_stop_month}_diag_job"
    
    flist="$fout"
    if [ -s $fdiag ] ; then
      # diagnostic string is not empty - submit or append to the existing string in .crawork
    
      # checks if the job is being updated
      ntrymax=10
      for n in `seq 1 1 $ntrymax` ; do
        if [ -f "$HOME/.queue/.crawork/.${runid}_${diagjob_sfx}_string_updtng" ] ; then
          sleep 5
        else
          break
        fi
        if [ $n -eq $ntrymax ] ; then
          abort='abort'
          exit 1
        fi
      done
      if [ -s "$HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string" ] ; then
        # append job to the existing string
        cat $fdiag >> $HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string
      else
        # submit diag job to FE
        dest=`echo $CMCFEDEST | cut -f2 -d'-'`
        ssh $dest "cd $WRK_DIR ; . env_setup_file ; rsub mdest=$dest $fdiag" && status=$? || status=$?
        echo status=$status
        if [ $status -ne 0 ] ; then
          # failed to submit. Copy to crawork
          cp $fdiag $HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string
        fi
      fi
      flist="$flist $fdiag"
    fi # -s $fdiag
    
    # move jobs to post_jobs subdirectory
    mv $flist $CCRNSRC/post_jobs/. && status=$? || status=$?
    echo status=$status
    if [ $status -ne 0 ] ; then
      # failed to move
      echo "Warning: hostname=`hostname`. Failed to move $fout $fdiag to $CCRNSRC/post_jobs/." > $HOME/.queue/${fout}_warning_failed_to_move
      ls -ld $CCRNSRC/post_jobs/. >> $HOME/.queue/${fout}_warning_failed_to_move 2>> $HOME/.queue/${fout}_warning_failed_to_move || :
    fi
  
  fi # $job_stop_month -eq $diag_end_month ...

fi # $with_post_processing -eq 1
