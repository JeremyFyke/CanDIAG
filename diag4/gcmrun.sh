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

# get namelist files for this run
cp $WRK_DIR/config/namelists/* .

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

#  ----------------------------------- Loop over number of months.

crnt_year=$(echo $year | awk '{printf "%04d",$1}')  # YYYY
crnt_monthd=$(echo $mon | awk '{printf "%02d",$1}') # MM
run_prfx=$(echo ${model} | sed -n -e 's/\(.*_\)[0-9]*_m[0-9][0-9][ _]*$/\1/p')
tail_suffix=$(echo ${model} | sed -n -e 's/^.*_$/_/p')

months_run=${months_run:-1}
number_of_internal_chunks=$(( ( months - 1 )/months_run + 1 ))
months_sofar=$months_run

for chunk_counter in $(seq $number_of_internal_chunks -1 1) ; do

  previous_year=$crnt_year
  previous_month=$crnt_monthd
  current_year=$crnt_year
  current_month=$(echo $crnt_monthd $months_run | awk '{printf "%02d",$1+$2-1}')
  if (( current_month > 12 )) ; then
    current_month=$(echo $current_month | awk '{printf "%02d",$1-12}')
    current_year=$(echo $current_year | awk '{printf "%04d",$1+1}')
  fi
  echo current_year=$current_year current_month=$current_month

  # model/restart names
  model="${run_prfx}${crnt_year}_m${crnt_monthd}${tail_suffix}"
  model_rs="${run_prfx}${current_year}_m${current_month}${tail_suffix}"
  echo model=$model
  echo model_rs=$model_rs

  # output modl.dat for debugging purposes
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

  #  ------------------------------- Rename and save rs files

  release  OLDRS
  mv NEWRS OLDRS
  save OLDRS ${model_rs}rs_nmf

  if [[ -s NEWTS ]] ; then
    release  OLDTS
    mv NEWTS OLDTS
    save OLDTS ${model_rs}ts_nmf
  fi

  #  ------------------------------- Save static files

  # ln AN   AN_SAVE
  # save    AN_SAVE ${model_rs}an
  # release AN_SAVE

  cp PAR  PARSAVE
  save    PARSAVE ${model_rs}par
  release PARSAVE

  #  ----------------------------------- CanCPL postlude

  if [[ $use_cancpl == on ]]; then
    . ${CANESM_SRC_ROOT}/CanCPL/lib/cpl_postlude
  fi

  #  ----------------------------------- CanNEMO postlude

  if [[ $use_nemo == on ]]; then
    . ${CANESM_SRC_ROOT}/CanNEMO/lib/nemo_postlude
  fi

  # setup for next month and adjust if necessary the "year" field:
  if (( chunk_counter > 1 )) ; then     # if this _isnt_ the last chunk
    crnt_monthd=$(( crnt_monthd + months_run ))
    if (( crnt_monthd > 12 )) ; then
      crnt_monthd=$(( crnt_monthd - 12 ))
      crnt_year=$(( crnt_year + 1 ))
    fi
    crnt_monthd=$(printf '%02d' $crnt_monthd)
    crnt_year=$(printf "%04d" $crnt_year)

    # adjust kfinal value for the next period. Do not exceed $months in total
    months_sofar=$(( months_sofar + months_run ))
    echo months_sofar=$months_sofar
    if (( months_sofar <= months )) ; then
      crnt_monthe=$(( crnt_monthd + months_run))
      echo crnt_monthe=$crnt_monthe
    else
      crnt_monthe=$(( crnt_monthd + months_sofar - months ))
      echo crnt_monthe=$crnt_monthe
      crnt_monthe=$(( mon + months ))
      echo crnt_monthe=$crnt_monthe
    fi
    cday1=`echo "0 31 59 90 120 151 181 212 243 273 304 334 365 396 424 455 485 516 546 577 608 638 669 699 730" | cut -f$crnt_monthd -d' '`
    cday2=`echo "0 31 59 90 120 151 181 212 243 273 304 334 365 396 424 455 485 516 546 577 608 638 669 699 730" | cut -f$crnt_monthe -d' '`
    echo cday1=$cday1
    echo cday2=$cday2
    ndays_run=`expr $cday2 - $cday1`
    echo ndays_run=$ndays_run
    kfinal=`echo $kfinal $ndays_run $delt | awk '{printf "%10d",$1+$2*86400/$3}'`
    echo kfinal=$kfinal
  fi

  #  --------------------------------- End of loop.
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

if [ $with_post_processing -eq 1 ] ; then

if [ $run_start_month -eq 1 ] ; then
  diag_end_month=12
else
  diag_end_month=`echo $run_start_month | awk '{printf "%02d",$1-1}'`
fi

echo current_month=$current_month diag_end_month=$diag_end_month
echo current_YYYYMM=$current_year$current_month run_stop_YYYYMM=$run_stop_year$run_stop_month

if [ $current_month -eq $diag_end_month -o $current_year$current_month -eq $run_stop_year$run_stop_month ] ; then

diag_start_year=$current_year
if [ $diag_start_year$run_start_month -gt $current_year$current_month ] ; then
  diag_start_year=`expr $current_year - 1`
fi

echo "make_diag_job_${runid}_${diag_start_year}m${run_start_month}_${current_year}m${current_month}"

cd $WRK_DIR

finp=make_diag_job_${runid}
fout=make_diag_job_${runid}_${diag_start_year}m${run_start_month}_${current_year}m${current_month}
diagjob_sfx=diagjob_`echo ${CMCFEDEST} | cut -f2 -d'-'`_${DIAGJOB_SFX}

# modify some parameters in make_diag_job_${runid}
rm -f $fout
cat $finp | sed \
 -e "s/^start\=[0-9:]\+/start\=$diag_start_year:$run_start_month/" \
 -e "s/^stop\=[0-9:]\+/stop\=$current_year:$current_month/" \
 -e "s/crawork\=.\+/crawork\=${runid}_${diagjob_sfx}/" \
> $fout

# create diag string to be run on front end
chmod +x $fout
./$fout

# the resulting diag job is saved in
fdiag="${runid}_${diag_start_year}m${run_start_month}_${current_year}m${current_month}_diag_job"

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

fi # $current_month -eq $diag_end_month ...

fi # $with_post_processing -eq 1
