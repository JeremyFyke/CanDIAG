#!/bin/bash

# ---------------------------------- Perform code checks

event_year=`echo $year | awk '{printf "%04d",$1}'`
event_mon=`echo $mon | awk '{printf "%02d",$1}'`
[ $production -eq 1 ] && flgs="-tx" || flgs="-tdx"   # use 'development' mode if production is off
strict_check $flgs $runid model-run-${event_year}m${event_mon}

#-----------------------------------

HOSTIDf6=`echo $HOSTID | sed -e 's/eccc.*-ppp/cs/g' -e 's/^ppp/cs/g' | cut -c 1-6` ; if [ "$HOSTIDf6" = 'xc1mom' -o "$HOSTIDf6" = 'xc2mom' -o "$HOSTIDf6" = 'xc3mom' -o "$HOSTIDf6" = 'xc4mom' ] ; then XCPRFX='aprun -n 1 -cc none ' ; fi


#  ----------------------------------- Setup to run in parallel mode.

. gcm_parallel_setup.sh

#  ----------------------------------- Loop over number of months.

crnt_year=`echo $year | awk '{printf "%04d",$1}'`
crnt_monthd=`echo $mon | awk '{printf "%02d",$1}'`
run_prfx=`echo ${model} | sed -n -e 's/\(.*_\)[0-9]*_m[0-9][0-9][ _]*$/\1/p'`
tail_suffix=`echo ${model} | sed -n -e 's/^.*_$/_/p'`

months_run=${months_run:-1}
nruns=`expr \( $months - 1 \) / $months_run + 1`
months_sofar=$months_run

for month_counter in `seq $nruns -1 1` ; do

  previous_year=$crnt_year
  previous_month=$crnt_monthd
  current_year=$crnt_year
  current_month=`echo $crnt_monthd $months_run | awk '{printf "%02d",$1+$2-1}'`
  if [ $current_month -gt 12 ] ; then
    current_month=`echo $current_month | awk '{printf "%02d",$1-12}'`
    current_year=`echo $current_year | awk '{printf "%04d",$1+1}'`
  fi
  echo current_year=$current_year current_month=$current_month

  # model/restart names
  model="${run_prfx}${crnt_year}_m${crnt_monthd}${tail_suffix}"
  model_rs="${run_prfx}${current_year}_m${current_month}${tail_suffix}"
  echo model=$model
  echo model_rs=$model_rs

  #  ----------------------------------- NEMO setup

  if [ "$use_nemo" = "on" ]; then
    . $CCRNSRC/CanESM/CanNEMO/lib/nemo_prelude
  fi

  #  ------------------------------- Run the model.
  cat prunsc
  ./prunsc && model_status=$? || model_status=$?
  echo model_status=$model_status

  #  ----------------------------------- CanNEMO postlude

  if [ "$use_nemo" = "on" ]; then
    . $CCRNSRC/CanESM/CanNEMO/lib/nemo_postlude
  fi

  # setup for next month and adjust if necessary the "year" field:

  if [ $month_counter -gt 1 ] ; then
    crnt_monthd=`expr $crnt_monthd + $months_run`
    if [ "$crnt_monthd" -gt 12 ] ; then
      crnt_monthd=`expr $crnt_monthd - 12`
      crnt_year=`expr $crnt_year + 1`
    fi
    crnt_monthd=` printf '%02d' $crnt_monthd`
    crnt_year=` printf "%04d" $crnt_year`

    # adjust kfinal value for the next period. Do not exceed $months in total
    months_sofar=`expr $months_sofar + $months_run`
    echo months_sofar=$months_sofar
    if [ $months_sofar -le $months ] ; then
      crnt_monthe=`expr $crnt_monthd + $months_run`
      echo crnt_monthe=$crnt_monthe
    else
      crnt_monthe=`expr $crnt_monthd + $months_sofar - $months`
      echo crnt_monthe=$crnt_monthe
      crnt_monthe=`expr $mon + $months`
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
cp nemo.exe $stored_exe_dir
save $stored_exe_dir $stored_exe_dir

# save environment and jobstring
cp $HOME/.queue/.crawork/${crawork}_string ${model_rs}jobstring
env > ${model_rs}env
save ${model_rs}jobstring ${model_rs}jobstring
save ${model_rs}env ${model_rs}env

##############################################################
# create and submit diagnostic job to frontend after 12 months
if [ $run_start_month -eq 1 ] ; then
  month_end=12
  start_year=$current_year
else
  month_end=`echo $run_start_month  | awk '{printf "%02d",$1-1}'`
  start_year=`expr $current_year - 1`
fi
echo month_end=$month_end  start_year=$start_year

if [ $current_month -eq $month_end ] ; then

cd $WRK_DIR

finp=make_diag_job_${runid}
fout=make_diag_job_${runid}_${start_year}m${run_start_month}_${current_year}m${current_month}
diagjob_sfx=diagjob_`echo ${CMCFEDEST} | cut -f2 -d'-'`_${DIAGJOB_SFX}

# modify some parameters in make_diag_job_${runid}
rm -f $fout
cat $finp | sed \
 -e "s/^start\=[0-9:]\+/start\=$start_year:$run_start_month/" \
 -e "s/^stop\=[0-9:]\+/stop\=$current_year:$current_month/" \
 -e "s/crawork\=.\+/crawork\=${runid}_${diagjob_sfx}/" \
> $fout

# create diag string to be run on front end
chmod +x $fout
./$fout

# the resulting diag job is saved in
fdiag="${runid}_${start_year}m${run_start_month}_${current_year}m${current_month}_diag_job"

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
# submit diag job to FE
if [ -s "$HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string" ] ; then
  cat $fdiag >> $HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string
else
  dest=`echo $CMCFEDEST | cut -f2 -d'-'`
  ssh $dest "cd $WRK_DIR ; . env_setup_file ; rsub mdest=$dest $fdiag" && status=$? || status=$?
  echo status=$status
  if [ $status -ne 0 ] ; then
    # failed to submit. Copy to crawork
    cp $fdiag $HOME/.queue/.crawork/${runid}_${diagjob_sfx}_string
  fi
fi

# move jobs to post_jobs subdirectory
mv $fout $fdiag $CCRNSRC/post_jobs/. && status=$? || status=$?
echo status=$status
if [ $status -ne 0 ] ; then
  # failed to move
  echo "Warning: hostname=`hostname`. Failed to move $fout $fdiag to $CCRNSRC/post_jobs/." > $HOME/.queue/${fout}_warning_failed_to_move
  ls -ld $CCRNSRC/post_jobs/. >> $HOME/.queue/${fout}_warning_failed_to_move 2>> $HOME/.queue/${fout}_warning_failed_to_move || :
fi

fi # $current_month -eq $month_end
