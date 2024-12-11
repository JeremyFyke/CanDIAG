#!/bin/bash
set -e
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Make sure we got a good environment
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# NOTE: the canam diagnostics require a big cluge of poorly documented variables and requires many diag binaries
#       so this environment check is by no means comprehensive. It is also possible _some_ of these vars _arent_
#       needed for some configurations.
#
is_defined $CANESM_SRC_ROOT     || { >&2 echo "CANESM_SRC_ROOT must be defined!"; exit 1;}
is_defined $canam_diag_decks    || { >&2 echo "canam_diag_decks must be defined!"; exit 1;}
is_defined $canam_diag_lon      || { >&2 echo "canam_diag_lon must be defined!"; exit 1;}
is_defined $canam_diag_lat      || { >&2 echo "canam_diag_lat must be defined!"; exit 1;}
is_defined $canam_diag_trac     || { >&2 echo "canam_diag_trac must be defined!"; exit 1;}
is_defined $canam_diag_datatype || { >&2 echo "canam_diag_datatype must be defined!"; exit 1;}
is_defined $job_start_year      || { >&2 echo "job_start_year must be defined!"; exit 1;}
is_defined $job_start_month     || { >&2 echo "job_start_month must be defined!"; exit 1;}
is_defined $runid               || { >&2 echo "runid must be defined!"; exit 1;}
is_defined $config              || { >&2 echo "config must be defined!"; exit 1;}
is_defined $delt                || { >&2 echo "delt must be defined!"; exit 1;}
is_defined $issp                || { >&2 echo "issp must be defined!"; exit 1;}
is_defined $isgg                || { >&2 echo "isgg must be defined!"; exit 1;}
is_defined $israd               || { >&2 echo "israd must be defined!"; exit 1;}
is_defined $isbeg               || { >&2 echo "isbeg must be defined!"; exit 1;}
is_defined $ilev                || { >&2 echo "ilev must be defined!"; exit 1;}
is_defined $g1                  || { >&2 echo "g1 must be defined!"; exit 1;}
is_defined $g2                  || { >&2 echo "g2 must be defined!"; exit 1;}
is_defined $uxxx                || { >&2 echo "uxxx (model file prefix) must be defined!"; exit 1;}
is_defined $diag_uxxx           || { >&2 echo "diag_uxxx (diag file prefix) must be defined!"; exit 1;}
is_on_path merge_diag_scripts   || { >&2 echo "merge_diag_scripts must be on your PATH!"; exit 1;}

#~~~~~~~~~~~~~~~~~~~~~
# Set downstream vars
#~~~~~~~~~~~~~~~~~~~~~

# year needed to compute the correct timestamps for diagnostics
year_offset = $((job_start_year-1))

# land mask file and used diag lat/lon vars
resol=${canam_diag_lon}_${canam_diag_lat}
mask=land_mask_${resol}
lon="$(printf "%5d" $canam_diag_lon)"
lat="$(printf "%5d" $canam_diag_lat)"

# list of tracers
trac=${canam_diag_trac}

# convert step variables to NUMBER of steps as opposed to seconds
issp=$((issp/delt))
israd=$((israd/delt))
isgg=$((isgg/delt))
isbeg=$((isbeg/delt))

# calculate plid (pressure lid?)
plid=$(echo $g1 $g2|awk '{printf "%10.3f",$1*sqrt($1/$2)*100000.0}')
plid="$(printf "%10.2f" $plid)"

# vars to satisfy downstream scripting
#   NOTE: we should assess the need for these
datatype=$canam_diag_datatype

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Join the specified diagnostics together into a single script
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
merged_diag_script=merged_diag_deck.sh
diag_script_location=${CANESM_SRC_ROOT}/CanDIAG/diag4
merge_diag_scripts -f -o $merged_diag_script -l $diag_script_location $canam_diag_decks
chmod +x $merged_diag_script
export PATH=${diag_script_location}:${PATH} # make scripts available
export AWK=awk

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Run the diag script on each month
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
int_year=$job_start_year
int_mon=$job_start_month
work_dir=$(pwd)
background_proc_num=0
while true; do
	# check if we should run this iteration
    if (( int_year > job_stop_year )) || (( int_year == job_stop_year && int_mon > job_stop_month )); then
    	break
	fi

    # pad strings to account for diags expecting zero padded date number
    mon=$(pad_integer $int_mon 2)
    year=$(pad_integer $int_year 4)

    # set other chunk specific inputs
    tmp_dir=${work_dir}/tmp.dc_${runid}_${year}${mon}
    flabel="${diag_uxxx}_${runid}_${year}_m${mon}_"
    model1="${uxxx}_${runid}_${year}_m${mon}_"

    # run the script in its own directory
    mkdir $tmp_dir
    if (( agcm_diag_parallel == 1 )); then
        # put each month into the background, and run in parallel
        #   storing the PID so we can check the exit status
        background_proc_num=$((background_proc_num + 1)) 
        log_file=${work_dir}/tmp.dc_${runid}_${year}${mon}.log

        # TEMPORARY - some of the agcm diag decks are failing in
        #   other CanAMg diagnostics (GEM suite) but the error handling
        #   isn't robust to catch them. As such, to mimic those diag
        #   pipelines we need to set allow_candiag_deck_failures="yes"
        if [[ "$allow_candiag_deck_failures" == "yes" ]]; then
            ( cd $tmp_dir; \
              source ${work_dir}/${merged_diag_script} > $log_file 2>&1 || : ) &
        else
            ( cd $tmp_dir; \
              source ${work_dir}/${merged_diag_script} > $log_file 2>&1 ) &
        fi
        pids[$background_proc_num]=$!
        year_months[$background_proc_num]="${year}${mon}"
    else
        # run each month sequentially
        cd $tmp_dir
        source ${work_dir}/${merged_diag_script}
        cd $work_dir
    fi

    # increment the year/mon counters
    if (( int_mon == 12 )); then
        int_mon=1
        int_year=$((int_year+1))
    else
        int_mon=$((int_mon+1))
    fi
done

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# If applicable, monitor the exit status of each parallel month
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
if (( agcm_diag_parallel == 1 )); then
    set +x
    echo "Diagnostics launched in parallel!"
    echo "  ..waiting for completion"
    background_proc_num=0
    failed_processes=""
    for pid in ${pids[*]}; do
        background_proc_num=$((background_proc_num + 1))
        wait $pid || failed_processes="$failed_processes $background_proc_num"
    done

    if [[ -z $failed_processes ]]; then
        echo "All diagnostics complete!"
    else
        >&2 echo "Failures detected!"
        >&2 echo "  See log files at ${work_dir}"
        for failed_process in $failed_processes; do
            year_mon=${year_months[${failed_process}]}
            >&2 echo "  Failure in ${year_mon}!"
            >&2 echo "      see tmp.dc_${runid}_${year_mon}.log"
        done
        exit 1
    fi
    set -x
fi
