#!/bin/bash
#   Assumptions:
#       - makes a hard assumption about postproc chunk size being a year and doesn't cross year boundaries
#       - assumes that:
#           year is in YYYY format (padded with 0s)
#       Both of these will limit the flexibility of this script in the future and should be improved/removed
is_defined $CANESM_SRC_ROOT         || bail "CANESM_SRC_ROOT must be defined!"
is_defined $runid                   || bail "runid must be defined!"
is_defined $year                    || bail "year must be defined!"
is_defined $year_rtdiag_start       || bail "year_rtdiag_start must be defined!"
is_defined $classic_rtd_staging_dir || bail "classic_rtd_staging_dir must be defined!"
is_defined $classic_rtd_env_command || bail "classic_rtd_env_command must be defined!"

# Set local params
repolocation=${CANESM_SRC_ROOT}/CanDIAG/classic_rtd

# activate environment
eval $classic_rtd_env_command

# run rtd 
input_file_type="ccc"
rtd_prev_year=""
if (( job_stop_year > year_rtdiag_start )); then # ASSUMPTION: this relies on the yearly assumptions
    # get the previous rtd file and append to it
    if (( job_start_month == 1 )) ; then
       yearm=$year
    else
       yearm=$(( year - 1 ))
    fi
    yearm1=$(( yearm - 1 ))
    yearm1=$(pad_integer $yearm1 4)
    access previous_year sc_${runid}_${year_rtdiag_start}${job_start_month}_${yearm1}${job_stop_month}_classic_rtd.nc
    rtd_prev_year="previous_year"
fi
python ${repolocation}/pyRTD_main.py $PWD $year ${input_file_type} ${rtd_prev_year}

# post  process CLASSIC rtd to add variables from rtd_post_processing.json
# QUESTION: what is this doing?
python ${repolocation}/pyRTD_post_processing.py classic_rtd.nc

# save
classicrtdfile=sc_${runid}_${year_rtdiag_start}${job_start_month}_${year}${job_stop_month}_classic_rtd.nc
if [[ -e "classic_rtd_postproc.nc" ]]; then
    save classic_rtd_postproc.nc ${classicrtdfile}
else
    save classic_rtd.nc ${classicrtdfile}
fi

# send file to staging directory
rm -f                ${classic_rtd_staging_dir}/${classicrtdfile}
cp -p classic_rtd.nc ${classic_rtd_staging_dir}/${classicrtdfile}
