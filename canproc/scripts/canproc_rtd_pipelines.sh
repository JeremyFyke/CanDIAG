#!/bin/bash

source /home/scrd108/canesm_libs/canproc/latest/bin/activate

export CANPROC_DIR=${CANESM_SRC_ROOT}/CanDIAG/canproc
export PATH=${CANPROC_DIR}/diagnostics:${PATH}

is_defined $runid             || { >&2 echo "runid must be defined!"; exit 1; }
is_defined $job_start_year    || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month   || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_stop_year     || { >&2 echo "job_stop_year must be defined!"; exit 1; }
is_defined $job_stop_month    || { >&2 echo "job_stop_month must be defined!"; exit 1; }
is_defined $uxxx              || { >&2 echo "uxxx (model file prefix) must be defined!"; exit 1; }
is_defined $year_rtdiag_start       || bail "year_rtdiag_start must be defined!"
is_defined $canam_rtd_staging_dir   || bail "canam_rtd_staging_dir must be defined!"
is_on_path access             || { >&2 echo "access must be on your PATH!"; exit 1; }
is_on_path cdo                || { >&2 echo "cdo must be on your PATH!"; exit 1; }
is_on_path save               || { >&2 echo "save must be on your PATH!"; exit 1; }

pipeline_config=${CANPROC_DIR}/config/rtd/core_rtd.yaml

rm -rf canproc_inp_dir
mkdir -p canproc_inp_dir
diag_input_dir=$PWD/canproc_inp_dir
diag_output_dir=$PWD/canproc_out_all
mkdir -p $diag_output_dir
start_yyyymmdd=$(echo $job_start_date | sed "s/-//g" | cut -c1-8)
stop_yyyymmdd=$(echo $job_stop_date | sed "s/-//g" | cut -c1-8)
numHrs=$(r.date ${stop_yyyymmdd} ${start_yyyymmdd})
numDays=$(( (numHrs+24) / 24 ))
if (( numDays > 31 )) ; then
   current_date=${start_yyyymmdd}
   mm=0
   while (( current_date < stop_yyyymmdd )); do
     mm=$(( mm + 1 ))
     mo=$(printf "%02d" ${mm})
     saved_nc_output_directory=${uxxx}_${runid}_${current_date}_nc
     access canproc_inp_dir/agcm_output_${mo} $saved_nc_output_directory
     current_date=$(date -d "$current_date +1 month" +"%Y%m%d")
   done
else
   saved_nc_output_directory=${uxxx}_${runid}_${start_yyyymmdd}_nc
   access canproc_inp_dir/agcm_output_01 $saved_nc_output_directory
fi
python ${CANPROC_DIR}/canproc-pipeline.py \
    -c $pipeline_config \
    -i $diag_input_dir \
    -o $diag_output_dir \
    -s distributed \
    -w 2 \
    -t 1

year_rtdiag_start=`echo $year_rtdiag_start | awk '{printf "%04d", $1}'`;
previous_rtd_date=$(date -d "$stop_yyyymmdd -1 month" +"%Y%m%d")
previous_rtd_yymm=$(echo $previous_rtd_date | cut -c1-6)
canproc_rtdfile=sc_${runid}_${year_rtdiag_start}${job_start_MM}_${job_stop_YYYY}${job_stop_MM}_rtdcp.nc
if [ $year -gt $year_rtdiag_start ]; then # ASSUMPTION: this relies on the yearly assumptions
    # get the previous rtd file and append to it
    access previous_year sc_${runid}_${year_rtdiag_start}${job_start_MM}_${previous_rtd_yymm}_rtdcp.nc

    # Concantenate previous year rtd file with current year
    cdo -mergetime previous_year $diag_output_dir/rtd_monthly.nc latest_rtd_monthly.nc
    rm -f $diag_output_dir/rtd_monthly.nc ; mv latest_rtd_monthly.nc $diag_output_dir/rtd_monthly.nc
fi

save $diag_output_dir/rtd_monthly.nc ${canproc_rtdfile}

# send file to staging directory
rm -f ${canam_rtd_staging_dir}/${canproc_rtdfile}
cp -p $diag_output_dir/rtd_monthly.nc ${canam_rtd_staging_dir}/${canproc_rtdfile}
