#!/bin/bash
source activate /home/aya001/.conda/envs/canproc

export CANPROC_DIR=${CANESM_SRC_ROOT}/CanDIAG/canesm-processor
export PATH=${CANPROC_DIR}/src:${CANPROC_DIR}/src/canproc:${PATH}

is_defined $runid             || { >&2 echo "runid must be defined!"; exit 1; }
is_defined $job_start_year    || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month   || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_stop_year     || { >&2 echo "job_stop_year must be defined!"; exit 1; }
is_defined $job_stop_month    || { >&2 echo "job_stop_month must be defined!"; exit 1; }
is_defined $uxxx              || { >&2 echo "uxxx (model file prefix) must be defined!"; exit 1; }
is_on_path access             || { >&2 echo "access must be on your PATH!"; exit 1; }

if [[ "$full_cmorization" == "off" ]]; then
  pipeline_config=${CANESM_SRC_ROOT}/CanDIAG/canesm-processor/config/cmip/dev_cmip6.yaml
else
  pipeline_config=${CANESM_SRC_ROOT}/CanDIAG/canesm-processor/config/cmip/core_cmip6.yaml
fi
for mm in $(seq $job_start_month $job_stop_month) ; do
  mo=$(printf "%02d" ${mm})
  saved_nc_output_directory=${uxxx}_${runid}_${job_start_year}_m${mo}_nc
  access agcm_output_${mo} $saved_nc_output_directory
  diag_output_dir=$PWD/canproc_out
  mkdir -p $diag_output_dir
  time python3 ${CANPROC_DIR}/src/canproc_pipelines_monthly.py $pipeline_config "agcm_output_${mo}" $diag_output_dir
  mv $diag_output_dir/diags $diag_output_dir/diags_$mo
done
mkdir -p $RUNPATH/new_diag
mv $diag_output_dir $RUNPATH/new_diag/canproc${job_start_year}${job_start_month}_${job_stop_year}${job_stop_month}
