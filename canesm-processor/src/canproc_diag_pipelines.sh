#!/bin/bash
source activate /space/hall5/sitestore/eccc/crd/ccrn/users/rlr001/miniconda3/envs/canproc-312
#source activate py3_canesm-processor_v2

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
  pipeline_config=${CANPROC_DIR}/config/cmip/dev_cmip6.yaml
else
  pipeline_config=${CANPROC_DIR}/config/cmip/core_cmip6.yaml
fi
rm -rf canproc_inp_dir
mkdir -p canproc_inp_dir
diag_input_dir=$PWD/canproc_inp_dir
diag_output_dir=$PWD/canproc_out_all
mkdir -p $diag_output_dir
for mm in $(seq $job_start_month $job_stop_month) ; do
  mo=$(printf "%02d" ${mm})
  saved_nc_output_directory=${uxxx}_${runid}_${job_start_year}_m${mo}_nc
  access canproc_inp_dir/agcm_output_${mo} $saved_nc_output_directory
done
time python3 ${CANPROC_DIR}/src/canproc-pipeline.py $pipeline_config $diag_input_dir $diag_output_dir -s distributed -w 10 -t 1

mkdir -p $RUNPATH/canproc_nc_output
mv $diag_output_dir/diags $RUNPATH/canproc_nc_output/diags${job_start_year}${job_start_month}_${job_stop_year}${job_stop_month}
