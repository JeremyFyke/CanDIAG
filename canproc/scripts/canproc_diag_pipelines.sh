#!/bin/bash

source /home/scrd102/canesm_libs/canproc/latest/bin/activate

export CANPROC_DIR=${CANESM_SRC_ROOT}/CanDIAG/canproc
export PATH=${CANPROC_DIR}/diagnostics:${PATH}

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
python ${CANPROC_DIR}/canproc-pipeline.py \
    -c $pipeline_config \
    -i $diag_input_dir \
    -o $diag_output_dir \
    -s distributed \
    -w 10 \
    -t 1

# Run the pressure-level variable pipeline
pipeline_pres_config=${CANPROC_DIR}/config/cmip/core_cmip6_plev.yaml
rm -rf canproc_inp_pres_dir
mkdir -p canproc_inp_pres_dir
diag_input_dir=$PWD/canproc_inp_pres_dir
diag_output_dir=$PWD/canproc_out_all

for mm in $(seq $job_start_month $job_stop_month) ; do
  mo=$(printf "%02d" ${mm})
  saved_nc_output_directory=pc_${runid}_${job_start_year}_m${mo}_nc
  access canproc_inp_pres_dir/agcm_output_${mo} $saved_nc_output_directory
done
if find "$diag_input_dir" -maxdepth 0 -empty | read; then
  echo "Pressure-level model output files not present."
else
  python ${CANPROC_DIR}/canproc-pipeline.py \
    -c $pipeline_pres_config \
    -i $diag_input_dir \
    -o $diag_output_dir \
    -s distributed \
    -w 10 \
    -t 1
fi

start_month=$(printf "%02d" ${job_start_month})
end_month=$(printf "%02d" ${job_stop_month})
fileList=$(ls canproc_out_all/diags/*/*)
canproc_runpath_base=canproc_diag${job_start_year}${start_month}_${job_stop_year}${end_month}
for file in $fileList ; do
    filename=$(basename "$file" ".nc")
    directory=$(dirname "$file")
    subfolder=$(basename "$directory")
    lng_name=${filename}_${job_start_year}${start_month}_${job_stop_year}${end_month}.nc
    mkdir -p ${RUNPATH}/${canproc_runpath_base}/$subfolder
    save $diag_output_dir/diags/$subfolder/${filename}.nc ${canproc_runpath_base}/$subfolder/${lng_name}
done

start_month=$(printf "%02d" ${job_start_month})
end_month=$(printf "%02d" ${job_stop_month})
fileList=$(ls canproc_out_all/diags/*/*)
canproc_runpath_base=canproc_diag${job_start_year}${start_month}_${job_stop_year}${end_month}
for file in $fileList ; do
    filename=$(basename "$file" ".nc")
    directory=$(dirname "$file")
    subfolder=$(basename "$directory")
    lng_name=${filename}_${job_start_year}${start_month}_${job_stop_year}${end_month}.nc
    mkdir -p ${RUNPATH}/${canproc_runpath_base}/$subfolder
    save $diag_output_dir/diags/$subfolder/${filename}.nc ${canproc_runpath_base}/$subfolder/${lng_name}
done
#canproc_diag_out=canproc_diag${job_start_year}${job_start_month}_${job_stop_year}${job_stop_month}
#mv $diag_output_dir/diags ${RUNPATH}/${canproc_diag_out}
#save-all-patt ${RUNPATH}/${canproc_diag_out} '*.nc*'
