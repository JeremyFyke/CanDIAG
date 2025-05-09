#!/bin/bash
#   Assumptions:
#       - makes a hard assumption about postproc chunk size being a year and doesn't cross year boundaries
#       - assumes that:
#           year is in YYYY format (padded with 0s)
#           mon  is in MM format (padded with 0s)
#       Both of these will limit the flexibility of this script in the future and should be improved/removed
is_defined $CANESM_SRC_ROOT         || bail "CANESM_SRC_ROOT must be defined!"
is_defined $WRK_DIR                 || bail "WRK_DIR must be defined!"
is_defined $runid                   || bail "runid must be defined!"
is_defined $year                    || bail "year must be defined!"
is_defined $mon                     || bail "mon must be defined!"
is_defined $year_rtdiag_start       || bail "year_rtdiag_start must be defined!"
is_defined $month_rtdiag_start      || bail "month_rtdiag_start must be defined!"
is_defined $canam_rtd_staging_dir   || bail "canam_rtd_staging_dir must be defined!"
is_defined $classic_rtd_env_command || bail "classic_rtd_env_command must be defined!"
is_defined $keep_old_rtdiag         || keep_old_rtdiag=off
is_defined $keep_old_rtdiag_number  || keep_old_rtdiag_number=3

# set memray executable location
memray_executable=/fs/homeu2/eccc/crd/ords/ccrn/rna001/DEVELOPMENT/land-rtd/nic-land-rtds/memrayenv/bin/memray
memray_output=/home/rna001/DEVELOPMENT/land-rtd/nic-rtds-53v2/
# Set local params
repolocation=${CANESM_SRC_ROOT}/CanDIAG/classic_rtd

# activate environment
# eval $classic_rtd_env_command
source /fs/homeu2/eccc/crd/ords/ccrn/rna001/DEVELOPMENT/land-rtd/nic-land-rtds/memrayenv/bin/activate


# run rtd 
yearm1=$(( year - 1 ))
yearm1=$(pad_integer $yearm1 4)
if [ $year -gt $year_rtdiag_start ]; then # ASSUMPTION: this relies on the yearly assumptions
    # get the previous rtd file and append to it
    access previous_year sc_${runid}_${year_rtdiag_start}01_${yearm1}12_classic_rtd.nc
    # python ${repolocation}/pyRTD_main.py $year previous_year
    ${memray_executable} run -f -o ${memray_output}/subsequent_years.bin ${repolocation}/pyRTD_main.py $year previous_year
else
    # start fresh
    ${memray_executable} run -f -o ${memray_output}/first_years.bin ${repolocation}/pyRTD_main.py $year
    # python ${repolocation}/pyRTD_main.py $year
fi

# post  process CLASSIC rtd to add variables from rtd_post_processing.json
# QUESTION: what is this doing?
# python ${repolocation}/pyRTD_post_processing.py classic_rtd.nc
${memray_executable} run -f -o ${memray_output}/postprocessing_years.bin ${repolocation}/pyRTD_post_processing.py classic_rtd.nc

# save
classicrtdfile=sc_${runid}_${year_rtdiag_start}01_${year}12_classic_rtd.nc
if [[ -e "classic_rtd_postproc.nc" ]]; then
    save classic_rtd_postproc.nc ${classicrtdfile}
else
    save classic_rtd.nc ${classicrtdfile}
fi

# clean old rtd files
if [[ "$keep_old_rtdiag" == "off" ]]; then
    difference=$((year - year_rtdiag_start)) 
    if [ $difference -gt $keep_old_rtdiag_number ]; then # ASSUMPTION: this relies on the yearly assumptions
        year2del=$(( year - keep_old_rtdiag_number ))
        year2del=$(( pad_integer $year2del 4 ))
        release old
        access  old sc_${runid}_${year_rtdiag_start}01_${year2del}12_classic_rtd.nc na nocp
        delete  old na || true
    fi
fi

# send file to staging directory
RTD_base_folder=$(dirname "$canam_rtd_staging_dir")
classic_rtd_staging_dir="${RTD_base_folder}/classic"
rm -f                ${classic_rtd_staging_dir}/${classicrtdfile}
cp -p classic_rtd.nc ${classic_rtd_staging_dir}/${classicrtdfile}
