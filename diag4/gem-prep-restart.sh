#!/bin/bash
# Using in the input restart for the AGCM, prep the contained files to setup for the
#   model simluation
set -e

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Make sure we have the desired input vars
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
is_defined $gem_input_dir           || { >&2 echo "gem_input_dir must be defined!"; exit 1 ;}
is_defined $gem_config_dir          || { >&2 echo "gem_config_dir must be defined!"; exit 1 ;}
is_defined $agcm_input_rs           || { >&2 echo "agcm_input_rs must be defined!"; exit 1 ;}
is_defined $gemphys_rstrt_bundle    || { >&2 echo "gemphys_rstrt_bundle must be defined!"; exit 1 ;}
is_defined $gemdyn_rstrt_bundle     || { >&2 echo "gemdyn_rstrt_bundle must be defined!"; exit 1; }
is_defined $job_start_date          || { >&2 echo "job_start_date must be defined!"; exit 1; }
is_defined $run_start_date          || { >&2 echo "run_start_date must be defined!"; exit 1; }
is_defined $job_start_year          || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month         || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_start_day           || { >&2 echo "job_start_day must be defined!"; exit 1; }
is_on_path editfst                  || { >&2 echo "editfst must exist!"; exit 1 ;}

#~~~~~~~~~~~~~~~~~
# Physics restart
#~~~~~~~~~~~~~~~~~
if (( agcm_init == 1 )) && [[ $job_start_date == $run_start_date ]]; then
    # do nothing. we are spinning up the physics
    echo "Ignoring AGCM physics restart file.. doing cold spin-up"
else
    # NOTE: we currently need this fake tar file as a signal file for GEM
    touch ${gem_input_dir}/cfg_0000/BUSPER.tar
    mkdir ${gem_config_dir}/busper
    mv ${agcm_input_rs}/${gemphys_rstrt_bundle}/* ${gem_config_dir}/busper/
fi

#~~~~~~~~~~~~~~~~~~
# Dynamics restart
#~~~~~~~~~~~~~~~~~~
# TODO: test if we actually need the analysis/physics file (it should be covered by the physcs restart, no?)
# TODO: test if we really need to extract fields by date, or otherwise

#-- create directory locations
# NOTE: we currently need to clear these from the stored input directory
rm -rf ${gem_input_dir}/cfg_0000/ANALYSIS
rm -rf ${gem_input_dir}/cfg_0000/MODEL_ANALYSIS
rm -rf ${gem_input_dir}/cfg_0000/MODEL_INREP

date_string=$(printf "%04d%02d%02d.000000" $job_start_year $job_start_month $job_start_day)
phys_fields_dir=${gem_input_dir}/cfg_0000/MODEL_ANALYSIS/VALID_${date_string}
dyn_fields_dir=${gem_input_dir}/cfg_0000/MODEL_INREP/VALID_${date_string}
mkdir -p $phys_fields_dir
mkdir -p $dyn_fields_dir

#-- store files and store names in content
# dyn fields
mv $agcm_input_rs/$gemdyn_rstrt_bundle $dyn_fields_dir/dynfields.fst
echo "1" > $dyn_fields_dir/content
echo "dynfields.fst" >> $dyn_fields_dir/content

# phys fields
( cd $phys_fields_dir; \
  ln -s $dyn_fields_dir/dynfields.fst physfields.fst )
echo "1" > $phys_fields_dir/content
echo "physfields.fst" > $phys_fields_dir/content
