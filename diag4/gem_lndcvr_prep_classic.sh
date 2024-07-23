#!/bin/bash
set -x
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Prep GEM landcover input fields
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Check necessary arguments/environment
#---------------------------------------
is_defined $CANAM_GEM_LNDCVR_DIR || { >&2 echo "CANAM_GEM_LNDCVR_DIR must be defined!"; exit 1; }
is_defined $CANAM_GEM_POPD_DIR   || { >&2 echo "CANAM_GEM_POPD_DIR must be defined!"; exit 1; }
is_defined $job_start_year       || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month      || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_start_day        || { >&2 echo "job_start_day must be defined!"; exit 1; }
is_defined $lndcvrmod            || { >&2 echo "lndcvrmod must be defined!"; exit 1; }
is_defined $gem_input_dir        || { >&2 echo "gem_input_dir must be defined!"; exit 1; }
is_on_path r.date                || { >&2 echo "r.date must be on your PATH!"; exit 1; }
is_on_path editfst               || { >&2 echo "editfst must be on your PATH!"; exit 1; }

# Get the land cover file
#-------------------------
modelyear=$job_start_year

# First, if not repeated annual cycle run
if [ $((10#$lndcvrmod)) == 12345 ] ; then
  lndcvr_ref_year=${modelyear}
  if [ ${modelyear} -lt 1850 ] ; then
     lndcvr_ref_year=1850
  fi
  next_year=$(( lndcvr_ref_year + 1 ))
  if [ ${modelyear} -gt 2100 ] ; then
     lndcvr_ref_year=2100
     next_year=${lndcvr_ref_year}
  fi
else  #if repeated anual cycle
  lndcvr_ref_year=$(echo $((10#$lndcvrmod)) | cut -c1-4)
fi

sameyear=0
if [ ${modelyear} == ${lndcvr_ref_year} ] ; then
  sameyear=1
fi
  
rm -f lndcvr_tmp.fst lndcvr_file dir_frac dir_frac2

lndcvr_infile=$(echo ${CANAM_GEM_LNDCVR_DIR}/*_${lndcvr_ref_year}.fst | xargs -n 1 basename)
ln -sf ${CANAM_GEM_LNDCVR_DIR}/${lndcvr_infile} lndcvr_tmp.fst
if [ -n "${next_year}" ] ; then
   lndcvr_infile2=$(echo ${CANAM_GEM_LNDCVR_DIR}/*_${next_year}.fst | xargs -n 1 basename)
   ln -sf ${CANAM_GEM_LNDCVR_DIR}/${lndcvr_infile2} lndcvr_tmp2.fst
fi

date_string=$(printf "%04d%02d%02d000000" ${modelyear} $job_start_month $job_start_day)
oucmcdate=$(${TASK_BIN}/r.date ${date_string})
cat << EOF > ./dir_frac
   desire(-1,"FRAC",-1,-1,-1,-1,-1)
   zap(-1,"FCNP",-1,${oucmcdate},-1,-1,-1)
   stdcopi(-1)
EOF

# Extract next year data for the rest of the year 
if [ $((10#$lndcvrmod)) == 12345 ] ; then
  cat << EOF2 >> ./dir_frac2
 desire(-1,"FRAC",-1,-1,-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
EOF2
fi

if [ -e ./dir_frac ]; then
  ${TASK_BIN}/editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i ./dir_frac
  ${TASK_BIN}/editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i  << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF
fi
if [ -e ./dir_frac2 ]; then
  ${TASK_BIN}/editfst -s lndcvr_tmp2.fst -d lndcvr_file.fst -i ./dir_frac2
  ${TASK_BIN}/editfst -s lndcvr_tmp2.fst -d lndcvr_file.fst -i  << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF
fi

# The next line needs future revision to account for CLASSIC's transientPOPD/fixedYearPOPD settings
popd_ref_year=${modelyear}
pop_infile=$(echo ${CANAM_GEM_POPD_DIR}/*_${popd_ref_year}.fst | xargs -n 1 basename)
editfst -s ${CANAM_GEM_POPD_DIR}/${pop_infile} -d lndcvr_file.fst -i 0


#--------------------
rm -f $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
mv lndcvr_file.fst $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
