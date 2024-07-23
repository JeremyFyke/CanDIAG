#!/bin/bash
set -x
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Prep GEM landcover input fields
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Check necessary arguments/environment
#---------------------------------------
is_defined $CANAM_GEM_LNDCVR_DIR || { >&2 echo "CANAM_GEM_LNDCVR_DIR must be defined!"; exit 1; }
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
  if [ ${modelyear} -gt 2014 ] ; then
     lndcvr_ref_year=2014
  fi
  if [ ${modelyear} -lt 1850 ] ; then
     lndcvr_ref_year=1850
  fi
  date_string=$(printf "%04d%02d%02d" $job_start_year $job_start_month $job_start_day)
  thismm=$job_start_month
  prevmm=$(echo $(r.date ${date_string} -4W) | cut -c5-6)
else  #if repeated anual cycle
  lndcvr_ref_year=$(echo $((10#$lndcvrmod)) | cut -c1-4)
  thismm=7
  prevmm=7
fi

sameyear=0
if [ ${modelyear} == ${lndcvr_ref_year} ] ; then
  sameyear=1
fi
  
monthdates=(121600000000 011600000000 021412000000 031600000000 041512000000 051600000000 061512000000 071600000000 081600000000 091512000000 101600000000 111512000000 121600000000 011600000000)

rm -f lndcvr_tmp.fst lndcvr_file dir_frac

lndcvr_infile=$(echo ${CANAM_GEM_LNDCVR_DIR}/*_${lndcvr_ref_year}.fst | xargs -n 1 basename)
ln -sf ${CANAM_GEM_LNDCVR_DIR}/${lndcvr_infile} lndcvr_tmp.fst

if [ ${run_start_year} == ${modelyear} ] ; then
  if [ ${prevmm} == 12 ] ; then
    prev_year=$(( lndcvr_ref_year - 1 ))
    timestamp0=${prev_year}${monthdates[0]}
  else
    prevmm=$((10#$prevmm))
    timestamp0=${lndcvr_ref_year}${monthdates[$prevmm]}  
  fi
  date_string=$(printf "%04d%02d%02d000000" ${modelyear} $job_start_month $job_start_day)
  incmcdate=$(r.date ${timestamp0})
  oucmcdate=$(r.date ${date_string})
       cat << EOF > ./dir_frac
   desire(-1,-1,-1,${incmcdate},-1,-1,-1)
   zap(-1,"FCNP",-1,${oucmcdate},-1,-1,-1)
   stdcopi(-1)
EOF
fi

# Extract mid-month data for the rest of the year 
if [ $((10#$lndcvrmod)) == 12345 ] ; then
  if [ $sameyear == 1 ] ; then
     cat << EOF2 >> ./dir_frac
 desire(-1,"FRAC",-1,-1,-1,-1,-1)
 stdcopi(-1)
EOF2
  else
    for mm in {1..12} ; do
       incmcdate=$(r.date ${lndcvr_ref_year}${monthdates[$mm]})
       oucmcdate=$(r.date ${modelyear}${monthdates[$mm]})
       cat << EOF2 >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
EOF2
    done
    # Add data for the first month in the following year
    next_year=$(( lndcvr_ref_year + 1 ))
    incmcdate=$(r.date ${next_year}${monthdates[13]})
    next_year=$(( modelyear + 1 ))
    oucmcdate=$(r.date ${next_year}${monthdates[13]})
    cat << EOF3 >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOF3
  fi
fi

if [ -e ./dir_frac ]; then
  editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i ./dir_frac
  editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i  << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF
fi

#--------------------
rm -f $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
mv lndcvr_file.fst $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
