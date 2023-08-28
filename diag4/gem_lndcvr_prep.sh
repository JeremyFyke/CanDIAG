#!/bin/bash
set -x
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Prep GEM landcover input fields
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

# Check necessary arguments/environment
#---------------------------------------
is_defined $DATAPATH_DB     || { >&2 echo "DATAPATH_DB must be defined!"; exit 1; }
is_defined $job_start_year  || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $lndcvrmod       || { >&2 echo "lndcvrmod must be defined!"; exit 1; }
is_defined $lndcvr          || { >&2 echo "lndcvr must be defined!"; exit 1; }
is_defined $gem_input_dir   || { >&2 echo "gem_input_dir must be defined!"; exit 1; }
is_on_path access           || { >&2 echo "access must be on your PATH!"; exit 1; }
is_on_path r.diag           || { >&2 echo "r.diag must be on your PATH!"; exit 1; }
is_on_path r.date           || { >&2 echo "r.date must be on your PATH!"; exit 1; }
is_on_path r.fstliste       || { >&2 echo "r.fstliste must be on your PATH!"; exit 1; }
is_on_path editfst          || { >&2 echo "editfst must be on your PATH!"; exit 1; }

# Get the land cover file
#-------------------------
modelyear=$job_start_year
if [ $((10#$lndcvrmod)) == 12345 ] ; then
  lndcvr_ref_year=${modelyear}
else
  lndcvr_ref_year=$(echo $((10#$lndcvrmod)) | cut -c1-4)
fi
startdate=$(r.date ${lndcvr_ref_year}0101 -${lndcvr_ref_year}01H)
access in_lndcvr ${lndcvr}_${lndcvr_ref_year}

# convert to fst format
#-----------------------
rm -f lndcvr_tmp.fst lndcvr_file
r.diag repack in_lndcvr in_lndcvr2 -npg=-32
r.diag convert -date $startdate -stamp NON -typvar A -levtyp 3 -time OUI -delt 3600 -etiket CanAM5 -ccrn in_lndcvr2 -rpn lndcvr_tmp.fst
rm -f in_lndcvr

# create editfst directive
#-------------------------
read -a datevs <<< $(r.fstliste -izfst lndcvr_tmp.fst -nomvar "FRAC" -unique -col 11)
rm -f ./dir_frac
if [ $((10#$lndcvrmod)) == 12345 ] ; then
    # Add data for the last month in the previous year and the first month in the reference year
    prev_year=$(( lndcvr_ref_year - 1 ))
    firstyymm=$(echo ${datevs[0]} | cut -c 1-6)
    if [[ "${firstyymm}" == "${prev_year}12" ]] ; then
        incmcdate=$(r.date ${datevs[0]})
        oucmcdate=$(r.date ${modelyear}0101000000)
        cat << EOF > ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,"FCNP",-1,${oucmcdate},-1,-1,${prev_year})
 stdcopi(-1)
EOF
    fi

    # First 12Hrs in the ${lndcvr_ref_year}0101 valid date corresponds to the first 12 months in the year
    for mm in {1..12} ; do
        thishr=$(printf "%02d" $(( mm - 1 )))
        thismm=$(printf "%02d" ${mm})
        indatev=${lndcvr_ref_year}0101${thishr}0000
        outdatev=${modelyear}${thismm}01000000
        incmcdate=$(r.date ${indatev})
        oucmcdate=$(r.date ${outdatev})
        cat << EOFTWO >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
EOFTWO
    done

    # Add data for the first month in the following year
    next_year=$(( lndcvr_ref_year + 1 ))
    lastdatetime=$(r.date ${startdate} +${next_year}01H)
    incmcdate=$(r.date ${lastdatetime})
    oucmcdate=$(r.date ${next_year}0101000000)
    cat << EOFTHREE >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOFTHREE

else
    # This is for repeated annual cycle run, there extract only the 7th month data from the reference year
    mm=7
    thishr=$(printf "%02d" $(( mm - 1 )))
    thismm=$(printf "%02d" ${mm})
    indatev=${lndcvr_ref_year}0101${thishr}0000
    outdatev=${modelyear}0101000000
    incmcdate=$(r.date ${indatev})
    oucmcdate=$(r.date ${outdatev})
    cat << EOFTWO > ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,"FCNP",-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOFTWO
fi

# Make modifications!
#--------------------
editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i ./dir_frac
rm -f $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
mv lndcvr_file.fst $gem_input_dir/cfg_0000/MODEL_INPUT/lndcvr_file.fst
