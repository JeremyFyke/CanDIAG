#!/bin/bash

export DATAPATH_DB=${DATAPATH_DB}:/space/hall6/sitestore/eccc/crd/ccrn/forcing/databases/datapath.db

set -x

modelyear=$(echo ${SEQ_SHORT_DATE} | cut -c1-4)
if [ $((10#$lndcvrmod)) == 12345 ] ; then
  lndcvr_ref_year=${modelyear}
else
  lndcvr_ref_year=$(echo $((10#$lndcvrmod)) | cut -c1-4)
fi
startdate=$(${TASK_BIN}/r.date ${lndcvr_ref_year}0101 -${lndcvr_ref_year}01H)
lndcvr_cccma=uva_cmip6_luh_v2h_land_cover_1850_2100_linear_128_64_hist_ssp2-4.5_feb_2019
${TASK_BIN}/access in_lndcvr ${lndcvr_cccma}_${lndcvr_ref_year}

rm -f lndcvr_tmp.fst lndcvr_file

${TASK_BIN}/r.diag repack in_lndcvr in_lndcvr2 -npg=-32
${TASK_BIN}/r.diag convert -date $startdate -stamp NON -typvar A -levtyp 3 -time OUI -delt 3600 -etiket CanAM5 -ccrn in_lndcvr2 -rpn lndcvr_tmp.fst
rm -f in_lndcvr
read -a datevs <<< $(${TASK_BIN}/r.fstliste -izfst lndcvr_tmp.fst -nomvar "FRAC" -unique -col 11)
rm -f ./dir_frac

if [ $((10#$lndcvrmod)) == 12345 ] ; then
# Add data for the last month in the previous year and the first month in the reference year
  prev_year=$(( lndcvr_ref_year - 1 ))
  firstyymm=$(echo ${datevs[0]} | cut -c 1-6)
  if [[ "${firstyymm}" == "${prev_year}12" ]] ; then
     incmcdate=$(${TASK_BIN}/r.date ${datevs[0]})
     oucmcdate=$(${TASK_BIN}/r.date ${modelyear}0101000000)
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
     incmcdate=$(${TASK_BIN}/r.date ${indatev})
     oucmcdate=$(${TASK_BIN}/r.date ${outdatev})
     cat << EOF2 >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
EOF2
  done
  # Add data for the first month in the following year
  next_year=$(( lndcvr_ref_year + 1 ))
  lastdatetime=$(${TASK_BIN}/r.date ${startdate} +${next_year}01H)
  incmcdate=$(${TASK_BIN}/r.date ${lastdatetime})
  oucmcdate=$(${TASK_BIN}/r.date ${next_year}0101000000)
  cat << EOF3 >> ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOF3

else
# This is for repeated annual cycle run, there extract only the 7th month data from the reference year
  mm=7
  thishr=$(printf "%02d" $(( mm - 1 )))
  thismm=$(printf "%02d" ${mm})
  indatev=${lndcvr_ref_year}0101${thishr}0000
  outdatev=${modelyear}0101000000
  incmcdate=$(${TASK_BIN}/r.date ${indatev})
  oucmcdate=$(${TASK_BIN}/r.date ${outdatev})
  cat << EOF2 > ./dir_frac
 desire(-1,-1,-1,${incmcdate},-1,-1,-1)
 zap(-1,"FCNP",-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOF2
fi

if [ -e ./dir_frac ]; then
  ${TASK_BIN}/editfst -s lndcvr_tmp.fst -d lndcvr_file.fst -i ./dir_frac
fi
