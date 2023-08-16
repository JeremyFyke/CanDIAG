#!/bin/bash

set -x
bc_emis_fields='BAIP,BSHP,BSFP,BSTP,BFIP,BBIP'
oc_emis_fields='OAIP,OSHP,OSFP,OSTP,OFIP,OBIP'
su_emis_fields='SAIP,SSHL,SSFP,SSTP,SFIP,SBIP'
oz_conc_fields='OZ'
vtau_fields='SWS1,SWS2,SWS3,SWS4,SWE1,SWE2,SWE3,SWE4,
             SWG1,SWG2,SWG3,SWG4,
             LWS1,LWS2,LWS3,LWS4,LWS5,LWS6,LWS7,LWS8,LWS9,
             LWE1,LWE2,LWE3,LWE4,LWE5,LWE6,LWE7,LWE8,LWE9,
             EL55,EL11,PRES'
rm -f out_transients.fst

amip_bc=""
if [ "${CANESM_mode}" == "AMIP" ] ; then
  amip_bc="gt_sic_sicn"
  amip_bc_fields='GT SIC SICN'
fi

modelyear=$(echo ${SEQ_SHORT_DATE} | cut -c1-4)
modelyear_prev=$(( modelyear - 1 ))

monthdates=(121600000000 011600000000 021412000000 031600000000 041512000000 051600000000 061512000000 071600000000 081600000000 091512000000 101600000000 111512000000 121600000000 011600000000)

for transients in su_emis bc_emis oc_emis oz_conc vtau ${amip_bc} ; do
   refmnt=0  # Initialize reference month to '0' for all transients' mode
   input_file=input_transient_tmp.fst
   if [ "${transients}" == "bc_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${bc_emis_fields}
   elif [ "${transients}" == "oc_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${oc_emis_fields}
   elif [ "${transients}" == "su_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${su_emis_fields}
   elif [ "${transients}" == "oz_conc" ] ; then
      transients_mode=${conc_ozone_scn_mode}
      transient_fields=${oz_conc_fields}
   elif [ "${transients}" == "vtau" ] ; then
      transients_mode=${vtau_scn_mode}
      transient_fields=${vtau_fields}
      # If VTAU scenario mode is +ve YYYYMM, the set the reference month
      if [ ${vtau_scn_mode} -ge 100000 ] ; then
         refmnt=$(echo $((10#${vtau_scn_mode})) | cut -c5-6)
         refmnt=$((10#${refmnt}))
      fi
   elif [ "${transients}" == "gt_sic_sicn" ] ; then
      transients_mode=${amip_bc_mode}
      transient_fields=${amip_bc_fields}
   fi

   transients_mode=${transients_mode#-}
   if [ ${transients_mode} -le 1000 ] ; then
      refyear=${modelyear}
      refyear_is_modelyear=1
   else
      refyear=$(echo $((10#${transients_mode})) | cut -c1-4)
      refyear_is_modelyear=0
   fi

   transient_file=$(echo ${TASK_INPUT}/canam_gem_transient_dir/*${refyear}* | xargs -n 1 basename)
   ln -sf ${TASK_INPUT}/canam_gem_transient_dir/${transient_file} ${input_file}

   if [ "${transients}" == "gt_sic_sicn" ] ; then
      input_file=input_amipbc_tmp.fst
      amipdata_file=$(echo ${TASK_INPUT}/canam_gem_amip_input_dir/*${refyear}* | xargs -n 1 basename)
      ln -sf ${TASK_INPUT}/canam_gem_amip_input_dir/${amipdata_file} ${input_file}

      # Exit the for loop if we're running the RCM, 'cos the AMIP BC are hourly instead of monthly
      if [ "${CANAM_GEM_mode}" == "RCM" ] ; then
         break
      fi
   fi

#read -a datevs <<< $(${TASK_BIN}/r.fstliste -izfst input_transient_tmp.fst -nomvar "OZ" -unique -col 11)
#refdatetime=$(echo ${datevs[0]} | cut -c 5-)
   modeldatetime=()
   refdatetime=()

   refyear_prev=$(( refyear - 1 ))
   refdatetime+=( $(echo ${refyear_prev}${monthdates[0]}) )
   #modeldatetime+=( $(echo ${modelyear_prev}${monthdates[0]}) )
   modeldatetime+=( $(echo ${modelyear}"010100") )
   if [ ${refmnt} == 0 ] ; then
      for mm in {1..12} ; do
         refdatetime+=( $(echo ${refyear}${monthdates[$mm]}) )
         modeldatetime+=( $(echo ${modelyear}${monthdates[$mm]}) )
      done
      modelyear_next=$(( modelyear + 1 ))
      refyear_next=$(( refyear + 1 ))
      refdatetime+=( $(echo ${refyear_next}${monthdates[13]}) )
      modeldatetime+=( $(echo ${modelyear_next}${monthdates[13]}) )
   else
      refdatetime+=( $(echo ${refyear}${monthdates[$refmnt]}) )
      modeldatetime+=( $(echo ${modelyear}"010100") )
   fi

   for dt in ${!refdatetime[@]} ; do
      incmcdate=$(${TASK_BIN}/r.date ${refdatetime[$dt]})
      rm -f dir_transients
      for fld in $(echo ${transient_fields} | xargs -n 6 -d , | tr ' ' ','); do
         select_fld=$(echo $fld | sed "s|,|','|g")
         echo " desire(-1,['$(echo $fld | sed "s|,|','|g")'],-1,${incmcdate},-1,-1,-1)" >>dir_transients
      done

      if [ ${refyear_is_modelyear} == 0 ] ; then
         oucmcdate=$(${TASK_BIN}/r.date ${modeldatetime[$dt]})
         cat << EOF >> ./dir_transients
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOF
      fi

      ${TASK_BIN}/editfst -s ${input_file} -d canam_gem_forcings.fst -i ./dir_transients

   done

done #transients_loop

#For RCM, simply add all the GT,SIC,SICN from the input file, assuming the right datetime stamps.
if [ "${CANAM_GEM_mode}" == "RCM" ] ; then
    ${TASK_BIN}/editfst -s input_amipbc_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['GT','SIC','SICN'])
 end
EOF
fi

${TASK_BIN}/editfst -s input_transient_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF

rm -f ./dir_transients

# Finally merge the file containing the transients forcings with the AMIP forcing data
if [ "${CANESM_mode}" == "AMIP" ] ; then
   ${TASK_BIN}/editfst -s input_amipbc_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF
fi
