#!/bin/bash
set -x
#~~~~~~~~~~~~~~~~~~~~~~~
# Prep GEM forcing files
#~~~~~~~~~~~~~~~~~~~~~~~

# Check necessary arguments/environment
#---------------------------------------
is_defined $CANAM_GEM_TRANSIENT_DIR || { >&2 echo "CANAM_GEM_TRANSIENT_DIR must be defined!"; exit 1; }
is_defined $job_start_year          || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $run_start_year          || { >&2 echo "run_start_year must be defined!"; exit 1; }
is_defined $config                  || { >&2 echo "config must be defined!"; exit 1; }
is_defined $bc_emis_fields          || { >&2 echo "bc_emis_fields must be defined!"; exit 1; }
is_defined $bc_emis_fields_en       || { >&2 echo "bc_emis_fields_en must be defined!"; exit 1; }
is_defined $oc_emis_fields          || { >&2 echo "oc_emis_fields must be defined!"; exit 1; }
is_defined $oc_emis_fields_en       || { >&2 echo "oc_emis_fields_en must be defined!"; exit 1; }
is_defined $su_emis_fields          || { >&2 echo "su_emis_fields must be defined!"; exit 1; }
is_defined $su_emis_fields_en       || { >&2 echo "su_emis_fields_en must be defined!"; exit 1; }
is_defined $oz_conc_fields          || { >&2 echo "oz_conc_fields must be defined!"; exit 1; }
is_defined $oz_conc_fields_en       || { >&2 echo "oz_conc_fields_en must be defined!"; exit 1; }
is_defined $vtau_fields             || { >&2 echo "vtau_fields must be defined!"; exit 1; }
is_defined $vtau_fields_en          || { >&2 echo "vtau_fields_en must be defined!"; exit 1; }
is_defined $em_aerosol_scn_mode     || { >&2 echo "em_aerosol_scn_mode must be defined!"; exit 1; }
is_defined $conc_ozone_scn_mode     || { >&2 echo "conc_ozone_scn_mode must be defined!"; exit 1; }
is_defined $vtau_scn_mode           || { >&2 echo "vtau_scn_mode must be defined!"; exit 1; }
is_defined $gem_input_dir           || { >&2 echo "gem_input_dir must be defined!"; exit 1; }
is_on_path r.date                   || { >&2 echo "r.date must be on your PATH!"; exit 1; }
is_on_path editfst                  || { >&2 echo "editfst must be on your PATH!"; exit 1; }
if (( agcm_init == 1 )); then
    is_defined $dyn_fields_dir  || { >&2 echo "agcm_init = 1! dyn_fields_dir must be defined and point to where the dynamics restart is!"; exit 1; }
fi
if [[ "${amip_bc_in_gem}" == "on" ]] ; then
    is_defined $amip_bc                     || { >&2 echo "amip_bc must be defined!"; exit 1; }
    is_defined $amip_bc_fields              || { >&2 echo "amip_bc_fields must be defined!"; exit 1; }
    is_defined $amip_bc_mode                || { >&2 echo "amip_bc_mode must be defined!"; exit 1 ;}
    is_defined $CANAM_GEM_AMIP_INPUT_DIR    || { >&2 echo "CANAM_GEM_AMIP_INPUT_DIR must be defined!"; exit 1; }
fi

run_forcing_dir=$gem_input_dir/cfg_0000/MODEL_INPUT
mkdir -p $run_forcing_dir

modelyear=$job_start_year
modelyear_prev=$(( modelyear - 1 ))
monthdates=(121600000000 011600000000 021412000000 031600000000 041512000000 051600000000 061512000000 071600000000 081600000000 091512000000 101600000000 111512000000 121600000000 011600000000)

for transients in su_emis bc_emis oc_emis oz_conc vtau ${amip_bc} ; do
   refmnt=0  # Initialize reference month to '0' for all transients' mode
   input_file=input_transient_tmp.fst
   if [ "${transients}" == "bc_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${bc_emis_fields}
      transient_fields_en=${bc_emis_fields_en}
   elif [ "${transients}" == "oc_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${oc_emis_fields}
      transient_fields_en=${oc_emis_fields_en}
   elif [ "${transients}" == "su_emis" ] ; then
      transients_mode=${em_aerosol_scn_mode}
      transient_fields=${su_emis_fields}
      transient_fields_en=${su_emis_fields_en}
   elif [ "${transients}" == "oz_conc" ] ; then
      transients_mode=${conc_ozone_scn_mode}
      transient_fields=${oz_conc_fields}
      transient_fields_en=${oz_conc_fields_en}
   elif [ "${transients}" == "vtau" ] ; then
      transients_mode=${vtau_scn_mode}
      transient_fields=${vtau_fields}
      transient_fields_en=${vtau_fields_en}
      # If VTAU scenario mode is +ve YYYYMM, the set the reference month
      if [ ${vtau_scn_mode} -ge 100000 ] ; then
         refmnt=$(echo $((10#${vtau_scn_mode})) | cut -c5-6)
         refmnt=$((10#${refmnt}))
      fi
   elif [ "${transients}" == "gt_sic_sicn" ] ; then
      transients_mode=${amip_bc_mode}
      transient_fields=${amip_bc_fields}
      transient_fields_en=""
      input_file=input_amipbc_tmp.fst
      monthdates=(120112000000 010112000000 020112000000 030112000000 040112000000 050112000000 060112000000 070112000000 080112000000 090112000000 100112000000 110112000000 120112000000 010112000000)
   fi

   transient_fields=$(echo ${transient_fields} | sed "s|[[:space:]]||g")
   transient_fields_en=$(echo ${transient_fields_en} | sed "s|[[:space:]]||g")

   transients_mode=${transients_mode#-}
   if [ ${transients_mode} -le 1000 ] ; then
      refyear=${modelyear}
      refyear_is_modelyear=1
   else
      refyear=$(echo $((10#${transients_mode})) | cut -c1-4)
      refyear_is_modelyear=0
   fi

   drefyear=$(printf "%04d" ${refyear})
   if [[ "${transients}" == "gt_sic_sicn" ]] ; then
      amipdata_file=${CANAM_GEM_AMIP_INPUT_DIR}/amipbc_${drefyear}.rpn
      if ! is_file $amipdata_file; then
         >&2 echo "$amipdata_file doesn't exist!"
         exit 1
      fi
      ln -sf ${amipdata_file} ${input_file}

      # Exit the for loop if we're running the RCM, 'cos the AMIP BC are hourly instead of monthly
      if [[ "${config}" == "RCM" ]] ; then
         break
      fi
   else
      transient_file=${CANAM_GEM_TRANSIENT_DIR}/transient_${drefyear}.rpn
      if ! is_file $transient_file; then
         >&2 echo "$transient_file doesn't exist!"
         exit 1
      fi
      ln -sf ${transient_file} ${input_file}
   fi

   modeldatetime=()
   refdatetime=()
   refyear_prev=$(( refyear - 1 ))
   drefyear_prev=$(printf "%04d" ${refyear_prev})
   dmodelyear=$(printf "%04d" ${modelyear})
   refdatetime0=$(echo ${drefyear_prev}${monthdates[0]})
   modeldatetime0=$(echo ${dmodelyear}"010100")
   refdatetime+=( ${refdatetime0} )
   modeldatetime+=( ${modeldatetime0} )
   if [ ${refmnt} == 0 ] ; then
      for mm in {1..12} ; do
         refdatetime+=( $(echo ${drefyear}${monthdates[$mm]}) )
         modeldatetime+=( $(echo ${dmodelyear}${monthdates[$mm]}) )
      done
      modelyear_next=$(( modelyear + 1 ))
      refyear_next=$(( refyear + 1 ))
      drefyear_next=$(printf "%04d" ${refyear_next})
      dmodelyear_next=$(printf "%04d" ${modelyear_next})
      refdatetime+=( $(echo ${drefyear_next}${monthdates[13]}) )
      modeldatetime+=( $(echo ${dmodelyear_next}${monthdates[13]}) )
   else
      refdatetime+=( $(echo ${drefyear}${monthdates[$refmnt]}) )
      modeldatetime+=( $(echo ${dmodelyear}"010100") )
   fi

   for dt in ${!refdatetime[@]} ; do
      incmcdate=$(r.date ${refdatetime[$dt]})
      rm -f dir_transients
      for fld in $(echo ${transient_fields} | xargs -n 5 -d , | tr ' ' ','); do
         select_fld=$(echo $fld | sed "s|,|','|g")
         echo " desire(-1,['$(echo $fld | sed "s|,|','|g")'],-1,${incmcdate},-1,-1,-1)" >>dir_transients
      done

      if [ ${refyear_is_modelyear} == 0 ] ; then
         oucmcdate=$(r.date ${modeldatetime[$dt]})
         cat << EOF >> ./dir_transients
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
 end
EOF
      fi

      editfst -s ${input_file} -d canam_gem_forcings.fst -i ./dir_transients

   done

   # Prepare initial emissions forcing fields
   if [ "${transients}" == "gt_sic_sicn" ] ; then
      continue
   fi

   if [ ${job_start_year} == ${run_start_year} ] && (( agcm_init == 1 )); then
      # doing a PHYSICS cold start - need to add more fields to the input "analysis file"
      incmcdate=$(r.date ${refdatetime0})
      oucmcdate=$(r.date ${modeldatetime0})
      rm -f dir_transients tmp_emis_anal
      for fld in $(echo ${transient_fields} | xargs -n 5 -d , | tr ' ' ','); do
         select_fld=$(echo $fld | sed "s|,|','|g")
         echo " desire(-1,['$(echo $fld | sed "s|,|','|g")'],-1,${incmcdate},-1,-1,-1)" >>dir_transients
      done
      cat << EOF >> ./dir_transients
 zap(-1,-1,-1,${oucmcdate},-1,-1,-1)
 stdcopi(-1)
EOF
      editfst -s ${input_file} -d tmp_emis_anal -i ./dir_transients
      IFS=', ' read -r -a infields <<< "${transient_fields}"
      IFS=', ' read -r -a infields_en <<< "${transient_fields_en}"
      rm -f dir_transients
      for ifl in ${!infields[@]} ; do
         fld=${infields[$ifl]}
         echo " desire(-1,['$fld'],-1,${oucmcdate},-1,-1,-1)" >>dir_transients
         echo " zap(-1,['${infields_en[$ifl]}'],-1,-1,-1,-1,-1)" >>dir_transients
         echo " stdcopi(-1)" >>dir_transients
      done

      editfst -s tmp_emis_anal -d analysis.fst -i ./dir_transients
   fi

done #transients_loop
rm -f ./dir_transients

#For RCM, simply add all the GT,SIC,SICN from the input file, assuming the right datetime stamps.
if [[ "${config}" == "RCM" ]] ; then
    editfst -s input_amipbc_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['GT','SIC','SICN'])
 end
EOF
fi

editfst -s input_transient_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF


# Finally merge the file containing the transients forcings with the AMIP forcing data (with  "${amip_bc_in_gem}" == "on" only)
if [[ "${amip_bc_in_gem}" == "on" ]] ; then
   editfst -s input_amipbc_tmp.fst -d canam_gem_forcings.fst -i << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF
fi

if [ -e tmp_emis_anal ] ; then
   # only triggered for physics cold starts
   editfst -s input_transient_tmp.fst -d analysis.fst -i << EOF
 desire(-1,['^^','>>','^>'])
 end
EOF

   editfst -s $dyn_fields_dir/dynfields.fst -d analysis.fst -i << EOF2
 desire(-1,['!!'])
 end
EOF2
fi


# Store the resulting file in the input directory
rm -f $run_forcing_dir/canam_gem_forcings.fst
mv canam_gem_forcings.fst $run_forcing_dir/canam_gem_forcings.fst
