#!/bin/bash

# Convert canesm timeseries data into 'cmorized' netcdf data
#
#   TODO: assess the parallelization across tables.. this implementation is a hack at best
#           - one thing to consider is having parallelization WITHIN pycmor itself, instead of
#               Clint's gobbly implementation below
#==================================================
# setup working directory, and setup conversion env
#==================================================
  CONV_DIR=$(pwd)
  eval ${ncconv_env_setup_command}
  export NCCONV_DIR=${CANESM_SRC_ROOT}/CCCma_tools/data_conv/ncconv
  export PATH=${NCCONV_DIR}/bin:${NCCONV_DIR}/pycmor:${PATH}

  # source additional pycmor settings (version strings/table lists)
  . ${NCCONV_DIR}/pycmor/pycmor.cfg
  output_dir=${nc_output_dir}
  if [ -z "${ncconv_drs_specs}" ]; then
    project_root=${ncconv_conv_project}
    ctab_depth=1
    var_depth=1
  else 
    project_root=${ncconv_drs_specs}
    ctab_depth=2
    var_depth=2
  fi
  tmp_nc_dir=output/${project_root}
  log_tar_file="${output_dir}/conv_logs/${chunk}.tar.gz"
  log_storage_dir=$(dirname $log_tar_file)

  # name of tmp directory where success lists are stored
  successes_tmp=successful_outputs_by_realm

  # get run tables
  assumed_experiment_table_dir="experiments_table"
  run_experiment_table_dir=$(dirname $ncconv_exptab)
  cp -r ${WRK_DIR}/config/netcdf_conv/projects projects
  cp -r ${run_experiment_table_dir} $assumed_experiment_table_dir
  experiments_table_file="${assumed_experiment_table_dir}/$(basename $ncconv_exptab)"

#=================
#   run pycmor
#=================
  # check if user provided a list of tables to convert
  if [[ -n $ncconv_tabs2conv ]]; then
    # use user defined list
    tabs2conv="$ncconv_tabs2conv"

  else
    # use default cmorlist from pycmor.cfg
    tabs2conv="$cmorlist"

  fi

  # build argument list
  if (( ncconv_prod_checks == 1 )) ; then
    pycmor_opts="--prod"
    # empty retracted_vars file, no retracted variables or now
    cp $NCCONV_DIR/tables/retracted_vars_template.json ${assumed_experiment_table_dir}/retracted_vars.json
  fi

  pycmor_opts="${pycmor_opts} -L -r $runid"
  pycmor_opts="${pycmor_opts} -p ${ncconv_conv_project} -k ${chunk}"
  if [[ "$ncconv_conv_project" == "CMIP7" ]]; then
    pycmor_opts="${pycmor_opts} -v cccma-table"
  else
    pycmor_opts="${pycmor_opts} -v ${version} -n ${newversion}"
  fi
  pycmor_opts="${pycmor_opts} --exptable ${experiments_table_file}"
  pycmor_opts="${pycmor_opts} --usertable ${ncconv_user_table}"
  if (( with_nc_compress>0 )) ; then
    pycmor_opts="${pycmor_opts} --deflatelevel ${with_nc_compress}"
    echo "Compressing CMORized Outputs"
  fi
  pycmor_opts="${pycmor_opts} --diagnostics ${ncconv_diagnostics_pipeline}"
  #below option is needed to patch mesh mask in runs with land processors eliminated (NEMO)
  pycmor_opts="${pycmor_opts} --nemo_cfg_file sc_${runid}_${job_start_YYYY}${job_start_MM}_${job_stop_YYYY}${job_stop_MM}_domain_cfg.nc"

  echo "Running pycmor with the following options: $tabs2conv $pycmor_opts"

  #######
  # Check files to make sure new cmor files generated
  #######

  ncout="${output_dir}"

  # if this is the first loop, the check can be skipped
  if [ $job_start_year -ne $run_start_year ] && [ -e "${ncout}/${project_root}" ]; then

    declare -A before
    variant_id_patt="r?i?p?f?"
    dir_project=$(find "${ncout}/${project_root}" -name ${variant_id_patt} -type d)
    ctabdirlist=$(find ${dir_project} -maxdepth $ctab_depth -mindepth $ctab_depth -type d)

    # Count files (non-recursive) before the rsync
    for ctabdir in $ctabdirlist; do
      # ctab=$(basename "$ctabdir")
      ctab="${ctabdir#$dir_project/}"  #remove everything up through variant id
      vardirlist=$(find $ctabdir -maxdepth $var_depth -mindepth $var_depth -type d)
      for vardir in $vardirlist; do
        # var=$(basename "$vardir")
        var="${vardir#$ctabdir/}" #remove everything up through ctabdir
        # Finds files which end in DDDD-DDDD.nc or DDDDDD-DDDDDD.nc, where D is a digit
        # This is done to only grab yearly files generated and avoid variables that are 
        #  not expected to generate yearly files
        before["$ctab $var"]=$(find $vardir -mindepth 3 -type f \
        -regextype posix-extended \
        -regex '.*[0-9]{4,}-[0-9]{4,}\.nc$' \
        -printf '.' | wc -c)
        # before["$ctab $var"]=$(find $vardir -mindepth 3 -type f  -regextype posix-extended -regex '.*([0-9]{4}-[0-9]{4}|[0-9]{6}-[0-9]{6})\.nc$' -printf '.' | wc -c)
        echo Before: $ctab $var -> ${before[$ctab $var]} files\n
      done
    done

  else
    first=true
  fi

  # check if we want to run the conversion in parallel groups
  if [[ "$tabs2conv" == *"|"* ]]; then
    # create an array for each group
    IFS='|' read -r -a table_groups <<< "$tabs2conv"

    # we need to run pycmor in temporary work spaces so the parallel processes
    #   don't interfere with each other. Here we define the basename for these dirs
    work_space_dirs="tmp_pycmor_work"

    # loop over each group, and launch pycmor
    for (( n=0; n < ${#table_groups[*]}; n++)); do
        # trim leading/trailing whitespace from table group list with 'xargs'
        table_group=$(echo ${table_groups[n]} | xargs)

        # prior to launching, create a workable subdirectory
        work_space=${CONV_DIR}/${work_space_dirs}_${n}
        
        # Split a table further into variables 
        # This table must be isolated on its own process like: 
        # "| table/var1 var2 .../ |"
        unset vars
        if [[ "$table_group" == *"/"* ]]; then
            vars=$(echo $table_group | cut -d'/' -f2)
            bad_stuff=$(echo $table_group | cut -d'/' -f3)
            table_group_tmp="${table_group}"
            table_group=$(echo $table_group | cut -d'/' -f1)
            work_space=${CONV_DIR}/${work_space_dirs}_part_${n}

            if [ -n "$bad_stuff" ] || [[ "${table_group}" == *" "* ]]; then
                bail_msg="Error in table_group: [ ${table_group_tmp} ]"
                bail_msg+="When specifying vars to convert using \"/\", each subdivided table must be given its own process. "
                bail $bail_msg
            fi
        fi

        mkdir $work_space

        (   cd $work_space;                  \
            cp -r ${CONV_DIR}/projects . ;   \
            cp -r ${CONV_DIR}/${assumed_experiment_table_dir} $assumed_experiment_table_dir ;   \
            pycmor.py $pycmor_opts -t "$table_group" -c "${vars}" >> conv.log${n} \
                                                   2> >(tee -a conv.log${n} >&2) ) & 
        pids+=($!) # collect the job id of the background process
    done

    # loop over the pids, wait for each to verify their success
    for pid in "${pids[@]}"; do 
        wait "$pid" || bail "Error in pycmor.py"
    done

    # link/move log files and output into parent directory
    #   - we use hard links for the directories to avoid copying a copious amount of files
    dirs2sync="pycmor_logs cmor_logs"
    for work_space_dir in $(ls -d ${work_space_dirs}*); do
        #first, check for output/ and copy it (hardlink)
        if [[ -d ${work_space_dir}/output/ ]]; then
            rsync -ax --link-dest=$(pwd)/${work_space_dir}/output/ $(pwd)/${work_space_dir}/output/ $(pwd)/output/
        fi

        #now we need to get the logs
        if [[ "$work_space_dir" == *"part"* ]]; then  #in the case that the table is split into parts, stream the files into a unified log
            pycmor_driver_log=$(basename ${work_space_dir}/pycmor-driver*.log)
            cat ${work_space_dir}/${pycmor_driver_log} >> $(pwd)/${pycmor_driver_log}
            mv ${work_space_dir}/conv.log* .
            for d in $dirs2sync; do
                logf_list=$(find ${work_space_dir}/$d/ -type f)
                for logf in $logf_list; do
                    logf_base=$(basename $logf)
                    path_logf=$(dirname $logf)
                    path_logf=${path_logf#*${work_space_dir}/} #remove the tmp workspace directory
                    mkdir -p ${path_logf}/
                    cat $logf >> $(pwd)/${path_logf}/${logf_base}
                done
            done
        else
            for d in $dirs2sync; do
                rsync -ax --link-dest=$(pwd)/${work_space_dir}/${d}/ $(pwd)/${work_space_dir}/${d}/ $(pwd)/${d}/
            done
            mv $work_space_dir/*.log* .
        fi
    done

    # take output in successes lists for each process and stream into unified successes list 
    for work_space_dir in $(ls -d ${work_space_dirs}*); do
      if [[ -d ${work_space_dir}/${successes_tmp} ]]; then
        mkdir -p ${successes_tmp}
        for f in $(ls ${work_space_dir}/${successes_tmp}); do
          cat ${work_space_dir}/${successes_tmp}/$f >> ${successes_tmp}/$f
        done
      fi
    done

  else
    # run all groups together

    if [[ "$tabs2conv" == *"/"* ]]; then
        bail_msg="Error in ncconv_tabs2conv:"
        bail_msg+="When specifying vars to convert using \"/\", each subdivided table must be given its own process. "
        bail $bail_msg
    fi

    pycmor.py $pycmor_opts -t "$tabs2conv" >> conv.log \
                                           2> >(tee -a conv.log >&2)
  fi

  # check how comprehensive the conversion was 
  log_parse -c >> comprehensive_conv.log 2>&1
#====================
#   handle output
#====================

  # make sure the storage location exists
  [[ -d $log_storage_dir ]] || mkdir -p $log_storage_dir

  # bundle up log files and store them
  dir_to_be_tarrd=$(basename $log_tar_file)
  dir_to_be_tarrd=${dir_to_be_tarrd%%.*}
  mkdir $dir_to_be_tarrd

  #-- Driver logs (one for each variable table)
  if compgen -G "pycmor-driver-log_*" > /dev/null; then
    #-- only store if any were produced
    mv pycmor-driver-log_* $dir_to_be_tarrd
  else
    echo "No pycmor driver logs produced"
  fi

  #-- other single log files/direcotires
  tmp_file_list="comprehensive_conv.log conv.log* cmor_logs pycmor_logs"
  for f in $tmp_file_list; do 
    if [[ -f $f ]] || [[ -d $f ]]; then
      mv $f $dir_to_be_tarrd
    else
      echo "No $f produced"
    fi
  done


  #-- clean old tar file
  [[ -f $log_tar_file ]] && rm -f $log_tar_file

  #-- create tar file
  tar -czvf $log_tar_file $dir_to_be_tarrd

  #-- store list of successful outputs, if it exists
  successes_store=${output_dir}/${successes_tmp}/${chunk}/
  if [[ -d "$successes_tmp" ]]; then
    mkdir -p ${successes_store}
    mv ${successes_tmp}/* ${successes_store} || echo "No successful file lists present in ${successes_tmp}"
  fi

  # store netcdf files if any were produced, bail if not
  if [[ -d "$tmp_nc_dir" ]] ; then
    # loop over rsync calls until the files are successfully transfered
    max_retries=10
    rsync_status=1
    count=0
    while [[ $rsync_status -ne 0 ]] ; do
        if (( count == max_retries )); then
            bail_msg="the ncconv job failed to transfer all output .nc files to $output_dir after $max_retries"
            bail_msg+=" retries of the rsync command! Why is it failing??"
            bail $bail_msg
        fi
        rsync -av $(dirname $tmp_nc_dir)/ $output_dir
        rsync_status=$?
        count=$((count+1))
        sleep 30
    done
  else
    bail_msg="pycmor failed to produce ANY output! An error occurred?"
    bail_msg="${bail_msg} See the chunk's ($chunk) conversion logs at ${log_storage_dir} for additional information."
    bail $bail_msg
  fi

  # use this variable to see if netcdf files have been created for these dates
  pycmor_pattern=$(printf "*%04d*.nc" $job_start_year)

  # final check using array 'before' to make sure every netcdf file was generated 
if [[ -z "$first" && "$ncconv_error_handling" == "True" ]]; then
    for ctabdir in $ctabdirlist; do
      # ctab=$(basename "$ctabdir")
      ctab="${ctabdir#$dir_project/}"  #remove everything up through variant id
      vardirlist=$(find $ctabdir -maxdepth $var_depth -mindepth $var_depth -type d)
      for vardir in $vardirlist; do
        var="${vardir#$ctabdir/}" #remove everything up through ctabdir
        # only checks locations which have yearly files
        if (( before["$ctab $var"] == 0 )); then
          continue 
        fi
        # finds files which end in $pycmor_chunk.nc or $pyscmor_year.nc, where $pycmor_chunk 
        # or $pyscmor_year are the dates of the year's data being created by pycmor
        after=$(find "$vardir" -mindepth 3 -type f \
            -name "$pycmor_pattern" \
            -printf '.' | wc -c)
        # when after = 0 that means the variable is not a yearly variable, so it is skipped
        if (( after == 0 )); then
          bail_msg="Pycmor did not create a file for $ctab $var"
          bail $bail_msg                  
        fi
      done
    done
  fi
  
