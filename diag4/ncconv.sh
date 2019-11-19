#!/bin/bash
# Convert canesm timeseries data into 'cmorized' netcdf data

#=====================
# Define bail function
#=====================
  # bail is a simple error exit routine
  bail_prefix="NETCDF CONV"
  bail(){
    echo `date`" $this_host $runid --- ${bail_prefix}: $*"
    exit 1
  }

#====================================================
# TEMPORARY: Only run ncconv for official CMIP runs
#====================================================
if (( CANESM_CMIP == 0 )) ; then
    bail "INLINE NETCDF CONV NOT YET SUPPORTED FOR NON-CMIP PROD RUNS - PLEASE SET with_netcdf_conv TO 0!"
fi
#==================================================
# setup working directory, and setup conversion env
#==================================================
  # activate pycmor environment
  source activate ${pycmor_env}

  # get NCCONV directory
  NCCONV_DIR=${CCRNSRC}/ncconv

  # If specified by the user, checkout a specific branch/commit of pycmor,
  # else leave it as the set commit
  [[ -n $ncconv_cmmt ]] && $(cd $NCCONV_DIR && git checkout $ncconv_cmmt)

  # setup directory
  ${NCCONV_DIR}/pycmor/config-pycmor 

  # source additional pycmor settings (version strings/table lists)
  . ${NCCONV_DIR}/pycmor/pycmor.cfg

  # navigate into working directory and setup additional path considerations
  cd netcdfconv
  . path_export.sh

#=========================================
# set entry in experiments table if needed
#=========================================
  BRANCH_EXISTS=0
  EXPTAB_DIR=$(dirname $ncconv_exptab)
  EXPTAB_FILENAME=$(basename $ncconv_exptab)

  # clone experiment table repo, if necessary
  [[ -d $EXPTAB_DIR ]] || git clone --branch master --single-branch $ncconv_exptab_repo $EXPTAB_DIR 
  cd $EXPTAB_DIR

  # check if a branch has already been made for this runid
  git show-ref --verify --quiet refs/heads/${runid} && BRANCH_EXISTS=1

  # if not, add branch with a new entry in the table
  if (( BRANCH_EXISTS == 0 )) ; then
    
    #---------------------------
    # check for proper meta data
    #---------------------------
    # set overrides
    [[ -n $override_activity_id ]]      && activity_id=$override_activity_id
    [[ -n $override_experiment_id ]]    && experiment_id=$override_experiment_id
    [[ -n $override_subexperiment_id ]] && subexperiment_id=$override_subexperiment_id

    #   check that all necessary fields are set
    [[ -z $variant_label ]]         && bail "MODEL VARIANT LABEL (rip number) MUST BE SET!"
    [[ -z $source_id ]]             && bail "SOURCE ID MUST BE SET!"
    [[ -z $activity_id ]]           && bail "ACTIVITY ID MUST BE SET!"
    [[ -z $experiment_id ]]         && bail "EXPERIMENT ID MUST BE SET!"
    [[ -z $parent_runid ]]          && bail "PARENT RUNID MUST BE SET!"
    [[ -z $parent_branch_time ]]    && bail "PARENT BRANCH TIME MUST BE SET!"

    # if subexperiment isn't set, set it to none
    [[ -z $subexperiment_id ]] && subexperiment_id="none"

    #----------------------------------
    # determine branch time information
    #----------------------------------
    # BTIP => branch time in parent
    # BTIC => branch time in child

    # branch_time_in_parent
    BTIP_yr=${parent_branch_time%_*}
    BTIP_mnth=${parent_branch_time#*_m}
    BTIP_mnth=${BTIP_mnth##+(0)} # remove leading zeros to allow for easy integer addition         
    BTIP_yr=${BTIP_yr##+(0)}
    if (( BTIP_mnth == 12 )) ; then
        # roll over to first day of next year
        tmp_yr=$((BTIP_yr+1))
        tmp_yr=$(printf '%04d' "$tmp_yr")       # pad to four digits
        branch_time_in_parent=${tmp_yr}:01:01:00
    else
        # roll over to next month
        tmp_yr=$(printf '%04d' "$BTIP_yr")      # pad to four digits
        tmp_mnth=$((BTIP_mnth+1))
        tmp_mnth=$(printf '%02d' "$tmp_mnth")   # pad to two digits
        branch_time_in_parent=${tmp_yr}:${tmp_mnth}:01:00
    fi

    # branch_time_in_child
    BTIC_yr=${run_start_time%:*}
    BTIC_yr=$(printf '%04d' "$BTIC_yr")         # pad to four digits
    # check if the user gave a month
    if [[ $run_start_time == *:* ]]; then
        BTIC_mnth=${run_start_time#*:}
        BTIC_mnth=$(printf '%02d' "$BTIC_mnth") # pad to two digits
    else
        # run mustve started from january
        BTIC_mnth=01
    fi
    branch_time_in_child=${BTIC_yr}:${BTIC_mnth}:01:00

    # build entry
    exptab_entry="| $runid | $activity_id | $source_id | $experiment_id | $subexperiment_id "
    exptab_entry=${exptab_entry}"| $variant_label | | $parent_runid | $branch_time_in_parent "
    exptab_entry=${exptab_entry}"| $branch_time_in_child | ${run_start_time/:/m}:${run_stop_time/:/m} | $USER | hall${HALLN} | | |"

    # create new branch
    git checkout -b $runid
      
    # insert entry into experiment table
    echo $exptab_entry >> $EXPTAB_FILENAME

    # add/commit
    git add $EXPTAB_FILENAME
    git commit -m "added experiment entry for $runid in $EXPTAB_FILENAME"
  fi

  cd -

#=================
#   run pycmor
#=================
  #-----------------------------------------------------------------------------------------------
  # NOTE: we need to add some consideration to determine when the 'production' flag should be used
  #-----------------------------------------------------------------------------------------------
  # check if user provided a list of tables to convert
  if [[ -n $ncconv_tabs2conv ]]; then
    # use user defined list
    tabs2conv="$ncconv_tabs2conv"
  else
    # use default cmorlist from pycmor.cfg
    tabs2conv="$cmorlist"
  fi
  
  # build argument list
  if (( CANESM_CMIP == 1 )) ; then
    pycmor_opts="--prod"
  fi
  pycmor_opts="${pycmor_opts} -L --exptable $ncconv_exptab -r $runid"
  pycmor_opts="${pycmor_opts} -d $NCCONV_DIR/tables/variable_tables -k ${year}01_${year}12" 
  pycmor_opts="${pycmor_opts} -v $version -n $newversion"

  # call pycmor
  # Note: the table list must be passed as a space delimited list, and thus must be within ""
  time pycmor.py $pycmor_opts -t "$tabs2conv" >> conv.log 2>&1

  # confirm that at least some netcdf files were produced
  if [[ ! -d "output" ]] ; then
    bail_msg="pycmor failed to produce ANY output! Are you sure the timeseries files are on disk?"
    bail_msg="${bail_msg} Set debug=on and check the logs produced in the conversion working directory"
    bail_msg=" for additional information"
    bail $bail_msg
  fi

#====================
#   handle output
#====================

  #---------------------------------
  # dump output to tape, if desired
  #---------------------------------
  if (( with_dump_nc == 1 )) ; then
    # bundle driver logs 
    mkdir pycmor_driver_logs
    mv pycmor-driver-log_* pycmor_driver_logs/

    # build file list
    files2arch="conv.log output cmor_logs pycmor_logs pycmor_driver_logs"

    # set archive project
    if [[ $shortermdir_tser == "on" ]] ; then
      hpcarchive_project=crd_short_term
    else
      hpcarchive_project=crd_cccma
    fi

    # archive
    datestamp=$(date -u +%Y%j%H%M)
    hpcarchive -g -p $hpcarchive_project -a $files2arch -c "nc_${runid}_${year}01_${year}12_${datestamp}"
  fi

  #------------------------------------------------------
  # store output (or subset) to users RUNPATH, if desired
  #------------------------------------------------------
  if (( keep_nc_on_disk == 1 )) ; then
    if [[ -n $keep_vartab_pairs ]] ; then 
      # only store user defined subset of data, so delete those that aren't desired
      
      # create regex pattern for matching all the given var/table pairs
      for vartab in $keep_vartab_pairs; do
        file_prefix=${vartab/:/_}
        PATTERN="${PATTERN} .*${file_prefix}.*"
      done
      # remove leading whitespace
      PATTERN=$(echo $PATTERN | sed 's/^ *//')

      # replace spaces between pattern list with 'or' syntax '\|'
      PATTERN=${PATTERN/\* \./\*\\|\.}

      # delete files that don't match the given pattern
      find output/ -type f -not -regex "$PATTERN" -delete

      # delete the resulting empty directories
      find output/ -type d -empty -delete
    fi

    rsync -avz output/ ${RUNPATH}/nc_output
  fi
