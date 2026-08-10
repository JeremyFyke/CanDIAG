#!/bin/bash
# Clean up script to get rid of necessary files from the post processing machines
#
#   This script relies on multiple functions in CanESM_shell_functions.sh, and a few other
#       tools within CCCma_tools (i.e. make_file_name_list/data_file_list)

#~~~~~~~~~~~~~~~
# tiled files
#~~~~~~~~~~~~~~~
if (( with_del_tiled_hist == 1 )); then
    # We need to check for existence of lists and concat if necessary
    if is_defined $mdeleteTILEDHIST_suffix_list; then 
        :
    elif is_defined $mdeleteTILEDHIST_suffix_list_common || is_defined $mdeleteTILEDHIST_suffix_list_agcm || is_defined $mdeleteTILEDHIST_suffix_list_ocean; then
        #concatenate lists from agcm, common, and ocean
        export mdeleteTILEDHIST_suffix_list="${mdeleteTILEDHIST_suffix_list_common} ${mdeleteTILEDHIST_suffix_list_agcm} ${mdeleteTILEDHIST_suffix_list_ocean}"
    else
        bail "mdeleteTILEDHIST_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    lsuffix_list=$(echo "$mdeleteTILEDHIST_suffix_list" | tr '[:upper:]' '[:lower:]')

    export suffix_list=${lsuffix_list}
    export prefix_list=${uxxx}
    export runid
    make_file_list_args="--nomulti_list"
    if [[ $mdeleteTILEDHIST_leave_last_mon == "on" ]]; then
        # add a month offset so the last files are left
        make_file_list_args="${make_file_list_args} --mon_offset=-1"
    fi
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    tmp_file_list=tmp_tiled_hist_file_list

    # -- create list and add filenames to a variable
    make_file_name_list $make_file_list_args --start=$start_arg --stop=$stop_arg $tmp_file_list ||
            bail "Failed to make $tmp_file_list"
    filelist=$(get_file_entries $tmp_file_list)

    # delete files
    delete_database_files $filelist

fi

#~~~~~~~~~~~~~~~
# history files
#~~~~~~~~~~~~~~~
if (( with_delhist == 1 )); then
    # We need to check for existence of lists and concat if necessary
    if is_defined $mdeleteHIST_suffix_list; then 
        :
    elif is_defined $mdeleteHIST_suffix_list_common || is_defined $mdeleteHIST_suffix_list_agcm || is_defined $mdeleteHIST_suffix_list_ocean; then
        #concatenate lists from agcm, common, and ocean
        export mdeleteHIST_suffix_list="${mdeleteHIST_suffix_list_common} ${mdeleteHIST_suffix_list_agcm} ${mdeleteHIST_suffix_list_ocean}"
    else
        bail "mdeleteHIST_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    # build list of files to delete

    # -- determine inputs to make_file_name_list
    export suffix_list=${mdeleteHIST_suffix_list}
    export prefix_list=${uxxx}
    export runid
    make_file_list_args="--nomulti_list"
    if [[ $mdeleteHIST_leave_last_mon == "on" ]]; then
        # add a month offset so the last files are left
        make_file_list_args="${make_file_list_args} --mon_offset=-1"
    fi
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    tmp_file_list=tmp_hist_file_list

    # -- create list and add filenames to a variable
    make_file_name_list $make_file_list_args --start=$start_arg --stop=$stop_arg $tmp_file_list ||
            bail "Failed to make $tmp_file_list!"
    filelist=$(get_file_entries $tmp_file_list)

    # delete files
    delete_database_files $filelist
fi

#~~~~~~~~~~~~~~~
# restart files
#~~~~~~~~~~~~~~~
if (( with_delrs == 1 )); then
    # We need to check for existence of lists and concat if necessary
    if is_defined $mdeleteRS_suffix_list; then 
        :
    elif is_defined $mdeleteRS_suffix_list_common || is_defined $mdeleteRS_suffix_list_agcm || is_defined $mdeleteRS_suffix_list_ocean; then
        #concatenate lists from agcm, common, and ocean
        export mdeleteRS_suffix_list="${mdeleteRS_suffix_list_common} ${mdeleteRS_suffix_list_agcm} ${mdeleteRS_suffix_list_ocean}"
    else
        bail "mdeleteRS_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    # build list of files to delete
    export suffix_list=${mdeleteRS_suffix_list}
    export prefix_list=${uxxx}
    export runid
    make_file_list_args="--nomulti_list"
    if [[ $mdeleteRS_leave_last_mon == "on" ]]; then
        # add a month offset so the last files are left
        make_file_list_args="${make_file_list_args} --mon_offset=-1"
    fi
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    tmp_file_list=tmp_rs_file_list

    # -- create list and add filenames to a variable
    make_file_name_list $make_file_list_args --start=$start_arg --stop=$stop_arg $tmp_file_list ||
            bail "Failed to make $tmp_file_list!"
    filelist=$(get_file_entries $tmp_file_list)

    # delete files
    delete_database_files $filelist
fi

#~~~~~~~~~~~~~~~~~~
# diagnostic files
#~~~~~~~~~~~~~~~~~~
if (( with_deldiag == 1 )); then
    # We need to check for existence of lists and concat if necessary
    if is_defined $mdeleteDIAG_suffix_list; then 
        :
    elif is_defined $mdeleteDIAG_suffix_list_common || is_defined $mdeleteDIAG_suffix_list_agcm || is_defined $mdeleteDIAG_suffix_list_ocean; then
        #concatenate lists from agcm, common, and ocean
        export mdeleteDIAG_suffix_list="${mdeleteDIAG_suffix_list_common} ${mdeleteDIAG_suffix_list_agcm} ${mdeleteDIAG_suffix_list_ocean}"
    else
        bail "mdeleteDIAG_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    # build list of files to delete
    export suffix_list=${mdeleteDIAG_suffix_list}
    export prefix_list=${mdeleteDIAG_prefix_list}
    export runid
    make_file_list_args="--nomulti_list"
    if [[ $mdeleteDIAG_leave_last_mon == "on" ]]; then
        # add a month offset so the last files are left
        make_file_list_args="${make_file_list_args} --mon_offset=-1"
    fi
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    tmp_file_list=tmp_rs_file_list

    # -- create list and add filenames to a variable
    make_file_name_list $make_file_list_args --start=$start_arg --stop=$stop_arg $tmp_file_list ||
            bail "Failed to make $tmp_file_list!"
    filelist=$(get_file_entries $tmp_file_list)

    # delete files
    delete_database_files $filelist
fi

#~~~~~~~~~~~~~~~~~~~
# time series files
#~~~~~~~~~~~~~~~~~~~
if (( with_del_tser == 1 )); then
    # build list of files to delete
    prefix=${tser_uxxx:-sc}
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    data_file_lists $runid $RUNPATH --start=$start_arg --stop=$stop_arg ||
            bail "Failed to make data file lists!"

    # delete the time series of the current year
    [[ -s ${prefix}_time_series_files ]] && fdb mdelete -f ${prefix}_time_series_files

    # delete the rtd from previous year (current year needed for concatenation
    if [ "$keep_old_rtdiag" != "on" ]; then
        rm -f ${prefix}_rtd_files
        data_path="${RUNID_ROOT}/data/$((job_stop_year - 1))"
        #export RUNPATH="${RUNID_ROOT}/data/$((job_stop_year - 1))" # temporary, just to remove the previous RTDs
        start_arg=$(printf "%04d:%02d" "$((job_start_year - 1))" "$job_start_month")
        stop_arg=$(printf "%04d:%02d" "$((job_stop_year - 1))"  "$job_stop_month")
        if [[ -d "$data_path" ]];then
          data_file_lists $runid "$data_path" --start=$start_arg --stop=$stop_arg ||
              bail "Failed to make data file lists!"
          [[ -s ${prefix}_rtd_files ]] && fdb mdelete -f ${prefix}_rtd_files || echo rtds not found
          # runlog json file
          run_start_date_YYYYMMDD=$(printf "%04d%02d%02d" $run_start_year $run_start_month $run_start_day )
          job_stop_date_YYYYMMDD=$(printf "%04d%02d%02d"  "$((job_stop_year - 1))"  $job_stop_month  $job_stop_day )
          access runlog.json runlog_${runid}_${run_start_date_YYYYMMDD}-${job_stop_date_YYYYMMDD}.json && \
              delete runlog.json || echo runlog.json not found
        fi

        #export RUNPATH="${RUNID_ROOT}/data/$job_stop_year" # back to normal
    fi

fi

#~~~~~~~~~~~~~~
# netcdf files
#~~~~~~~~~~~~~~
if (( with_del_nc == 1 )); then
    # get list of files we want to delete
    netcdf_dir="${RUNID_ROOT}/data/nc_output"
    start_arg=$(printf "%04d-%02d-%02d" $job_start_year $job_start_month $job_start_day)
    stop_arg=$(printf "%04d-%02d-%02d" $job_stop_year $job_stop_month $job_stop_day)
    filelist=$( get_list_of_cmorized_netcdf_files -c -f data_directory=${netcdf_dir} chunk_start_date=${start_arg} chunk_stop_date=${stop_arg} )

    # remove entries from list if user wants to keep some files on disk
    if is_defined $keep_vartab_pairs; then
        # create regex pattern to identify files to keep
        for vartab in $keep_vartab_pairs; do
            file_prefix=${vartab/:/_}
            PATTERN="${PATTERN} \S*${file_prefix}\S*" # '\S' is non-white space characters
        done
        PATTERN=$(echo $PATTERN | sed 's/^ *//') # remove leading whitespace
        PATTERN=${PATTERN//\* \\/\*\|\\}         # add 'OR' syntax instead of spaces

        # determine what files to keep and remove them from the file list
        files_to_keep=$( echo $filelist | grep -Po "$PATTERN" )
        for fl in $files_to_keep; do
            filelist=$(echo $filelist | sed "s#${fl}##" )
        done
    fi

    # delete files then clean empty directories
    rm -f $filelist
    find $netcdf_dir -type d -empty -delete
fi
