#!/bin/bash
# Clean up script to get rid of necessary files from the post processing machines
#
#   This script relies on multiple functions in CanESM_shell_functions.sh, and a few other
#       tools within CCCma_tools (i.e. make_file_name_list/data_file_list)
is_defined $runid                   || { >&2 echo "runid must be defined!"; exit 1; }
is_defined $RUNPATH                 || { >&2 echo "RUNPATH must be defined!"; exit 1; }
is_defined $RUNID_ROOT              || { >&2 echo "RUNID_ROOT must be defined!"; exit 1; }
is_defined $job_start_year          || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month         || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_stop_year           || { >&2 echo "job_stop_year must be defined!"; exit 1; }
is_defined $job_stop_month          || { >&2 echo "job_stop_month must be defined!"; exit 1; }
is_defined $with_delhistFE          || { >&2 echo "with_delhistFE must be defined!"; exit 1; }
is_defined $with_delrsFE            || { >&2 echo "with_delrsFE must be defined!"; exit 1; }
is_defined $with_deldiag            || { >&2 echo "with_deldiag must be defined!"; exit 1; }
is_defined $with_del_tser           || { >&2 echo "with_del_tser must be defined!"; exit 1; }
is_defined $with_del_nc             || { >&2 echo "with_del_nc must be defined!"; exit 1; }

# TEMPORARY REMOVAL OF THIS CHECK FOR GEM SUITE
#is_on_path make_file_name_list      || { >&2 echo "make_file_name_list must be on your PATH!"; exit 1; }
#is_on_path data_file_lists          || { >&2 echo "data_file_lists must be on your PATH!"; exit 1; }

#~~~~~~~~~~~~~~~
# history files
#~~~~~~~~~~~~~~~
if (( with_delhistFE == 1 )); then
    # We need to check for existence of lists and concat if necessary
    files2delete=""
    if is_defined $mdeleteHIST_suffix_list; then 
        :
    elif is_defined $mdeleteHIST_suffix_list_common || is_defined $mdeleteHIST_suffix_list_agcm || is_defined $mdeleteHIST_suffix_list_ocean || is_defined $mdeleteHIST_suffix_list_cpl; then
        #concatenate lists from agcm, common, and ocean
        export mdeleteHIST_suffix_list="${mdeleteHIST_suffix_list_common} ${mdeleteHIST_suffix_list_agcm} ${mdeleteHIST_suffix_list_ocean} ${mdeleteHIST_suffix_list_cpl}"

        # build list of files to delete
        for suffix_item in $mdeleteHIST_suffix_list ; do
            if [ "${suffix_item}" == "gs" ] || [ "${suffix_item}" == "nc" ] ; then continue ; fi # These are monthly (post-processed) cccma history files
            hist_delete_item=${model}${suffix_item}
            files2delete="$files2delete ${hist_delete_item}"
        done

        if is_defined $mdeleteHIST_suffix_list_agcm ; then
           # Special handling for regridded "gs" and "nc" history files
           start_date=$(echo $job_start_date | sed "s/-//g" | cut -c1-8)
           stop_date=$(echo $job_stop_date | sed "s/-//g" | cut -c1-8)
           for suffix_item in $mdeleteHIST_suffix_list_agcm ; do
               current_date=${start_date}
               if [ "${suffix_item}" == "gs" ] ; then
                  while (( current_date < stop_date )); do
                      current_year=$(echo $current_date | cut -c1-4)
                      current_month=$(echo $current_date | cut -c5-6)
                      gsdir=${uxxx}_${runid}_${current_year}_m${current_month}_gs
                      files2delete="$files2delete ${gsdir}"
                      current_date=$(date -d "$current_date +1 month" +"%Y%m%d")
                  done
               fi
               if [ "${suffix_item}" == "nc" ] ; then
                  while (( current_date < stop_date )); do
                      gsdir1=${uxxx}_${runid}_${current_date}_nc
                      gsdir2=pc_${runid}_${current_date}_nc
                      files2delete="$files2delete ${gsdir1} ${gsdir2}"
                      current_date=$(date -d "$current_date +1 month" +"%Y%m%d")
                  done
               fi
           done
        fi
        if is_defined $mdeleteHIST_suffix_list_ocean ; then
           # Special handling for ocean files
           for suffix_item in $mdeleteHIST_suffix_list_ocean ; do
               hist_delete_item=${model}${job_stop_YYYY}${job_stop_MM}${job_stop_DD}_${suffix_item}
               files2delete="$files2delete ${hist_delete_item}"
           done
        fi
    else
        bail "mdeleteHIST_suffix_list or model specific lists (common, agcm, ocean, cpl) not defined!"
    fi 

    # delete files
    delete_database_files $files2delete
fi

#~~~~~~~~~~~~~~~
# restart files
#~~~~~~~~~~~~~~~
if (( with_delrsFE == 1 )); then
    # We need to check for existence of lists and concat if necessary
    files2delete=""
    if is_defined $mdeleteRS_suffix_list; then 
        :
    elif is_defined $mdeleteRS_suffix_list_common || is_defined $mdeleteRS_suffix_list_agcm || is_defined $mdeleteRS_suffix_list_ocean || is_defined $mdeleteRS_suffix_list_cpl; then
        #concatenate lists from agcm, common, and ocean, and build list of files to delete
        export mdeleteRS_suffix_list="${mdeleteRS_suffix_list_common} ${mdeleteRS_suffix_list_agcm} ${mdeleteRS_suffix_list_ocean} ${mdeleteRS_suffix_list_cpl}"
        if is_defined $mdeleteRS_suffix_list_agcm ; then
           for suffix_item in $mdeleteRS_suffix_list_agcm ; do
               files2delete="$files2delete ${prefix}_${grid_label_atm,,}_${job_restart_YYYY}${job_restart_MM}${job_restart_DD}_${suffix_item}"
           done
        fi
        if is_defined $mdeleteRS_suffix_list_ocean ; then
           for suffix_item in $mdeleteRS_suffix_list_ocean ; do
               files2delete="$files2delete ${prefix}_${grid_label_ocn,,}_${job_restart_YYYY}${job_restart_MM}${job_restart_DD}_${suffix_item}"
           done
        fi
        if is_defined $mdeleteRS_suffix_list_cpl; then
           for suffix_item in $mdeleteRS_suffix_list_cpl ; do
               files2delete="$files2delete ${prefix}_${job_restart_YYYY}${job_restart_MM}${job_restart_DD}_${suffix_item}"
           done
        fi
    else
        bail "mdeleteRS_suffix_list or model specific lists (common, agcm, ocean, cpl) not defined!"
    fi 

    # delete files
    delete_database_files $files2delete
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
    prefix_list=""
    diag_delete_item=""
    for prefix_item in $mdeleteDIAG_prefix_list ; do
        if [ "${prefix_item}" == "canproc_diag" ] ; then
           # Add CanPROC diagnostics files/folders  if present
           start_date=$(echo $job_start_date | sed "s/-//g" | cut -c1-8)
           stop_date=$(echo $job_stop_date | sed "s/-//g" | cut -c1-8)
           diag_delete_item=${prefix_item}_${job_start_YYYY}${job_start_MM}_${job_stop_YYYY}${job_stop_MM}
        else
           prefix_list="${prefix_list} ${prefix_item}"
        fi
    done
    export prefix_list=${prefix_list}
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
    filelist="$filelist ${diag_delete_item}"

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
        start_arg=$(printf "%04d:%02d" "$((job_start_year - 1))" "$job_start_month")
        stop_arg=$(printf "%04d:%02d" "$((job_stop_year - 1))"  "$job_stop_month")
        if [[ -d "$data_path" ]];then
          data_file_lists $runid "$data_path" --start=$start_arg --stop=$stop_arg ||
              bail "Failed to make data file lists!"
          [[ -s ${prefix}_rtd_files ]] && fdb mdelete -f ${prefix}_rtd_files
          # runlog json file
          run_start_date_YYYYMMDD=$(printf "%04d%02d%02d" $run_start_year $run_start_month $run_start_day )
          job_stop_date_YYYYMMDD=$(printf "%04d%02d%02d"  "$((job_stop_year - 1))"  $job_stop_month  $job_stop_day )
          access runlog.json runlog_${runid}_${run_start_date_YYYYMMDD}-${job_stop_date_YYYYMMDD}.json && \
              delete runlog.json || echo runlog.json not found
        fi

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
