#!/bin/bash
# Driver script to archive files associated with a run
#   
#   The main workhorse of this script in 'archive-files', which is a tool in CCCma_tools.
#       It also relies on make_file_name_lists, data_file_lists, and other functions within 
#       CanESM_shell_functions.sh

# Check environment
is_defined $job_start_date                  || { >&2 echo "job_start_date must be defined!"; exit 1; }
is_defined $job_start_year                  || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month                 || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_start_day                   || { >&2 echo "job_start_day must be defined!"; exit 1; }
is_defined $job_stop_year                   || { >&2 echo "job_stop_year must be defined!"; exit 1; }
is_defined $job_stop_month                  || { >&2 echo "job_stop_month must be defined!"; exit 1; }
is_defined $job_stop_day                    || { >&2 echo "job_stop_day must be defined!"; exit 1; }
is_defined $with_dump_rs                    || { >&2 echo "with_dump_rs must be defined!"; exit 1; }
is_defined $with_dump_hist                  || { >&2 echo "with_dump_hist must be defined!"; exit 1; }
is_defined $with_dump_diag                  || { >&2 echo "with_dump_diag must be defined!"; exit 1; }
is_defined $with_dump_tser                  || { >&2 echo "with_dump_tser must be defined!"; exit 1; }
is_defined $with_dump_nc                    || { >&2 echo "with_dump_nc must be defined!"; exit 1; }
is_defined $with_dump_config                || { >&2 echo "with_dump_config must be defined!"; exit 1; }
is_defined $RUNPATH                         || { >&2 echo "RUNPATH must be defined!"; exit 1; }
is_defined $RUNID_ROOT                      || { >&2 echo "RUNID_ROOT must be defined!"; exit 1; }
is_defined $uxxx                            || { >&2 echo "uxxx must be defined!"; exit 1; }
is_on_path archive-files                    || { >&2 echo "archive-files must be on your PATH!"; exit 1; }
is_on_path hpcarchive                       || { >&2 echo "hpcarchive must be on your PATH!"; exit 1; }
is_on_path make_file_name_list              || { >&2 echo "make_file_name_list must be on your PATH!"; exit 1; }
is_on_path data_file_lists                  || { >&2 echo "data_file_lists must be on your PATH!"; exit 1; }

# Restart files
#   TODO: there is a notable amount of repeated code in here.. we can probably take a functional
#           approach to clean this up
if (( with_dump_rs == 1 )); then
    # NOTE: the restarts actually have the normal "model file" prefix, but they get archived
    #   with an restart specific prefix..
    if [[ $job_start_date == $run_start_date ]] && [[ ! -z "$canesm_dump_histRS0_suffix_list" ]] ; then
        is_defined $job_restart_year                || { >&2 echo "job_restart_year must be defined!"; exit 1; }
        is_defined $job_restart_month               || { >&2 echo "job_restart_month must be defined!"; exit 1; }
        #--------------------------
        # archive initial restarts 
        #--------------------------

        # We need to check for existence of lists and concat if necessary
        if is_defined $canesm_dump_histRS0_suffix_list; then 
            :
        elif is_defined $canesm_dump_histRS0_suffix_list_common || is_defined $canesm_dump_histRS0_suffix_list_agcm || is_defined $canesm_dump_histRS0_suffix_list_ocean || is_defined $canesm_dump_histRS0_suffix_list_cpl; then
            #concatenate lists from agcm, common, and ocean
            export canesm_dump_histRS0_suffix_list="${canesm_dump_histRS0_suffix_list_common} ${canesm_dump_histRS0_suffix_list_agcm} ${canesm_dump_histRS0_suffix_list_ocean} ${canesm_dump_histRS0_suffix_list_cpl} "
        else
            bail "canesm_dump_histRS0_suffix_list or model specific lists (common, agcm, ocean) not defined!"
        fi 

        #bandaid for histRS0 in Maestro case
        if is_defined $months_rs; then
            export canesm_dump_histRS0_suffix_list="${canesm_dump_histRS0_suffix_list//months_rs/${months_rs}}"
        fi
        if is_defined $months_ab; then
            export canesm_dump_histRS0_suffix_list="${canesm_dump_histRS0_suffix_list//months_ab/${months_ab}}"
        fi
        if is_defined $last_month_in_year; then
            export canesm_dump_histRS0_suffix_list="${canesm_dump_histRS0_suffix_list//last_month_in_year/${last_month_in_year}}"
        fi

        # produce list of files
        #   - first run legacy scrip make_file_name_list to produce key/value pair file 
        #       - here we set 'make_file_name_list' stop/stop be the same date as we only want files for this month
        export suffix_list=$canesm_dump_histRS0_suffix_list
        export prefix_list=${uxxx}
        export runid
        start_arg=$(printf "%04d:%02d" $job_restart_year $job_restart_month)
        stop_arg=$(printf "%04d:%02d" $job_restart_year $job_restart_month)
        filelist_name=tmp_arch_rs0_filelist
        make_file_name_list --start=$start_arg --stop=$stop_arg $filelist_name || bail "Failed to make $filelist_name!"

        #   - now extract file entries into shellvar
        files2archive=$(get_file_entries $filelist_name)

        # archive
        date_string=$(printf "%04d_m%02d" $job_restart_year $job_restart_month)
        time_stamp=$(date -u +%Y%j%H%M)
        archive_name=${canesm_dump_histRS0_prefix}_${runid}_${date_string}_${time_stamp}
        archive_project=$canesm_dump_rs_project

        archive-files -c -a $archive_name -p $archive_project $files2archive
    fi

    #------------------------------------------------------------------------
    # archive produced restarts (associated with the end of the model chunk)
    #------------------------------------------------------------------------

    # We need to check for existence of lists and concat if necessary
    if is_defined $canesm_dump_histRS_suffix_list; then 
        :
    elif is_defined $canesm_dump_histRS_suffix_list_common || is_defined $canesm_dump_histRS_suffix_list_agcm || is_defined $canesm_dump_histRS_suffix_list_ocean || is_defined $canesm_dump_histRS_suffix_list_cpl; then
        #concatenate lists from agcm, common, and ocean
        export canesm_dump_histRS_suffix_list="${canesm_dump_histRS_suffix_list_common} ${canesm_dump_histRS_suffix_list_agcm} ${canesm_dump_histRS_suffix_list_ocean} ${canesm_dump_histRS_suffix_list_cpl}"
    else
        bail "canesm_dump_histRS_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    #bandaid for histRS in Maestro case
    if is_defined $months_rs; then
        export canesm_dump_histRS_suffix_list="${canesm_dump_histRS_suffix_list//months_rs/${months_rs}}"
    fi
    if is_defined $months_ab; then
        export canesm_dump_histRS_suffix_list="${canesm_dump_histRS_suffix_list//months_ab/${months_ab}}"
    fi
    if is_defined $last_month_in_year; then
        export canesm_dump_histRS_suffix_list="${canesm_dump_histRS_suffix_list//last_month_in_year/${last_month_in_year}}"
    fi

    # produce list of files
    #   - first run legacy scrip make_file_name_list to produce key/value pair file 
    export suffix_list=$canesm_dump_histRS_suffix_list
    export prefix_list=${uxxx}
    export runid
    data_directory=${RUNPATH}
    filelist_name=tmp_arch_rs_filelist
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    make_file_name_list --start=$start_arg --stop=$stop_arg $filelist_name || bail "Failed to make $filelist_name!"

    #   - now extract file entries into shellvar
    files2archive=$(get_file_entries $filelist_name)

    # Get the rtds files into the restart bundles (in addition to the times series archive)
    #
    # TODO: for time efficiency reasons, the data_file_lists function is call here, but
    # this is FAR from the most optimal method. But I'll advice to keep it like this until
    # a full refactor of make_file_name_list and data_file_lists is done. 
    # Nicolas L. 2026-09-28
    #
    data_file_lists $runid ${RUNPATH} --start=${start_arg} --stop=${stop_arg}
    if ! is_zero_size sc_rtd_files; then
        files2archive="${files2archive} $(cat sc_rtd_files)"
    fi

    # archive
    date_string=$(printf "%04d_m%02d" $job_stop_year $job_stop_month)
    time_stamp=$(date -u +%Y%j%H%M)
    archive_name=${canesm_dump_histRS_prefix}_${runid}_${date_string}_${time_stamp}
    archive_project=$canesm_dump_rs_project

    archive-files -c -a $archive_name -p $archive_project $files2archive
fi

#~~~~~~~~~~~~~~~~
# History files
#~~~~~~~~~~~~~~~~
if (( with_dump_hist == 1 )); then
    # archive history files for every month of the chunk

    # We need to check for existence of lists and concat if necessary
    if is_defined $canesm_dump_hist_suffix_list; then 
        :
    elif is_defined $canesm_dump_hist_suffix_list_common || is_defined $canesm_dump_hist_suffix_list_agcm || is_defined $canesm_dump_hist_suffix_list_ocean || is_defined $canesm_dump_hist_suffix_list_cpl; then
        #concatenate lists from agcm, common, and ocean
        export canesm_dump_hist_suffix_list="${canesm_dump_hist_suffix_list_common} ${canesm_dump_hist_suffix_list_agcm} ${canesm_dump_hist_suffix_list_ocean} ${canesm_dump_hist_suffix_list_cpl}"
    else
        bail "canesm_dump_hist_suffix_list or model specific lists are not defined!"
    fi 

    #bandaid for hist in Maestro case
    if is_defined $months_gs; then 
        export canesm_dump_hist_suffix_list="${canesm_dump_hist_suffix_list//months_gs/${months_gs}}"
    fi
    if is_defined $months_rs; then
        export canesm_dump_hist_suffix_list="${canesm_dump_hist_suffix_list//months_rs/${months_rs}}"
    fi

    # set constant input variables
    export suffix_list=$canesm_dump_hist_suffix_list
    export prefix_list=${canesm_dump_hist_prefix}
    export runid
    archive_project=$canesm_dump_hist_project

    # interate through all the months
    tmp_year=$job_start_year
    tmp_month=$job_start_month
    while true ; do
        # check if we should run this iteration
        if (( tmp_year > job_stop_year )) || (( tmp_year == job_stop_year && tmp_month > job_stop_month )); then
            break
        fi

        # produce filelist
        #   - first run legacy scrip make_file_name_list to produce key/value pair file 
        #       - here we set 'make_file_name_list' stop/stop be the same date as we only want files for this month
        make_file_name_list_status=""
        filelist_name=tmp_arch_hist_${tmp_year}_${tmp_month}
        start_arg=$(printf "%04d:%02d" $tmp_year $tmp_month)
        stop_arg=$(printf "%04d:%02d" $tmp_year $tmp_month)
        make_file_name_list --start=$start_arg --stop=$stop_arg $filelist_name || make_file_name_list_status="failed"
        if [[ "$make_file_name_list_status" == "failed" ]] && is_file $filelist_name ; then
            # make_file_name_list failed for an unknown reason, bail
            bail "Unexpected error from make_file_name_list!"
        fi

        # archive files if any were found
        if is_file $filelist_name; then
            # extract file entries into a shell var
            files2archive=$(get_file_entries $filelist_name)

            # archive
            date_string=$(printf "%04d_m%02d" $tmp_year $tmp_month)
            time_stamp=$(date -u +%Y%j%H%M)
            archive_name=${canesm_dump_hist_prefix}_${runid}_${date_string}_${time_stamp}
            archive-files -c -a $archive_name -p $archive_project $files2archive  &
            pids+=($!) # collect the job id of the background process
        fi

        # break if config =='OMIP' because only annual historical files are produce then
        [[ $config == "OMIP" ]] && break

        # increment month
        if (( tmp_month == 12 )); then
            tmp_month=1
            tmp_year=$((tmp_year+1))
        else
            tmp_month=$((tmp_month+1))
        fi
    done
    
    # loop over the pids, wait for each to verify their success
    for pid in "${pids[@]}"; do 
        wait "$pid" || bail "Error in the history files archive"
    done

fi

#~~~~~~~~~~~~~~~~~~
# Diagnostic files
#~~~~~~~~~~~~~~~~~~
if (( with_dump_diag == 1 )); then
    file_prefix=${diag_uxxx:-dc}

    # We need to check for existence of lists and concat if necessary
    if is_defined $canesm_dump_diag_suffix_list; then 
        :
    elif is_defined $canesm_dump_diag_suffix_list_common || is_defined $canesm_dump_diag_suffix_list_agcm || is_defined $canesm_dump_diag_suffix_list_ocean; then
        #concatenate lists from agcm, common, and ocean
        export canesm_dump_diag_suffix_list="${canesm_dump_diag_suffix_list_common} ${canesm_dump_diag_suffix_list_agcm} ${canesm_dump_diag_suffix_list_ocean}"
    else
        bail "canesm_dump_diag_suffix_list or model specific lists (common, agcm, ocean) not defined!"
    fi 

    # produce list of files
    #   - first run legacy scrip make_file_name_list to produce key/value pair file 
    export suffix_list=$canesm_dump_diag_suffix_list
    export prefix_list=$file_prefix
    export runid
    filelist_name=tmp_arch_diag_filelist
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    make_file_name_list --start=$start_arg --stop=$stop_arg $filelist_name || bail "Failed to make $filelist_name!"

    #   - now extract file entries into a shell var
    files2archive=$(get_file_entries $filelist_name)

    # archive
    date_string=$(printf "%04d%02d_%04d%02d" $job_start_year $job_start_month $job_stop_year $job_stop_month)
    time_stamp=$(date -u +%Y%j%H%M)
    archive_name=${file_prefix}_${runid}_${date_string}_${time_stamp}
    archive_project=$canesm_dump_diag_project
    archive-files -c -a $archive_name -p $archive_project $files2archive
fi

#~~~~~~~~~~~~~~~~~~~~
# Time Series Files
#~~~~~~~~~~~~~~~~~~~~
if (( with_dump_tser == 1 )); then
    # produce intermediate filelists
    file_prefix=${tser_uxxx:-sc}
    
    #   - first run legacy script data_file_lists to produce lists of specific filetypes
    data_directory=${RUNPATH}
    start_arg=$(printf "%04d:%02d" $job_start_year $job_start_month)
    stop_arg=$(printf "%04d:%02d" $job_stop_year $job_stop_month)
    data_file_lists $runid $data_directory --start=${start_arg} --stop=${stop_arg}
    if is_zero_size ${file_prefix}_time_series_files; then
        bail "Failed to build timeseries file list!"
    fi

    #   - join rtd/time-series file lists together into a shell variable
    files2archive=$(cat ${file_prefix}_time_series_files)
    if ! is_zero_size ${file_prefix}_rtd_files; then
        files2archive="${files2archive} $(cat ${file_prefix}_rtd_files)"
    fi
    
    # runlog json file
     run_start_date_YYYYMMDD=$(printf "%04d%02d%02d" $run_start_year $run_start_month $run_start_day )
     job_stop_date_YYYYMMDD=$(printf "%04d%02d%02d"  $job_stop_year  $job_stop_month  $job_stop_day )
     access runlog_${runid}_${run_start_date_YYYYMMDD}-${job_stop_date_YYYYMMDD}.json runlog_${runid}_${run_start_date_YYYYMMDD}-${job_stop_date_YYYYMMDD}.json && \
       files2archive="${files2archive} runlog_${runid}_${run_start_date_YYYYMMDD}-${job_stop_date_YYYYMMDD}.json" || echo runlog.json not found
    
    # archive
    date_string=$(printf "%04d%02d_%04d%02d" $job_start_year $job_start_month $job_stop_year $job_stop_month)
    time_stamp=$(date -u +%Y%j%H%M)
    archive_name=${file_prefix}_${runid}_${date_string}_${time_stamp}
    archive_project=$canesm_dump_tser_project
    archive-files -c -a $archive_name -p $archive_project $files2archive
fi

#~~~~~~~~~~~~~~
# Netcdf Files
#~~~~~~~~~~~~~~
if (( with_dump_nc == 1 )); then
    file_prefix=${ncdf_uxxx:-nc}
    netcdf_dir="${RUNID_ROOT}/data/nc_output"

    # get list of netcdf files (function from CanESM_shell_functions.sh)
    start_arg=$(printf "%04d-%02d-%02d" $job_start_year $job_start_month $job_start_day)
    stop_arg=$(printf "%04d-%02d-%02d" $job_stop_year $job_stop_month $job_stop_day)
    files2archive=$( get_list_of_cmorized_netcdf_files -f -c data_directory=${netcdf_dir} chunk_start_date=${start_arg} chunk_stop_date=${stop_arg} )

    # archive
    date_string=$(printf "%04d%02d_%04d%02d" $job_start_year $job_start_month $job_stop_year $job_stop_month)
    time_stamp=$(date -u +%Y%j%H%M)
    archive_name=${file_prefix}_${runid}_${date_string}_${time_stamp}
    archive_project=$canesm_dump_nc_project

    # archive the files but maintain part of the file structure within the archive (achieved via '-s')
    archive-files -s ${netcdf_dir}/ -a $archive_name -p $archive_project $files2archive
fi

#~~~~~~~~~~~~~~
# Config Files
#~~~~~~~~~~~~~~
if (( with_dump_config == 1 )) ; then
    is_defined $canesm_dump_cfg_files || { >&2 echo "canesm_dump_cfg_files must be defined if 'with_dump_config' == 1"; exit 1; }

    # we do this at the beginning and end of a run segment
    if [[ "$job_start_date" == "$run_segment_start_date" ]] || [[ "$job_stop_date" == "$run_segment_stop_date" ]]; then

        file_prefix=cfg
        date_string=$(printf "%04d%02d_%04d%02d" $job_start_year $job_start_month $job_stop_year $job_stop_month)
        time_stamp=$(date -u +%Y%j%H%M)
        archive_name=${file_prefix}_${runid}_${date_string}_${time_stamp}
        archive_project=$canesm_dump_cfg_project
        archive-files -n -a $archive_name -p $archive_project $canesm_dump_cfg_files
    fi
fi
