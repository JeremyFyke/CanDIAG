#!/bin/bash
# Clean up script to get rid of necessary files on the back end machines
#
#   This script relies on multiple functions in CanESM_shell_functions.sh and a 
#       few other tooks within CCCma_tools (i.e. make_file_name_list)
#

if (( with_delhistBE == 1 )); then
    # TODO: change this switch name .. it is NOT just history files
    #           - currently, it is just a BUNCH of a different file types
    
    # -- determine inputs to make_file_name_list
    export suffix_list=${mdeleteBE_suffix_list}
    export prefix_list=${mdeleteBE_prefix_list:-${uxxx}}
    export runid
    make_file_list_args="--nomulti_list"
    if [[ $mdeleteBE_leave_last_mon == "on" ]]; then
        # add a month offset so the last files are left
        make_file_list_args="${make_file_list_args} --mon_offset=-1"
    fi
    date_args="--start=$(printf "%04d:%02d" $job_start_year $job_start_month)"
    date_args="${date_args} --stop=$(printf "%04d:%02d" $job_stop_year $job_stop_month)"
    tmp_file_list=tmp_be_file_clean_list

    # -- create list and add filenames to a variable
    make_file_name_list $make_file_list_args $date_args $tmp_file_list ||
            bail "Failed to make $tmp_file_list!"
    filelist=$(get_file_entries $tmp_file_list)

    # delete files
    delete_database_files $filelist
fi
