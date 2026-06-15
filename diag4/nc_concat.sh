#!/bin/bash
# Concatenate CMORized netcdf data (typically done at the end of a simulation)
#-----------------------------------------------------------------------------
set -e

# get the processor count from the job, or default to 40
ncpus=${nprocx:-40}

#====================================
# Get run years from experiment table
#====================================
# Determine index of Run start:stop year column
START_STOP_HEADING="NC start:stop year"

# -- Turn headings into bash array, loop through it, looking for $START_STOP_HEADING
IFS='|' read -ra HEADINGS <<< "$(head -n 1 $ncconv_exptab)"
for i in "${!HEADINGS[@]}"; do
    # trim leading and trailing white space 
    HEADING=$( echo ${HEADINGS[$i]} | awk '{$1=$1;print}')

    # store index and break from loop if found
    if [[ $HEADING == $START_STOP_HEADING ]]; then
        START_STOP_IND=$i
        break
    fi
done

# extract entry from experiment table and populate into array
# -- Pattern ensures to only match rows with the FULL runid in the first column
RUNID_ENTRY=$(cat $ncconv_exptab | grep "^\s*|\s*${runid}\b")
IFS='|' read -ra RUNID_ENTRY_ARRAY <<< "$RUNID_ENTRY"

# export start_time and stop_time into the environment to be used by
# ncat.var after removing leading/trailing whitespace with 'awk'
START_STOP_ENTRY=${RUNID_ENTRY_ARRAY[$START_STOP_IND]}
start_time=${START_STOP_ENTRY%%:*}
stop_time=${START_STOP_ENTRY##*:}
export start_time=$( echo $start_time | awk '{$1=$1;print}' )
export stop_time=$( echo $stop_time | awk '{$1=$1;print}' )

#========================================
# Determine list of tables to concatenate
#========================================
# get cimp6 directory structure down to variant number
ncout="$RUNPATH/nc_output"
cd $ncout
if [ -z "${ncconv_drs_specs}" ]; then
    project_root=${ncconv_conv_project}
else 
    project_root=${ncconv_drs_specs}
fi
variant_id_patt="r?i?p?f?"
#dir_project=${ncout}/$(find "${project_root}" -maxdepth 5 -mindepth 5 -type d)
dir_project=${ncout}/$(find "${project_root}" -name ${variant_id_patt} -type d)

# get cmor table list in the directory
cd $dir_project
# [[ $ctablist ]] || ctablist=$(ls )
if [ -z "$ctablist" ]; then
    if [[ "$ncconv_conv_project" == "CMIP6" || "$ncconv_conv_project" == "SNAPSI" ]]; then
        ctablist=$(ls )

        # remove some tables from the concatenation list
        #   - fixed and climatology tables are ignored for obvious reasons
        #   - subdaily frequencies are not functional at the moment
        do_not_concat_list="Ofx fx Oclim CFsubhr 6hrLev"
        for ctab in $do_not_concat_list ; do
            ctablist=$(echo ${ctablist} | sed "s/${ctab}//")
        done
    elif [[ "$ncconv_conv_project" == "CMIP7" ]]; then
        #in CMIP7 tables are organized by region/frequency/variable/brand/
        ctablist=$(find . -maxdepth 2 -mindepth 2 -type d | sed 's|^./||') 
    
        # do_not_concat_list="fx subhr 1hr 3hr 6hr"
        # for ctab in $do_not_concat_list ; do
        #     ctablist=$(echo ${ctablist} | sed "s/.*${ctab}//")
        # done
    fi
fi



#===================================================================================================
# Loop over all (desired) cmor tables, putting the concatenation for each variable in the background
#===================================================================================================
# limit the number of queued/running background processes to 2*ncpus
proc_limit=$((2 * ncpus))
n_procs=0
ncconv_dir=${CANESM_SRC_ROOT}/CCCma_tools/data_conv/ncconv
for ctab in $ctablist; do
    cd $dir_project/$ctab
    # get variable list in the directory
    if [[ "$ncconv_conv_project" == "CMIP6" || "$ncconv_conv_project" == "SNAPSI" ]]; then
        varslist=$(ls )
    elif [[ "$ncconv_conv_project" == "CMIP7" ]]; then
        varslist=$(find . -maxdepth 2 -mindepth 2 -type d | sed 's|^./||')
    fi

    # loop over all variables and do the concatenation
    for var in $varslist ; do
        (${ncconv_dir}/bin/ncat_${ncconv_conv_project}.var $runid $ctab $var $ncout ${project_root}) &

        # increment the process count, waiting if we've reached the limit
        n_procs=$((n_procs + 1))
        if (( n_procs == proc_limit )) ; then
          wait
          n_procs=0
        fi
    done
done

# Wait for all background processes to finish
wait
echo "Concatenation done!"
