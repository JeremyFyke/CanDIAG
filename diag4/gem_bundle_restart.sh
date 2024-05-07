#!/bin/bash
set -e

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Make sure we have the inputs we need
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
is_defined $tmp_workspace                || { >&2 echo "tmp_workspace must be defined!"; exit 1; }
is_defined $gem_output_dir               || { >&2 echo "gem_output_dir must be defined!"; exit 1; }
is_defined $chunk_start_year             || { >&2 echo "chunk_start_year must be defined!"; exit 1; }
is_defined $chunk_start_month            || { >&2 echo "chunk_start_month must be defined!"; exit 1; }
is_defined $chunk_start_day              || { >&2 echo "chunk_start_day must be defined!"; exit 1; }
is_defined $GEM_BUILD_DIR                || { >&2 echo "GEM_BUILD_DIR must be defined!"; exit 1; }
is_defined $gemphys_rstrt_inp_prefix     || { >&2 echo "gemphys_rstrt_inp_prefix must be defined!"; exit 1;}
is_defined $gemphys_rstrt_bundle         || { >&2 echo "gemphys_rstrt_bundle must be defined!"; exit 1;}
is_defined $gemdyn_rstrt_inp_prefix_list || { >&2 echo "gemdyn_rstrt_inp_prefix_list must be defined!"; exit 1; }
is_on_path editfst                       || { >&2 echo "editfst must be on your PATH!"; exit 1; }

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Set environment/configs for restart prep
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# TODO: these need to be set in our configuration files
gem_date_string=$( printf "%04d%02d%02d" $chunk_start_year $chunk_start_month $chunk_start_day )
gem_next_date_string=$( printf "%04d%02d%02d" $((chunk_start_year+1)) $chunk_start_month $chunk_start_day )

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Make sure we are in a clean space
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
rm -rf ${gemdyn_rstrt_bundle}
rm -rf ${gemphys_rstrt_bundle}

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Determine which output files contains restart data
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Note that depending on gem's output settings, individual data files may have
#   a letter attached to the end, referred to below as "output_step_id". This will
#   only be present if GEM is writing output files at monthly (n) or daily (d) intervals. When using
#   hours, there will be no letter.

# first determine the housing directory
output_directories=$(ls -d --color=never ${gem_output_dir}/cfg_0000/laststep_*)
final_laststep_suffix=$( for f in $output_directories; do echo ${f##*laststep_}; done | sort | tail -n 1 )
final_output_directory=${gem_output_dir}/cfg_0000/laststep_${final_laststep_suffix}

# next determine the suffix for the final files
output_files=$(find $final_output_directory -name "*${gem_date_string}*")
output_step_id=$( echo $output_files | awk '{print $NF}' | xargs basename | awk -F_ '{print $NF}' | sed "s/[0-9]*//" )
if [[ -z $output_step_id ]]; then
    final_output_suffix=$(for f in $output_files; do echo ${f##*_}; done | sort | uniq | tail -n 1)
else
    final_output_suffix=$(for f in $output_files; do echo ${f##*_} | sed "s/${output_step_id}//"; done | sort | uniq | tail -n 1)
    final_output_suffix=${final_output_suffix}${output_step_id}
fi

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Retile the Dynamics outputs and add into bundle
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# TODO: get some documentation on how the below editfst commands work..
echo "STARTING DYNAMICS BUNDLING!"
for file_type in $gemdyn_rstrt_inp_prefix_list; do
    file_prefix=${file_type}${gem_date_string}00
    file_list=$(find ${final_output_directory} \
                    -name "${file_prefix}-*${final_output_suffix}")
    num_files=$(echo $file_list | wc -w)
    echo "Retiling $num_files $file_type files and putting them into ${gemdyn_rstrt_bundle}!"

    editfst -s ${file_list} -d ${gemdyn_rstrt_bundle} -i <<EOF
exclure (-1,[">>","^^","^>","!!"])
EOF

    editfst -s ${file_list} -d ${gemdyn_rstrt_bundle} -e -i <<EOF
desire (-1,[">>","^^","^>","!!"])
EOF
done
chmod +w ${gemdyn_rstrt_bundle}
echo "DYNAMICS BUNDLING COMPLETE"

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# Gather all necessary physics outputs into bundle
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
# NOTE: we maintain the directory structure underneath ${base_dir} so
#   we can easily drop these directories into the same structure for
#   inputting into the next chunk
echo ""
echo "STARTING PHYSICS BUNDLING"
file_list=$(find ${tmp_workspace} -name "${gemphys_rstrt_inp_prefix}*${gem_next_date_string}*")
num_files=$(echo $file_list | wc -w)
base_dir=${tmp_workspace}/cfg_0000
echo "Storing ${num_files} ${gemphys_rstrt_inp_prefix} files in ${gemphys_rstrt_bundle}"
mkdir ${gemphys_rstrt_bundle}
for f in ${file_list}; do
    dest_file=${gemphys_rstrt_bundle}/${f##${base_dir}/}
    mkdir -p $(dirname ${dest_file})
    cp ${f} $dest_file
done
chmod -R +w ${gemphys_rstrt_bundle}
echo "PHYSICS BUNDLING COMPLETE"
