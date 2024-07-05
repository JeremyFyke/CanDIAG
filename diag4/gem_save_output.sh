#!/bin/bash
# TODO:
#   - think on how this _could_ work for runs that cross year boundaries
is_defined $gem_output_dir  || { >&2 echo "gem_output_dir must be defined!"; exit 1; }
is_defined $model           || { >&2 echo "model must be defined!"; exit 1; }
is_defined $model_rs        || { >&2 echo "model_rs must be defined!"; exit 1; }

# Tracers info file
#   Note: this file is constant throughout the simulation so we only need one
tracers_info_file=$(find ${gem_output_dir}/cfg_0000 -name "TRACERS_INFO" | head -n 1)
mv $tracers_info_file .
save TRACERS_INFO ${model_rs}tracers_info
release TRACERS_INFO

# Raw Gem Output
mkdir GEM_OUTPUT
mv ${gem_output_dir}/cfg_0000/laststep_* GEM_OUTPUT
save GEM_OUTPUT ${model}tiled_gem
release GEM_OUTPUT

