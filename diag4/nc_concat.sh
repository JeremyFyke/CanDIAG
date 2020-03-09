#!/bin/bash
# Concatenate CMORized netcdf data (typically done at the end of a simulation)

#====================================
# Get run years from experiment table
#====================================


#========================================
# Determine list of tables to concatenate
#========================================
# get cimp6 directory structure down to variant number
ncout="$RUNPATH/nc_output"
cd $ncout
dircmip6=${ncout}/$(find CMIP6 -maxdepth 5 -mindepth 5 -type d)

# get cmor table list in the directory
cd $dircmip6
[[ $ctablist ]] || ctablist=$(ls )

# Do not concatenate fixed tables
# Sub-daily tables need to be tested for different time stamps
for ctab in Ofx fx CFsubhr 6hrLev ; do
  ctablist=$(echo ${ctablist} | sed "s/${ctab} / /")
done

# loop over all cmor tables, putting the concatenation for each one in the background
for ctab in $ctablist; do
  cd $dircmip6/$ctab
  # get variable list in the directory
  [[ $varslist ]] || varslist=$(ls )

  # loop over all variables and do the concatenation
  for var in $varslist ; do
    (${CCRNSRC}/ncconv/bin/ncat.var $runid $ctab $var $ncout)&
  done
  varslist=""
done

wait 
echo "Concatenation done!"
