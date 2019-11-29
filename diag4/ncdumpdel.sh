#!/bin/bash
# Dump and/or delete 'cmorized' netcdf data
WRK_DIR=`pwd`

#=====================
# Define bail function
#=====================
  # bail is a simple error exit routine
  bail_prefix="NETCDF CONV"
  bail(){
    echo `date`" $this_host $runid --- ${bail_prefix}: $*"
    exit 1
  }

#=============
# Archive Data
#=============
if (( with_dump_nc == 1 )) ; then
    # Archive directory name
    now=`date -u +%Y%j%H%M`
    this_archive=${ncdf_uxxx}_${runid}_${run_start_year}${run_start_month}_${run_stop_year}${run_stop_month}_${now}

    # Copy all netcdf files into a directory which we can dump
    mkdir output
    cd $RUNPATH/nc_output
    # files with dates
    find . -name "*${run_start_year}*-${run_stop_year}*" -exec cp -p --parents \{\} $WRK_DIR/output \;
    # fixed files without dates
    find . -name "*_fx_*" -exec cp -p --parents \{\} $WRK_DIR/output \;
    find . -name "*_Ofx_*" -exec cp -p --parents \{\} $WRK_DIR/output \;

    cd $WRK_DIR

    # dump using hpcarchive
    if [ "$shortermdir_ncdf" = "on" ] ; then
      hpcarchive_project=crd_short_term
    else
      hpcarchive_project=crd_cccma
    fi

    if [ "$hpcarchive_checksum" = "on" ] ; then
      hcparchive_checksum_arg="-k"
    else
      hcparchive_checksum_arg=""
    fi

    # build file list
    files2arch="output"

    hpcarchive ${hcparchive_checksum_arg} -v -g -p ${hpcarchive_project} -a ${files2arch} -c ${this_archive}
fi

#==========================================
# Delete data, potentially keeping a subset
#==========================================
