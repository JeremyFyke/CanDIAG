#!/bin/sh
#                  tmstats             sk - Feb 20/17
#   ---------------------------------- compute statistics on all fields
#                                      in tm file

#  ---------------------------------- access tm files

      splitfiles_tm="on"
      spltdir=${splitdir:-"$CANDIAG_TMPDIR/tmp_${flabel}_${username}_npaktm"}
      wrkdir=`pwd`
.     tmfiles.cdk

#  ---------------------------------- Do for each variables in splitdir
      cd $spltdir
      vars=`cat .VARTABLE | cut -c1-4`

#  ----------------------------------- compute and save standard statistics.

      rcm="on" # to avoid calculating zonal averages
      statsav $vars $wrkdir/old_dat $wrkdir/dummy "off" ; rcm="off" # set rcm back to off

#  ----------------------------------- save the first time step for some variables
#                                      (needed for budget calculations)
      echo "                   1         1" > ic.rcopy
      vars="CVEG CDEB CHUM"
      vars1=""
      rm -f ic.xsave
      for v in $vars ; do
	# select 1st record
        rcopy $v $v.1 input=ic.rcopy
	# accumulate variables and input cards for xsave
        vars1="$vars1 $v.1"
        echo "C*XSAVE       $v
" >> ic.xsave
      done
      # xsave into diagnostic file
      xsave $wrkdir/old_dat $vars1 $wrkdir/new_dat input=ic.xsave
      mv $wrkdir/new_dat $wrkdir/old_dat

#   ---------------------------------- save results
      cd $wrkdir
      save old_dat ${flabel}tp



