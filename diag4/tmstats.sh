#!/bin/sh
#                  tmstats             sk - Feb 20/17
#   ---------------------------------- compute statistics on all fields
#                                      in tm file

    ### canam_gem now has all history files saved in the gs directory
    if [[ $splitfiles == off ]]; then
      . ggfiles.cdk

      varinst="CVEG CDEB CHUM CLAI CVGL CVGS CVGR WFRA CURF BRFR C3CR C4CR \
               CRPF C3GR C4GR GRSF BDTF BETF NDTF NETF TREE VEGF C3PF C4PF \
               CLND CPRD NH4M NO3M NVEG NDEB NHUM NVLE NVRO NVST MALD VHTR \
               VGHV VGHT CVGA CVTR NPRD VGHG"
      GSVARS=`fmtselname $varinst`
      echo "C*SELECT  STEPS $t1 $t2 $t3 LEVS-9100 1000 NAME$GSVARS" | ccc select npakgg $varinst || true
     
      varaccu="CFNP CFNE CFRV CFGP CFNB CFFV CFFD CFLV CFLD CFLH CBRN CFRH \
               CFHT CFLF CFRD CFRG CFRM CFNL CFNS CFNR CH4H CH4N CW1D CW2D \
               FCOL CFPD NFBN NFDE NFFE NFGN NFGF NFGA NFNM NFOX NFUP NFVS \
               NF2O VMAX SMFC NFLH NFVO GTT"
      GSVARS=`fmtselname $varaccu`
      echo "C*SELECT  STEPS $t1 $t2 $t3 LEVS-9100 1000 NAME$GSVARS" | ccc select npakgg $varaccu || true
     
      ### check if file exists and has a size greater than zero
      for var in $varinst; do
        [[ -s $var ]] && instlist="$instlist $var"
      done
     
      for var in $varaccu; do
        [[ -s $var ]] && acculist="$acculist $var"
      done
     
      ###  compute and save standard statistics for all variables
      rm -f old_tp new_tp dummy
      rcm="on"  # to avoid calculating zonal averages
      statsav $acculist old_tp dummy "off"
      rcm="off" # set rcm back to off
     
      ### save the first time step for instantaneous variables (needed for budget calculations)
      echo "                   1         1" > ic.rcopy
      varstep1=""
      rm -f ic.xsave
      for var in $instlist; do
        ### select 1st record
        rcopy $var $var.1 input=ic.rcopy
        ### accumulate variables and input cards for xsave
        varstep1="$varstep1 $var.1"
        echo -e "C*XSAVE       $var\n"  >> ic.xsave
      done
     
      xsave old_tp $varstep1 new_tp input=ic.xsave
      save new_tp ${flabel}tp

    else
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
    fi



