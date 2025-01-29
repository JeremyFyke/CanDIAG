#!/bin/sh
#                  xtrachem            KVS - Oct 13/09.
#   ---------------------------------- Generates extra information about
#                                      tracer sources/sinks
# -------------------------------------------------------------------------
#
.   ggfiles.cdk
#
#  Select sulphate-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      WDL6 WDD6 WDS6  DD6
SELECT     SLO3 SLHP SDO3 SDHP SSO3 SSHP DOX4" | ccc select npakgg WDL6 WDD6 WDS6 DD6 \
                  SLO3 SLHP SDO3 SDHP \
                  SSO3 SSHP DOX4
#
#  Select sulphur dioxide-related fields: misc
#
echo "SELECT          $r1 $r2 $r3         1    1      WDL4 WDD4 WDS4  DD4
SELECT     ESVC ESVE NOXD DOXD" | ccc select npakgg WDL4 WDD4 WDS4 DD4 \
                  ESVC ESVE NOXD DOXD
#
#  Select sulphur dioxide-related fields: prescribed emissions
#
both_lltrans_vars="EAIS ESHS ESTS EFIS"
new_lltrans_vars="EFFS EABS ESAS"
old_lltrans_vars="ESFS EBIS"
VARS1=$(fmtselname ${both_lltrans_vars})
VARS2=$(fmtselname ${new_lltrans_vars})
VARS3=$(fmtselname ${old_lltrans_vars})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${both_lltrans_vars}
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS2" | ccc select npakgg ${new_lltrans_vars} || true
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS3" | ccc select npakgg ${old_lltrans_vars} || true
#
#  Select black and organic carbon deposition fields
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLB WDDB WDSB  DDB
SELECT     WDLO WDDO WDSO  DDO" | ccc select npakgg WDLB WDDB WDSB DDB \
                  WDLO WDDO WDSO DDO
#
#  Select black carbon prescribed emissions
#
both_lltrans_vars="EAIB ESHB ESTB EFIB"
new_lltrans_vars="EFFB EABB ESAB"
old_lltrans_vars="ESFB EBIB"
VARS1=$(fmtselname ${both_lltrans_vars})
VARS2=$(fmtselname ${new_lltrans_vars})
VARS3=$(fmtselname ${old_lltrans_vars})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${both_lltrans_vars}
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS2" | ccc select npakgg ${new_lltrans_vars} || true
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS3" | ccc select npakgg ${old_lltrans_vars} || true
#
#  Select organic carbon prescribed emissions
#
both_lltrans_vars="EAIO ESHO ESTO EFIO"
new_lltrans_vars="EFFO EABO ESAO"
old_lltrans_vars="ESFO EBIO"
VARS1=$(fmtselname ${both_lltrans_vars})
VARS2=$(fmtselname ${new_lltrans_vars})
VARS3=$(fmtselname ${old_lltrans_vars})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${both_lltrans_vars}
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS2" | ccc select npakgg ${new_lltrans_vars} || true
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS3" | ccc select npakgg ${old_lltrans_vars} || true
#
#  Select sea salt-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLS WDDS WDSS  DDS" | ccc select npakgg WDLS WDDS WDSS DDS
#
#  Select mineral dust-related fields: total dust
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLD WDDD WDSD  DDD" | ccc select npakgg WDLD WDDD WDSD DDD
#
#  Select mineral dust-related fields: fine-mode dust
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLA WDDA WDSA  DDA" | ccc select npakgg WDLA WDDA WDSA DDA
#
#  Select mineral dust-related fields: coarse-mode dust
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLC WDDC WDSC  DDC" | ccc select npakgg WDLC WDDC WDSC DDC
#
#  Select DMS-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      EDSL EDSO" | ccc select npakgg EDSL EDSO
#
#  Select fire emissions (only if using interactive fires)
#
if [ "$with_ctem_fire" == ".true." ] ; then
  echo "SELECT          $r1 $r2 $r3         1    1      EMBC EMOC EMS2" | ccc select npakgg EMBC EMOC EMS2
  # later maybe add DOMB NUMF (if not on classic side)
fi

#if [ "$with_cffeps_plume" == ".true." ] ; then
#  echo "SELECT          $r1 $r2 $r3         1    1      NMFI FIE" | ccc select npakgg NMFI FIE
#fi
#
#  Compute and save statistics.
#
    vars1="WDL6 WDD6 WDS6 DD6 \
            SLO3 SLHP SDO3 SDHP \
            SSO3 SSHP DOX4 \
            WDL4 WDD4 WDS4 DD4 \
            ESVC ESVE NOXD DOXD \
            WDLB WDDB WDSB DDB \
            WDLO WDDO WDSO DDO \
            WDLS WDDS WDSS DDS \
            WDLD WDDD WDSD DDD \
            WDLA WDDA WDSA DDA \
            WDLC WDDC WDSC DDC \
            EDSL EDSO \
            EAIS ESTS EFIS ESHS \
            EAIB ESTB EFIB ESHB \
            EAIO ESTO EFIO ESHO"

    if [ -s EFFS ] ; then
       vars2="EFFS EABS ESAS EFFB EABB ESAB EFFO EABO ESAO"
    else
       vars2="ESFS EBIS ESFB EBIB ESFO EBIO"
    fi
    vars="$vars1 $vars2"

    if [ "$with_ctem_fire" == ".true." ] ; then 
      vars3="EMBC EMOC EMS2"
      vars="$vars $vars3"
    fi
    
  #   if [ "$with_cffeps_plume" == ".true." ] ; then 
  #    vars4="NMFI FIE"
  #    vars="$vars $vars4"
  #  fi   
    
    statsav $vars new_gp new_xp $stat2nd
#
#  Save results.
#
    access oldgp ${flabel}gp
    xjoin oldgp new_gp newgp
    save newgp ${flabel}gp
    delete oldgp

    if [ "$rcm" != "on" ] ; then
    access oldxp ${flabel}xp
    xjoin oldxp new_xp newxp
    save newxp ${flabel}xp
    delete oldxp
    fi
