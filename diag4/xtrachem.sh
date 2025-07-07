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
varlist="WDL6 WDD6 WDS6  DD6 SLO3 SLHP SDO3 SDHP SSO3 SSHP DOX4"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}                  
#
#  Select sulphur dioxide-related fields: misc
#
varlist="WDL4 WDD4 WDS4  DD4 ESVC ESVE NOXD DOXD"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  Select sulphur dioxide-related fields: prescribed emissions
#
varlist="EAIS EFFS EABS ESHS ESTS EFIS ESAS"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  Select black and organic carbon deposition fields
#
varlist="WDLB WDDB WDSB  DDB WDLO WDDO WDSO  DDO"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  Select black carbon prescribed emissions
#
varlist="EAIB EFFB EABB ESHB ESTB EFIB ESAB"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  Select organic carbon prescribed emissions
#
varlist="EAIO EFFO EABO ESHO ESTO EFIO ESAO"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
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
ctem_fire_vars="EMBC EMOC EMS2"
VARS1=$(fmtselname ${ctem_fire_vars})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${ctem_fire_vars} || true
#
#  Compute and save statistics.
#
    vars="WDL6 WDD6 WDS6 DD6 \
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
            EAIS EFFS EABS ESTS \
            ESHS ESAS EFIS \
            EAIB EFFB EABB ESTB \
            ESHB ESAB EFIB \
            EAIO EFFO EABO ESTO \
            ESHO ESAO EFIO"

    if [ -s EMBC ] ; then
      vars2="EMBC EMOC EMS2"
      vars="$vars $vars2"
    fi
    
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