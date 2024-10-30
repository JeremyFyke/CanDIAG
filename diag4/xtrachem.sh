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
echo "SELECT          $r1 $r2 $r3         1    1      ESFS EAIS ESTS EFIS
SELECT     ESHS EBIS EFFS EABS ESAS" | ccc select npakgg ESFS EAIS ESTS EFIS \
                  ESHS EBIS EFFS EABS ESAS
#
#  Select black carbon-related fields: deposition (simulated) + emissions (prescribed)
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLB WDDB WDSB  DDB
SELECT     ESFB EAIB ESTB EFIB ESHB EBIB EFFB EABB ESAB" | ccc select npakgg WDLB WDDB WDSB DDB \
           ESFB EAIB ESTB EFIB ESHB EBIB EFFB EABB ESAB
#
#  Select organic carbon-related fields: deposition (simulated) + emissions (prescribed)
#
echo "SELECT          $r1 $r2 $r3         1    1      WDLO WDDO WDSO  DDO
SELECT     ESFO EAIO ESTO EFIO ESHO EBIO EFFO EABO ESAO" | ccc select npakgg WDLO WDDO WDSO DDO \
                  ESFO EAIO ESTO EFIO ESHO EBIO EFFO EABO ESAO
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
#
#  Compute and save statistics.
#
if [ "$with_ctem_fire" == ".true." ] ; then

    statsav WDL6 WDD6 WDS6 DD6 \
            SLO3 SLHP SDO3 SDHP \
            SSO3 SSHP DOX4 \
            WDL4 WDD4 WDS4 DD4 \
            ESFS EAIS ESTS EFIS \
            EBIS ESHS EFFS EABS ESAS \
            ESVC ESVE NOXD DOXD \
            WDLB WDDB WDSB DDB \
            ESFB EAIB ESTB EFIB \
            EBIB ESHB EFFB EABB ESAB \
            WDLO WDDO WDSO DDO \
            ESFO EAIO ESTO EFIO \
            EBIO ESHO EFFO EABO ESAO \
            WDLS WDDS WDSS DDS \
            WDLD WDDD WDSD DDD \
            WDLA WDDA WDSA DDA \
            WDLC WDDC WDSC DDC \
            EDSL EDSO \
            EMBC EMOC EMS2 \
            new_gp new_xp $stat2nd
else
    statsav WDL6 WDD6 WDS6 DD6 \
            SLO3 SLHP SDO3 SDHP \
            SSO3 SSHP DOX4 \
            WDL4 WDD4 WDS4 DD4 \
            ESFS EAIS ESTS EFIS \
            EBIS ESHS EFFS EABS ESAS \
            ESVC ESVE NOXD DOXD \
            WDLB WDDB WDSB DDB \
            ESFB EAIB ESTB EFIB \
            EBIB ESHB EFFB EABB ESAB \
            WDLO WDDO WDSO DDO \
            ESFO EAIO ESTO EFIO \
            EBIO ESHO EFFO EABO ESAO \
            WDLS WDDS WDSS DDS \
            WDLD WDDD WDSD DDD \
            WDLA WDDA WDSA DDA \
            WDLC WDDC WDSC DDC \
            EDSL EDSO \
            new_gp new_xp $stat2nd
fi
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
