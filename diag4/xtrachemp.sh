#!/bin/sh
#                  xtrachemp           KVS - Dec 05/13
#   ---------------------------------- Generates extra information about
#                                      tracer sources/sinks
# ----------------------------------------------------------------------
#
#  Output variables:
#
#  1) Prescribed (anthro+burning) emission fluxes
#
#    ** both old and new sectors **
#
#  EAIS : Total sulphur aircraft emissions
#  ESHS : Total sulphur shipping emissions
#  ESTS : Total sulphur stack emissions
#  EFIS : Total sulphur fire plume emissions
#  EAIB : Total black carbon aircraft emissions
#  ESHB : Total black carbon shipping emissions
#  ESTB : Total black carbon stack emissions
#  EFIB : Total black carbon vegetation fire emissions. New: EMBC
#  EAIO : Total organic carbon aircraft emissions
#  ESHO : Total organic carbon shipping emissions
#  ESTO : Total organic carbon stack emissions
#  EFIO : Total organic carbon fire plume emissions
#
#    ** old emission sectors only **
#
#  ESFS : Total sulphur surface emissions (ant+burn)
#  EBIS : Total sulphur surface biomass burning emissions 
#  ESFB : Total black carbon surface emissions (ant+burn)
#  EBIB : Total black carbon surface biomass burning emissions 
#  ESFO : Total organic carbon surface emissions (ant+burn)
#  EBIO : Total organic carbon surface biomass burning emissions 
#
#    ** new emission sectors only **
#
#  EFFS: Sulphur emissions from surface fossil fuels
#  EABS: Sulphur emissions from surface anthro biomass burning
#  ESAS: Sulphur emissions from surface natural biomass burning
#
#    ** note on prescribed emissions **
#
#  With the old emission sectors, PAM used the following emissions: 
#     surface fossil fuel: ESFX-EBIX-ESHX
#     above-surface fossil fuel: ESTX
#     surface biomass burning: EBIX
#     above-surface burning: EFIX
#     surface shipping: ESHX
#     aviation: EAIX 
#  The total emissions of any species was equal to ESFX + ESTX + EAIX + EFIX, 
#  which were the sectors used by the bulk scheme.
#  With the new emission sectors there is no subtraction, 
#  so the total emissions of any species = the sum of all sectors.
#
#
#  2) Natural emission fluxes
#
#  EDSL : Sulphur emissions from DMS land sources
#  EDSO : Sulphur emissions from DMS marine sources
#  EDSV : Sulphur emissions from continuously emitting volcanoes
#  ESVE : Sulphur emissions from erruptive volcanoes
#  NOXD : Sulphur nighttime oxidation of DMS to sulphur dioxide
#  DOXD : Sulphur daytime oxidation of DMS to sulphur dioxide
#
#  3) Chemical and microphysical processes (***currently unavailable***)
#
#  DOX4 : Sulphur daytime oxidation by hydroxyl
#  WDD4 : Sulphur wet deposition due to deep convection
#  WDS4 : Sulphur wet deposition due to shallow convection
#   DD4 : Sulphur dry deposition
#
.   ggfiles.cdk
#
#  ---------------------------------- select sulphate-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      DOX4" | ccc select npakgg DOX4
#
#  ---------------------------------- select sulphur dioxide-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      WDD4 WDS4  DD4 DOXD
SELECT     ESVC ESVE NOXD" | ccc select npakgg WDD4 WDS4 DD4 DOXD \
                  ESVC ESVE NOXD
#
#  ---------------------------------- select sulphur dioxide emissions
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
#  ---------------------------------- select black carbon emissions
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
#  ---------------------------------- select organic carbon emissions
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
#  ---------------------------------- select DMS-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      EDSL EDSO" | ccc select npakgg EDSL EDSO
#
#  ----------------------------------- compute and save statistics.
#
    vars1="DOX4 \
            WDD4 WDS4 DD4 DOXD \
            ESVC ESVE NOXD \
            EDSL EDSO \
            EAIS ESTS EFIS ESHS \
            EAIB ESTB EFIB ESHB \
            EAIO ESTO EFIO ESHO"

     if [ -s EABS ] ; then
       vars2="EFFS EABS ESAS EFFB EABB ESAB EFFO EABO EFIO"
     else
       vars2="ESFS EBIS ESFB EBIB ESFO EBIO"
     fi
     vars="$vars1 $vars2"
     statsav $vars new_gp new_xp $stat2nd
#
#  ----------------------------------- save results.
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
