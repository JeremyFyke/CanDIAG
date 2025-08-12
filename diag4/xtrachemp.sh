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
#  EAB4 : Total sulphur anthro and biomass burning emissions
#  EABB : Total black carbon anthro and biomass burning emissions
#  EABO : Total organic carbon anthro and biomass burning emissions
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
varlist="WDD4 WDS4  DD4 DOXD ESVC ESVE NOXD"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}                  
#
#  ---------------------------------- select sulphur dioxide emissions
#
varlist="EAIS EFFS EABS ESHS ESTS EFIS ESAS"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  ---------------------------------- select black and organic carbon emissions
#
echo "SELECT          $r1 $r2 $r3         1    1      EABB EABO" | ccc select npakgg EABB EABO
#
#  ---------------------------------- select DMS-related fields
#
echo "SELECT          $r1 $r2 $r3         1    1      EDSL EDSO" | ccc select npakgg EDSL EDSO
#
#  ----------------------------------- compute and save statistics.
#
    vars="DOX4 \
            WDD4 WDS4 DD4 DOXD \
            ESVC ESVE NOXD \
            EDSL EDSO \
            EAB4 EABB EABO"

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