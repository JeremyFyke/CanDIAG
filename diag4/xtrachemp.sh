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
#  EAIB : black carbon aircraft emissions
#  EFFB : black carbon surface fossil fuel emissions 
#  EABB : black carbon surface anthro biomass burning emissions
#  ESHB : black carbon shipping emissions
#  ESTB : black carbon stack emissions
#  ESAB : black carbon surface fire emissions
#  EFIB : black carbon vegetation fire emissions.
#
#  EAIO : organic carbon aircraft emissions
#  EFFO : organic carbon surface fossil fuel emissions 
#  EABO : organic carbon surface anthro biomass burning emissions
#  ESHO : organic carbon shipping emissions
#  ESTO : organic carbon stack emissions
#  ESAO : organic carbon surface fire emissions
#  EFIO : organic carbon fire plume emissions
#
#  EAIS : sulphur aircraft emissions
#  EFFS : sulphur surface fossil fuel emissions 
#  EABS : sulphur surface anthro biomass burning emissions
#  ESHS : sulphur shipping emissions
#  ESTS : sulphur stack emissions
#  ESAS : sulphur surface fire emissions
#  EFIS : sulphur fire plume emissions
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
#  ---------------------------------- select black carbon emissions
#
varlist="EAIB EFFB EABB ESHB ESTB EFIB ESAB"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
#
#  ---------------------------------- select organic carbon emissions
#
varlist="EAIO EFFO EABO ESHO ESTO EFIO ESAO"
VARS1=$(fmtselname ${varlist})
echo "SELECT          $r1 $r2 $r3         1    1 NAME$VARS1" | ccc select npakgg ${varlist}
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
            EAIS EFFS EABS ESTS \
            ESHS ESAS EFIS \
            EAIB EFFB EABB ESTB \
            ESHB ESAB EFIB \
            EAIO EFFO EABO ESTO \
            ESHO ESAO EFIO"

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