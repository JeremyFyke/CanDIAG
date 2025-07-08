#!/bin/sh
#                  xtradust_bulk       Y.PENG - Apr 30/12
#   ---------------------------------- DUST RELATED ARRAYS
#                                      dust emission fluxes
#                                      surface properties
#                                      misc diagnostics
#

.     ggfiles.cdk
#   ----------------------------------
#                                      mineral dust emission: total, fine mode, coarse mode
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1       ESD ESDA ESDC ESDX" | ccc select npakgg ESD ESDA ESDC ESDX
#                                      surface properties
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME GUST VGFR SMFR ZSPD" | ccc   select npakgg GUST VGFR SMFR ZSPD
#                                      dust emission calculation diagnostics
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME DMSK" | ccc   select npakgg DMSK
#
      release npakgg

#  ---------------------------------- Compute and save statistics.
      statsav ESD ESDA ESDC ESDX \
              GUST VGFR SMFR ZSPD \
              DMSK \
              new_gp new_xp $stat2nd

#   ---------------------------------- save results.
      release oldgp
      access  oldgp ${flabel}gp
      xjoin   oldgp new_gp newgp
      save    newgp ${flabel}gp
      delete  oldgp

      if [ "$rcm" != "on" ] ; then
      release oldxp
      access  oldxp ${flabel}xp
      xjoin   oldxp new_xp newxp
      save    newxp ${flabel}xp
      delete  oldxp
      fi
