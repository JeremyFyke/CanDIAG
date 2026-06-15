#!/bin/sh
#
#                  cldmic2             KvS - Oct 3/2006
#   ---------------------------------- Microphysical sources and sinks.
#
#                                      jcl - Mar. 26, 2009
#                                      Added ice sedimentation
#
#                                      jcl - Feb. 16, 2012
#                                      Added cloud microphysical diagnostics
#                                      Consistent with "aerosol" table in
#                                      CMIP5 data request.
#
#                                     jcl - 20 April 2026
#                                     Make code ble to handle case that there
#                                     are no variables available so we can just
#                                     use deck all the time.
# -------------------------------------------------------------------------
#
.   ggfiles.cdk

# Variables to hold fields for output
      vars=""
#  ---------------------------------- select input fields.
#
    varnames="evp frh frk frs mlti mlts racl saci sacl sub sedi rain snow vagg"
    varnames=" ${varnames} vaut vcnd vdep vevp vfrh vfrk vfrs vmli vmls vrcl vsci vscl vsub vsed"
    varnames=" ${varnames} rliq rice cliq cice  lnc rell reli cldl cldi ctln clln"
    varnames_u=`echo ${varnames} | tr 'a-z' 'A-Z'`

    V=`fmtselname ${varnames}`
    echo "C*SELECT   STEP         0 999999999    1     -900199999 NAME${V}" | ccc select npakgg ${varnames_u} || true

    for ivar in ${varnames_u} ; do
      if [ -s $ivar ] ; then
        vars="$vars $ivar"
      fi
    done

# Only try to save the variables if there is something to save, i.e., $vars is not empty

      if [ -n "$vars" ]; then
# ----------------------------------- Compute the statistics and save the fields to a file

        statsav ${vars} new_gp new_xp off
        rm ${vars}

#  ---------------------------------- save results.

        access oldgp ${flabel}gp na
        xjoin oldgp new_gp newgp
        save newgp ${flabel}gp na
        delete oldgp na

      fi
