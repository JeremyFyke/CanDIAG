#!/bin/sh
#
#                  aodpth_volc1        KVS - Jul 17/13
#   ---------------------------------- EXTRACT AEROSOL RADIATIVE PROPERTIES
#                                      available if %aodpth is defined
#                                      (bulk or PLA aerosol scheme)
#
.     ggfiles.cdk
#
#  ----------------------------------  AEROSOL RADIATIVE PROPERTIES
#                                      AT BAND 1
#
varnames="ODBV EXB2 EXB3 EXBT ODB2 ODB3 ODBT OFB2 OFB3 OFBT ABB2 ABB3 ABBT"

ARVARS=$(fmtselname ${varnames})
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME$ARVARS" | ccc select npakgg ${varnames} || true
#
#  ----------------------------------- AEROSOL RADIATIVE PROPERTIES
#                                      AT 550 NM
#
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME EXS1 EXS2 EXS3 EXS4
SELECT     EXS5 EXST ODS1 ODS2 ODS3 ODS4 ODS5 ODST OFS1 OFS2 OFS3 OFS4 OFS5 OFST
SELECT     ABS1 ABS2 ABS3 ABS4 ABS5 ABST" | ccc select npakgg EXS1 EXS2 EXS3 EXS4 \
                    EXS5 EXST ODS1 ODS2 \
                    ODS3 ODS4 ODS5 ODST \
                    OFS1 OFS2 OFS3 OFS4 \
                    OFS5 OFST ABS1 ABS2 \
                    ABS3 ABS4 ABS5 ABST
#
#  ------ STRATOSPHERIC AEROSOL OPTICAL DEPTH AT 550 NM (TYPE 1)
#
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME ODSV" | ccc select npakgg ODSV || true

#
#  -------------------DUST AND TOTAL OPTICAL DEPTH, AAOD, AE
#                     IN DAYLIGHT AND UNDER CLEAR-SKY CONDITIONS
#
vars1="ODM3 ODMT ABMT OFMT ODMK"
VARS1=$(fmtselname $vars1)
echo "SELECT    STEPS $t1 $t2 $t3 LEVS    1    1 NAME$VARS1" | ccc select npakgg $vars1 || true

#  ----------------------------------- MASK OUT REGIONS WITH MISSING VALUES
#
#
echo ' FMASK            -1   -1   GT        0.' > .fmask_input_card
fmask ABST AMSK  input=.fmask_input_card
fmask ODST OMSK  input=.fmask_input_card
#
      release npakgg
#
#  ----------------------------------  SAVE SELECTED FIELDS
#
      vars="EXS1 EXS2 EXS3 EXS4 \
            EXS5 EXST ODS1 ODS2 \
            ODS3 ODS4 ODS5 ODST \
            OFS1 OFS2 OFS3 OFS4 \
            OFS5 OFST ABS1 ABS2 \
            ABS3 ABS4 ABS5 ABST \
            AMSK OMSK"
      if [ -s ODMT ] ; then
        vars="$vars ODM3 ODMT ABMT OFMT ODMK"
      fi
      if [ -s ODSV ] ; then
        vars="$vars ODSV"
      fi
      for ivar in ${varnames} ; do
        if [ -s $ivar ] ; then
          vars="$vars $ivar"
        fi
      done

      echo $vars

# Only try to save the variables if there is something to save, i.e., $vars is not empty

      if [ -n "$vars" ]; then
# ----------------------------------- Compute the statistics and save the fields to a file

        statsav ${vars} new_gp new_xp $stat2nd
        rm ${vars}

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
      fi
