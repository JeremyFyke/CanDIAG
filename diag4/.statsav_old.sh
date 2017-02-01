#!/bin/sh
set -e
#  Do all calculations in a temporary subdirectory.
#                  statsav             rh,fm,ec - Apr 14/08 - sk 
#   ---------------------------------- Compute & save 1st- and, optionally,
#                                      2nd-order statistics from input time
#                                      series of model or observed fields on
#                                      Gaussian or lat/lon grids.
#                                      By default, 2nd moments are computed
#                                      unless the last argument is "off".
#
#   Usage:
#
#   statsav [mask=mask_filename] x1 [x2 ...] gp xp [stat2nd]
#
#   Input arguments:
#
#   mask             - optional "masking" switch via which the actual "mask" 
#                      filename gets passed.
#                      "mask" file will contain: 0=missing values, 
#                                                1=non-missing values.
#   x1,...           - input files (one variable per file).
#                      Superlabels are constructed from the input file names.
#   stat2nd          - optional switch for 2nd order statistics:
#           = [on]   - compute second moment statistics (default),
#           = off    - don't compute 2nd-order statistics,
#           = timmax - compute time maximum,
#           = timmin - compute time minimum.
#
#   Output arguments:
#
#   gp - output statistics on grids
#   xp - output statistics as zonal averages
#

#
#   ---------------------------------- create temp dir for statsav calculations
#
Pwd=`pwd` ; TmpDir=.tmp_statsav.$$ ; mkdir $TmpDir ; cd $TmpDir

#
#   ---------------------------------- get the total number of arguments
#
narg=$#

#
#   ---------------------------------- check for the mask switch
#
dirctv="$*"
statsav_mask=`echo $dirctv | sed -n -e 's/^.* *mask=.*$/on/gp'`
if [ "$statsav_mask" = "on" ] ; then
 for arg in $dirctv
  do 
   case $arg in
    mask=*) eval $arg ; msk="$mask" ;;
         *) ndirctv="$ndirctv $arg" ;;
   esac
  done
  set $ndirctv 
  narg=$#
  unset ndirctv
  tmsk=.statsav_t$msk
  timavg $Pwd/$msk $tmsk
  echo "\n *** statsav: calculating masked statistics. ***\n"
else
  statsav_mask='off'
fi
unset dirctv
#
#   ---------------------------------- check for the stat2nd switch
#
eval stat2nd=\${$narg}
if [ "$stat2nd" = "on"     -o "$stat2nd" = "off" -o \
     "$stat2nd" = "timmax" -o "$stat2nd" = "timmin" ] ; then
  narg=`expr $narg - 1`
else
  stat2nd="on"
fi
#
#   ---------------------------------- determine the number of input files and
#                                      the names of output files
ninp=`expr $narg - 2`
if [ $ninp -lt 1 ] ; then
  echo " *** ERROR in statsav: number of input files is less than 1. ***"
  exit 1
fi
narg1=`expr $narg - 1`
eval gpout=$Pwd/\${$narg1}
eval xpout=$Pwd/\${$narg}
#
#   ---------------------------------- initialize xsave args and input cards
#
targ=""
zarg=""
tp2arg=""
zp2arg=""
zs2arg=""
rm -f .tlab .zlab .tp2lab .zp2lab .zs2lab
#
#   ---------------------------------- do for each input file
#
nf=1
while [ $nf -le $ninp ] ; do
#                                      form upper case 4-character name for xsave
  NAME=`echo "    $1" | tail -5c | tr 'a-z' 'A-Z'`
#
#   ---------------------------------- compute statistics
#
  f=$Pwd/$1
  m=$Pwd/$msk
  if [ "$stat2nd" = "off" ] ; then
    echo " "
    echo " *** statsav: NOT calculating 2nd order statistics. ***"
    echo " "
    if [ "$statsav_mask" = "off" ] ; then
      timavg   $f  t$1 _ _
      zonavg  t$1  z$1 _ _
    else
      mlt      $f $m     m$1
      timavg  m$1 tm$1 _ _
      div    tm$1 $tmsk t$1
      rzonavg t$1 $tmsk z$1 _ _
      rm m$1 tm$1
    fi
  elif [ "$stat2nd" = "timmax" ] ; then
    echo " "
    echo " *** statsav: calculating TIME MAXIMUM statistics. ***"
    echo " "
    timmax  $f  x$1
    if [ "$rcm" != "on" ] ; then
    zonavg x$1 zx$1 _ _
    fi
  elif [ "$stat2nd" = "timmin" ] ; then
    echo " "
    echo " *** statsav: calculating TIME MINIMUM statistics. ***"
    echo " "
    timmin  $f  x$1
    if [ "$rcm" != "on" ] ; then
    zonavg x$1 zx$1
    fi
  else
    if [ "$statsav_mask" = "off" ] ; then
      timavg    $f   t$1 _ tp2$1
      if [ "$rcm" != "on" ] ; then
      zonavg   t$1   z$1 _ zs2$1
      zonavg tp2$1 zp2$1 _ _
      fi
    else
      mlt     $f   $m m$1
      timavg m$1 tm$1 _ tmp2$1
      div   tm$1 $tmsk   t$1
      div tmp2$1 $tmsk tp2$1
      if [ "$rcm" != "on" ] ; then
      rzonavg   t$1 $tmsk   z$1 _ zs2$1
      rzonavg tp2$1 $tmsk zp2$1 _ _
      fi
      rm m$1 tm$1 tmp2$1
    fi
  fi
#
#   ---------------------------------- accumulate command line arguments and
#                                      input cards for xsave
#
  if [ "$stat2nd" = "timmax" ] ; then
#   ---------------------------------- time maximum
    targ=$targ" x$1"
    echo "              TIME MAXIMUM $1
NEWNAM     ${NAME}" >> .tlab
#
    zarg=$zarg" zx$1"
    echo "              (TIME MAXIMUM ${1})
NEWNAM     ${NAME}" >> .zlab
  elif [ "$stat2nd" = "timmin" ] ; then
#   ---------------------------------- time minimum
    targ=$targ" x$1"
    echo "              TIME MINIMUM $1
NEWNAM     ${NAME}" >> .tlab
#
    zarg=$zarg" zx$1"
    echo "              (TIME MINIMUM ${1})
NEWNAM     ${NAME}" >> .zlab
  else
#   ---------------------------------- time means
    targ=$targ" t$1"
    echo "              $1
NEWNAM     ${NAME}" >> .tlab
#
    zarg=$zarg" z$1"
    echo "              (${1})
NEWNAM     ${NAME}" >> .zlab
    if [ "$stat2nd" = "on" ] ; then
#   ---------------------------------- 2nd order statistics
      tp2arg=$tp2arg" tp2$1"
      echo "              ${1}\"2
NEWNAM     ${NAME}" >> .tp2lab
#
      zp2arg=$zp2arg" zp2$1"
      echo "              (${1}\"2)
NEWNAM     ${NAME}" >> .zp2lab
#
      zs2arg=$zs2arg" zs2$1"
      echo "              (${1}*2)
NEWNAM     ${NAME}" >> .zs2lab
    fi
  fi
#
#   ---------------------------------- xsave statistics (every 20 input fields)
#
  set +e
  remnd=`expr $nf % 20`
  set -e
  if [ $nf -eq $ninp -o $remnd -eq 0 ] ; then
    if [ "$stat2nd" = "on" ] ; then
#                                      grids
      cat .tlab .tp2lab > .ttp2xsave
      xsave $gpout $targ $tp2arg .newg input=.ttp2xsave
      rm -f $targ $tp2arg .ttp2xsave
#                                      zonal means
      if [ "$rcm" != "on" ] ; then
      cat .zlab .zp2lab .zs2lab > .zps2xsave
      xsave $xpout $zarg $zp2arg $zs2arg .newx input=.zps2xsave
      rm -f $zarg $zp2arg $zs2arg .zps2xsave
      fi
    else
#                                      grids
      xsave $gpout $targ .newg input=.tlab
      rm -f $targ
#                                      zonal means
      if [ "$rcm" != "on" ] ; then
      xsave $xpout $zarg .newx input=.zlab
      rm -f $zarg
      fi
    fi
    mv .newg $gpout
    if [ "$rcm" != "on" ] ; then
    mv .newx $xpout
    fi
#                                      reset arguments and input cards
    targ=""
    targ=""
    zarg=""
    tp2arg=""
    zp2arg=""
    zs2arg=""
    rm -f .tlab .zlab .tp2lab .zp2lab .zs2lab
  fi
  nf=`expr $nf + 1`
  if [ $nf -le $ninp ] ; then
   shift
  fi
done
#                                      clean up statsav temp directory
cd $Pwd ; rm -rf $TmpDir

exit 0
