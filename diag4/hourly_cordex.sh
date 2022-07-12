#!/bin/sh

if [ -z "$year_offset" ] ; then
  echo "ERROR in daily_cmip6.dk: undefined variable year_offset"
  exit 1
fi
if [ -z "$delt" ] ; then
  echo "ERROR in daily_cmip6.dk: undefined variable delt"
  exit 1
fi

yearoff=`echo "$year_offset"  | $AWK '{printf "%4d", $0+1}'`
deltmin=`echo "$delt"         | $AWK '{printf "%5d", $0/60.}'`
echo "C*TSTEP   $deltmin     ${yearoff}010100          MODEL     YYYYMMDDHH" > ic.tstep_model_6h
echo "C*BINSML      6         1         1" > ic.bins6h

. ggfiles.cdk
### hourly accumulative variables list to be selected from gs file
varlist="rofo rof smlt ufs vfs fn zn "

for var in $varlist; do
  binsml npakgg/${var^^} $var.6h input=ic.bins6h

  ### relable time step
  tstep $var.6h $var input=ic.tstep_model_6h
done

### hourly instantaneous variables list to be selected from gs file
varlist="tg wgf wgl sno sicn"
for var in $varlist; do
  rsplit npakgg/${var^^} tmp1 tmp2 tmp3 tmp4 tmp5 $var.6h

  ### relable time step
  tstep $var.6h $var input=ic.tstep_model_6h
done
rm -f *.6h tmp*

rm -f ic.xsave
### 6-hourly variables list to be output
varlist="rofo rof smlt ufs vfs fn zn tg wgf wgl sno sicn"

for var in $varlist; do
  #rm -f tmp
  #if [[ $var == wgft ]]; then
  #  echo "BINS          3" | ccc bins wgf tmp
  #  echo "XLIN.             3.        0. WGFT" | ccc xlin tmp wgft
  #elif [[ $var == wgt ]]; then
  #  add wgf wgl wgt
  #  echo "BINS          3" | ccc bins wgt tmp
  #  echo "XLIN.             3.        0.  WGT" | ccc xlin tmp wgt
  #fi
  #rm -f tmp

  ### accumulate xsave input card
  echo -e "C*XSAVE       ${var^^}\n" >> ic.xsave
done

access old6h ${flabel}6h
xsave old6h $varlist new6h input=ic.xsave

delete old6h
save new6h ${flabel}6h

#####################################################
### hourly variables list to be selected from gs file. pnsl is GEM output
varlist="pnsl lnsp st sq su sv srh pcp pcpc pcpn qfs swa cldt gt fss fdl fsg flg fso fsr olr hfl hfs pblh pwat clwt cict wgf wgl"

for var in $varlist; do
  ### relable time step
  tstep npakgg/${var^^} $var input=ic.tstep_model_6h
done

rm -f ic.xsave
### hourly variables list to be output
varlist="ps psl rsus rlus fss fdl olr fso fsr st sq su sv srh pcp pcpc pcpn swa gt cldt qfs hfl hfs pblh pwat clwv cict wgf1 wgt1"

for var in $varlist; do
  rm -f tmp
  if [[ $var == ps ]]; then
    expone lnsp tmp
    echo "XLIN            1.00             PS" | ccc xlin tmp ps
  elif [[ $var == psl ]]; then
    echo "XLIN            0.01            PSL" | ccc xlin pnsl psl
  elif [[ $var == rsus ]]; then
    sub fss fsg tmp
    echo "XLIN            1.00           RSUS" | ccc xlin tmp rsus
  elif [[ $var == rlus ]]; then
    sub fdl flg tmp
    echo "XLIN            1.00           RLUS" | ccc xlin tmp rlus
  elif [[ $var == wgf1 ]]; then
    # compute first layer hourly wgf1
    echo "C*SELLEV      1    1" > ic.sellev1
    sellev wgf tmp input=ic.sellev1 
    echo "XLIN.             1.        0. WGF1" | ccc xlin tmp wgf1
  elif [[ $var == wgt1 ]]; then
    # compute first layer hourly wgt1
    echo "C*SELLEV      1    1" > ic.sellev1
    sellev wgf wgf1 input=ic.sellev1 
    sellev wgl wgl1 input=ic.sellev1 
    add wgf1 wgl1 tmp
    echo "XLIN.             1.        0. WGT1" | ccc xlin tmp wgt1
  elif [[ $var == clwv ]]; then
    add clwt cict tmp
    echo "XLIN            1.00           CLWV" | ccc xlin tmp clwv
  fi
  rm -f tmp

  ###accumulate xsave input card
  echo -e "C*XSAVE       ${var^^}\n" >> ic.xsave
done

xsave old1h $varlist new1h input=ic.xsave

save new1h ${flabel}1h

