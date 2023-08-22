#!/bin/bash
set -ex

is_defined $runid               || { >&2 echo "runid must be defined!"; exit 1; }
is_defined $job_start_year      || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_date      || { >&2 echo "job_start_date must be defined!"; exit 1; }
is_defined $job_stop_date       || { >&2 echo "job_stop_date must be defined!"; exit 1; }
is_defined $config              || { >&2 echo "config must be defined!"; exit 1; }
is_defined $nlat                || { >&2 echo "nlat must be defined!"; exit 1; }
is_defined $lonsl               || { >&2 echo "lonsl must be defined!"; exit 1; }
is_defined $delt                || { >&2 echo "delt must be defined!"; exit 1; }
is_defined $isgg                || { >&2 echo "isgg must be defined!"; exit 1; }
is_defined $isbeg               || { >&2 echo "isbeg must be defined!"; exit 1; }
is_defined $israd               || { >&2 echo "israd must be defined!"; exit 1; }
is_on_path access               || { >&2 echo "access must be on your PATH!"; exit 1; }
is_on_path r.fstliste           || { >&2 echo "r.fstliste must be on your PATH!"; exit 1; }
is_on_path editfst              || { >&2 echo "editfst must be on your PATH!"; exit 1; }
is_on_path pgsm                 || { >&2 echo "pgsm must be on your PATH!"; exit 1; }
is_on_path d.compute_pressure   || { >&2 echo "d.compute_pressure must be on your PATH!"; exit 1; }
is_on_path r.diag               || { >&2 echo "r.diag must be on your PATH!"; exit 1; }
is_on_path sortlab              || { >&2 echo "sortlab must be on your PATH!"; exit 1; }
is_on_path spltall              || { >&2 echo "spltall must be on your PATH!"; exit 1; }
is_on_path ccc                  || { >&2 echo "ccc must be on your PATH!"; exit 1; }
is_on_path sortime              || { >&2 echo "sortime must be on your PATH!"; exit 1; }
is_on_path sortlev              || { >&2 echo "sortlev must be on your PATH!"; exit 1; }
is_on_path sortvar              || { >&2 echo "sortvar must be on your PATH!"; exit 1; }
is_on_path select               || { >&2 echo "select must be on your PATH!"; exit 1; }
is_on_path relabl               || { >&2 echo "relabl must be on your PATH!"; exit 1; }
is_on_path txt2bin              || { >&2 echo "txt2bin must be on your PATH!"; exit 1; }
is_on_path joinup               || { >&2 echo "joinup must be on your PATH!"; exit 1; }
is_on_path xsave                || { >&2 echo "xsave must be on your PATH!"; exit 1; }
is_on_path sortime              || { >&2 echo "sortime must be on your PATH!"; exit 1; }
is_on_path save                 || { >&2 echo "save must be on your PATH!"; exit 1; }


function monthly_convert {
  set -x

  mnt=$1

  gsfile=${uxxx}_${runid}_${job_start_year}_m${mnt}_gs
  tempdir=${workdir}/monthly_convert_${mnt}
  mnt=10#${mnt}
  mkdir -p ${tempdir}
  cd ${tempdir}
  rm -f $gsfile

  #number of days before the begining of the month
  nmd=(0 31 59 90 120 151 181 212 243 273 304 334 365)

  # Single-level tracer diagnostics.
  # VInn - vertical integral,
  # XKnn/XLnn - lowest level concentration,
  # XFnn - surface flux.
  #tracer diagnostics
  tracer_diag_fields=(VIXX XFXX XKXX XLXX)

  # get the run's tracer info
  if [[ ! -e TRACERS_INFO ]]; then
      access TRACERS_INFO TRACERS_INFO
  fi
  source TRACERS_INFO

  #Obtain and process each model output file within the month
  # Note: This assumes the output are requested from outcfg.out in hourly steps
  if [[ $mnt -gt 0 ]] ; then
     prev_mnt=$(( mnt - 1 ))
     file_out_start=$(expr ${nmd[${prev_mnt}]} * 24 + $outfreq)
#     file_out_start=$(( file_out_start + outfreq ))
     file_out_stop=$(expr ${nmd[$mnt]} * 24)
  else
     #special case, only for the initial hour to obtain grid description fields
     file_out_start=${outfreq}
     file_out_stop=${file_out_start}
  fi

  for file_out_suffix in $(seq ${file_out_start} ${outfreq} ${file_out_stop}) ; do
     modfile=${gem_date}_$(printf "%08d" ${file_out_suffix})
     rm -f ccctmp* griddesc.tmp

     if [[ $modgrid == U || ${file_out_suffix} == ${runlength} ]]; then
        # for GYY output on U grid, interpolate data to target GU/GG grid
        if [[ $modgrid == U ]] ; then
          # Create a copy of the tictac on target grid here
          cp u_grid_tictac ${modfile}
          read -r ip1 ip2 ip3 <<<$(r.fstliste -izfst ${modfile} -nomvar ">>" -col 3-5)
          # else; in case of last step in a RCM run, the dynamical fields output
          #       are expected to be on the larger model grid (as opposed to the 'core' physics grid).
          #       Therefore, interpolate all the model output fields at this step to the physics grid
        else
          read -r ip1 ip2 ip3<<<$(r.fstliste -izfst model_out_dir/${modfile} -nomvar "SICN" -col 15-17)
          editfst -s model_out_dir/${modfile} -d ${modfile} <<EOF
   desire(-1,[">>","^^","!!"],-1,-1,$ip1,$ip2)
   end
EOF
        fi

        echo "
      SORTIE(STD,4000,R)
      SETINTX($setintx)
      GRILLE(TAPE2,$ip1,$ip2,$ip3)
      HEURE(TOUT)
      CHAMP(TOUT)
      CHAMP('UV',TOUT)  " > p1.dir

        pgsm -iment ${TASK_INPUT}/model_out_dir/${modfile} -ozsrt ${modfile} -i p1.dir
        rm -f liste p1.dir

     else
        ln -s model_out_dir/${modfile} ${modfile}
     fi

     if [[ ${file_out_suffix} -eq ${file_out_start} ]]; then
        read -r lonsl nlat <<<$(r.fstliste -izfst ${modfile} -nomvar "SICN" -col 6-7)
        read -r ig1 ig2 <<<$(r.fstliste -izfst ${modfile} -nomvar "SICN" -col 15-16)
        # Obtain the tictac info for the grid description super-label
        if [[ $mnt -eq 0 ]] ; then
           rm -f zticztac.fst
           editfst -s ${modfile} -d zticztac.fst <<EOF
   desire(-1,">>",-1,-1,$ig1,$ig2)
   zap('A',"ZTIC")
   stdcopi(-1)
   desire(-1,"^^",-1,-1,$ig1,$ig2)
   zap('A',"ZTAC")
   stdcopi(-1)
   end
EOF
           #Disable the next line for now, it crashes r.diag's convert...
           #${TASK_BIN}/editfst -s zticztac.fst -d ${modfile} -i 0
        fi
     fi

    ### Hack to temporarily include 'RIVO' for use in the gsstats7.sh diagnostic script
     rm -f rivo_temp.fst
     editfst -s ${modfile} -d rivo_temp.fst <<EOF
   desire(-1,"ROVG")
   zap(-1,"RIVO")
   end
EOF
     editfst -s rivo_temp.fst -d ${modfile} -i 0
    ###

    ### convert data from rpn format into ccc format
     # generate px (in hPa) on-the-fly
     [[ -z $(r.fstliste -izfst $modfile -nomvar "PX") && $(r.fstliste -izfst $modfile -nomvar "TT") ]] && d.compute_pressure -s $modfile -d $modfile -var all_levels

     # remove ES from rpn file to avoid conflict with SHUM(HU), which will be converted into ES in ccc format
     [[ -z $(r.fstliste -izfst $modfile -nomvar "ES") ]] && mv $modfile ccctmp0 || r.diag enleve $modfile ./ccctmp0 -name es

     # convert SHUM into ES. Don't forget to set moist=Q in ccc diag package
     r.diag convert -opktyp PK92 -es SHUM -pmslmb -rpn ccctmp0 -ccrn ./ccctmp1

     # remove tictactoe
     sortlab ccctmp1 ccctmp2

     # split all variables by name
     spltall ccctmp2

      ### Create mask/soil parameters to go into data description
     desc_vars=(MASK DZG PORG FLND FLKU FLKR PLAT PLON CLON CLAT ZTIC ZTAC)
     if [[ ${mnt} -eq 0 ]]; then
        if [[ -f LO ]]; then
          echo "C*  NEWNAM ZLON"| ccc newnam LO PLON
          sed -i '0,/  LO /s//ZLON /' .VARTABLE
          rm -f LO
        fi

        if [[ -f LA ]]; then
          echo "C*  NEWNAM ZLAT"| ccc newnam LA PLAT
          sed -i '0,/  LA /s//ZLAT /' .VARTABLE
          rm -f LA
        fi

        for var in ${desc_vars[@]} ; do
           if [[ -f $var ]] ; then
              cat $var >> griddesc.tmp
           fi
        done
        return 0
     fi

     if [[ $(basename $( readlink model_out_dir )) == "pres" ]]; then
      # sort selected dynamics variables into hourly files based on the timestamps inside the file
        for var in $(cat .VARTABLE |awk '{print $1}'); do
           if [[ -s $var ]]; then
              if [[ $modfile != *d && $modhour == $nexthour ]]; then
                 :
              else
                 rm -f sortout*
                 sortime $var
                 for sortout in $(ls sortout*); do
                     [[ -s $sortout ]] && sortlev $sortout ${sortout}lev
                 done
                 cat sortout*lev >> gpres_$var
              fi
           fi
        done
     else
      # remove level 1 from the output of GEM dynamics variables
        for var in U V TEMP ES PHI RHUM ; do
           if [[ -s $var ]]; then
              nvar=$(printf "%4s\n" ${var})
              echo "C*ENLEVE STEP           0  99999999    6 LEVS    1    1 name $nvar"| ccc enleve $var tempo
              mv tempo $var
           fi
        done

      # in gem output, phi has been output on both the momentum levels and the thermal levels
      # here we select and keep phi on the thermal levels only
        if [[ -f PHI ]]; then
          sortvar PHI TEMP tempo; mv tempo PHI
        fi

      # Rename PMSL (converted from the 'PN' field in the original RPN output format) to PNSL,
      # to avoid conflict with GCM diag PMSL
        if [[ -f PMSL ]]; then
          echo "C*  NEWNAM PNSL"| ccc newnam PMSL PNSL
          sed -i '0,/PMSL /s//PNSL /' .VARTABLE
          rm -f PMSL
        fi

      # split px into thermal levels (APT) and momentum levels (APM)
        if [[ -f PX ]]; then
          sortvar PX TEMP tempo

          echo "C*  NEWNAM  APT"| ccc newnam tempo APT
          sed -i -e '/ PX /p' -e '0,/  PX /s// APT /' .VARTABLE

          sortvar PX U tempo
          echo "C*  NEWNAM  APM"| ccc newnam tempo APM
          sed -i '0,/  PX /s// APM /' .VARTABLE
          rm -f PX
        fi

      # keep/rename omeg on level 1 into 1000
        if [[ -f OMEG ]]; then
          printf "C*RELABL   GRID           OMEG    1\nC*RELABL   GRID           OMEG 1000" | ccc relabl OMEG tempo
          mv tempo OMEG
        fi

        # Avoid doubly-listing fields in the data description superlabel
        for var in ${desc_vars[@]} ; do
           if [[ -f $var ]] ; then
              rm -f $var
              sed -i '/'$var'/d' .VARTABLE
           fi
        done

        #Split up single-level tracer diagnostic fields into component vectors
        for var in ${tracer_diag_fields[@]} ; do
           if [[ -f $var ]] ; then
              ntr=1
              while [ $ntr -le $ntrac ] ; do
                 i2=$(printf "%02d" ${ntr})
                 eval xn=\${it$i2}
                 if [ -n ${xn} ] ; then
                    xnnn="${var:0:2}$i2"
                    rm -f $xnnn TMP0
                    echo "SELECT    STEPS         1 999999999    1 LEVS   $i2   $i2 NAME $var" | ccc select $var TMP0 || true
                    printf "C*RELABL   GRID           $var  $i2\nC*RELABL   GRID           $xnnn   1" | ccc relabl TMP0 $xnnn
                    rm -f TMP0
                    echo $xnnn >> .VARTABLE
                 fi
                 ntr=$(( ntr + 1 ))
              done
              rm -f $var
              sed -i '/'$var'/d' .VARTABLE
           fi
        done

         # for all other steps of the month, all variables go to gs file
        while read line; do
          var=$(echo $line | cut -d" " -f1)
          cat $var >> ccctmp3
          rm -f $var
        done < .VARTABLE

        # sort vertical levels monotonically
        sortlev ccctmp3 ccctmp4

      # put data description at the begining of each gs file
        if [[ ${file_out_suffix} -eq ${file_out_start} ]]; then

          delt=${CanAM_delt%.*}
          # Reset output intervals in units of model time-step
          # get israd (steps of output frequency of accumulated variables)
          israd=$((israd/delt))
          # get isgg and isbeg (unit in steps)
          isgg=$((isgg/delt))
          isbeg=$((isbeg/delt))
          rm -f dummy parm.*
          echo " +PARM                                         "   > parm.txt
          echo "    nlat=${nlat}                               "  >> parm.txt
          echo "    lonsl=$(( lonsl - 1 ))                     "  >> parm.txt
          echo "    ilev=${ilev}                               "  >> parm.txt
          echo "    levs=$(( ilev + 1 ))                       "  >> parm.txt
          echo "    delt=${delt}                               "  >> parm.txt
          echo "    isgg=${isgg}                               "  >> parm.txt
          echo "    isbeg=${isbeg}                             "  >> parm.txt
          echo "    israd=${israd}                             "  >> parm.txt
          txt2bin parm.txt parm.ccc

          # access tracers_info and convert to binary
          echo " +TRIN" > txt2bin_tr.in
          cat TRACERS_INFO >> txt2bin_tr.in
          txt2bin txt2bin_tr.in TRIN output=TRINFO_out
          rm -f TRINFO_out txt2bin_tr.in

          if [[ -e ${workdir}/monthly_convert_00/griddesc.tmp ]]; then
            sortlev ${workdir}/monthly_convert_00/griddesc.tmp griddesc.ccc
            cat griddesc.ccc >> parm.ccc
          fi

          # merge TRIN and PAR records
          joinup datadesc TRIN parm.ccc

          printf "C*XSAVE       DATA DESCRIPTION  \n\n"  > ic.xsave
          printf "C*XSAVE       MODEL OUTPUT      \n\n" >> ic.xsave
          xsave dummy datadesc ccctmp4 $gsfile input=ic.xsave
          rm -f ic.xsave dummy parm.* TRIN datadesc griddesc.ccc
        else
          # sort by time in case of GEM output are saved in daily files
          sortime ccctmp4
          cat sortout* >> $gsfile
          rm -f sortout*
        fi

     fi
  done

  save $gsfile $gsfile
  cd ${workdir} ; rm -rf ${tempdir}
}

#--------------------------------------------------------------------
# Script start
#--------------------------------------------------------------------
workdir=$(pwd)
if [[ $config == "ESM" ]]; then
    uxxx=mc
else
    uxxx=ma
fi
gem_date=${job_start_date//-/}00

# get the length of model run in hours
runlength_days=$( days_between $job_start_date $job_stop_date )
runlength=$(( runlength_days * 24 ))

# make sure we have workable dates
# TODO: this needs to be generalized to support going across year boundaries
dayofyear_start=$( conv_month_day_to_day_of_year $job_start_month $job_start_day )
dayofyear_stop=$(  conv_month_day_to_day_of_year $job_stop_month $job_stop_day   )
if (( dayofyear_start >= dayofyear_stop )) || (( runlength_days > 365 )); then
    bail "rpnfstd_2_cccma.sh: currently assumes it runs in chunks less than or a year and doesn't cross year boundaries!"
fi

firststep=${gem_date}_$(printf "%08d" 0)
laststep=${gem_date}_$(printf "%08d" ${runlength})

# Determine the model grid from the first file
modgrid=$(r.fstliste -izfst model_out_dir/${firststep} -nomvar TT -col 14)
if [[ ${modgrid} == U ]] ; then
  # todo: parameter to control interpolation form GY to GU/GG grid
  setintx=lineair    #lineair or voisin or cubique
else
  setintx=cubique
fi

issp=${issp:-21600}         # dynamic fields output interval in seconds
outfreq=$(( issp / 3600 ))  # in hours

#First obtain the grid descrption/masksoil variables
thismnt=00
monthly_convert $thismnt > ${workdir}/monthly_convert_${thismnt}_job.log 2>&1

# Run the file format conversion script in parallel
for mm in $(seq ${job_start_month} ${job_stop_month}) ; do
  thismnt=$(printf "%02d" ${mm})
  (monthly_convert $thismnt > ${workdir}/monthly_convert_${thismnt}_job.log 2>&1) &
  sleep 3
done

wait
rm -rf ${workdir}/monthly_convert_00

echo "model history files in CCCma format created"
