#!/bin/bash
#
# Currently assumes:
#   - we aren't crossing year boundaries
#   - we start at the beginning of a month, and end at the end of one
#
#   TODO:
#       - assess what the GEM_TICTAC_FILE is
set -ex

is_defined $runid               || { >&2 echo "runid must be defined!"; exit 1; }
is_defined $job_start_date      || { >&2 echo "job_start_date must be defined!"; exit 1; }
is_defined $job_start_year      || { >&2 echo "job_start_year must be defined!"; exit 1; }
is_defined $job_start_month     || { >&2 echo "job_start_month must be defined!"; exit 1; }
is_defined $job_stop_date       || { >&2 echo "job_stop_date must be defined!"; exit 1; }
is_defined $job_stop_year       || { >&2 echo "job_stop_year must be defined!"; exit 1; }
is_defined $job_stop_month      || { >&2 echo "job_stop_month must be defined!"; exit 1; }
is_defined $config              || { >&2 echo "config must be defined!"; exit 1; }
is_defined $POSTPROC_CHUNK_SIZE || { >&2 echo "POSTPROC_CHUNK_SIZE must be defined!"; exit 1; }
is_defined $months              || { >&2 echo "months (model chunk size) must be defined!"; exit 1; }
is_defined $delt                || { >&2 echo "delt must be defined!"; exit 1; }
is_defined $isgg                || { >&2 echo "isgg must be defined!"; exit 1; }
is_defined $isbeg               || { >&2 echo "isbeg must be defined!"; exit 1; }
is_defined $israd               || { >&2 echo "israd must be defined!"; exit 1; }
is_defined $issp                || { >&2 echo "issp must be defined!"; exit 1; }
is_defined $GEM_TICTAC_FILE     || { >&2 echo "GEM_TICTAC_FILE must be defined!"; exit 1; }
is_defined $uxxx                || { >&2 echo "uxxx (model file prefix) must be defined!"; exit 1; }
is_on_path access               || { >&2 echo "access must be on your PATH!"; exit 1; }
is_on_path r.fstliste           || { >&2 echo "r.fstliste must be on your PATH!"; exit 1; }
is_on_path editfst              || { >&2 echo "editfst must be on your PATH!"; exit 1; }
is_on_path pgsm                 || { >&2 echo "pgsm must be on your PATH!"; exit 1; }
is_on_path d.compute_pressure   || { >&2 echo "d.compute_pressure must be on your PATH!"; exit 1; }
is_on_path r.diag               || { >&2 echo "r.diag must be on your PATH!"; exit 1; }
is_on_path sortlab              || { >&2 echo "sortlab must be on your PATH!"; exit 1; }
is_on_path spltall              || { >&2 echo "spltall must be on your PATH!"; exit 1; }
is_on_path ccc                  || { >&2 echo "ccc must be on your PATH!"; exit 1; }
is_on_path sortlev              || { >&2 echo "sortlev must be on your PATH!"; exit 1; }
is_on_path sortvar              || { >&2 echo "sortvar must be on your PATH!"; exit 1; }
is_on_path select               || { >&2 echo "select must be on your PATH!"; exit 1; }
is_on_path relabl               || { >&2 echo "relabl must be on your PATH!"; exit 1; }
is_on_path txt2bin              || { >&2 echo "txt2bin must be on your PATH!"; exit 1; }
is_on_path joinup               || { >&2 echo "joinup must be on your PATH!"; exit 1; }
is_on_path xsave                || { >&2 echo "xsave must be on your PATH!"; exit 1; }
is_on_path sortime              || { >&2 echo "sortime must be on your PATH!"; exit 1; }
is_on_path save                 || { >&2 echo "save must be on your PATH!"; exit 1; }

# TODO: move this environment consideration.. it should be coming from a PLATFORM config file
if [ -z "$F_UFMTENDIAN" ] ; then
    F_UFMTENDIAN='big' ; export F_UFMTENDIAN
fi
FORT_BUFFERED=TRUE ; export FORT_BUFFERED
FORT_BUFFERCOUNT=100 ; export FORT_BUFFERCOUNT
FORT_BLOCKSIZE=1048576 ; export FORT_BLOCKSIZE
export OMP_STACKSIZE=2G
export AWK=awk

function rotate_wind {
  ### rotate uu vv; su sv; ufs vfs and oufs ovfs from tic/tac wind to lon/lat wind, if they exist
  set -x

  infile=$1
  outfile=$2
  
  export BIG_TMPDIR=$(pwd)
  
  wind=""
  for var in uu vv su sv ufs vfs oufs ovfs suu svv suum svvm; do
    cvar=$(printf "%-4s" ${var^^})
    [[ $(r.fstliste -izfst $infile -nomvar "${cvar}" -col 1) ]] && wind="$wind $var"
  done

  rm -f $wind *.rot
  r.diag select $infile $wind -name $wind
  r.diag enleve $infile cccWindTmp -name $wind

  if [[ -e uu ]]; then
    ### sort uu and vv
    rm -f u1 v1
    r.diag fsttri -s uu -d u1 -ip1 1
    r.diag fsttri -s vv -d v1 -ip1 1
    ### rotate sorted uu and vv
    r.diag ggvecz u1 v1 uu.rot vv.rot
    rm -f u1 v1
  fi

  if [[ -e suu ]]; then
    ### sort suu and svv
    rm -f u1 v1
    r.diag fsttri -s suu -d u1 -ip1 1
    r.diag fsttri -s svv -d v1 -ip1 1
    ### rotate sorted uu and vv
    r.diag ggvecz u1 v1 suu.rot svv.rot
    rm -f u1 v1
  fi

  if [[ -e suum ]]; then
    ### sort suum and svvm
    rm -f u1 v1
    r.diag fsttri -s suum -d u1 -ip1 1
    r.diag fsttri -s svvm -d v1 -ip1 1
    ### rotate sorted uu and vv
    r.diag ggvecz u1 v1 suum.rot svvm.rot
    rm -f u1 v1
  fi

  ### rotate surface vectors
  [[ -e su   ]] && r.diag ggvecz   su   sv   su.rot   sv.rot
  [[ -e ufs  ]] && r.diag ggvecz  ufs  vfs  ufs.rot  vfs.rot
  [[ -e oufs ]] && r.diag ggvecz oufs ovfs oufs.rot ovfs.rot

  r.diag joinup $outfile cccWindTmp *.rot 
  rm -f $wind *.rot
}

function monthly_convert {
  set -x

  mnt=$1
  padded_month=$(pad_integer $mnt 2)
  gsfile=${uxxx}_${runid}_${chunk_start_year}_m${padded_month}_gs # chunk_start_year defined before this function gets called
  tempdir=${workdir}/monthly_convert_${padded_month}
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
  tracer_diag_fields=(VIXX VMXX VSXX XFXX XKXX XLXX)

  # get the run's tracer info
  if [[ ! -e TRACERS_INFO ]]; then
      access TRACERS_INFO ${uxxx}_${runid}_${padded_stop_year}_m${padded_stop_month}_tracers_info nocp=off
  fi
  source TRACERS_INFO

  # Figure out what file suffixes we need
  if [[ $output_step_method == "hourly" ]]; then
    is_defined $outfreq || { >&2 echo "outfreq must be defined!"; exit 1; }
    file_suffix_end=""
    start_mnth_minus1=$(( chunk_start_month - 1 ))
    if (( mnt > 0 )) ; then
      prev_mnt=$(( mnt - 1 ))
      file_out_start=$(( nmd[${prev_mnt}] * 24 + outfreq - nmd[${start_mnth_minus1}] * 24 ))
      file_out_stop=$(( nmd[$mnt] * 24 - nmd[${start_mnth_minus1}] * 24))
    else
      # special case for the zeroth conversion
      #   we open the initial physics output file to obtain grid description/invariant fields
      file_out_start=${outfreq}
      file_out_stop=${file_out_start}
    fi
    sequence=$(seq ${file_out_start} ${outfreq} ${file_out_stop})
  elif [[ $output_step_method == "daily" ]]; then
    file_suffix_end="d"
    start_mnth_minus1=$(( chunk_start_month - 1 ))
    if (( mnt > 0 )); then
        prev_mnt=$(( mnt - 1 ))
        file_out_start=$(( nmd[${prev_mnt}] + 1 - nmd[${start_mnth_minus1}] ))
        file_out_stop=$(( nmd[${mnt}] - nmd[${start_mnth_minus1}] ))
    else
        # special case for the zeroth conversion
        #   we open the initial physics output file to obtain grid description/invariant fields
        file_out_start=1
        file_out_stop=1
    fi
    sequence=$( seq ${file_out_start} ${file_out_stop} )
  elif [[ $output_step_method == "monthly" ]]; then
    # we only need one file
    file_suffix_end="n"
    if (( mnt > 0 )); then
        file_out_start=$mnt
        file_out_stop=$mnt
        sequence=$mnt
    else
        # special case, for the zeroth conversion
        file_out_start=1
        file_out_stop=1
        sequence=1
    fi
  fi

  # Loop over each file within the month
  for file_out_suffix in ${sequence} ; do
     modfile=${gem_date}_$(printf "%08d" ${file_out_suffix})${file_suffix_end}
     rm -f ccctmp* griddesc.tmp

     if [[ $modgrid == U || ${file_out_suffix} == ${runlength} ]]; then
        # for GYY output on U grid, interpolate data to target GU/GG grid (uniform grid)
        if [[ $modgrid == U ]] ; then
          # Create a copy of the tictac on target grid here
          cp $GEM_TICTAC_FILE ${modfile}
          read -r ip1 ip2 ip3 <<<$(r.fstliste -izfst ${modfile} -nomvar ">>" -col 3-5)
          # else; in case of last step in a RCM run, the dynamical fields output
          #       are expected to be on the larger model grid (as opposed to the 'core' physics grid).
          #       Therefore, interpolate all the model output fields at this step to the physics grid
        else
          read -r ip1 ip2 ip3 <<<$(r.fstliste -izfst ${workdir}/gem_output/${modfile} -nomvar "SICN" -col 15-17)
          editfst -s ${workdir}/gem_output/${modfile} -d ${modfile} <<EOF
   desire(-1,[">>","^^","!!"],-1,-1,$ip1,$ip2)
   end
EOF
        fi

        echo "
      sortie(STD,4000,R)
      setintx($setintx)
      grille(TAPE2,$ip1,$ip2,$ip3)
      heure(TOUT)
      compac=origin
      champ(TOUT)
      champ('USMK',TOUT)
      champ('VSXX',TOUT)
      champ('UV',TOUT)  " > p1.dir

        pgsm -iment ${workdir}/gem_output/${modfile} -ozsrt ${modfile} -i p1.dir
        rm -f liste p1.dir

     else
        ln -s ${workdir}/gem_output/${modfile} ${modfile}
     fi

     if [[ ${file_out_suffix} -eq ${file_out_start} ]]; then
        read -r lonsl nlat <<<$(r.fstliste -izfst ${modfile} -nomvar "SICN" -col 6-7)
        read -r ig1 ig2 <<<$(r.fstliste -izfst ${modfile} -nomvar "SICN" -col 15-16)
        # Obtain the tictac info for the grid description super-label
        if (( mnt == 0 )); then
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
     [[ -z $(r.fstliste -izfst $modfile -nomvar "ES") ]] && mv $modfile ccctmp || r.diag enleve $modfile ./ccctmp -name es

     # Rotate wind fields to true East/North
     rotate_wind ccctmp ccctmp0
     
     # convert SHUM into ES. Don't forget to set moist=Q in ccc diag package
     r.diag convert -opktyp PK92 -es SHUM -pmslmb -rpn ccctmp0 -ccrn ./ccctmp1

     # remove tictactoe
     sortlab ccctmp1 ccctmp2

     # split all variables by name
     spltall ccctmp2

      ### Create mask/soil parameters to go into data description
     desc_vars=(MASK DZG PORG FLND FLKU FLKR PLAT PLON CLON CLAT ZTIC ZTAC)
     if (( mnt == 0 )); then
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

     # sort the time (in ibuf2) in case there is more than a single
     #  timestep in each file
     sortime ccctmp3
     cat sortout* > ccctmp3
     rm -f sortout*

     # sort vertical levels monotonically
     sortlev ccctmp3 ccctmp4

     # put data description at the begining of each gs file
     if [[ ${file_out_suffix} -eq ${file_out_start} ]]; then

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
        # simply inject the final file into the gs file
        cat ccctmp4 >> $gsfile
     fi
  done

  save $gsfile $gsfile
  cd ${workdir} ; rm -rf ${tempdir}
}

#--------------------------------------------------------------------
# Script start
#--------------------------------------------------------------------
workdir=$(pwd)
num_model_chunks_per_post_proc=$(( POSTPROC_CHUNK_SIZE / months ))
first_chunk="yes"
for n in $(seq ${num_model_chunks_per_post_proc}); do
    cd $workdir

    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    # Determine dates for this chunk
    #~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
    date_array=( $(determine_job_dates segment_start_date=$job_start_date job_chunk_duration=$months num_chunks_ran=$((n-1))) )

    # populate start vars
    chunk_start_date=${date_array[0]}
    chunk_start_array=( ${chunk_start_date//-/ } )
    padded_start_year=${chunk_start_array[0]}
    padded_start_month=${chunk_start_array[1]}
    padded_start_day=${chunk_start_array[2]}
    chunk_start_year=$(strip_leading_zeros $padded_start_year)
    chunk_start_month=$(strip_leading_zeros $padded_start_month)
    chunk_start_day=$(strip_leading_zeros $padded_start_day)

    # populate stop vars
    chunk_stop_date=${date_array[1]}
    chunk_stop_array=( ${chunk_stop_date//-/ } )
    padded_stop_year=${chunk_stop_array[0]}
    padded_stop_month=${chunk_stop_array[1]}
    padded_stop_day=${chunk_stop_array[2]}
    chunk_stop_year=$(strip_leading_zeros $padded_stop_year)
    chunk_stop_month=$(strip_leading_zeros $padded_stop_month)
    chunk_stop_day=$(strip_leading_zeros $padded_stop_day)

    #~~~~~~~~~~~~~~~~~~~
    # Get the input file
    #~~~~~~~~~~~~~~~~~~~
    [[ -e gem_output ]] && rm -rf gem_output
    saved_output_directory=${uxxx}_${runid}_${padded_start_year}_m${padded_start_month}_gem
    access gem_output $saved_output_directory

    # determine the chunking of output files by looking at a single file
    #   Note: we may want to add consideration for different output
    #       step methods
    gem_date=${chunk_start_date//-/}00
    output_files=$(ls gem_output/${gem_date}* )
    test_file=$( echo $output_files | awk '{print $1}' | xargs basename )
    test_step_identifier=$( echo $test_file | awk -F_ '{print $NF}' ) # split by '_' and get last entry
    if [[ $test_step_identifier == *n ]]; then
        # output files are created monthly and have suffixes ending with "${MONTH_NUM}n"
        output_step_method="monthly"
    elif [[ $test_step_identifier == *d ]]; then
        # output files are created daily ahd have suffixes ending with "${DAY_NUM}d"
        output_step_method="daily"
    else
        # output files are created with suffixes that represent the number of hours since the
        #   simulation started
        output_step_method="hourly"
    fi

    # get the length of model run, according to the output step method
    #   and determine first and last output files for this job
    runlength_days=$( days_between $chunk_start_date $chunk_stop_date )
    if [[ $output_step_method == "hourly" ]]; then
        runlength=$(( runlength_days * 24 ))
        firststep_file=${gem_date}_$(printf "%08d" 0)
        laststep_file=${gem_date}_$(printf "%08d" ${runlength})

        # we need to open files every n hours to get the desired vars
        if [[ $isgg -lt $isbeg ]] ; then
           outfreq=$(( isgg / 3600 ))
        else
           outfreq=$(( isbeg / 3600 ))
        fi
    elif [[ $output_step_method == "daily" ]]; then
        runlength=${runlength_days}
        fiststep_file=${gem_date}_$(printf "%08d" 0)d
        laststep_file=${gem_date}_$(printf "%08d" ${runlength})d
    elif [[ $output_step_method == "monthly" ]]; then
        runlength=${months}
        firststep_file=${gem_date}_$(printf "%08d" 0)n
        laststep_file=${gem_date}_$(printf "%08d" ${runlength})n
    fi

    # make sure we have workable dates
    # TODO: this needs to be generalized to support going across year boundaries
    dayofyear_start=$( conv_month_day_to_day_of_year $chunk_start_month $chunk_start_day )
    dayofyear_stop=$(  conv_month_day_to_day_of_year $chunk_stop_month $chunk_stop_day   )
    if (( dayofyear_start >= dayofyear_stop )) || (( runlength_days > 365 )); then
        bail "rpnfstd_2_cccma.sh: currently assumes it runs in chunks less than or a year and doesn't cross year boundaries!"
    fi

    # Determine the model grid from the last file
    modgrid=$(r.fstliste -izfst gem_output/${laststep_file} -nomvar TT -col 14)
    if [[ ${modgrid} == U ]] ; then
      # todo: parameter to control interpolation form GY to GU/GG grid
      setintx=lineair    #lineair or voisin or cubique
    else
      setintx=cubique
    fi

    # First obtain the grid descrption/masksoil variables
    if [[ $first_chunk == "yes" ]]; then
        thismnt=0
        monthly_convert $thismnt > ${workdir}/monthly_convert_$(printf "%02d" $thismnt)_job.log 2>&1
    fi

    # Run the file format conversion script in parallel, storing the PIDs so we can
    #   check the exit status of each parallel process
    set +x
    for mm in $(seq ${chunk_start_month} ${chunk_stop_month}) ; do
        monthly_convert $mm > ${workdir}/monthly_convert_$(printf "%02d" ${mm})_job.log 2>&1 &
        pids[${mm}]=$!
        sleep 3
    done
    echo "Monthly conversion tasks launched!"
    echo "  See monthly_convert_* logs in ${workdir} to monitor them"

    # Wait for each pid explicitly and check their exit status
    failures=""
    for mm in $(seq ${chunk_start_month} ${chunk_stop_month}); do
        wait ${pids[${mm}]} || failures="${failures} $mm"
    done
    if [[ -z ${failures} ]]; then
        echo "All conversion tasks completed successfully!"
        echo "  Model history files in CCCma format created"
    else
        echo "Failures detected!"
        for mm in ${failures}; do
            echo "===================== Output from conversion for month $mm ============================"
            cat ${workdir}/monthly_convert_$(printf "%02d" ${mm})_job.log
            echo ""
        done
        exit 1
    fi
    set -x

    first_chunk="no"
done
