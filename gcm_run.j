#!/bin/csh -f

#######################################################################
#                     Batch Parameters for Run Job
#######################################################################

#@BATCH_TIME@RUN_T
#@RUN_P
#@BATCH_JOBNAME@RUN_N
#@RUN_Q
#@BATCH_GROUP
#@BATCH_JOINOUTERR
#@BATCH_NAME -o gcm_run.o%j

#######################################################################
#                         System Settings
#######################################################################

umask 022

limit stacksize unlimited

#######################################################################
#           Architecture Specific Environment Variables
#######################################################################

setenv ARCH `uname`

if ($ARCH == Darwin) then
   set GSED = `which gsed`
   if ( "$GSED" != "" ) then
      set ISED = ( $GSED -i )
   else
      set ISED = ( sed -i.bak )
   endif
else
   set ISED = ( sed -i )
endif

setenv SITE             @SITE
setenv GEOSDIR          @GEOSDIR
setenv GEOSBIN          @GEOSBIN
setenv GEOSETC          @GEOSETC
setenv GEOSUTIL         @GEOSSRC

source $GEOSBIN/g5_modules
# We only prepend to DY/LD_LIBRARY_PATH if it exists
if ( $?@LD_LIBRARY_PATH_CMD ) then
   setenv @LD_LIBRARY_PATH_CMD "${@LD_LIBRARY_PATH_CMD}:${GEOSDIR}/lib"
else
   setenv @LD_LIBRARY_PATH_CMD "${GEOSDIR}/lib"
endif
# We only add BASEDIR to the @LD_LIBRARY_PATH_CMD if BASEDIR is defined (i.e., not running with Spack)
if ( $?BASEDIR ) then
    setenv @LD_LIBRARY_PATH_CMD "${@LD_LIBRARY_PATH_CMD}:${BASEDIR}/${ARCH}/lib"
    setenv PATH "${PATH}:${BASEDIR}/${ARCH}/bin"
endif

# Spack preserves macOS fallback paths under SPACK_DYLD_* because SIP strips DYLD_* from child processes.
if ( $?SPACK_DYLD_FALLBACK_LIBRARY_PATH ) then
    if ( $?DYLD_FALLBACK_LIBRARY_PATH ) then
        setenv DYLD_FALLBACK_LIBRARY_PATH "${SPACK_DYLD_FALLBACK_LIBRARY_PATH}:${DYLD_FALLBACK_LIBRARY_PATH}"
    else
        setenv DYLD_FALLBACK_LIBRARY_PATH "$SPACK_DYLD_FALLBACK_LIBRARY_PATH"
    endif
endif

setenv RUN_CMD "@RUN_CMD"

setenv GCMVER `cat $GEOSETC/.AGCM_VERSION`
echo   VERSION: $GCMVER

#######################################################################
#             Experiment Specific Environment Variables
#######################################################################


setenv  EXPID   @EXPID
setenv  EXPDIR  @EXPDIR
setenv  HOMDIR  @HOMDIR

setenv  RSTDATE @RSTDATE
setenv  GCMEMIP @GCMEMIP

#######################################################################
#             REMIP (chained replay) settings, see gcm_remip.setup
#######################################################################

setenv  REMIP      @REMIP
setenv  STARTDATE  @STARTDATE
setenv  ENDDATE    @ENDDATE
setenv  ANA_STREAM @ANASTREAM
setenv  REPLAYSRC  @REPLAYSRC
setenv  ANA_EXPID  "@ANAEXPID"
set     KEEPDATES = ( @KEEPDATES )
setenv  CATCH_SRC  "@CATCHSRC"
setenv  CATCH_ONLY @CATCHONLY

# CHAINED: the per-RSTDATE layout is shared by GCMEMIP and REMIP
set CHAINED = FALSE
if ( $GCMEMIP == TRUE || $REMIP == TRUE ) set CHAINED = TRUE

#######################################################################
#                          DSL configuration
#######################################################################

# ensure Python path is correct even when DSL is off because of a dependency in MAPLPy
if ( $?PYTHONPATH ) then
   setenv PYTHONPATH       ${PYTHONPATH}:${GEOSDIR}/lib/Python/
else
   setenv PYTHONPATH       ${GEOSDIR}/lib/Python/
endif
if ( $?USE_DSL ) then
   setenv FV3_DACEMODE BuildAndRun
   setenv GEOS_DSL_BACKEND UNSET
   # PYFV3 cannot currently support KJI backends, so force IJK
   setenv GEOS_DSL_PYFV3_BACKEND $GEOS_DSL_BACKEND:s/KJI/IJK/
   setenv GT_CACHE_ROOT ${EXPDIR}/.DSL_CACHE
   setenv GT4PY_COMPILE_OPT_LEVEL 3
   setenv NDSL_CONSTANTS GEOS
   setenv NDSL_LITERAL_PRECISION 32
   setenv NDSL_LOGLEVEL INFO
   setenv NDSL_UNSAFE_MODE True
   setenv PYTHONWARNINGS "ignore"
endif

#######################################################################
#                 Create Experiment Sub-Directories
#######################################################################

if (! -e $EXPDIR/restarts   ) mkdir -p $EXPDIR/restarts
if (! -e $EXPDIR/holding    ) mkdir -p $EXPDIR/holding
if (! -e $EXPDIR/archive    ) mkdir -p $EXPDIR/archive
if (! -e $EXPDIR/post       ) mkdir -p $EXPDIR/post
if (! -e $EXPDIR/plot       ) mkdir -p $EXPDIR/plot

if( $CHAINED == TRUE ) then
    if (! -e $EXPDIR/restarts/$RSTDATE ) mkdir -p $EXPDIR/restarts/$RSTDATE
    set SCRDIR_NAME = scratch.$RSTDATE
else
    set SCRDIR_NAME = scratch
endif

# Handling of TSE_TMPDIR
# ----------------------
#
# TSE_TMPDIR only exists at NCCS so first we check if it is defined

if ( $?TSE_TMPDIR ) then

   # Next, we might not want to always use TSE_TMPDIR as the scratch
   # if we need a permanent scratch directory for debugging or other
   # purposes. So we can set a flag USE_TSE_TMPDIR to TRUE if we want
   # and we default to TRUE

   set USE_TSE_TMPDIR = FALSE

   # If we want to use TSE_TMPDIR as the scratch, we create a scratch
   # directory under TSE_TMPDIR and link it to SCRDIR

   if ( $USE_TSE_TMPDIR == TRUE ) then

      # Finally, we should be careful as there is a possibility we
      # could collide if two runs use the same TSE_TMPDIR (for example
      # a packable job). So we use $SLURM_JOB_ID and, if defined,
      # $SLURM_ARRAY_TASK_ID to create a unique scratch directory

      set TSE_TMPDIR_NAME = $SLURM_JOB_ID
      if ( $?SLURM_ARRAY_TASK_ID ) then
         set TSE_TMPDIR_NAME = ${TSE_TMPDIR_NAME}_${SLURM_ARRAY_TASK_ID}
      endif

      setenv SCRDIR $TSE_TMPDIR/$TSE_TMPDIR_NAME/$SCRDIR_NAME

      if ( -e $EXPDIR/$SCRDIR_NAME || -l $EXPDIR/$SCRDIR_NAME ) /bin/rm -rf $EXPDIR/$SCRDIR_NAME
      if ( -e $SCRDIR ) /bin/rm -rf $SCRDIR
      mkdir -p $SCRDIR
      ln -s $SCRDIR $EXPDIR/$SCRDIR_NAME

   else

      # If USE_TSE_TMPDIR is FALSE, we create a scratch directory
      # as we did before under the experiment directory

      setenv SCRDIR $EXPDIR/$SCRDIR_NAME
      if (-e $SCRDIR ) /bin/rm -rf $SCRDIR
      mkdir -p $SCRDIR
   endif # USE_TSE_TMPDIR

else

   # If TSE_TMPDIR is not defined, we are not at NCCS and we have to
   # act as we did before and create a scratch directory under the
   # experiment directory

   setenv SCRDIR $EXPDIR/$SCRDIR_NAME
   if (-e $SCRDIR ) /bin/rm -rf $SCRDIR
   mkdir -p $SCRDIR

endif # is TSE_TMPDIR defined

cd $SCRDIR

#######################################################################
#                   Set Experiment Run Parameters
#######################################################################

set       NX  = `grep '^\s*NX:'             $HOMDIR/AGCM.rc | cut -d: -f2`
set       NY  = `grep '^\s*NY:'             $HOMDIR/AGCM.rc | cut -d: -f2`
set  AGCM_IM  = `grep '^\s*AGCM_IM:'        $HOMDIR/AGCM.rc | cut -d: -f2`
set  AGCM_JM  = `grep '^\s*AGCM_JM:'        $HOMDIR/AGCM.rc | cut -d: -f2`
set  AGCM_LM  = `grep '^\s*AGCM_LM:'        $HOMDIR/AGCM.rc | cut -d: -f2`
set  OGCM_IM  = `grep '^\s*OGCM\.IM_WORLD:' $HOMDIR/AGCM.rc | cut -d: -f2`
set  OGCM_JM  = `grep '^\s*OGCM\.JM_WORLD:' $HOMDIR/AGCM.rc | cut -d: -f2`

@COUPLED set  OGCM_LM  = `grep '^\s*OGCM\.LM:'       $HOMDIR/AGCM.rc | cut -d: -f2`
@COUPLED set       NX  = `grep '^\s*OGCM\.NX:'       $HOMDIR/AGCM.rc | cut -d: -f2`
@COUPLED set       NY  = `grep '^\s*OGCM\.NY:'       $HOMDIR/AGCM.rc | cut -d: -f2`

# Calculate number of cores/nodes for IOSERVER
# --------------------------------------------

set USE_IOSERVER      = @USE_IOSERVER
set NUM_OSERVER_NODES = `grep '^\s*IOSERVER_NODES:'  $HOMDIR/AGCM.rc | cut -d: -f2`
set NUM_BACKEND_PES   = `grep '^\s*NUM_BACKEND_PES:' $HOMDIR/AGCM.rc | cut -d: -f2`

# Check for Over-Specification of CPU Resources
# ---------------------------------------------
if ($?SLURM_NTASKS) then
   set  NCPUS = $SLURM_NTASKS
else if ($?PBS_NODEFILE) then
   set  NCPUS = `cat $PBS_NODEFILE | wc -l`
else
   set  NCPUS = NULL
endif

@ MODEL_NPES = $NX * $NY

if ($?SLURM_NTASKS_PER_NODE) then
   set NCPUS_PER_NODE = $SLURM_NTASKS_PER_NODE
else if ($?SLURM_CPUS_ON_NODE) then
   set NCPUS_PER_NODE = $SLURM_CPUS_ON_NODE
else if ($?PBS_NODEFILE) then
   # Get CPU count for the first node (assuming homogeneous cluster)
   set NCPUS_PER_NODE = `sort $PBS_NODEFILE | uniq -c | head -1 | awk '{print $1}'`
else
   # This is the default value if nothing is specified that is used
   # for desktops and laptops from gcm_setup
   set NCPUS_PER_NODE = @NCPUS_PER_NODE
endif

set NUM_MODEL_NODES=`echo "scale=6;($MODEL_NPES / $NCPUS_PER_NODE)" | bc | awk 'function ceil(x, y){y=int(x); return(x>y?y+1:y)} {print ceil($1)}'`

if ( $NCPUS != NULL ) then

   if ( $USE_IOSERVER == 1 ) then

      @ TOTAL_NODES = $NUM_MODEL_NODES + $NUM_OSERVER_NODES
      @ TOTAL_PES = $TOTAL_NODES * $NCPUS_PER_NODE

      if( $TOTAL_PES > $NCPUS ) then
         echo "CPU Resources are Over-Specified"
         echo "--------------------------------"
         echo "Allotted  NCPUs: $NCPUS"
         echo "Requested NCPUs: $TOTAL_PES"
         echo ""
         echo "Specified NX: $NX"
         echo "Specified NY: $NY"
         echo ""
         echo "Specified model nodes: $NUM_MODEL_NODES"
         echo "Specified oserver nodes: $NUM_OSERVER_NODES"
         echo "Specified cores per node: $NCPUS_PER_NODE"
         exit 1
      endif

   else

      @ TOTAL_PES = $MODEL_NPES

      if( $TOTAL_PES > $NCPUS ) then
         echo "CPU Resources are Over-Specified"
         echo "--------------------------------"
         echo "Allotted  NCPUs: $NCPUS"
         echo "Requested NCPUs: $TOTAL_PES"
         echo ""
         echo "Specified NX: $NX"
         echo "Specified NY: $NY"
         echo ""
         echo "Specified model nodes: $NUM_MODEL_NODES"
         echo "Specified cores per node: $NCPUS_PER_NODE"
         exit 1
      endif

   endif

else
   # This is for the desktop path

   @ TOTAL_PES = $MODEL_NPES

endif

#######################################################################
#                       GCMEMIP Setup
#######################################################################

if( $GCMEMIP == TRUE & ! -e $EXPDIR/restarts/$RSTDATE/cap_restart ) then

cd $EXPDIR/restarts/$RSTDATE

cp $HOMDIR/CAP.rc CAP.rc.orig
awk '{$1=$1};1' < CAP.rc.orig > CAP.rc

set year  = `echo $RSTDATE | cut -d_ -f1 | cut -b1-4`
set month = `echo $RSTDATE | cut -d_ -f1 | cut -b5-6`

# Copy Restarts from v11.5.2 REPLAY to MERRA-2
# ----------------------------------------------
ln -s /discover/nobackup/projects/gmao/geos_itv/sdrabenh/REMIP_Experiments/v11.5.2_L072_C180_M2_REMIP/restarts/restarts.e${year}${month}10_21z.tar .
tar -xvf restarts.e${year}${month}10_21z.tar --wildcards "*_internal_rst*"

# Regrid v11.5.2 Restarts
# ------------------------------------------------
set RSTID = `/bin/ls *catch* | /bin/grep -Po '^.*(?=\.\w+_rst\.)'`
set day   = `/bin/ls *catch* | /bin/grep -Po '(?<=\d{6})\d{2}(?=_21z)'`
$GEOSBIN/remap_restarts.py command_line -np -ymdh ${year}${month}${day}21 -grout C${AGCM_IM} -levsout ${AGCM_LM} -out_dir . -rst_dir . -expid $RSTID -bcvin NL3 -oceanin 1440x720 -in_bc_base /discover/nobackup/projects/gmao/bcs_shared/fvInput/ExtData/esm/tiles -newid regrid -nobkg -nolcv -bcvout @LSMBCS -rs 3 -oceanout @OCEANOUT -out_bc_base @BC_BASE

     set IMC = $AGCM_IM
if(     $IMC < 10 ) then
     set IMC = 000$IMC
else if($IMC < 100) then
     set IMC = 00$IMC
else if($IMC < 1000) then
     set IMC = 0$IMC
endif

set  chk_type = `ls -1 regrid.catch*_internal_rst.${year}${month}${day}_21z.nc4 | xargs /usr/bin/file -Lb --mime-type `
if( "$chk_type" =~ "application/octet-stream" ) set ext = bin
if( "$chk_type" =~ "application/x-hdf"        ) set ext = nc4

$GEOSBIN/stripname regrid.
$GEOSBIN/stripname .${year}${month}${day}_21z.$ext

# Create CAP.rc and cap_restart
# -----------------------------
set   nymd = ${year}${month}${day}
set   nhms = 210000
echo $nymd $nhms > cap_restart

set curmonth = $month
      @ count = 0
while( $count < 4 )
       set date  = `$GEOSBIN/tick $nymd $nhms 86400`
       set nymd  =  $date[1]
       set nhms  =  $date[2]
       set year  = `echo $nymd | cut -c1-4`
       set month = `echo $nymd | cut -c5-6`
       if( $curmonth != $month ) then
        set curmonth  = $month
             @ count  = $count + 1
       endif
end
set oldstring =  `grep '^\s*END_DATE:' CAP.rc`
set newstring =  "END_DATE: ${year}${month}01 210000"
/bin/mv CAP.rc CAP.tmp
cat CAP.tmp | sed -e "s?$oldstring?$newstring?g" > CAP.rc
/bin/rm CAP.tmp

endif

#######################################################################
#                         REMIP Setup
#######################################################################
# Start the chain from the GEOS-FP full restart (21z) of $ANA_STREAM at
# $STARTDATE, remapped to the experiment grid. The stream is chosen by
# gcm_remip.setup; the restart always comes from an FP stream, also when
# the replay source (REPLAYSRC) is ERA5.

if( $REMIP == TRUE & ! -e $EXPDIR/restarts/$RSTDATE/cap_restart ) then

set FP_ARCHIVE = /discover/nobackup/projects/gmao/geos_fp_arch
set FP_BC_BASE = /discover/nobackup/projects/gmao/bcs_shared/fvInput/ExtData/esm/tiles

cd $EXPDIR/restarts/$RSTDATE

cp $HOMDIR/CAP.rc CAP.rc.orig
awk '{$1=$1};1' < CAP.rc.orig > CAP.rc

set year  = `echo $STARTDATE | cut -b1-4`
set month = `echo $STARTDATE | cut -b5-6`
set day   = `echo $STARTDATE | cut -b7-8`
set hour  = 21

set SRC_DIR  = "${FP_ARCHIVE}/${ANA_STREAM}/rs/Y${year}/M${month}"
set TAR_FILE = "${ANA_STREAM}.rst.${year}${month}${day}_${hour}z.tar"
if ( ! -e "${SRC_DIR}/${TAR_FILE}" ) then
    echo "ERROR: Source archive not found at ${SRC_DIR}/${TAR_FILE}"
    exit 1
endif

set rst_files = ()
foreach comp ( achem cabc cabr caoc catch du fvcore gocart hemco lake landice moist ni openwater pchem seaicethermo ss su )
    set rst_files = ( $rst_files "${ANA_STREAM}.${comp}_internal_rst.${year}${month}${day}_${hour}z.nc4" )
end

tar -b 2048 -xf "${SRC_DIR}/${TAR_FILE}" --occurrence=1 $rst_files

# Remap the FP restarts to the experiment grid
# --------------------------------------------
set RSTID = `/bin/ls *catch_internal_rst* | /bin/grep -Po '^.*(?=\.\w+_rst\.)'`

$GEOSBIN/remap_restarts.py command_line -np \
    -ymdh ${year}${month}${day}${hour} \
    -grout C${AGCM_IM} \
    -levsout ${AGCM_LM} \
    -out_dir . \
    -rst_dir . \
    -expid $RSTID \
    -bcvin NL3 \
    -oceanin CS \
    -in_bc_base $FP_BC_BASE \
    -newid regrid \
    -nobkg \
    -nolcv \
    -bcvout @LSMBCS \
    -rs 3 \
    -oceanout @OCEANOUT \
    -out_bc_base @BC_BASE

set chk_type = `ls -1 regrid.catch_internal_rst.${year}${month}${day}_${hour}z.nc4 | xargs /usr/bin/file -Lb --mime-type `
set ext = bin
if ( "$chk_type" =~ *"application/x-hdf"* ) set ext = nc4

$GEOSBIN/stripname regrid.
$GEOSBIN/stripname .${year}${month}${day}_${hour}z.${ext}

# Replace the remapped catch with a spun-up catch (CATCH_SRC), if given
# ---------------------------------------------------------------------
if ( "$CATCH_SRC" != "" ) then
    if ( ! -e "$CATCH_SRC" ) then
        echo "ERROR: CATCH_SRC not found: $CATCH_SRC"
        exit 1
    endif
    /bin/cp -f $CATCH_SRC catch_internal_rst
    echo "catch_internal_rst replaced by $CATCH_SRC"
endif

# Drop the extracted FP source files and remap work directories
# -------------------------------------------------------------
/bin/rm -f ${ANA_STREAM}.*
/bin/rm -rf InData OutData upper_data

# Create CAP.rc and cap_restart
# -----------------------------
set nymd = ${year}${month}${day}
set nhms = 210000
echo $nymd $nhms > cap_restart

set oldstring =  `grep '^\s*END_DATE:' CAP.rc`
set newstring =  "END_DATE: ${ENDDATE} 210000"
/bin/mv CAP.rc CAP.tmp
cat CAP.tmp | sed -e "s?$oldstring?$newstring?g" > CAP.rc
/bin/rm CAP.tmp

endif

set GIGATRAJ  = `grep '^\s*GIGATRAJ_PARCELS_FILE:'     AGCM.rc | cut -d: -f2`

#######################################################################
#   Move to Scratch Directory and Copy RC Files from Home Directory
#######################################################################

cd $SCRDIR
/bin/rm -rf *
cp -f  $EXPDIR/RC/* .
cp     $EXPDIR/cap_restart .
cp     $EXPDIR/linkbcs .
if ($GIGATRAJ != "") then
   cp   $EXPDIR/$GIGATRAJ .
endif
cp -f  $HOMDIR/*.rc .
cp -f  $HOMDIR/*.nml .
cp -f  $HOMDIR/*.yaml .
cp     $GEOSBIN/bundleParser.py .

cp -f  $HOMDIR/RC.ww3/mod_def.* .
cp -f  $HOMDIR/RC.ww3/ww3*.nml .

# REMIP: after a failed segment, retry with a different tau_i2s
# -------------------------------------------------------------
if ( $REMIP == TRUE ) then
   set NRETRY = 0
   if ( -e $EXPDIR/restarts/$RSTDATE/retry ) set NRETRY = `cat $EXPDIR/restarts/$RSTDATE/retry`
   if ( $NRETRY > 0 ) sed -i "/gfdl_mp_nml/a tau_i2s = 300.00${NRETRY}" fvcore_layout.rc
endif

cat fvcore_layout.rc >> input.nml
if (-z input.nml) then
   echo "try cat for input.nml again"
   cat fvcore_layout.rc >> input.nml
endif
if (-z input.nml) then
   echo "input.nml is zero-length"
   exit 2
endif

@MOM6cp -f  $HOMDIR/MOM_input .
@MOM6cp -f  $HOMDIR/MOM_override .
@DATAATMcp -f  $HOMDIR/MOM_saltrestore .
@DATAATMcp -f  $HOMDIR/MOM_dataatm .
@CICE6cp -f  $HOMDIR/ice_in .

if( $CHAINED == TRUE ) then
    cp -f  $EXPDIR/restarts/$RSTDATE/cap_restart .
    cp -f  $EXPDIR/restarts/$RSTDATE/CAP.rc .
endif

# REMIP: replay and aerosol analyses come from the stream / source of this chain
# ------------------------------------------------------------------------------
if ( $REMIP == TRUE ) then
   # uncomment the replay block of this chain's source (tag in AGCM.rc: #ERA5 #M2 #M21C #FP #X_EXP)
   switch ( $REPLAYSRC )
      case ERA5:
         set RTAG = ERA5
         breaksw
      case MERRA2:
         set RTAG = M2
         breaksw
      case M21C:
         set RTAG = M21C
         breaksw
      case X_EXP:
         set RTAG = X_EXP
         breaksw
      default:
         set RTAG = FP
         breaksw
   endsw
   grep -q "^#${RTAG} " AGCM.rc
   if ( $status != 0 ) then
      echo "ERROR: no #${RTAG} replay lines in AGCM.rc for REPLAYSRC=$REPLAYSRC"
      exit 1
   endif
   sed -i -E -e "s?^#${RTAG} ??" -e 's?@ANA_EXPID?'${ANA_EXPID}'?g' AGCM.rc
   echo "REPLAY source ${REPLAYSRC}: uncommented #${RTAG} lines in AGCM.rc"
   sed -i -E -e 's?^(\s*RECORD_FREQUENCY:\s*).*?\1240000?' \
             -e 's?^(\s*RECORD_REF_DATE:\s*).*?\1'${STARTDATE}'?' \
             -e 's?^(\s*RECORD_REF_TIME:\s*).*?\1210000?' AGCM.rc
   echo "REMIP restart records: daily at 21z from ${STARTDATE}"
   grep -q '^\s*REPLAY_ANA_EXPID:' AGCM.rc
   if ( $status != 0 ) then
      echo "ERROR: REMIP needs an active REPLAY_ANA_EXPID in AGCM.rc (replay experiment)"
      exit 1
   endif
   if ( $REPLAYSRC == ERA5 ) then
      set ERA5_LOCATION = /discover/nobackup/projects/gmao/osse2/stage/era5
      sed -i -E -e 's?^(\s*REPLAY_ANA_EXPID:\s*).*?\1era5?' \
                -e 's?^(\s*REPLAY_ANA_LOCATION:\s*).*?\1'${ERA5_LOCATION}'?' \
                -e 's?^(\s*REPLAY_FILE:\s*).*?\1ana/L137/Y%y4/M%m2/era5-L137.ana.eta.%y4%m2%d2_%h2z.nc4?' \
                -e 's?^(\s*REPLAY_FILE_FREQUENCY:\s*).*?\121600?' \
                -e 's?^(\s*REPLAY_FILE_REFERENCE_TIME:\s*).*?\1000000?' AGCM.rc
   else if ( $REPLAYSRC == FP ) then
      sed -i -E -e 's?^(\s*REPLAY_ANA_EXPID:\s*).*?\1'${ANA_STREAM}'?' \
                -e 's?^(\s*REPLAY_ANA_LOCATION:\s*).*?\1/discover/nobackup/projects/gmao/geos_fp_arch/'${ANA_STREAM}'?' \
                -e 's?^(\s*REPLAY_FILE:\s*.*/)[^/.]+(\.ana\.eta)?\1'${ANA_STREAM}'\2?' AGCM.rc
   endif
endif

set END_DATE  = `grep '^\s*END_DATE:'     CAP.rc | cut -d: -f2`
set NUM_SGMT  = `grep '^\s*NUM_SGMT:'     CAP.rc | cut -d: -f2`
set FSEGMENT  = `grep '^\s*FCST_SEGMENT:' CAP.rc | cut -d: -f2`
set USE_SHMEM = `grep '^\s*USE_SHMEM:'    CAP.rc | cut -d: -f2`

#######################################################################
#              Create HISTORY Collection Directories
#######################################################################

set collections = ''
foreach line ("`cat HISTORY.rc`")
   set firstword  = `echo $line | awk '{print $1}'`
   set firstchar  = `echo $firstword | cut -c1`
   set secondword = `echo $line | awk '{print $2}'`

   if ( $firstword == "::" ) goto done

   if ( $firstchar != "#" ) then
      set collection  = `echo $firstword | sed -e "s/'//g"`
      set collections = `echo $collections $collection`
      if ( $secondword == :: ) goto done
   endif

   if ( $firstword == COLLECTIONS: ) then
      set collections = `echo $secondword | sed -e "s/'//g"`
   endif
end

done:
   foreach collection ( $collections )
      if (! -e $EXPDIR/$collection )         mkdir $EXPDIR/$collection
      if (! -e $EXPDIR/holding/$collection ) mkdir $EXPDIR/holding/$collection
   end

#######################################################################
#                        Link Boundary Datasets
#######################################################################
setenv BCSDIR    @BCSDIR
@DATAOCEANsetenv SSTDIR    @SSTDIR
setenv BCRSLV    @ATMOStag_@OCEANtag
@MOM5setenv SSTDIR  @COUPLEDIR/SST/MERRA2/${OGCM_IM}x${OGCM_JM}/v1
@MOM6setenv SSTDIR  @COUPLEDIR/SST/MERRA2/${OGCM_IM}x${OGCM_JM}/v1

#this is hard-wired for NAS for now - should make it more general
@DATAOCEANsetenv BCTAG `basename $BCSDIR`
@COUPLEDsetenv BCTAG `basename @COUPLEDIR/@OCNMODEL/${OGCM_IM}x${OGCM_JM}`
setenv EMISSIONS @EMISSIONS
chmod +x linkbcs

@GCMRUN_CATCHCNset LSM_CHOICE = `grep LSM_CHOICE:  AGCM.rc | cut -d':' -f2`
@GCMRUN_CATCHCNif ($LSM_CHOICE == 2) then
@GCMRUN_CATCHCN  grep -v "'CNFROOTC'" HISTORY.rc > Hist_tmp.rc && mv Hist_tmp.rc HISTORY.rc
@GCMRUN_CATCHCNendif
#######################################################################
#                  Setup executable
#######################################################################

@SINGULARITY_BUILD #######################################################################
@SINGULARITY_BUILD #             Settings for Singularity - EXPERIMENTAL
@SINGULARITY_BUILD #######################################################################
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Based on work on discover, to run you need to load the same compiler
@SINGULARITY_BUILD # and MPI to match those in the container. For example, if your container was
@SINGULARITY_BUILD # built with:
@SINGULARITY_BUILD #   GNU 11.2.0
@SINGULARITY_BUILD #   Intel Fortran 2021.6.0 (aka Intel oneAPI 2022.1.0)
@SINGULARITY_BUILD #   Intel MPI 2021.6.0 (aka Intel oneAPI 2022.1.0)
@SINGULARITY_BUILD # then you would need to load:
@SINGULARITY_BUILD #   source /usr/share/modules/init/csh
@SINGULARITY_BUILD #   module purge
@SINGULARITY_BUILD #   module load comp/gcc/11.2.0
@SINGULARITY_BUILD #   module load comp/intel/2021.6.0
@SINGULARITY_BUILD #   module load mpi/impi/2021.6.0
@SINGULARITY_BUILD #
@SINGULARITY_BUILD # And then also append ${GEOSDIR}/lib to LD_LIBRARY_PATH
@SINGULARITY_BUILD #   setenv LD_LIBRARY_PATH ${LD_LIBRARY_PATH}:${GEOSDIR}/lib
@SINGULARITY_BUILD #
@SINGULARITY_BUILD # For now we use the fact that on discover we can source g5_modules
@SINGULARITY_BUILD #
@SINGULARITY_BUILD # If you are using singularity, set the path to the singularity sandbox here
@SINGULARITY_BUILD setenv SINGULARITY_SANDBOX @SINGULARITY_SANDBOX
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Error out if SINGULARITY_SANDBOX is not set
@SINGULARITY_BUILD if( $SINGULARITY_SANDBOX == "" ) then
@SINGULARITY_BUILD    echo "ERROR: You must set SINGULARITY_SANDBOX to the path to your Singularity sandbox"
@SINGULARITY_BUILD    exit 3
@SINGULARITY_BUILD endif
@SINGULARITY_BUILD
@SINGULARITY_BUILD # If SINGULARITY_SANDBOX is non-empty, then run executable in singularity sandbox
@SINGULARITY_BUILD echo "We are running under Singularity"
@SINGULARITY_BUILD echo ""
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Load the Singularity module
@SINGULARITY_BUILD module load singularity
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Set Singularity Bind Paths. Note: These are dependent on where you are running.
@SINGULARITY_BUILD # By default, we'll assume you are running this script from NOBACKUP
@SINGULARITY_BUILD
@SINGULARITY_BUILD setenv REAL_BIND_PATH @REAL_BIND_PATH
@SINGULARITY_BUILD setenv BASE_BIND_PATH @BASE_BIND_PATH
@SINGULARITY_BUILD setenv BOUNDARY_DIR @BOUNDARY_DIR
@SINGULARITY_BUILD setenv SINGULARITY_BIND_PATH "-B ${NOBACKUP}:${NOBACKUP}:rw,${REAL_BIND_PATH}:${REAL_BIND_PATH}:rw,${BASE_BIND_PATH}:${BASE_BIND_PATH}:ro,${BOUNDARY_DIR}:${BOUNDARY_DIR}:ro"
@SINGULARITY_BUILD
@SINGULARITY_BUILD # If you are running from a different location, you will need to change the bind path
@SINGULARITY_BUILD # Also, note that often $NOBACKUP is, say, /discover/nobackup/username, but gcm_setup
@SINGULARITY_BUILD # will set GEOSDIR, GEOSBIN, etc. above to something like /gpfsm/dnbXX/username which
@SINGULARITY_BUILD # is the "real" physical path that /discover/nobackup/username is a symlink to.
@SINGULARITY_BUILD # You might need to change all the gpfsm paths to nobackup paths.
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Set a variable to encapsulate all Singularity details
@SINGULARITY_BUILD setenv SINGULARITY_RUN "singularity exec $SINGULARITY_BIND_PATH $SINGULARITY_SANDBOX"
@SINGULARITY_BUILD
@SINGULARITY_BUILD # Detect if GEOSgcm.x is in the experiment directory
@SINGULARITY_BUILD if (-e $EXPDIR/GEOSgcm.x) then
@SINGULARITY_BUILD    echo "Found GEOSgcm.x in $EXPDIR"
@SINGULARITY_BUILD
@SINGULARITY_BUILD    # If SINGULARITY_SANDBOX is non-empty and GEOSgcm.x is found in the experiment directory,
@SINGULARITY_BUILD    # force the use of GEOSgcm.x in the installation directory
@SINGULARITY_BUILD    if( $SINGULARITY_SANDBOX != "" ) then
@SINGULARITY_BUILD       echo "NOTE: Testing has shown Singularity only works when running with"
@SINGULARITY_BUILD       echo "      the GEOSgcm.x executable directly from the installation bin directory"
@SINGULARITY_BUILD       echo ""
@SINGULARITY_BUILD       echo "      So, we will *ignore* the local GEOSgcm.x and "
@SINGULARITY_BUILD       echo "      instead use $GEOSBIN/GEOSgcm.x"
@SINGULARITY_BUILD       echo ""
@SINGULARITY_BUILD    else
@SINGULARITY_BUILD       echo "Using GEOSgcm.x from $GEOSBIN"
@SINGULARITY_BUILD    endif
@SINGULARITY_BUILD    setenv GEOSEXE $GEOSBIN/GEOSgcm.x
@SINGULARITY_BUILD else
@SINGULARITY_BUILD    echo "Using GEOSgcm.x from $GEOSBIN"
@SINGULARITY_BUILD    setenv GEOSEXE $GEOSBIN/GEOSgcm.x
@SINGULARITY_BUILD endif

@NATIVE_BUILD if (-e $EXPDIR/GEOSgcm.x) then
@NATIVE_BUILD    echo "Copying $EXPDIR/GEOSgcm.x to $SCRDIR"
@NATIVE_BUILD    echo ""
@NATIVE_BUILD    /bin/cp $EXPDIR/GEOSgcm.x $SCRDIR/GEOSgcm.x
@NATIVE_BUILD else
@NATIVE_BUILD    echo "$EXPDIR/GEOSgcm.x not found. Please link or copy the executable to the experiment directory."
@NATIVE_BUILD    exit 4
@NATIVE_BUILD endif
@NATIVE_BUILD setenv GEOSEXE $SCRDIR/GEOSgcm.x

#######################################################################
#                         Get RESTARTS
#######################################################################

set rst_files      = `grep "RESTART_FILE"    AGCM.rc | grep -v VEGDYN | grep -v "#" | cut -d ":" -f1 | cut -d "_" -f1-2`
set rst_file_names = `grep "RESTART_FILE"    AGCM.rc | grep -v VEGDYN | grep -v "#" | cut -d ":" -f2`

set chk_files      = `grep "CHECKPOINT_FILE" AGCM.rc | grep -v "#" | cut -d ":" -f1 | cut -d "_" -f1-2`
set chk_file_names = `grep "CHECKPOINT_FILE" AGCM.rc | grep -v "#" | cut -d ":" -f2`

set monthly_chk_names = `cat $EXPDIR/HISTORY.rc | grep -v '^[\t ]*#' | sed -n 's/\([^\t ]\+\).monthly:[\t ]*1.*/\1/p' | sed 's/$/_rst/' `

set dummy = `echo $rst_file_names`
set rst_file_names = ''
set tile_rsts = (catch catchcn route lake landice openwater saltwater seaicethermo)

# check if it resarts by face
# ----------------------------------
set rst_by_face = NO
if( $CHAINED == TRUE ) then
   if(-e $EXPDIR/restarts/$RSTDATE/fvcore_internal_rst & -e $EXPDIR/restarts/$RSTDATE/fvcore_internal_face_1_rst) then
     echo "grid-based internal_rst and internal_face_x_rst should not co-exist"
     echo "please remove all *internal_rst except these tile-based restarts :"
     foreach rst ( $tile_rsts )
        echo ${rst}_internal_rst
     end
     exit 5
   endif
   if(-e $EXPDIR/restarts/$RSTDATE/fvcore_internal_face_1_rst) then
     set rst_by_face = YES
   endif
else
   if(-e $EXPDIR/fvcore_internal_rst & -e $EXPDIR/fvcore_internal_face_1_rst) then
     echo "grid-based internal_rst and internal_face_x_rst should not co-exist"
     echo "please remove all *internal_rst except these tile-based restarts :"
     foreach rst ( $tile_rsts )
        echo ${rst}_internal_rst
     end
     exit 5
   endif
   if(-e $EXPDIR/fvcore_internal_face_1_rst) then
     set rst_by_face = YES
   endif
endif

set Rbyface = `grep READ_RESTART_BY_FACE: AGCM.rc | grep -v "#" |  cut -d ":" -f2`
if ($rst_by_face == NO) then
  if ($Rbyface == YES)  then
     sed -i '/READ_RESTART_BY_FACE:/c\READ_RESTART_BY_FACE: NO' AGCM.rc
  endif
else
  # make sure num_readers is multiple of 6
  @ num_readers = `grep NUM_READERS: AGCM.rc | grep -v "#" |  cut -d ":" -f2`
  @ remainer = $num_readers % 6
  if ($remainer != 0) then
     sed -i '/NUM_READERS:/c\NUM_READERS: 6' AGCM.rc
  endif

  if ($Rbyface != YES)  then
     sed -i '/READ_RESTART_BY_FACE:/c\READ_RESTART_BY_FACE: YES' AGCM.rc
  endif
endif

set Wbyface = `grep WRITE_RESTART_BY_FACE: AGCM.rc | grep -v "#" |  cut -d ":" -f2`
if ($Wbyface == YES)  then
  # make sure num_readers is multiple of 6
  @ num_writers = `grep NUM_WRITERS: AGCM.rc | grep -v "#" |  cut -d ":" -f2`
  @ remainer = $num_writers % 6
  if ($remainer != 0) then
     sed -i '/NUM_WRITERS:/c\NUM_WRITERS: 6' AGCM.rc
  endif
endif
# Remove possible bootstrap parameters (+/-)
# ------------------------------------------
foreach rst ( $dummy )
  set length  = `echo $rst | awk '{print length($0)}'`
  set    bit  = `echo $rst | cut -c1`
  if(  "$bit" == "+" | \
       "$bit" == "-" ) set rst = `echo $rst | cut -c2-$length`
  set is_tile_rst = FALSE
  if ($rst_by_face == YES) then
     foreach tile_rst ($tile_rsts)
       if ( $rst =~ *$tile_rst* ) then
         set is_tile_rst = TRUE
         break
       endif
     end
  endif
  if ($is_tile_rst == FALSE & $rst_by_face == YES) then
    set part1 = `echo $rst:q | sed 's/_rst/ /g'`
      foreach n (1 2 3 4 5 6)
         set rst = ${part1}_face_${n}_rst
         set rst_file_names = `echo $rst_file_names $rst`
      end
  else
    set rst_file_names = `echo $rst_file_names $rst`
  endif
end

# WGCM runtime parameters
# -----------------------
set USE_WAVES = `grep '^\s*USE_WAVES:' AGCM.rc| cut -d: -f2`
set wavemodel = `cat WGCM.rc | grep "wave_model:" | cut -d "#" -f1 | cut -d ":" -f 2 | sed 's/\s//g'`
set wavewatch = 0
if (($USE_WAVES != 0) && ($wavemodel == "WW3") ) set wavewatch = 1

# Copy Restarts to Scratch Directory
# ----------------------------------
if( $CHAINED == TRUE ) then
    foreach rst ( $rst_file_names $monthly_chk_names )
      if(-e $EXPDIR/restarts/$RSTDATE/$rst ) cp $EXPDIR/restarts/$RSTDATE/$rst . &
    end
else
    foreach rst ( $rst_file_names $monthly_chk_names )
      if(-e $EXPDIR/$rst ) cp $EXPDIR/$rst . &
    end

    # WW3 restart file
    if( $wavewatch ) then
        set rst_ww3 = "restart.ww3"
        if(-e $EXPDIR/${rst_ww3} ) /bin/cp $EXPDIR/${rst_ww3} . &
    endif
endif
wait

@COUPLED /bin/mkdir INPUT
@COUPLED cp $EXPDIR/RESTART/* INPUT

# Copy and Tar Initial Restarts to Restarts Directory
# ---------------------------------------------------
set edate = e`cat cap_restart | cut -c1-8`_`cat cap_restart | cut -c10-11`z
set numrs = `/bin/ls -1 ${EXPDIR}/restarts/*${edate}* | wc -l`
if ( $REMIP == TRUE ) set numrs = 1
if($numrs == 0) then
   foreach rst ( $rst_file_names )
      if( -e $rst & ! -e ${EXPDIR}/restarts/$EXPID.${rst}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV} ) then
            cp $rst ${EXPDIR}/restarts/$EXPID.${rst}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV} &
      endif
   end
   wait
@COUPLED    cp -r $EXPDIR/RESTART ${EXPDIR}/restarts/RESTART.${edate}
   # WW3 restart file
   if( $wavewatch ) then
       set rst_ww3 = "restart.ww3"
       if( -e ${rst_ww3} ) cp ${rst_ww3}  ${EXPDIR}/restarts/$EXPID.${rst_ww3}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}
   endif
   cd $EXPDIR/restarts
      @DATAOCEAN tar cf  restarts.${edate}.tar $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}
      @COUPLED tar cvf  restarts.${edate}.tar $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV} RESTART.${edate}
     /bin/rm -rf `/bin/ls -d -1     $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}`
     @COUPLED /bin/rm -rf RESTART.${edate}
   cd $SCRDIR
endif

# If any restart is binary, set NUM_READERS to 1 so that
# +-style bootstrapping of missing files can occur in
# MAPL. pbinary cannot do this, but pnc4 can.
# ------------------------------------------------------
set found_binary = 0

foreach rst ( $rst_file_names )
   if (-e $rst) then
      set rst_type = `/usr/bin/file -Lb --mime-type $rst`
      if ( $rst_type =~ "application/octet-stream" ) then
         set found_binary = 1
      endif
   endif
end

if ($found_binary == 1) then
   /bin/mv AGCM.rc AGCM.tmp
   cat AGCM.tmp | sed -e "/^NUM_READERS/ s/\([0-9]\+\)/1/g" > AGCM.rc
   /bin/rm AGCM.tmp
endif


##################################################################
######
######         Perform multiple iterations of Model Run
######
##################################################################

@ counter    = 1
while ( $counter <= ${NUM_SGMT} )

/bin/rm -f  EGRESS

if( $CHAINED == TRUE ) then
    cp -f  $EXPDIR/restarts/$RSTDATE/CAP.rc .
else
    cp -f $HOMDIR/CAP.rc .
endif

/bin/mv CAP.rc CAP.rc.orig
awk '{$1=$1};1' < CAP.rc.orig > CAP.rc

# Set Time Variables for Current_(c), Ending_(e), and Segment_(s) dates
# ---------------------------------------------------------------------
set nymdc = `awk '{print $1}' cap_restart`
set nhmsc = `awk '{print $2}' cap_restart`
set nymde = `grep '^\s*END_DATE:' CAP.rc | cut -d: -f2 | awk '{print $1}'`
set nhmse = `grep '^\s*END_DATE:' CAP.rc | cut -d: -f2 | awk '{print $2}'`
set nymds = `grep '^\s*JOB_SGMT:' CAP.rc | cut -d: -f2 | awk '{print $1}'`
set nhmss = `grep '^\s*JOB_SGMT:' CAP.rc | cut -d: -f2 | awk '{print $2}'`

# Compute Time Variables at the Finish_(f) of current segment
# -----------------------------------------------------------
set nyear   = `echo $nymds | cut -c1-4`
set nmonth  = `echo $nymds | cut -c5-6`
set nday    = `echo $nymds | cut -c7-8`
set nhour   = `echo $nhmss | cut -c1-2`
set nminute = `echo $nhmss | cut -c3-4`
set nsec    = `echo $nhmss | cut -c5-6`
       @ dt = $nsec + 60 * $nminute + 3600 * $nhour + 86400 * $nday

set nymdf = $nymdc
set nhmsf = $nhmsc
set date  = `$GEOSBIN/tick $nymdf $nhmsf $dt`
set nymdf =  $date[1]
set nhmsf =  $date[2]
set year  = `echo $nymdf | cut -c1-4`
set month = `echo $nymdf | cut -c5-6`
set day   = `echo $nymdf | cut -c7-8`

     @  month = $month + $nmonth
while( $month > 12 )
     @  month = $month - 12
     @  year  = $year  + 1
end
     @  year  = $year  + $nyear
     @ nymdf  = $year * 10000 + $month * 100 + $day

if( $nymdf >  $nymde )    set nymdf = $nymde
if( $nymdf == $nymde )    then
    if( $nhmsf > $nhmse ) set nhmsf = $nhmse
endif

set yearc = `echo $nymdc | cut -c1-4`
set yearf = `echo $nymdf | cut -c1-4`

# For Non-Reynolds SST, Modify local CAP.rc Ending date if Finish time exceeds Current year boundary
# --------------------------------------------------------------------------------------------------
if( @OCEANtag != DE0360xPE0180 ) then
    if( $yearf > $yearc ) then
       @ yearf = $yearc + 1
       @ nymdf = $yearf * 10000 + 0101
        set oldstring = `grep '^\s*END_DATE:' CAP.rc`
        set newstring = "END_DATE: $nymdf $nhmsf"
        /bin/mv CAP.rc CAP.tmp
        cat CAP.tmp | sed -e "s?$oldstring?$newstring?g" > CAP.rc
    endif
endif

# Select proper AMIP GOCART Emission RC Files
# -------------------------------------------
if( ${EMISSIONS} == AMIP_EMISSIONS ) then
    set AMIP_EMISSIONS_DIRECTORY = $EXPDIR/RC/AMIP

    if( $AGCM_LM == 72 ) then
        cp ${AMIP_EMISSIONS_DIRECTORY}/*.rc .
        cp ${AMIP_EMISSIONS_DIRECTORY}/*.yaml .
    else
        set files = `/bin/ls -1 ${AMIP_EMISSIONS_DIRECTORY}/*.rc ${AMIP_EMISSIONS_DIRECTORY}/*.yaml`
        foreach file ($files)
          /bin/rm -f `basename $file`
          /bin/rm -f dummy
          cp $file dummy
          cat dummy | sed -e "s|/L72/|/L${AGCM_LM}/|g" | sed -e "s|z72|z${AGCM_LM}|g" > `basename $file`
        end
    endif

endif

# Set WW3 start date and time
# ---------------------------
if( $wavewatch ) then
    cp ww3_multi.nml ww3_multi.nml.orig
    awk '{$1=$1};1' < ww3_multi.nml.orig > ww3_multi.nml

    # set start date
    set oldstring =  `grep '^\s*DOMAIN%START' ww3_multi.nml`
    set newstring =  "DOMAIN%START = '${nymdc} ${nhmsc}'"

    /bin/mv ww3_multi.nml ww3_multi.nml.tmp
    cat ww3_multi.nml.tmp | sed -e "s?$oldstring?$newstring?g" > ww3_multi.nml
    /bin/rm ww3_multi.nml.tmp

    # set end date
    set oldstring =  `grep '^\s*DOMAIN%STOP' ww3_multi.nml`
    set newstring =  "DOMAIN%STOP = '${nymde} ${nhmse}'"

    /bin/mv ww3_multi.nml ww3_multi.nml.tmp
    cat ww3_multi.nml.tmp | sed -e "s?$oldstring?$newstring?g" > ww3_multi.nml
    /bin/rm ww3_multi.nml.tmp
endif

@COUPLED# gcm_setup will make sure AGCM.rc, MOM_override and CICE6 use a Ocean DT
@COUPLED# consistent with CAP.rc HEARTBEAT_DT. But a user might change the
@COUPLED# HEARTBEAT_DT in CAP.rc at run time, so we need to update the dt in
@COUPLED# the other files

@COUPLEDset HEARTBEAT_DT = `grep '^\s*HEARTBEAT_DT:' CAP.rc | cut -d: -f2 | awk '{print $1}'`

@COUPLED $ISED -e "s/OGCM_RUN_DT: [0-9]\+\(\.[0-9]\+\)\?/OGCM_RUN_DT: $HEARTBEAT_DT/g" AGCM.rc
@MOM5 $ISED -e "s/dt_cpld = [0-9]\+\(\.[0-9]\+\)\?,/dt_cpld = $HEARTBEAT_DT,/g" \
@MOM5        -e "s/dt_atmos = [0-9]\+\(\.[0-9]\+\)\?,/dt_atmos = $HEARTBEAT_DT,/g" MOM_override
@MOM6 $ISED -e "s/DT = [0-9]\+\(\.[0-9]\+\)\?/DT = $HEARTBEAT_DT/g" \
@MOM6        -e "s/DT_THERM = [0-9]\+\(\.[0-9]\+\)\?/DT_THERM = $HEARTBEAT_DT/g" MOM_override
@CICE6 $ISED -E "s/^([[:space:]]*dt[[:space:]]*=[[:space:]]*)[0-9]+(\.[0-9]+)?/\1${HEARTBEAT_DT}/" ice_in

if( $AGCM_LM  != 72 ) then
    set files = `/bin/ls  *.yaml`
    foreach file ($files)
      cp $file dummy
      cat dummy | sed -e "s|/L72/|/L${AGCM_LM}/|g" | sed -e "s|z72|z${AGCM_LM}|g" > $file
    end

endif

@MP_TURN_OFF_WSUB_EXTDATA# 1MOM and GFDL microphysics do not use WSUB_CLIM
@MP_TURN_OFF_WSUB_EXTDATA# -------------------------------------------------
@MP_TURN_OFF_WSUB_EXTDATA/bin/mv WSUB_ExtData.yaml WSUB_ExtData.tmp
@MP_TURN_OFF_WSUB_EXTDATAcat WSUB_ExtData.tmp | sed -e '/collection:/ s#WSUB_SWclim.*#/dev/null#' > WSUB_ExtData.yaml
@MP_TURN_OFF_WSUB_EXTDATA/bin/rm WSUB_ExtData.tmp

# Construct extdata.yaml list for all components based on RC files
# ----------------------------------------------------------------
$GEOSBIN/construct_extdata_yaml_list.py GEOS_ChemGridComp.rc

# Keep this due to MAPL expectation of an ExtData.rc file, but it is not actually used for anything
touch ExtData.rc

# Move GOCART to use RRTMGP Bands
# -------------------------------
set USE_RRTMGP_IRRAD = `grep -E '^\s*USE_RRTMGP_IRRAD:' AGCM.rc | cut -d: -f2 | awk '{print $1+0}'`
set USE_RRTMGP_SORAD = `grep -E '^\s*USE_RRTMGP_SORAD:' AGCM.rc | cut -d: -f2 | awk '{print $1+0}'`
if ( "$USE_RRTMGP_IRRAD" == "1" && "$USE_RRTMGP_SORAD" == "1" ) then
   set instance_files = `/bin/ls -1 *_instance*.rc`
   foreach instance ($instance_files)
      /bin/mv $instance $instance.tmp
      cat $instance.tmp | sed -E -e 's/(^|[^[:alnum:]_])RRTMG([^[:alnum:]_]|$)/\1RRTMGP\2/' > $instance
      /bin/rm $instance.tmp
   end
   echo "GOCART moved to RRTMGP bands"
else
   echo "GOCART stays on RRTMG bands (USE_RRTMGP_IRRAD=${USE_RRTMGP_IRRAD}, USE_RRTMGP_SORAD=${USE_RRTMGP_SORAD})"
endif

# Link Boundary Conditions for Appropriate Date
# ---------------------------------------------
setenv YEAR $yearc
./linkbcs

# Get proper ridge scheme GWD internal restart
# --------------------------------------------
if ( $rst_by_face == YES ) then
  echo "WARNING: The generated gwd_internal_face_x_rst are used"
  #foreach n (1 2 3 4 5 6)
    #/bin/rm gwd_internal_face_${n}_rst
    #/bin/cp @GWDRSDIR/gwd_internal_c${AGCM_IM}_face_${n} gwd_internal_face_${n}_rst
  #end
else
  if (! -e gwd_internal_rst) then
    echo "WARNING: gwd_internal_rst not found. Setting NCAR_NRDG to 0"
    # Now, if the user has already set an NCAR_NRDG value, we need to
    # change it to 0. If they haven't set it, we need to add it to the
    # AGCM.rc file.
    if ( `grep -c "NCAR_NRDG:" AGCM.rc` == 0 ) then
      echo "NCAR_NRDG: 0" >> AGCM.rc
    else
      sed -i '/NCAR_NRDG:/c\NCAR_NRDG: 0' AGCM.rc
    endif
  endif
endif

if (! -e tile.bin) then
$GEOSBIN/binarytile.x tile.data tile.bin
endif

# If running in dual ocean mode, link sst and fraci data here
#set yy  = `cat cap_restart | cut -c1-4`
#echo $yy
#ln -sf $SSTDIR/dataoceanfile_MERRA2_SST.${OGCM_IM}x${OGCM_JM}.${yy}.data sst.data
#ln -sf $SSTDIR/dataoceanfile_MERRA2_ICE.${OGCM_IM}x${OGCM_JM}.${yy}.data fraci.data

@CICE6 #detect existence of certain fields in CICE6 restart
@CICE6 ncdump -h INPUT/iced.nc | grep 'apnd' > /dev/null
@CICE6 if( $status == 0 ) then
@CICE6    echo 'pond state in restart, turn on restart flag if not already'
@CICE6    $ISED -E 's/^[[:space:]]*restart_pond_lvl[[:space:]]*=[[:space:]]*\.false\./    restart_pond_lvl  = .true./' ice_in
@CICE6 else
@CICE6    echo 'pond state NOT in restart, turn off restart flag if already on'
@CICE6    $ISED -E 's/^[[:space:]]*restart_pond_lvl[[:space:]]*=[[:space:]]*\.true\./    restart_pond_lvl  = .false./' ice_in
@CICE6 endif

# Test Openwater Restart for Number of tiles correctness
# ------------------------------------------------------

if ( -x $GEOSBIN/rs_numtiles.x ) then

   set N_OPENW_TILES_EXPECTED = `grep '^\s*0' tile.data | wc -l`
   @SINGULARITY_BUILD set N_OPENW_TILES_FOUND = `$RUN_CMD 1 $SINGULARITY_RUN $GEOSBIN/rs_numtiles.x openwater_internal_rst | grep Total | awk '{print $NF}'`
   @NATIVE_BUILD set N_OPENW_TILES_FOUND = `$RUN_CMD 1 $GEOSBIN/rs_numtiles.x openwater_internal_rst | grep Total | awk '{print $NF}'`

   if ( $N_OPENW_TILES_EXPECTED != $N_OPENW_TILES_FOUND ) then
      echo "Error! Found $N_OPENW_TILES_FOUND tiles in openwater. Expect to find $N_OPENW_TILES_EXPECTED tiles."
      echo "Your restarts are probably for a different ocean."
      exit 7
   endif

endif

# Check for MERRA2OX Consistency
# ------------------------------

# The MERRA2OX pchem file is only valid until 202608, so this is a first
# attempt at a check to make sure you aren't using it and are past the date

# Check for MERRA2OX by looking at AGCM.rc
set PCHEM_CLIM_YEARS = `awk '/pchem_clim_years/ {print $2}' AGCM.rc`

# If it is 48, we are using MERRA2OX
if ( $PCHEM_CLIM_YEARS == 48 ) then

   # Grab the date from cap_restart
   set YEARMON = `cat cap_restart | cut -c1-6`

   # Set a magic date
   set MERRA2OX_END_DATE = "202608"

   # String comparison seems to work here...
   if ( $YEARMON > $MERRA2OX_END_DATE ) then
      echo "You seem to be using MERRA2OX pchem species file, but your simulation date [${YEARMON}] is after 202608. This file is only valid until this time."
      exit 8
   endif
endif

# Environment variables for MPI, etc
# ----------------------------------

@SETENVS

@MPT_SHEPHERD

# Run bundleParser.py
#---------------------
python3 bundleParser.py

# If REPLAY, link necessary forcing files
# ---------------------------------------
set  REPLAY_MODE = `grep '^\s*REPLAY_MODE:' AGCM.rc | cut -d: -f2`
if( $REPLAY_MODE == 'Exact' | $REPLAY_MODE == 'Regular' ) then

     set ANA_EXPID    = `grep '^\s*REPLAY_ANA_EXPID:'    AGCM.rc | cut -d: -f2`
     set ANA_LOCATION = `grep '^\s*REPLAY_ANA_LOCATION:' AGCM.rc | cut -d: -f2`

     set REPLAY_FILE        = `grep '^\s*REPLAY_FILE:'   AGCM.rc | cut -d: -f2`
     set REPLAY_FILE09      = `grep '^\s*REPLAY_FILE09:' AGCM.rc | cut -d: -f2`
     set REPLAY_FILE_TYPE   = `echo $REPLAY_FILE           | cut -d"/" -f1 | grep -v %`
     set REPLAY_FILE09_TYPE = `echo $REPLAY_FILE09         | cut -d"/" -f1 | grep -v %`

     # Modify GAAS_GridComp_ExtData and Link REPLAY files
     # ---------------------------------------------
     /bin/mv -f GAAS_GridComp_ExtData.yaml GAAS_GridComp_ExtData.yaml.tmpl
     cat GAAS_GridComp_ExtData.yaml.tmpl | sed -e "s?das.aod_?chem/Y%y4/M%m2/${ANA_EXPID}.aod_?g" > GAAS_GridComp_ExtData.yaml

     /bin/ln -sf ${ANA_LOCATION}/chem .
     /bin/ln -sf ${ANA_LOCATION}/${REPLAY_FILE_TYPE} .
     /bin/ln -sf ${ANA_LOCATION}/${REPLAY_FILE09_TYPE} .

     # ERA5 replay: the analyses must be staged on disk readable from the
     # compute nodes (not /css); stop before the model starts if any is missing
     # -------------------------------------------------------------------------
     if ( "$ANA_EXPID" =~ *era5* ) then
        $GEOSBIN/check_era5.sh $ANA_LOCATION ./cap_restart ./CAP.rc
        if ( $status != 0 ) then
           echo "ERA5 analyses are not staged locally; stopping before the model starts"
           exit 1
        endif
     endif

endif

# Establish safe default number of OpenMP threads
# -----------------------------------------------
@MIT # ---------------------------------------------------
@MIT # For MITgcm restarts - before running GEOSgcm.x
@MIT # ---------------------------------------------------
@MIT
@MIT # set time interval for segment in seconds
@MIT
@MIT set yearc  = `echo $nymdc | cut -c1-4`
@MIT set monthc = `echo $nymdc | cut -c5-6`
@MIT set dayc   = `echo $nymdc | cut -c7-8`
@MIT set hourc  = `echo $nhmsc | cut -c1-2`
@MIT set minutec = `echo $nhmsc | cut -c3-4`
@MIT set secondc = `echo $nhmsc | cut -c5-6`
@MIT
@MIT set yearf  = `echo $nymdf | cut -c1-4`
@MIT set monthf = `echo $nymdf | cut -c5-6`
@MIT set dayf   = `echo $nymdf | cut -c7-8`
@MIT set hourf  = `echo $nhmsf | cut -c1-2`
@MIT set minutef = `echo $nhmsf | cut -c3-4`
@MIT set secondf = `echo $nhmsf | cut -c5-6`
@MIT
@MIT set yearf = `echo $nymdf | cut -c1-4`
@MIT
@MIT set time1 = `date -u -d "${yearc}-${monthc}-${dayc}T${hourc}:${minutec}:${secondc}" "+%s"`
@MIT set time2 = `date -u -d "${yearf}-${monthf}-${dayf}T${hourf}:${minutef}:${secondf}" "+%s"`
@MIT
@MIT      @ mitdt = $time2 - $time1
@MIT echo "Segment time: $mitdt"
@MIT
@MIT
@MIT # Set-up MITgcm run directory
@MIT if (! -e mitocean_run) mkdir -p mitocean_run
@MIT cd mitocean_run
@MIT
@MIT # link mit configuration and initialization files
@MIT ln -sf $EXPDIR/mit_input/* .
@MIT # link mitgcm restarts if exist
@MIT /bin/ln -sf $EXPDIR/restarts/pic* .
@MIT # make an archive folder for mitgcm run
@MIT mkdir $EXPDIR/mit_output
@MIT
@MIT # Calculate segment time steps
@MIT set mit_nTimeSteps = `cat ${SCRDIR}/AGCM.rc | grep OGCM_RUN_DT: | cut -d: -f2 | tr -s " " | cut -d" " -f2`
@MIT @ mit_nTimeSteps = ${mitdt} / $mit_nTimeSteps
@MIT
@MIT #change namelist variables in data - nTimeSteps, chkptFreq and monitorFreq
@MIT sed -i "s/nTimeSteps.*/nTimeSteps       = ${mit_nTimeSteps},/" data
@MIT sed -i "s/chkptFreq.*/chkptFreq        = ${mitdt}.0,/" data
@MIT sed -i "s/pChkptFreq.*/pChkptFreq        = ${mitdt}.0,/" data
@MIT # get nIter0
@MIT
@MIT if (! -e ${EXPDIR}/restarts/MITgcm_restart_dates.txt ) then
@MIT   set nIter0 = `grep nIter0 data | tr -s " " | cut -d"=" -f2 | cut -d"," -f1 | awk '{$1=$1;print}'`
@MIT else
@MIT   set nIter0 = `grep "$nymdc $nhmsc" ${EXPDIR}/restarts/MITgcm_restart_dates.txt | cut -d" " -f5`
@MIT   if ( $nIter0 == "" ) then
@MIT     echo "No ocean restart file for $nymdc $nhmsc, exiting"
@MIT     echo "If this is a new initialized experiment, delete:"
@MIT     echo "${EXPDIR}/restarts/MITgcm_restart_dates.txt"
@MIT     echo "and restart"
@MIT     exit 9
@MIT   else
@MIT     sed -i "s/nIter0.*/ nIter0           = ${nIter0},/" data
@MIT   endif
@MIT endif
@MIT
@MIT cd ..
@MIT # ---------------------------------------------------
@MIT # End MITgcm restarts - before running GEOSgcm.x
@MIT # ---------------------------------------------------

# Set OMP_NUM_THREADS
# -------------------
setenv OMP_NUM_THREADS 1
if ($OMP_NUM_THREADS > 1) then
  setenv OMP_STACKSIZE 16M
  setenv KMP_AFFINITY compact
  echo OMP_STACKSIZE    $OMP_STACKSIZE
  echo KMP_AFFINITY     $KMP_AFFINITY
  ./strip GWD_GridComp.rc
  sed -i -e "s|FALSE|TRUE|g" GWD_GridComp.rc
endif
echo OMP_NUM_THREADS $OMP_NUM_THREADS

# Run GEOSgcm.x
# -------------
if( $USE_SHMEM == 1 ) $GEOSBIN/RmShmKeys_sshmpi.csh >& /dev/null

if( $USE_IOSERVER == 1 ) then
   set IOSERVER_OPTIONS = "--npes_model $MODEL_NPES --nodes_output_server $NUM_OSERVER_NODES"
   set IOSERVER_EXTRA   = "--oserver_type multigroup --npes_backend_pernode $NUM_BACKEND_PES"
else
   set IOSERVER_OPTIONS = ""
   set IOSERVER_EXTRA   = ""
endif

@SINGULARITY_BUILD @OCEAN_PRELOAD $RUN_CMD $TOTAL_PES $SINGULARITY_RUN $GEOSEXE $IOSERVER_OPTIONS $IOSERVER_EXTRA --logging_config 'logging.yaml'
@NATIVE_BUILD @OCEAN_PRELOAD @SEVERAL_TRIES $RUN_CMD $TOTAL_PES $GEOSEXE $IOSERVER_OPTIONS $IOSERVER_EXTRA --logging_config 'logging.yaml'

# Capture the return code from GEOSgcm.x
# --------------------------------------
set run_status = $status

if ($run_status != 0) then
   echo "GEOSgcm.x failed with return code $run_status"
   if ( $REMIP == TRUE ) then
      set NR = 0
      if ( -e $EXPDIR/restarts/$RSTDATE/retry ) set NR = `cat $EXPDIR/restarts/$RSTDATE/retry`
      @ NR = $NR + 1
      if ( $NR <= 3 ) then
         echo $NR > $EXPDIR/restarts/$RSTDATE/retry
         echo "REMIP: resubmitting $RSTDATE with retry $NR"
         cd $HOMDIR
         @BATCH_CMD $HOMDIR/gcm_run.j$RSTDATE
      endif
   endif
   exit $run_status
endif

if( $USE_SHMEM == 1 ) $GEOSBIN/RmShmKeys_sshmpi.csh >& /dev/null

if( -e EGRESS ) then
   set rc = 0
else
   echo "EGRESS file not found, GEOSgcm.x likely failed"
   exit 10
endif
echo GEOSgcm Run Status: $rc

# Reset OpenMP Threads to 1
setenv OMP_NUM_THREADS 1
./strip GWD_GridComp.rc
sed -i -e "s|TRUE|FALSE|g" GWD_GridComp.rc

@MIT # ---------------------------------------------------
@MIT # For MITgcm restarts - after running GEOSgcm.x
@MIT # ---------------------------------------------------
@MIT
@MIT set STEADY_STATE_OCEAN=`grep STEADY_STATE_OCEAN AGCM.rc | cut -d':' -f2 | tr -d " "`
@MIT
@MIT # update ocean only if activated. Otherwize use the same pickups (passive ocean).
@MIT if ( ${STEADY_STATE_OCEAN} != 0 ) then
@MIT
@MIT   if ( ${rc} == 0 ) then
@MIT
@MIT     # Update nIter0 for next segment
@MIT     set znIter00 = `echo $nIter0 | awk '{printf("%010d",$1)}'`
@MIT     @ nIter0 = $nIter0 + $mit_nTimeSteps
@MIT     set znIter0 = `echo $nIter0 | awk '{printf("%010d",$1)}'`
@MIT
@MIT     # to update MITgcm restart list file
@MIT     sed -i "/${nIter0}/d" ${EXPDIR}/restarts/MITgcm_restart_dates.txt
@MIT     echo "Date_GEOS5 $nymdf $nhmsf NITER0_MITgcm ${nIter0}" >> ${EXPDIR}/restarts/MITgcm_restart_dates.txt
@MIT
@MIT     /bin/mv $SCRDIR/mitocean_run/STDOUT.0000 $EXPDIR/mit_output/STDOUT.${znIter00}
@MIT
@MIT   endif
@MIT
@MIT   cd $SCRDIR/mitocean_run
@MIT
@MIT   # Check existance of roling pickups
@MIT   set nonomatch rp =  ( pickup*ckptA* )
@MIT   echo $rp
@MIT   # Rename and move them if exist
@MIT   if ( -e $rp[1] ) then
@MIT     set timeStepNumber=`cat pickup.ckptA.meta | grep timeStepNumber | tr -s " " | cut -d" " -f5 | awk '{printf("%010d",$1)}'`
@MIT     foreach fname ( pickup*ckptA* )
@MIT       set bname = `echo ${fname} | cut -d "." -f1 | cut -d "/" -f2`
@MIT       set aname = `echo ${fname} | cut -d "." -f3`
@MIT       echo $EXPDIR/restarts/${bname}.${timeStepNumber}.${aname}
@MIT       /bin/mv ${fname} $EXPDIR/restarts/${bname}.${timeStepNumber}.${aname}
@MIT     end
@MIT   endif
@MIT
@MIT   # Check existance of permanent pickups
@MIT   set nonomatch pp =  ( pickup* )
@MIT   echo $pp
@MIT   # Move them if exist
@MIT   if ( -e $pp[1] ) then
@MIT     foreach fname ( pickup* )
@MIT       if ( ! -e $EXPDIR/restarts/${fname} ) /bin/mv ${fname} $EXPDIR/restarts/${fname}
@MIT     end
@MIT   endif
@MIT
@MIT   /bin/mv T.* $EXPDIR/mit_output/
@MIT   /bin/mv S.* $EXPDIR/mit_output/
@MIT   /bin/mv U.* $EXPDIR/mit_output/
@MIT   /bin/mv V.* $EXPDIR/mit_output/
@MIT   /bin/mv W.* $EXPDIR/mit_output/
@MIT   /bin/mv PH* $EXPDIR/mit_output/
@MIT   /bin/mv Eta.* $EXPDIR/mit_output/
@MIT
@MIT   /bin/mv AREA.* $EXPDIR/mit_output/
@MIT   /bin/mv HEFF.* $EXPDIR/mit_output/
@MIT   /bin/mv HSNOW.* $EXPDIR/mit_output/
@MIT   /bin/mv UICE.* $EXPDIR/mit_output/
@MIT   /bin/mv VICE.* $EXPDIR/mit_output/
@MIT
@MIT   #copy mit output to mit_output
@MIT   foreach i (`grep -i filename data.diagnostics  | grep "^ " | cut -d"=" -f2 | cut -d"'" -f2 | awk '{$1=$1;print}'`)
@MIT    /bin/mv ${i}* $EXPDIR/mit_output/
@MIT   end
@MIT
@MIT   foreach i (`grep -i stat_fName data.diagnostics | grep "^ " | cut -d"=" -f2 | cut -d"'" -f2 | awk '{$1=$1;print}'`)
@MIT    /bin/mv ${i}* $EXPDIR/mit_output/
@MIT   end
@MIT
@MIT   cd $SCRDIR
@MIT
@MIT endif
@MIT
@MIT # ---------------------------------------------------
@MIT # End MITgcm restarts - after running GEOSgcm.x
@MIT # ---------------------------------------------------


#######################################################################
#   Rename Final Checkpoints => Restarts for Next Segment and Archive
#        Note: cap_restart contains the current NYMD and NHMS
#######################################################################

set edate  = e`awk '{print $1}' cap_restart`_`awk '{print $2}' cap_restart | cut -c1-2`z

@COUPLED cp -r RESTART ${EXPDIR}/restarts/RESTART.${edate}
@COUPLED cp RESTART/* INPUT

# Move Intermediate Checkpoints to RESTARTS directory
# ---------------------------------------------------
if ( $REMIP == TRUE ) then
   # REMIP: give intermediate (dated) checkpoints full restart names so that
   # the KEEPDATES handling below can find them by date
   set nonomatch
   set intermediate_checkpoints = ( *_checkpoint.* )
   unset nonomatch
   if ( -e "$intermediate_checkpoints[1]" ) then
      foreach checkpoint ($intermediate_checkpoints)
         set chk_type = `/usr/bin/file -Lb --mime-type $checkpoint`
         if ( "$chk_type" =~ *"application/octet-stream"* ) then
            set ext = bin
         else
            set ext = nc4
         endif
         # e.g. fvcore_internal_checkpoint.20251129_2100z.nc4 -> HHMMz becomes HHz
         set raw_date  = `echo $checkpoint | awk -F. '{print $(NF-1)}'`
         set file_date = `echo $raw_date | sed 's/[0-9][0-9]z$/z/'`
         set chk_base  = `echo $checkpoint | awk -F. '{print $1}'`
         set rst_base  = `echo $chk_base | sed 's/_checkpoint$/_rst/'`
         /bin/mv -f $checkpoint ${EXPDIR}/restarts/${EXPID}.${rst_base}.e${file_date}.${GCMVER}.${BCTAG}_${BCRSLV}.${ext}
      end
   endif
else
   set   checkpoints  =    `/bin/ls -1 *_checkpoint.*`
   if( $#checkpoints != 0 ) /bin/mv -f *_checkpoint.* ${EXPDIR}/restarts
endif


# Rename Final Checkpoints for Archive
# ------------------------------------
    set checkpoints = `/bin/ls -1 *_checkpoint`
foreach checkpoint ($checkpoints)
        set   chk_type = `/usr/bin/file -Lb --mime-type $checkpoint`
            if ( $chk_type =~ "application/octet-stream" ) then
                  set ext  = bin
            else
                  set ext  = nc4
            endif
       /bin/mv            $checkpoint      $EXPID.${checkpoint}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.$ext
       $GEOSBIN/stripname _checkpoint _rst $EXPID.${checkpoint}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.$ext
end


# Remove Initial RESTARTS
# -----------------------
set restarts = `/bin/ls -1 *_rst`
/bin/rm -f $restarts


# Copy Renamed Final Checkpoints to RESTARTS directory
# ----------------------------------------------------
    set  restarts = `/bin/ls -1 $EXPID.*_rst.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.*`
foreach  restart ($restarts)
cp $restart ${EXPDIR}/restarts &
end
wait

# Remove EXPID from RESTART name
# ------------------------------
    set  restarts = `/bin/ls -1 $EXPID.*_rst.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.*`
foreach  restart ($restarts)
$GEOSBIN/stripname $EXPID. '' $restart
end

# Remove DATE and VERSION Stamps from RESTART name
# ------------------------------------------------
    set  restarts = `/bin/ls -1 *_rst.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.*`
foreach  restart ($restarts)
$GEOSBIN/stripname .${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.\* '' $restart
end

# WW3 restarts - assumes that there is at least one NEW restart file
# ------------------------------------------------------------------
if( $wavewatch ) then

    set ww3checkpoint  = `/bin/ls -1 restart[0-9][0-9][0-9].ww3 | sort -n | tail -n 1`
    set rst_ww3 = "restart.ww3"
    if ( $#ww3checkpoint != 0 ) /bin/mv -f $ww3checkpoint $rst_ww3
    cp $rst_ww3 ${EXPDIR}/restarts/$EXPID.${rst_ww3}.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.bin

    # remove intermediate restarts
    set ww3checkpoint  = `/bin/ls -1 restart[0-9][0-9][0-9].ww3 | sort -n | tail -n 1`
    if ( $#ww3checkpoint != 0 ) /bin/rm  ./restart[0-9][0-9][0-9].ww3
endif

# TAR ARCHIVED RESTARTS
# ---------------------
cd $EXPDIR/restarts
if( $FSEGMENT == 00000000 & $REMIP != TRUE ) then
        @DATAOCEAN tar cf  restarts.${edate}.tar $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.*
        @COUPLED tar cvf  restarts.${edate}.tar $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.* RESTART.${edate}
     /bin/rm -rf `/bin/ls -d -1     $EXPID.*.${edate}.${GCMVER}.${BCTAG}_${BCRSLV}.*`
        @COUPLED /bin/rm -rf RESTART.${edate}
endif

# REMIP: keep only the 21z restarts listed in KEEPDATES (tarred), drop the rest
# -----------------------------------------------------------------------------
if ( $REMIP == TRUE ) then
   set dd   = $nymdc
   set dend = `awk '{print $1}' $SCRDIR/cap_restart`
   while ( $dd < $dend )
      set dt2 = `$GEOSBIN/tick $dd 210000 86400`
      set dd  = $dt2[1]
      if ( $CATCH_ONLY == 1 ) then
         set nonomatch
         set cf = ( $EXPID.catch_internal_rst.e${dd}_21z.* )
         unset nonomatch
         if ( -e "$cf[1]" ) then
            mkdir -p $EXPDIR/restarts/catch
            /bin/mv $cf[1] $EXPDIR/restarts/catch/
         endif
      endif
      set nonomatch
      set flist = ( $EXPID.*.e${dd}_21z.* )
      unset nonomatch
      if ( -e "$flist[1]" ) then
         set keepit = 0
         foreach k ( $KEEPDATES )
            if ( $k == $dd ) set keepit = 1
         end
         if ( $keepit == 1 ) tar cf restarts.e${dd}_21z.tar $flist
         /bin/rm -f $flist
      endif
   end
   find . -maxdepth 1 -name "${EXPID}.*.e*z.*" ! -name "*_21z.*" -delete
endif


#######################################################################
#               Move HISTORY Files to Holding Directory
#######################################################################

# Move current files to /holding
# ------------------------------
cd $SCRDIR
foreach collection ( $collections )
   /bin/mv `/bin/ls -1 *.${collection}.*` $EXPDIR/holding/$collection
end

@COUPLED # MOM-Specific Output Files
@COUPLED # -------------------------
@MOM5 set dsets="ocean_month"
@MOM6 set dsets="ocean_state prog_z sfc_ave forcing"
@MOM5  foreach dset ( $dsets )
@MOM5  set num = `/bin/ls -1 $dset.nc | wc -l`
@MOM5  if($num != 0) then
@MOM5     if(! -e $EXPDIR/MOM_Output) mkdir -p $EXPDIR/MOM_Output
@MOM5     /bin/mv $SCRDIR/$dset.nc $EXPDIR/MOM_Output/$dset.${edate}.nc
@MOM5  endif
@MOM5  end
@MOM6  foreach dset ( $dsets )
@MOM6  set num = `/bin/ls -1 $dset.nc | wc -l`
@MOM6  if($num != 0) then
@MOM6     if(! -e $EXPDIR/MOM_Output) mkdir -p $EXPDIR/MOM_Output
@MOM6     /bin/mv $SCRDIR/$dset.nc $EXPDIR/MOM_Output/$dset.${edate}.nc
@MOM6  endif
@MOM6  end

@CICE6 # CICE6-Specific Output Files
@CICE6 # -------------------------
@CICE6 set dsets="iceh"
@CICE6 foreach dset ( $dsets )
@CICE6  set num = `/bin/ls -1 $dset.*.nc | wc -l`
@CICE6  if($num != 0) then
@CICE6     if(! -e $EXPDIR/CICE_Output) mkdir -p $EXPDIR/CICE_Output
@CICE6     /bin/mv $SCRDIR/$dset.*.nc $EXPDIR/CICE_Output/
@CICE6  endif
@CICE6 end
@CICE6
#######################################################################
#                 Run Post-Processing and Forecasts
#######################################################################

if ($rc == 0) then

$GEOSUTIL/post/gcmpost.script -source $EXPDIR -movefiles

if( $FSEGMENT != 00000000 ) then
     set REPLAY_BEG_DATE = `grep '^\s*BEG_REPDATE:' $HOMDIR/CAP.rc | cut -d: -f2`
     set REPLAY_END_DATE = `grep '^\s*END_REPDATE:' $HOMDIR/CAP.rc | cut -d: -f2`
     set nday            = `echo $FSEGMENT | bc`
         @ dt  = 10800 - 86400 * $nday
     set date  = `$GEOSBIN/tick $nymdc $nhmsc $dt`
     set nymdz =  $date[1]
     set nhmsz =  $date[2]

     if( $nymdz >= ${REPLAY_BEG_DATE} & \
         $nymdz <= ${REPLAY_END_DATE} ) then
         setenv CYCLED .TRUE.
         $EXPDIR/forecasts/gcm_forecast.setup $nymdz $nymdz $nday TRUE
     endif
endif

endif

#######################################################################
#                         Update Iteration Counter
#######################################################################

set enddate = `echo  $END_DATE | cut -c1-8`
set capdate = `cat cap_restart | cut -c1-8`

if ( $capdate < $enddate ) then
@ counter = $counter    + 1
else
@ counter = ${NUM_SGMT} + 1
endif

if ($rc != 0) then
  @ counter = ${NUM_SGMT} + 1
endif

end   # end of segment loop; remain in $SCRDIR

#######################################################################
#                              Re-Submit Job
#######################################################################

if( $CHAINED == TRUE ) then
     foreach rst ( `/bin/ls -1 *_rst` )
        /bin/rm -f $EXPDIR/restarts/$RSTDATE/$rst
     end
        /bin/rm -f $EXPDIR/restarts/$RSTDATE/cap_restart
     foreach rst ( `/bin/ls -1 *_rst` )
       cp $rst $EXPDIR/restarts/$RSTDATE/$rst &
     end
     wait
     cp cap_restart $EXPDIR/restarts/$RSTDATE/cap_restart
     if( $REMIP == TRUE & $rc == 0 ) /bin/rm -f $EXPDIR/restarts/$RSTDATE/retry
else
     foreach rst ( `/bin/ls -1 *_rst` )
        /bin/rm -f $EXPDIR/$rst
     end
        /bin/rm -f $EXPDIR/cap_restart
     foreach rst ( `/bin/ls -1 *_rst` )
       cp $rst $EXPDIR/$rst &
     end
     wait
     cp cap_restart $EXPDIR/cap_restart

     if( $wavewatch ) then
        set rst_ww3 = "restart.ww3"
        /bin/rm -f $EXPDIR/$rst_ww3
        cp $rst_ww3 $EXPDIR/$rst_ww3 &
        wait
     endif
endif

@COUPLED cp -rf RESTART $EXPDIR

if ( $rc == 0 ) then
      if ( $REMIP == TRUE ) /bin/rm -rf $SCRDIR/*
      cd  $HOMDIR
      if ( $REMIP == TRUE & $capdate >= $enddate ) then
          /bin/rm -f $EXPDIR/restarts/$RSTDATE/*_rst
          echo "REMIP chain $RSTDATE finished at $capdate"
      endif
      if ( $CHAINED == TRUE ) then
          if( $capdate < $enddate ) @BATCH_CMD $HOMDIR/gcm_run.j$RSTDATE
          else
          if( $capdate < $enddate ) @BATCH_CMD $HOMDIR/gcm_run.j
      endif
endif
