This is an adjusted version of classic_run_time_diagnostics that accounts for some organizational changes in the naming and 
location of history files in CanESM6.

Importantly,

1) As CanESM6 runs at 1-degree, node resources need to be increased for the diagnostics loops. Change this from 4 to 30 GB in:
$WRK_DIR/CanESM/CanAM/gem/maestrofiles/resources/canesm/runcycle/postproc/runtime_diagnostics/agcm_runtime_diag.xml

2) Snippets for implementing the CLASSIc RTD must be manually added to $WRK_DIR/CanESM/CanDIAG/diag4/rtdiag74.sh by running 
add_pyRTD_snippet_2_rtdiag74.sh (this won't be necessary once a CanESM6 setup script runs this)