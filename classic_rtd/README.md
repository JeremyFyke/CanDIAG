# CLASSIC RUN TIME DIAGNOSTICS (RTD)

Welcome to the CLASSIC RTD code. Here you can find information about the python
implementation of the RTD developed for CLASSIC variables.
The implementation is based on the original RTD written using bash and CCCma technology.

There is also the browser RTD which is a separate part and it runs with R. One can find the browser files inside the `rtdplot_agcm3` folder, including the 
[readme file](rtdplot_agcm3/README.md).

## How to run
There are basically 2 components. The RTD bash code and the python scripts.  

### Conda environment
**IMPORTANT**: To make sure scripts of this project will run, one should test if the 
`python_classic_netcdf_rtd` environment is correct installed. 
You can do this by running the command below:
```
conda activate python_classic_netcdf_rtd  
```

If you don't have `python_classic_netcdf_rtd` installed already then you need to install it. 
Typing into your command prompt, use the command below to set up a new environment to run 
the scripts of this folder:
```
conda env create -f python_classic_netcdf_rtd.yaml 
```
More info about creating and managing environments with conda inside the 
[conda documentation](https://conda.io/projects/conda/en/latest/user-guide/tasks/manage-environments.html#)

### RTD bash code
The actual implementation STILL NEEDS THE ORIGINAL RTD TO RUN. 
The pyRTD will run after the regular RTD is done. 
The script `add_pyRTD_snippet_2_rtdiag74.sh` will add the necessary code to the `rtdiag74.sh` of your run.

The steps are:
1. Follow the 
[insctructions to run CanESM](https://gitlab.com/cccma/canesm/-/blob/develop_canesm/Running_readme.md)
 until one finishes step 4. 
 
2. Copy the file `add_pyRTD_snippet_2_rtdiag74.sh` located in 
`/space/hall5/sitestore/eccc/crd/ccrn/users/scrd110/Aranildo_space/repo/nurture-projects/classic_run_time_diagnostics/`
to the work directory (`$WRK_DIR`) of your run. 
The `$WRK_DIR` should be something like `path/your_production_folder/your-runid`.

3. Run the `add_pyRTD_snippet_2_rtdiag74.sh` script. 
The script will insert the necessary code to the `rtdiag74.sh` file inside your runid source code (`${WRK_DIR}/CanESM_source_link/CanDIAG/diag4`).

4. Continue with Steps 5 and 6 of the 
[insctructions to run CanESM](https://gitlab.com/cccma/canesm/-/blob/develop_canesm/Running_readme.md)

The snipet of code below is the example of the one inserted in the end of the regular RTD file (`rtdiag74.sh`) pointing to the CLASSIC RTD.
```
. ssmuse-sh -x /fs/ssm/eccc/crd/ccrp/ssm/miniconda3_22.11.1_all
conda activate python_classic_netcdf_rtd 

repolocation=/space/hall5/sitestore/eccc/crd/ccrn/users/scrd110/Aranildo_space/repo/nurture-projects/classic_run_time_diagnostics/

# checking if is the 1st year to create a new file or to load the older one
if [ $year -gt ${year_rtdiag_start} ] ; then
    access previous_year sc_${runid}_${year_rtdiag_start}01_${yearm1}12_classic_rtd.nc
    python ${repolocation}pyRTD_main.py $year previous_year 
else
    python ${repolocation}pyRTD_main.py $year 
fi

classicrtdfile=sc_${runid}_${year_rtdiag_start}01_${year}12_classic_rtd.nc	
save classic_rtd.nc ${classicrtdfile}

if [ "$keep_old_rtdiag" != "on" ] ; then
    difference=$((year - year_rtdiag_start))
    if [ $difference -gt $keep_old_rtdiag_number ]; then
            release old
            access  old sc_${runid}_${year_rtdiag_start}01_${yearmo}12_classic_rtd.nc na nocp
            delete  old na || true
    fi
fi

RTD_base_folder=$(dirname "$canam_rtd_staging_dir")
classic_rtd_staging_dir="${RTD_base_folder}/classic"

rm -f                ${classic_rtd_staging_dir}/${classicrtdfile}
cp -p classic_rtd.nc ${classic_rtd_staging_dir}/${classicrtdfile}
```

## JSON file 
The `rtd.json` file is located in the same directory of the python scripts.
Thus, the `pyRTD_main.py` script will search for the json file inside the `repolocation` path.

Below there is an example of how the json file is structured:
```
#Variable to be extracted from CCCma file.
"PCP": 
{ 
    "ncdf_name": 
    #each child key corresponds to the variable that will be calculated and saved in the NCDF file. 
    {
        #Unique name of the variable. THIS SHOULD BE UNIQUE IN THE ENTIRE NCDF FILE!
        "PCP_global_sum_over_land":{
            #The final result of the operation will be multiplied by this number. 
            "scale": 8.64E-11, 
            #The final result of the operation will be added/subtracted by this number. 
            "offset": -273.15, 
            "description":"This is the descripition about this variable.", 
            "short_description":"Variable shorter descripition", 
            "comment":"Comments about this variable should be added here. For instance, conversion factors used by the scale key. kg/m2.s = mm/s x 86400 = mm/day x (1/1000) = m/day x m2 etc..",
            #Fraction of land/ocean/ice/etc to be used when calculating the quantity. 
            "fraction": "FLND",
            "unit": "1000 km3/month",
            #The unit to be used on the annual calculation. 
            "annual_unit": "Pg C/year",
            #Name of the operation and will be used to calculate this variable. 
            "operation": "global_sum_of_monthly_averages",
        },
        "PCP_global_sum_over_land_30N_90N":{
            "description":"Same as above but using Precipitation over land 30N-90N", 
            "comment":"",
            "unit": "1000 km3/year",
            "operation": "global_sum_of_monthly_averages",
            "initial_lat": 90,
            "final_lat": 30
        }            
    },
    #Which CCCma file type the original variable (e.g. PCP) is located. gs, ts, etc.
    "file_type": "gs"
},
#Combination of variables is allowed and they are performed using the same order as they appear.
"CFGP,CFRV,CFRH" : 
{ 
    "ncdf_name":
    {
        "CFGP_CFRV_CFRH_global_sum_of_monthly_averages":{
            "description":"Testing application of expressions with 3 variables", 
            "comment":"Testing application of expressions with 3 variables",
            "fraction": "FLND",
            "unit": "unitless",
            "annual_unit": "Pg C/year",
            "operation": "global_sum_of_monthly_averages",
            #The type of combination. A comma should separate the combinations if more the one combination is used. 
            "variable_combination": "-,+"
        }
    },
    "file_type": "tm"
},
# The same idea of combination goes to the combination of fractions:
"HFL" :
{ 
    "ncdf_name":
    {
        "HFL_global_mean_over_land_with_lakes":{
            "description":"Latent heat flux over land", 
            "comment":"",
            "fraction": "FLND,FLKU,FLKR",
            "fraction_combination": "+,-",
            "unit": "W/m2",
            "operation": "global_mean_of_monthly_averages"
        }
    },
    "file_type": "gs"
}
```
## Default Values
There are some keys that can be omitted from the operation if not used. This is possible secause they have neutral defaults values when the internal class is initialized.   
```
offset: float = 0.0
scale: float = 1.0
number_of_levels: int = 0
initial_lat: float = None
final_lat: float = None
fraction: str = None
```

## Things to pay attention and possible caveats
These are issues related to the actual implementation. They can be solved/adapted if needed (hopefully) without any major changes in the code. Thus some small code changes might be necessary.

* The unique name of the variable (e.g. `PCP_global_sum_over_land`) **SHOULD BE UNIQUE IN THE ENTIRE NCDF FILE!, NOT ONLY FOR THE VARIABLE**. If a duplicate name occurs then the value of the last calculation in the json file will prevail. 

* The combination of variables (for instance `"CFGP,CFRV,CFRH"` and `"variable_combination": "-,+"`) is only possible if the main variables are ALL in the same CCCma file type. For example, if they are inside the `tm` file. 

* Also for the combination of variables, the assumption is no conversion is needed before the combination. Thus the `scale` and `offset` will be applied only **AFTER** the combination and the calculation of the operation. 

* To optmize the performance of the calculations, all the operations of the `gs` files are performed 1st followed by the `tm` files. Therefore the order should be kept in the `json` file. If an operation of a `tm` comes before a `gs` file the code will crash. This can be ajdusted and changed in the future to avoid crashes.

* The code outputs monthly quantities as well as yearly quantities.

* The code has 2 options to read the CCCma file. One uses `nccrip` and the other uses the `fstd2nc` package. Technically both can be used without problems by only switching a parameter. However the `fstd2nc` package had an issue when loading `gs` files so the use with the `fstd2nc` **WAS NOT FULLY TESTED**. 


## Adding a new operation
Operation is the function used to compute for instance conservative global means/integrals. 
Several different operations could be applied to a variable. 
The operations are hard coded in the python script.
Thus below are the steps necessary if one wants to add a new operation which **DOES NOT EXIST** in the python script:

1. Add the operation to the function `call_operation` inside the `operation.py` script.
2. If the yearly quantity of the operation to be added **IS NOT THE SUM OF ALL MONTHS** then the operation should be added to the respective type of annual aggregation list.
3. After steps 1. and 2. then the operation can be added to the json file.

If one wants to apply an existing operation to a variable then it only needs to add the correct keys inside the json file, no changes inside the python code are necessary.

## Run offline option
The pyRTD above should run with `xflow` without problems. There is also an option to run the pyRTD on "offline" mode.
The offline script (`pyRTD_offline_main.py`) is basically a wrapper to the regular functions, 
but instead of reading the history files generated on the fly (gs01 and tm01 which are normally deleted after they are used in a regular run) 
it reads the history files saved by CanESM (normally with a different name such as mc_runid_year_month).

When running CanESM one can keep the history files (`_gs` and `_tm` files) by using the option `with_delhistFE = 0` in `canesm.cfg`. 

The idea is, when one wants to implement a new operation or do some more in-depth test then it can use the offline version. 
Thus any operation that works on the offline framework must also work on the online version (e.g. using `xflow`).

