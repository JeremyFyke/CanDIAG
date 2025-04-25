"""Perform operations related to IO of CCCma and grid area files."""
from os.path import exists, join, splitext
import xarray as xr
import subprocess
import os
from dataclasses import dataclass

from common import FIX_VARIABLES, create_time_labels, create_file_names_offline

# TODO remove this long path and use regular nccrip
NCCRIP_PATH = "/space/hall5/sitestore/eccc/crd/ccrn/users/rva001/2023/look_at_fire_in_CLASSIC_in_CanESM/nccrip_linux64_ppp5"

@dataclass
class OfflineParameters:
    """Values of paramters to load the CCCma files offline."""

    year: int 
    runid: int
    run_path: str

def _nccrip_2_ncdf_file(stdout_file, variables, month, file_type, offline_parameters=None):
    """Use nccrip to generate the ncdf file."""
    unique_list = list(set(variables))

    # for CanESM6, all variables now under "gsXX" ("tm" no longer produced)
    if file_type == 'tm':
        file_type = 'gs'

    if offline_parameters is None:
        folder_name = file_type + str(month).zfill(2)
    else:
        folder_name = create_file_names_offline(offline_parameters.runid, 
                                              offline_parameters.year, 
                                              str(month).zfill(2),
                                              file_type)
        folder_name = join(offline_parameters.run_path, offline_parameters.runid, 
                         'data', folder_name)        

    with open(stdout_file, 'a') as f:
        print(
            'Current working directory is {}'.format(os.getcwd()),
            file=f
        )
        print(
            'folder_name is {}'.format(folder_name),
            file=f
        )        

    for v in unique_list:

        # check if CCCma file is there first (for N cycle vars)
        if exists('{}/{}'.format(folder_name,v)):
            
            result = subprocess.run([NCCRIP_PATH, 
                                    '-no_default_meta',
                                    '-nopfx',
                                    '{}/{}'.format(folder_name,v)], 
                                    capture_output=True, 
                                    text=True, 
                                    check=True)
            
            # Extract the output file name from the result
            output = result.stdout.strip()
            with open(stdout_file, 'a') as f:
                print(
                    'Actual output file name from nccrip for {}: {}'.format(v,output),
                    file=f
                )        

            # fix name and put it under gs folder
            os.rename(
                src='x_{}.nc'.format(v.lower()),
                dst='{}/{}'.format(folder_name,'x_{}.nc'.format(v.lower()))
            )  

        else:

            with open(stdout_file, 'a') as f:
                print(
                    'CCCma file does not exist for {}, abandoning nccrip'.format(v),
                    file=f
                )                    


def _create_ncdf_nccrip_name(stdout_file, variable, month, file_type, offline_parameters=None):

    if offline_parameters is None:
        # saving original file_name:
        # file_name = file_type + str(month).zfill(2) + \
        #     '_x_' + variable.lower() + '.nc'
        # example of actual file name in new CanESM6 environment before adding -nopfx: "gs01/rofb_x_rofb.nc"
        file_name = file_type + str(month).zfill(2) + \
            '/' + 'x_' + variable.lower() + '.nc'        
        # with open(stdout_file, 'a') as f:
        #     print(
        #         'expected filename to be produced for {} via _create_ncdf_nccrip_name: {}"'.format(variable,file_name),
        #         file=f
        #     )                
            
    else:
        file_name = create_file_names_offline(offline_parameters.runid, 
                                              offline_parameters.year, 
                                              str(month).zfill(2),
                                              file_type)
        file_name = file_name[:10] + '_' + variable.lower() + '.nc'
        file_name = join(offline_parameters.run_path, offline_parameters.runid, 
                         'data', file_name)
                
    # if variable in FIX_VARIABLES: note Jan 14: not sure if this is necessary
    #     base_name, _ = splitext(file_name)
    #     file_name = base_name + '_data_desc.nc'            
    
    return file_name


def _load_ncdf_files(stdout_file, variables, file_type, year, month, offline_parameters=None):
    """Load the nc files generated previously using nccrip."""
    combined_ds = None
    frequencies_combined_ds = {}
    unique_list = list(set(variables))
    for v in unique_list:

        with open(stdout_file, 'a') as f:
            print(
                '',
                file=f
            )            

        with open(stdout_file, 'a') as f:
            print(
                'attempting to load {}'.format(v),
                file=f
            )        

        file_name = _create_ncdf_nccrip_name(stdout_file, v, month, file_type, offline_parameters)

        with open(stdout_file, 'a') as f:
            print(
                'loaded file name for {} as {}'.format(v,file_name),
                file=f
            )       

        if not exists(file_name):

            with open(stdout_file, 'a') as f:
                print(
                    ' _load_ncdf_files check, file_name not there: {}'.format(file_name),
                    file=f
                )

            continue

        if v in FIX_VARIABLES:

            with open(stdout_file, 'a') as f:
                print(
                    ' {} in FIX_VARIABLES: loading into xarray'.format(v),
                    file=f
                )    

            temp_ds = xr.load_dataset(file_name)

            with open(stdout_file, 'a') as f:
                print(
                    ' {} loaded into xarray'.format(v),
                    file=f
                )    

            temp_ds = temp_ds.isel(time=0).drop_vars('time')

            with open(stdout_file, 'a') as f:
                print(
                    temp_ds,
                    file=f
                )    

        else:

            # TODO move the time and lev correction to a separate function
            with open(stdout_file, 'a') as f:
                print(
                    ' {} not in FIX_VARIABLES: loading into xarray'.format(v),
                    file=f
                )        

            try:
                temp_ds = xr.load_dataset(file_name)
            except Exception as e:
                with open(stdout_file, 'a') as f:
                    print(
                        'error in loading {} is : {}'.format(file_name,e),
                        file=f
                    )    

            with open(stdout_file, 'a') as f:
                print(
                    temp_ds,
                    file=f
                )             

            with open(stdout_file, 'a') as f:
                print(
                    'creating time labels for {}'.format(v),
                    file=f
                )   

            temp_ds = create_time_labels(temp_ds, year, month)

            with open(stdout_file, 'a') as f:
                print(
                    temp_ds,
                    file=f
                )       

            time_size = temp_ds.dims['time']
            if time_size not in frequencies_combined_ds.values():
                new_name = 'time'
                if len(frequencies_combined_ds) > 0:
                    new_name = 'time' + str(len(frequencies_combined_ds))
                    temp_ds = temp_ds.rename({'time': new_name})
                frequencies_combined_ds[new_name] = time_size
            else:
                frequency = [key for key, val in frequencies_combined_ds.items()
                             if val == time_size]
                temp_ds = temp_ds.rename({'time': frequency[0]})

            if 'lev' in temp_ds.dims:
                temp_ds = temp_ds.rename({'lev': 'level'})
                if combined_ds is not None:
                    level_coords = [
                        coord for coord in combined_ds.coords if coord.startswith('level')]
                    new_level = True
                    for level_coord in level_coords:
                        # Check if the level coordinate exists in combined_ds and the values match
                        if (combined_ds.coords[level_coord] == temp_ds.coords['level']).all():
                            # Rename the 'level' coordinate to match the level coordinate in xarray a
                            temp_ds = temp_ds.rename({'level': level_coord})
                            new_level = False
                            break  # Exit loop after renaming

                    if new_level:
                        temp_ds = temp_ds.rename(
                            {'level': 'level'+str(len(level_coords))})
                        
        with open(stdout_file, 'a') as f:
            print(
                '{} done, onto next variable'.format(v),
                file=f
            )   

        temp_ds = temp_ds.sel(lon=temp_ds.lon != 360.0)
        if combined_ds is None:
            combined_ds = temp_ds
        else:
            combined_ds = combined_ds.merge(temp_ds)

    with open(stdout_file, 'a') as f:
        print(
            '_load_ncdf_files function reaching endpoint',
            file=f
        )   

    return combined_ds


def _load_files_after_january(
    stdout_file,
    variables, 
    file_type, 
    year, 
    original_ds, 
    offline_parameters=None
):
    # Check if there are variables to be loaded (one could load FIX_VARIABLES only)
    for month in range(2, 13):
        _nccrip_2_ncdf_file(stdout_file, variables, month, file_type, offline_parameters)
        monthly_temp_ds = _load_ncdf_files(stdout_file,
                                           variables, 
                                           file_type, 
                                           year, 
                                           month, 
                                           offline_parameters)
        original_ds = original_ds.merge(monthly_temp_ds)

    return original_ds


def load_annual_file_nccrip(stdout_file,variables, year, file_type):
    """Generate ncdf files (using nccrip), load and combine the files.

    It will load all the monhtly files for the defined variables and combine
    the monthly values in one annual dataset.

    Args:
        variables (list): variables to be selected and returned in the.
        runid (string): CanESM runid.
        year (int): Year of the run.
        file_type (string): if tm or gs file.

    Returns:
        annual_ds (datasets): ds with all the values of the year.
        fixed_variables_ds (dataset):  ds with the fixed variables.
    """
    # if a variable has more than 2 values it split to get from the code
    variables = ','.join(variables).split(',')
    fixed_variables_ds = None

    # This is for the 1st month only to also get the fixed variables if needed.
    if file_type == 'gs':
        _nccrip_2_ncdf_file(stdout_file, variables + FIX_VARIABLES, 1, file_type) # working fine
        annual_ds = _load_ncdf_files(stdout_file, variables + FIX_VARIABLES, file_type, year, 1)
        with open(stdout_file, 'a') as f:
            print('',file=f)        
        with open(stdout_file, 'a') as f:
            print(
                'annual_ds created by _load_ncdf_files, printing below',
                file=f
            )             
        with open(stdout_file, 'a') as f:
            print(
                annual_ds,
                file=f
            )                 
        variables_present = [var for var in FIX_VARIABLES if var in annual_ds.variables]
        fixed_variables_ds = annual_ds[variables_present]
        fixed_variables_ds['NO_GLACIER_BINARY'] = xr.where(
            fixed_variables_ds['DPTH'] < -3.5, 0, 1)
        fixed_variables_ds['NO_GLACIER_OR_BEDROCK_BINARY'] = xr.where(
            fixed_variables_ds['DPTH'] <= -3.0, 0, 1)
        
        variables_present = [var for var in variables if var in annual_ds.variables]
        annual_ds = annual_ds[variables_present]
    else:
        _nccrip_2_ncdf_file(stdout_file, variables, 1, file_type)
        annual_ds = _load_ncdf_files(stdout_file, variables, file_type, year, 1)
        with open(stdout_file, 'a') as f:
            print('',file=f)        
        with open(stdout_file, 'a') as f:
            print(
                'annual_ds created by _load_ncdf_files, printing below',
                file=f
            )             
        with open(stdout_file, 'a') as f:
            print(
                annual_ds,
                file=f
            )             

    # Check if there are variables to be loaded (one could load FIX_VARIABLES only)
    if variables:
        # for m in range(2, 13):
        #     _nccrip_2_ncdf_file(variables, m, file_type)
        #     monthly_temp_ds = _load_ncdf_files(variables, file_type, year, m)
        #     annual_ds = annual_ds.merge(monthly_temp_ds)
        try:
            annual_ds = _load_files_after_january(stdout_file,
                                                variables, 
                                                file_type, 
                                                year, 
                                                annual_ds,
                                                offline_parameters=None)
        except Exception as e:
            with open(stdout_file, 'a') as f:
                print(
                    'error in _load_files_after_january is : {}'.format(e),
                    file=f
                )                

    # glacier binary mask (DPTH=-4)     
    with open(stdout_file, 'a') as f:
        print('',file=f)
    with open(stdout_file, 'a') as f:
        print(
            'load_annual_file_nccrip function reached endpoint',
            file=f
        )            
    return annual_ds, fixed_variables_ds
