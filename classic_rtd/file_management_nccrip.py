"""Perform operations related to IO of CCCma and grid area files."""
from os.path import exists
import xarray as xr
import subprocess
import os

from common import FIX_VARIABLES, create_time_labels, log_message


NCCRIP_PATH = f"{os.environ.get('WRK_DIR')}/executables/bin_diag/nccrip_float1"


def _run_nccrip(stdout_file, folder_name, variable):
    """Run nccrip on the given file name."""
    result = subprocess.run(
        [
            NCCRIP_PATH,
            '-nopfx',
            f'{folder_name}/{variable}'
        ],
        capture_output=True,
        text=True,
        check=True
    )
    log_message(stdout_file, f"Actual output file name from nccrip for {variable}: {result.stdout.strip()}")


def _nccrip_2_ncdf_file(stdout_file, variables, month, file_type):
    """Use nccrip to generate the ncdf file."""
    unique_list = list(set(variables))

    # for CanESM6, all variables now under "gsXX" ("tm" no longer produced)
    folder_name = f'{file_type}{str(month).zfill(2)}'

    log_message(stdout_file, f"Current working directory is {os.getcwd()}")
    log_message(stdout_file, f"folder_name is {folder_name}")

    for var in unique_list:
        # check if CCCma file is there first (for N cycle vars)
        if exists(f'{folder_name}/{var}'):
            _run_nccrip(stdout_file, folder_name, var)
            # fix name and put it under gs folder
            os.rename(
                src=f'x_{var.lower()}.nc',
                dst=f'{folder_name}/x_{var.lower()}.nc'
            )
        else:
            log_message(stdout_file, f'CCCma file does not exist in {folder_name}/{var}, abandoning nccrip')
            unique_list.remove(var)  # remove variables that don't have a CCCma file

    return unique_list


def _create_ncdf_nccrip_name(variable, month, file_type):
    """Create the ncdf file name for nccrip."""
    return f"{file_type}{str(month).zfill(2)}/x_{variable.lower()}.nc"


def _load_ncdf_files(stdout_file, variables, file_type, year, month):
    """Load the nc files generated previously using nccrip."""
    combined_ds = None
    frequencies_combined_ds = {}
    unique_list = list(set(variables))

    for variable in unique_list:
        log_message(stdout_file, f"Attempting to load: {variable}")
        # all files are in the gsXX folder
        file_name = _create_ncdf_nccrip_name(variable, month, file_type)

        try:
            # Check if the file loads properly
            temp_ds = xr.load_dataset(file_name)
            log_message(stdout_file, f"Loaded dataset for {variable}")
        except Exception as e:
            log_message(stdout_file, f"Error loading {file_name}: {e}")
            continue

        if variable in FIX_VARIABLES:
            temp_ds = temp_ds.isel(time=0).drop_vars('time')
        else:
            temp_ds = create_time_labels(temp_ds, year, month)
            temp_ds = _handle_time_and_level(temp_ds, frequencies_combined_ds, combined_ds)

        temp_ds = temp_ds.sel(lon=temp_ds.lon != 360.0)
        combined_ds = temp_ds if combined_ds is None else combined_ds.merge(temp_ds)

    log_message(stdout_file, "_load_ncdf_files function reached endpoint")
    return combined_ds


def _handle_time_and_level(temp_ds, frequencies_combined_ds, combined_ds):
    """Handle time and level dimensions in the dataset."""
    time_size = temp_ds.sizes['time']
    if time_size not in frequencies_combined_ds.values():
        new_time_name = f"time{len(frequencies_combined_ds)}" if frequencies_combined_ds else "time"
        temp_ds = temp_ds.rename({'time': new_time_name})
        frequencies_combined_ds[new_time_name] = time_size
    else:
        existing_time_name = next(key for key, val in frequencies_combined_ds.items() if val == time_size)
        temp_ds = temp_ds.rename({'time': existing_time_name})

    if 'lev' in temp_ds.sizes:
        temp_ds = temp_ds.rename({'lev': 'level'})
        if combined_ds is not None:
            level_coords = [coord for coord in combined_ds.coords if coord.startswith('level')]
            for level_coord in level_coords:
                if (combined_ds.coords[level_coord] == temp_ds.coords['level']).all():
                    temp_ds = temp_ds.rename({'level': level_coord})
                    break
            else:
                temp_ds = temp_ds.rename({'level': f"level{len(level_coords)}"})

    return temp_ds


def _load_files_after_january(
    stdout_file,
    variables,
    file_type,
    year, 
    original_ds,
):
    # Check if there are variables to be loaded (one could load FIX_VARIABLES only)
    for month in range(2, 13):
        _nccrip_2_ncdf_file(stdout_file, variables, month, file_type)
        monthly_temp_ds = _load_ncdf_files(
            stdout_file,
            variables,
            file_type,
            year,
            month,
        )
        original_ds = original_ds.merge(monthly_temp_ds)

    return original_ds


def load_annual_file_nccrip(stdout_file, variables, year, file_type):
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
        #  common variables are properly converted netcdf files
        common_variables = _nccrip_2_ncdf_file(stdout_file, variables + FIX_VARIABLES, 1, file_type)
        annual_ds = _load_ncdf_files(stdout_file, common_variables, file_type, year, 1)
        log_message(stdout_file, '')
        log_message(stdout_file, 'annual_ds created by _load_ncdf_files, printing below')
        log_message(stdout_file, f'{annual_ds}')

        variables_present = [var for var in FIX_VARIABLES if var in annual_ds.variables]
        fixed_variables_ds = annual_ds[variables_present]
        fixed_variables_ds['NO_GLACIER_BINARY'] = xr.where(
            fixed_variables_ds['DPTH'] < -3.5, 0, 1)
        fixed_variables_ds['NO_GLACIER_OR_BEDROCK_BINARY'] = xr.where(
            fixed_variables_ds['DPTH'] <= -3.0, 0, 1
        )

        variables_present = [var for var in variables if var in annual_ds.variables]
        annual_ds = annual_ds[variables_present]
    else:
        common_variables = _nccrip_2_ncdf_file(stdout_file, variables, 1, file_type)
        # for CanESM6, all variables now under "gsXX" ("tm" no longer produced)
        # hard code at gs
        annual_ds = _load_ncdf_files(stdout_file, common_variables, "gs", year, 1)
        log_message(stdout_file, '')
        log_message(stdout_file, 'annual_ds created by _load_ncdf_files, printing below')
        log_message(stdout_file, f'{annual_ds}')

    # Check if there are variables to be loaded (one could load FIX_VARIABLES only)
    if common_variables:
        try:
            annual_ds = _load_files_after_january(
                stdout_file,
                common_variables,
                file_type,
                year,
                annual_ds,
            )
        except Exception as e:
            log_message(stdout_file, f"Error in _load_files_after_january: {e}")

    # glacier binary mask (DPTH=-4)
    log_message(stdout_file, "")
    log_message(stdout_file, "load_annual_file_nccrip function reached endpoint")
    return annual_ds, fixed_variables_ds
