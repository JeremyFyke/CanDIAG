"""Perform operations related to IO of CCCma and grid area files."""
from os.path import exists
from pathlib import Path
import xarray as xr
import subprocess
import os
import shutil

from common import FIX_VARIABLES, create_time_labels, log_message


NCCRIP_PATH = f"{os.environ.get('EXEC_STORAGE_DIR')}/bin_diag/nccrip_float1"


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
            shutil.move(
                src=f'x_{var.lower()}.nc',
                dst=f'{folder_name}/x_{var.lower()}.nc'
            )
        else:
            log_message(stdout_file, f'CCCma file does not exist in {folder_name}/{var}, abandoning nccrip')
            unique_list.remove(var)  # remove variables that don't have a CCCma file

    return unique_list


def _load_mfncdf_files(stdout_file, variables, year, infile):
    """Load the generated or regridded model output nc files."""
    combined_ds = xr.Dataset()
    frequencies_combined_ds = {}
    unique_list = list(set(variables))

    base = Path.cwd()
    for variable in unique_list:
        log_message(stdout_file, f"Attempting to load: {variable}")
        log_message(stdout_file, f"Loading variable with mfdataset: {variable}")
        if infile == "ccc":
            matches = list(base.glob(f'gs??/x_{variable.lower()}.nc'))
        else:
            matches = list(base.glob(f'gs??_nc/{variable}.nc'))

        if not matches:
            log_message(stdout_file, f"_load_mfncdf_files check, {variable} not available")
            continue

        log_message(stdout_file, f"Loaded dataset for {variable}")

        if variable in FIX_VARIABLES:
            temp_ds = xr.open_mfdataset(matches[0])[variable]
            temp_ds = temp_ds.isel(time=0).drop_vars('time')
        else:
            temp_ds = xr.open_mfdataset(matches)[variable]
            temp_ds = create_time_labels(temp_ds, year)
            temp_ds = _handle_time_and_level(temp_ds, frequencies_combined_ds, combined_ds)

        temp_ds = temp_ds.sel(lon=temp_ds.lon != 360.0)
        combined_ds = combined_ds.merge(temp_ds)

    return combined_ds


def _handle_time_and_level(temp_ds, frequencies_combined_ds, combined_ds):
    """Handle time and level dimensions in the dataset. This adds a unique
    name if there are different frequencies in the time dimension. Same for levels
    """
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


def _rip_and_load_files(
    stdout_file,
    variables,
    file_type,
    infile,
    year,
):
    """Load and combine the input files.
    It will load all the monthly files for the defined variables and combine
    the monthly values in one annual dataset.
    Args:
        variables (list): variables to be selected and returned in the.
        file_type (string): if tm or gs file.
        year (int): Year of the run.
    Returns:
        new_ds (datasets): ds with all the values of the year.
    """
    if infile == "ccc":
        for month in range(1, 13):
            log_message(stdout_file, f"Processing month: {month}")
            _nccrip_2_ncdf_file(stdout_file, variables, month, file_type)

    new_ds = _load_mfncdf_files(stdout_file, variables, year, infile)

    log_message(stdout_file, f"Variables: {variables}")
    log_message(stdout_file, "Now attempting to load data arrays!")

    log_message(stdout_file, f"New dataset: {new_ds}")

    return new_ds


def load_annual_file_nccrip(stdout_file, variables, year, infile, file_type):
    """Load and combine the input files.

    It will load all the monthly files for the defined variables and combine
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

    if file_type == 'gs':
        #  common variables are properly converted netcdf files
        annual_ds = _rip_and_load_files(stdout_file, variables + FIX_VARIABLES, file_type, infile, year)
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
        if infile == 'ccc':
            # Generate ncdf files (using nccrip),
            common_variables = _nccrip_2_ncdf_file(stdout_file, variables, 1, file_type)
        else:
            common_variables = variables
        # for CanESM6, all variables now under "gsXX" ("tm" no longer produced)
        # hard code at gs
        annual_ds = _rip_and_load_files(stdout_file, common_variables, "gs", infile, year,)
        log_message(stdout_file, '')
        log_message(stdout_file, 'annual_ds created by _load_ncdf_files, printing below')
        log_message(stdout_file, f'{annual_ds}')

    log_message(stdout_file, "")
    log_message(stdout_file, "load_annual_file_nccrip function reached endpoint")
    return annual_ds, fixed_variables_ds
