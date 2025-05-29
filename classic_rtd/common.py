"""Common functions related to IO of CCCma and grid area files."""
from os.path import join, exists, dirname
import numpy as np
import json
import xarray as xr
from collections import defaultdict
import cftime
import datetime
import cdo


# The fixed variables are likely the masks that will be used when doing the operations"
# DPTH is used to determine when glacier are present.
# glacier binary mask (DPTH=-4)
# glacier & bedrock binary mask (DPTH=-3 + DPTH=-4)

FIX_VARIABLES = ['FLND', 'FLKU', 'FLKR', 'DPTH']
DAYS_IN_MONTH = np.array([31, 28, 31, 30, 31, 30, 31, 31, 30, 31, 30, 31])


def log_message(stdout_file, message, mode='a'):
    """Helper function to log messages to the stdout file."""
    with open(stdout_file, mode) as f:
        print(message, file=f)


def load_json():
    """Load the json file with all the information about variables and operations."""
    # TODO change this fixed address of the json file
    script_dir = dirname(__file__)  # <-- absolute dir the script is in
    with open(join(script_dir, 'rtd.json')) as f:
        rtd_config = json.load(f)

    # Group the data by file_type
    grouped_data = defaultdict(list)
    for key, value in rtd_config.items():
        file_type = value['file_type']
        grouped_data[file_type].append(key)

    return rtd_config, grouped_data


def generate_grid_area(target_grid):
    """Load grid area file or creates one using cdo if the file does not exist."""
    # generates grid area with CDO
    if not exists("grid_area.nc"):
        cdo_obj = cdo.Cdo()
        target_grid.to_netcdf('target_grid.nc')
        cdo_obj.gridarea(input='target_grid.nc',
                         output="grid_area.nc")
        del cdo_obj

    grid_area = xr.open_dataset("grid_area.nc")

    return grid_area['cell_area']


def simplify_coords(ds, name):
    """Remove non desirable characters (e.g. numbers) from the coordinate name."""
    for coord_name in ds.coords:
        if coord_name != name and coord_name.startswith(name):
            ds = ds.rename({coord_name: name})

    return ds


def create_time_labels(ds, year):
    """Create and assign the time labels to the 'time' coordinate."""
    frequency_in_hours = np.sum(DAYS_IN_MONTH) * 24 / len(ds['time'].values)
    frequency_in_hours = datetime.timedelta(hours=frequency_in_hours)
    initial_time_stamp_zero_hour = cftime.datetime(
        year, 1, 1, 0, 0, 0, calendar='noleap'
    )
    time_values_datetime = [initial_time_stamp_zero_hour +
                            n*frequency_in_hours for n in range(len(ds['time'].values))]

    ds = ds.assign_coords({'time': np.array(time_values_datetime)})

    return ds


def adjust_annual_ds(inital_ds, variables):
    """Few adjustments on the dataset like coords names and selection of variable."""
    adjusted_ds = simplify_coords(inital_ds, 'time')
    adjusted_ds = simplify_coords(adjusted_ds, 'level')
    if len(variables.split(',')) < 2:
        adjusted_ds = adjusted_ds[variables]

    return adjusted_ds


def combine_previous_dataset(final_ds, previous_data):
    """Combine calculated dataset with previous one adding the days since 0000-01-01."""
    if previous_data is not None:
        previous_ds = xr.load_dataset(previous_data)
        final_ds = xr.merge([final_ds, previous_ds])

    return final_ds
