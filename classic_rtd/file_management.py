"""Perform operations related to IO of CCCma and grid area files."""
from os.path import join, exists
import numpy as np

# import cftime
import cccbuffer
from common import generate_time_stamps, FIX_VARIABLES


def load_cccma_file(file_path, variable):
    """Load the CCCma format file and removes the extra longitude."""
    ds_load = cccbuffer.Buffer(file_path).to_xarray()
    selected_ds = ds_load[variable]
    ds_load.close()
    del ds_load
    # remove extra CCCma longitude
    selected_ds = selected_ds.sel(lon=selected_ds.lon != 360.0)

    return selected_ds.compute()


def _correct_time_step_ahead(ds, time_dims):
    """Correct the time stepsand rename the time coordinates."""
    for tname in time_dims:
        time_values_datetime = generate_time_stamps(ds[tname].values[0].year,
                                                    ds[tname].values[0].month,
                                                    len(ds[tname].values))
        ds = ds.assign_coords({tname: np.array(time_values_datetime)})

    return ds


def load_annual_file_tm(variables, runid, year):
    """Load the monthly tm files and combine to an annual object."""
    unique_list = list(set(','.join(variables).split(',')))
    annual_ds = load_cccma_file('tm01', unique_list)
    time_dims = [dim for dim in annual_ds[unique_list].dims if 'time' in dim]
    annual_ds = _correct_time_step_ahead(annual_ds, time_dims)

    for m in range(2, 13):
        file_name = 'tm' + str(m).zfill(2)
        monthly_temp_ds = load_cccma_file(file_name, unique_list)
        monthly_temp_ds = _correct_time_step_ahead(monthly_temp_ds, time_dims)

        annual_ds = annual_ds.merge(monthly_temp_ds)

    return annual_ds


def load_annual_file_gs(variables, runid, year):
    """Load the monthly gs files and combine to an annual object."""
    unique_list = list(set(','.join(variables).split(',')))
    annual_ds = load_cccma_file('tm01', unique_list + FIX_VARIABLES)

    fixed_variables_ds = annual_ds[FIX_VARIABLES]
    if unique_list:
        time_dims = [dim for dim in annual_ds[unique_list].dims if 'time' in dim]
        annual_ds = _correct_time_step_ahead(annual_ds[unique_list], time_dims)

        for m in range(2, 13):
            file_name = 'gs' + str(m).zfill(2)
            monthly_temp_ds = load_cccma_file(file_name, unique_list)
            monthly_temp_ds = _correct_time_step_ahead(monthly_temp_ds, time_dims)
            annual_ds = annual_ds.merge(monthly_temp_ds)

    return annual_ds, fixed_variables_ds
