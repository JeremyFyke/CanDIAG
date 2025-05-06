"""Operations functions for CLASSIC RTD."""
import numpy as np
import xarray as xr
from dataclasses import dataclass

from common import DAYS_IN_MONTH

# lists that define the type of annual aggregation of an operation.
# If the yearly quantity of the operation IS NOT THE SUM OF ALL MONTHS
# then the name of the operation should be in one of the lists below.
OPERATIONS_YEARLY_MEAN = ['global_mean_of_monthly_averages',
                          'avg_N_levels_global_mean_of_monthly_averages']
OPERATIONS_YEARLY_1st_DAY = ['global_sum_1st_day_month']
OPERATIONS_YEARLY_last_DAY = ['global_sum_last_day_month']


@dataclass
class OperationValues:
    """Class with common values to be used by the operations. Values are loaded from json."""

    offset: float = 0.0
    scale: float = 1.0
    number_of_levels: int = 0
    initial_lat: float = None
    final_lat: float = None
    fraction: str = None


def create_yearly_data(monthly_ds, dict_options, var):
    """Generate yearly quantities for all variable on the dataset based on monthly values."""
    yearly_final_ds = monthly_ds.resample(time='YE').sum()
    yearly_final_ds = yearly_final_ds.rename({'time': 'time_year'})

    if yearly_final_ds[var].operation in OPERATIONS_YEARLY_MEAN:
        final_value = sum(monthly_ds[var].values*DAYS_IN_MONTH)/365
        yearly_final_ds[var].values = np.array([final_value])
    elif yearly_final_ds[var].operation in OPERATIONS_YEARLY_1st_DAY:
        yearly_final_ds[var].values = np.array([monthly_ds[var].isel(time=0).values])
    elif yearly_final_ds[var].operation in OPERATIONS_YEARLY_last_DAY:
        yearly_final_ds[var].values = np.array([monthly_ds[var].isel(time=11).values])
    else:
        if 'annual_unit' in dict_options:
            yearly_final_ds[var].attrs["unit"] = dict_options["annual_unit"]

    yearly_final_ds = yearly_final_ds.rename_vars({var: 'annual_' + var})

    return yearly_final_ds


def variable_combination(grid_data, variables, expression):
    """Combine 2 or more variables according to an expression. For instance varA+varB."""
    grid_datas = [grid_data[var] for var in variables]
    final_data = grid_datas[0]
    for op, data in zip(expression.split(','), grid_datas[1:]):
        final_data = eval('final_data' + op + 'data')

    return final_data


def _select_final_grid(grid_data, grid_area, land_frac, operation_values, dict_options):
    """Selection of latitude range and fraction of land to be used."""
    final_grid_data = grid_data
    final_grid_area = grid_area
    final_land_frac = land_frac
    if operation_values.initial_lat is not None:
        final_grid_data = grid_data.sel(lat=slice(operation_values.final_lat,
                                                  operation_values.initial_lat))
        final_grid_area = grid_area.sel(lat=slice(operation_values.final_lat,
                                                  operation_values.initial_lat))
        final_land_frac = land_frac.sel(lat=slice(operation_values.final_lat,
                                                  operation_values.initial_lat))

    if operation_values.fraction is not None:
        fraction_list = operation_values.fraction.split(',')                
        if len(fraction_list) > 1:
            final_land_frac = variable_combination(final_land_frac,
                                                   fraction_list,
                                                   dict_options['fraction_combination'])
        else:
            final_land_frac = final_land_frac[operation_values.fraction]
    else:
        final_land_frac = None

    return final_grid_data, final_grid_area, final_land_frac


def _add_ncdf_attributes(calculated_ds, dict_options, variable, operation,
                         operation_values, var_name):
    """Add attributes to be saved on the ncdf file."""
    # getting subset of attributes from the json file
    ncdf_attributes = {'unit', 'description', 'comment', 'short_description'}
    attributes = {k: dict_options[k] for k in dict_options.keys() & ncdf_attributes}
    attributes['original_variable'] = variable
    attributes['operation'] = operation
    if operation_values.fraction is not None:
        attributes['fraction'] = operation_values.fraction

    if 'short_description' not in attributes:
        attributes['short_description'] = attributes["description"]

    calculated_ds = calculated_ds.assign_attrs(attributes)
    calculated_ds = calculated_ds.to_dataset(name=var_name)

    return calculated_ds


def call_operation(grid_data, variable, var_name, dict_options, grid_area,
                   land_frac):
    """Perform operation on a dataArray and returns a dataset with calculated monthly values.
       Selections (lat range, layers, etc.) are performed before the operation and conversions
       (scale, offset, etc.) are performed after the operation.

    Args:
        grid_data (dataarray): grid values.
        variable (string): the name of the variable inside the CCCma file (max 4 letters).
        var_name (string): Name of the variable that will be added to the NCDF format.
        dict_options (dict): Options to be used on the operations.
        grid_area (dataarray): Area of the grid calculated using cdo.
        land_frac (dataarray): final fraction of land.

    Returns:
        dataset: results of the operation.
    """
    # TODO this is the way to reduce the code below and use the json file to call
    # the function automatically.
    # # Additional arguments from the main script
    # additional_arguments = {"arg3": 5}

    # # Iterate through the functions in the JSON
    # for function_name, arguments in data.items():
    #     # Merge the arguments from the JSON file and the additional arguments
    #     merged_arguments = {**arguments, **additional_arguments}

    #     # Get the function object by its name
    #     function = getattr(__main__, function_name)

    #     # Call the function with the merged arguments
    #     result = function(**merged_arguments)

    operation = dict_options['operation']
    # loading values in the json to class
    filtered_dict = {key: value for key, value in dict_options.items(
    ) if key in OperationValues.__annotations__.keys()}
    operation_values = OperationValues(**filtered_dict)

    final_grid_data, final_grid_area, final_land_frac = _select_final_grid(grid_data,
                                                                           grid_area,
                                                                           land_frac,
                                                                           operation_values,
                                                                           dict_options)

    if 'global_sum_of_monthly_averages' == operation:
        monthly_ds = global_sum_of_monthly_averages(final_grid_data,
                                                    final_grid_area,
                                                    operation_values,
                                                    final_land_frac)
    elif 'global_sum_1st_day_month' == operation:
        monthly_ds = global_sum_1st_day_month(final_grid_data,
                                              final_grid_area,
                                              operation_values,
                                              final_land_frac)
    elif 'global_sum_last_day_month' == operation:
        monthly_ds = global_sum_last_day_month(final_grid_data,
                                               final_grid_area,
                                               operation_values,
                                               final_land_frac)
    elif 'global_mean_of_monthly_averages' == operation:
        monthly_ds = global_mean_of_monthly_averages(final_grid_data,
                                                     final_grid_area,
                                                     operation_values,
                                                     final_land_frac)
    elif 'global_sum_of_monthly_sums' == operation:
        monthly_ds = global_sum_of_monthly_sums(final_grid_data,
                                                final_grid_area,
                                                operation_values,
                                                final_land_frac)
    elif 'add_N_levels_global_mean_of_monthly_averages' == operation:
        monthly_ds = add_N_levels_global_mean_of_monthly_averages(final_grid_data,
                                                                  final_grid_area,
                                                                  operation_values,
                                                                  final_land_frac)
    elif 'avg_N_levels_global_mean_of_monthly_averages' == operation:
        monthly_ds = avg_N_levels_global_mean_of_monthly_averages(final_grid_data,
                                                                  final_grid_area,
                                                                  operation_values,
                                                                  final_land_frac)

    monthly_ds = _add_ncdf_attributes(monthly_ds, dict_options, variable,
                                      operation, operation_values, var_name)
    annually_ds = create_yearly_data(monthly_ds, dict_options, var_name)
    monthly_ds = monthly_ds.rename_vars({var_name: 'monthly_' + var_name})
    calculated_ds = xr.merge([monthly_ds, annually_ds])

    del operation_values

    return calculated_ds


def _calculate_global_sum(grid_data, cell_area, offset, scale, grid_data_fraction):
    """Calculate global sum."""
    global_data = grid_data.copy()
    if grid_data_fraction is not None:
        global_data = global_data * grid_data_fraction

    global_sum = (global_data * cell_area).sum(['lat', 'lon'], skipna=True)
    calculated_global_sum = (global_sum + offset) * scale

    return calculated_global_sum


def global_sum_of_monthly_sums(grid_data, cell_area, operation_values,
                               grid_data_fraction):
    """Calculate monthly sums for each grid cell then calculate the global sum."""
    monthly_sum = grid_data.resample(time='1ME').sum(dim='time', skipna=True)

    # getting 1st day of each month only to correct the label later
    mask_time = np.logical_and(grid_data.time.dt.day == 1, grid_data.time.dt.hour == 0)
    time_1st_day_each_month = grid_data.sel(time=mask_time).time

    global_sum = _calculate_global_sum(monthly_sum,
                                       cell_area,
                                       operation_values.offset,
                                       operation_values.scale,
                                       grid_data_fraction)

    # label time as 1st day of each month
    global_sum['time'] = time_1st_day_each_month

    return global_sum


def add_N_levels_global_mean_of_monthly_averages(grid_data,
                                                 cell_area,
                                                 operation_values,
                                                 grid_data_fraction):
    """Add 1st N levels for each grid cell and calculate global mean of monthly averages."""
    if operation_values.number_of_levels > 0:
        grid_data = grid_data.isel(level=slice(0, operation_values.number_of_levels))

    summed_ds = grid_data.sum(dim='level')
    global_mean = global_mean_of_monthly_averages(summed_ds, cell_area,
                                                  operation_values,
                                                  grid_data_fraction)
    return global_mean


def avg_N_levels_global_mean_of_monthly_averages(grid_data,
                                                 cell_area,
                                                 operation_values,
                                                 grid_data_fraction):
    """Average 1st N levels for each grid cell and calculate global mean of monthly averages."""
    if operation_values.number_of_levels > 0:
        grid_data = grid_data.isel(level=slice(0, operation_values.number_of_levels))

    mean_ds = grid_data.mean(dim='level')
    global_mean = global_mean_of_monthly_averages(mean_ds,
                                                  cell_area,
                                                  operation_values,
                                                  grid_data_fraction)
    return global_mean


def global_mean_of_monthly_averages(grid_data, cell_area, operation_values,
                                    grid_data_fraction):
    """Calculate the mean of each month for each grid cell then the global mean."""
    monthly_means = grid_data.resample(time='1ME').mean(dim='time')

    # getting 1st day of each month only to correct the label later
    mask_time = np.logical_and(grid_data.time.dt.day == 1, grid_data.time.dt.hour == 0)
    time_1st_day_each_month = grid_data.sel(time=mask_time).time

    land_area = cell_area
    if grid_data_fraction is not None:
        land_area = (cell_area * grid_data_fraction)

    global_mean = (monthly_means * land_area).sum(['lat', 'lon'],
                                                  skipna=True)/land_area.sum(['lat', 'lon'], skipna=True)
    global_mean = (global_mean + operation_values.offset) * operation_values.scale

    global_mean['time'] = time_1st_day_each_month

    return global_mean


def global_sum_of_monthly_averages(grid_data, cell_area, operation_values,
                                   grid_data_fraction):
    """Calculate sum of each month for each grid cell then the global mean."""
    monthly_means = grid_data.resample(time='1ME').mean(dim='time')

    # getting 1st day of each month only to correct the label later
    mask_time = np.logical_and(grid_data.time.dt.day == 1, grid_data.time.dt.hour == 0)
    time_1st_day_each_month = grid_data.sel(time=mask_time).time

    global_sum = _calculate_global_sum(monthly_means,
                                       cell_area,
                                       operation_values.offset,
                                       operation_values.scale,
                                       grid_data_fraction)
    days_in_month = xr.DataArray(DAYS_IN_MONTH, dims='time', coords=global_sum.coords)
    global_sum = global_sum * days_in_month

    # label time as 1st day of each month
    global_sum['time'] = time_1st_day_each_month

    return global_sum


def global_sum_1st_day_month(grid_data, global_area, operation_values,
                             grid_data_fraction):
    """Select 1st value of each month for each grid cell then calculates the global sum."""
    mask_time = np.logical_and(grid_data.time.dt.day == 1, grid_data.time.dt.hour == 0)
    grid_data_1st_day_each_month = grid_data.sel(time=mask_time)

    global_sum = _calculate_global_sum(grid_data_1st_day_each_month,
                                       global_area,
                                       operation_values.offset,
                                       operation_values.scale,
                                       grid_data_fraction)

    return global_sum


def global_sum_last_day_month(grid_data, global_area, operation_values,
                              grid_data_fraction):
    """Select last value of each month for each grid cell then calculates the global sum."""
    # getting labels only to combine the datarrays in the same dataset
    mask_time = np.logical_and(grid_data.time.dt.day == 1, grid_data.time.dt.hour == 0)
    time_1st_day_each_month = grid_data.sel(time=mask_time).time

    last_day_each_month = grid_data.resample(time='1ME').last()
    global_sum = _calculate_global_sum(last_day_each_month,
                                       global_area,
                                       operation_values.offset,
                                       operation_values.scale,
                                       grid_data_fraction)

    # label time as 1st day of each month but in fact it is the last value of each month
    global_sum['time'] = time_1st_day_each_month

    return global_sum
