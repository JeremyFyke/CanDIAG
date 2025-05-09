"""Perform operations related to IO of CCCma and grid area files."""
from os.path import exists, splitext, join
import xarray as xr
import subprocess
import os

from common import FIX_VARIABLES, create_time_labels, create_file_names_offline


NCCRIP_PATH = f"{os.environ.get('WRK_DIR')}/executables/bin_diag/nccrip_float1"


def _get_month_str(month):
    return str(month).zfill(2)


def _build_folder_name(file_type, month_str, offline_parameters=None):
    """Generate folder path based on offline parameters or default."""
    if offline_parameters is None:
        return f"{file_type}{month_str}"

    file_base = create_file_names_offline(
        offline_parameters.get('runid'),
        offline_parameters.get('year'),
        month_str,
        file_type
    )

    return join(
        offline_parameters.get('run_path'),
        offline_parameters.get('runid'),
        "data",
        file_base
    )


def _run_nccrip(folder_name, variables):
    """Run nccrip on the given file name."""
    command = [NCCRIP_PATH, f"var={' '.join(sorted(set(variables)))}", folder_name]
    subprocess.run(command, check=True)


def _nccrip_2_ncdf_file(variables, month, file_type, offline_parameters=None):
    """Use nccrip to generate the NetCDF file."""
    month_str = _get_month_str(month)
    folder_name = _build_folder_name(file_type, month_str, offline_parameters)
    _run_nccrip(folder_name, variables)


def _create_ncdf_nccrip_name(variable, month, file_type, offline_parameters=None):
    """Create NetCDF filename for use with nccrip."""
    month_str = _get_month_str(month)
    var_str = variable.lower()

    if offline_parameters:
        file_base = create_file_names_offline(
            offline_parameters['runid'],
            offline_parameters['year'],
            month_str,
            file_type
        )
        file_name = join(
            offline_parameters['run_path'],
            offline_parameters['runid'],
            "data",
            f"{file_base[:10]}_{var_str}.nc"
        )
    else:
        file_name = f"{file_type}{month_str}_x_{var_str}.nc"

    return splitext(file_name)[0] + "_data_desc.nc" if variable in FIX_VARIABLES else file_name


def _load_ncdf_files(variables, file_type, year, month, offline_parameters=None):
    """Load NetCDF files generated previously using nccrip."""
    combined_ds = None
    time_dim_map = {}

    for var in variables:
        file_path = _create_ncdf_nccrip_name(var, month, file_type, offline_parameters)
        if not exists(file_path):
            print("Missing file:", file_path)
            continue

        ds = xr.load_dataset(file_path)

        if var in FIX_VARIABLES:
            ds = ds.isel(time=0).drop_vars("time")
        else:
            ds = _process_time_and_level(ds, year, month, time_dim_map, combined_ds)

        # Remove lon=360 (duplicate of lon=0)
        ds = ds.sel(lon=ds.lon != 360.0)

        combined_ds = ds if combined_ds is None else combined_ds.merge(ds)

    return combined_ds


def _process_time_and_level(ds, year, month, time_dim_map, combined_ds):
    """Adjust time and level dimensions for merging compatibility."""
    ds = create_time_labels(ds, year, month)
    time_len = ds.dims["time"]

    # Handle time dimension naming
    time_dim_name = _get_or_assign_time_name(time_len, time_dim_map)
    if time_dim_name != "time":
        ds = ds.rename({"time": time_dim_name})

    # Handle level dimension naming
    if "lev" in ds.dims:
        ds = ds.rename({"lev": "level"})

        if combined_ds is not None:
            level_coord_name = _match_or_create_level_coord(ds, combined_ds)
            if level_coord_name != "level":
                ds = ds.rename({"level": level_coord_name})

    return ds


def _get_or_assign_time_name(length, time_dim_map):
    """Assign unique name to each time frequency."""
    for name, size in time_dim_map.items():
        if size == length:
            return name
    name = "time" if not time_dim_map else f"time{len(time_dim_map)}"
    time_dim_map[name] = length
    return name


def _match_or_create_level_coord(ds, combined_ds):
    """Match level coordinates across datasets or assign a new name."""
    existing_levels = [coord for coord in combined_ds.coords if coord.startswith("level")]
    for coord in existing_levels:
        if (combined_ds.coords[coord] == ds.coords["level"]).all():
            return coord
    return f"level{len(existing_levels)}"


def _load_files_after_january(
        variables, file_type, year, original_ds,  offline_parameters=None
):
    # Check if there are variables to be loaded (one could load FIX_VARIABLES only)
    for month in range(2, 13):
        _nccrip_2_ncdf_file(variables, month, file_type, offline_parameters)
        monthly_temp_ds = _load_ncdf_files(
            variables, file_type, year, month, offline_parameters
        )
        original_ds = original_ds.merge(monthly_temp_ds)

    return original_ds


def _load_annual_file_nccrip_core(variables, year, file_type, offline_parameters=None):
    """
    Core function to load annual NetCDF files, online or offline.

    Args:
        variables (list of str): Target variables to load.
        year (int): Simulation year.
        file_type (str): 'gs' or 'tm'.
        offline_parameters (dict, optional): Offline mode params (runid, run_path, etc.).

    Returns:
        Tuple[xr.Dataset, xr.Dataset or None]: Annual dataset, fixed variables dataset.
    """
    variables = list(variables)
    fixed_ds = None
    month = 1

    def call_nccrip_and_load(vars_to_load):
        _nccrip_2_ncdf_file(vars_to_load, month, file_type, offline_parameters)
        return _load_ncdf_files(vars_to_load, file_type, year, month, offline_parameters)

    if file_type == 'gs':
        all_vars = variables + FIX_VARIABLES
        jan_ds = call_nccrip_and_load(all_vars)

        fixed_vars = [v for v in FIX_VARIABLES if v in jan_ds.variables]
        fixed_ds = jan_ds[fixed_vars]

        if "DPTH" in fixed_ds:
            fixed_ds["NO_GLACIER_BINARY"] = xr.where(fixed_ds.DPTH < -3.5, 0, 1)
            fixed_ds["NO_GLACIER_OR_BEDROCK_BINARY"] = xr.where(fixed_ds.DPTH <= -3.0, 0, 1)

        annual_ds = jan_ds[[v for v in variables if v in jan_ds.variables]]
    else:
        annual_ds = call_nccrip_and_load(variables)

    if variables:
        annual_ds = _load_files_after_january(
            variables, file_type, year, annual_ds, offline_parameters
        )

    return annual_ds, fixed_ds


def load_annual_file_nccrip(variables, year, file_type):
    """Online version of nccrip annual loader."""
    return _load_annual_file_nccrip_core(variables, year, file_type)


def load_annual_file_nccrip_offline(variables, year, file_type, runid, run_path):
    """Offline version of nccrip annual loader."""
    offline_parameters = {"year": year, "runid": runid, "run_path": run_path}
    return _load_annual_file_nccrip_core(variables, year, file_type, offline_parameters)
