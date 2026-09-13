"""Python run time diagnostics (RTD) main script."""
import argparse
import os
from datetime import datetime
import sys
import traceback

import xarray as xr

from common import (
    adjust_annual_ds,
    combine_previous_dataset,
    generate_grid_area,
    load_json,
    log_message,
)
from file_management_nccrip import load_annual_file_nccrip
from operations import call_operation, variable_combination


def _main_nccrip(stdout_file, year, infile, previous_data=None):

    print('Loading json file.')
    rtd_config, variables = load_json()

    variables['gs'] = [v for v in variables['gs']]

    print('Converting annual gs files to nc files using nccrip.')
    annual_gs, land_fractions = load_annual_file_nccrip(stdout_file, variables['gs'], year, infile, 'gs')
    log_message(stdout_file, "")
    log_message(stdout_file, annual_gs)
    log_message(stdout_file, "")

    print('Reading grid area.')
    area = generate_grid_area(land_fractions['FLND'])

    print('Variable loop.')
    rtd_dataset = None
    for file_type, var in variables.items():  # starts with gs, then tm
        if file_type == 'tm':
            del annual_gs

            log_message(stdout_file, "")
            log_message(stdout_file, "attempting load_annual_file_nccrip for tm case")
            log_message(stdout_file, "")

            annual_tm, _ = load_annual_file_nccrip(stdout_file, variables[file_type], year, infile, file_type)

        for v in var:
            log_message(stdout_file, "")
            log_message(stdout_file, f"Variable Loop: {v}")
            log_message(stdout_file, "")

            var_list = v.split(',')
            print(var_list)
            if file_type == 'tm':
                annual_ds = annual_tm
            else:
                annual_ds = annual_gs

            variables_present = [var for var in var_list if var in annual_ds.variables]
            log_message(stdout_file, "")
            log_message(stdout_file, f"variables_present: {variables_present}")
            log_message(stdout_file, "")

            if len(variables_present) == len(var_list):
                annual_ds = annual_ds[var_list]
                annual_ds = adjust_annual_ds(annual_ds, v)

                log_message(stdout_file, "")
                log_message(stdout_file, f"running variable combination loop for {v} under {file_type}")
                log_message(stdout_file, "")

                for var_key, var_values in rtd_config[v]['ncdf_name'].items():
                    log_message(stdout_file, "")
                    log_message(stdout_file, f"var_key: {var_key}")
                    log_message(stdout_file, "")

                    if len(var_list) > 1:
                        try:
                            annual_ds = variable_combination(
                                annual_ds,
                                var_list,
                                var_values['variable_combination']
                            )
                        except Exception as e:
                            log_message(stdout_file, f"error in variable_combination: {e}")

                    operation_ds = call_operation(
                        annual_ds, v, var_key, var_values, area, land_fractions, stdout_file
                    )

                    if rtd_dataset is None:
                        rtd_dataset = operation_ds
                    else:
                        rtd_dataset = xr.merge([rtd_dataset, operation_ds])

                    log_message(stdout_file, "")
                    log_message(stdout_file, "rtd_dataset:")
                    log_message(stdout_file, str(rtd_dataset))
                    log_message(stdout_file, f"size of rtd_dataset in GB: {rtd_dataset.nbytes / (1024**3)}")
                    log_message(stdout_file, "")

                del annual_ds

    print('Combining final file.')
    log_message(stdout_file, "")
    log_message(stdout_file, "Combining final file")
    log_message(stdout_file, "")
    final_ds = combine_previous_dataset(rtd_dataset, previous_data)

    return final_ds


if __name__ == '__main__':

    parser = argparse.ArgumentParser(
        description="python run time diagnostics (RTD).",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    parser.add_argument("WRK_DIR", help="WRK_DIR location for run settings")
    parser.add_argument("year", help="Year of the run")
    parser.add_argument("file_type", help="Model output file type")
    parser.add_argument("previous_ncdf_file", help="Previous NCDF file if exists",
                        nargs='?', const=None)

    args = vars(parser.parse_args())

    print('Arguments received. Starting RTD.')

    stdout_file = os.path.join(args['WRK_DIR'], '.pyrtd_stdout.txt')
    with open(stdout_file, 'a'):
        pass

    current_datetime = datetime.now()
    log_message(stdout_file, "", mode='w')
    log_message(stdout_file, "")
    log_message(stdout_file, f"running diagnostic loop at {current_datetime}")

    try:
        rtd_ds = _main_nccrip(stdout_file, int(args['year']), args['file_type'], args['previous_ncdf_file'])
    except Exception as e:
        log_message(stdout_file, "")
        log_message(stdout_file, "Error in RTD main loop:")
        log_message(stdout_file, str(e))
        log_message(stdout_file, traceback.format_exc())
        log_message(stdout_file, sys.stdout.read())
        sys.exit(1)

    log_message(stdout_file, "Saving RTD file.")
    log_message(stdout_file, rtd_ds)
    log_message(stdout_file, f"Size of rtd_ds: {rtd_ds.nbytes / (1024**3)} GB")
    log_message(stdout_file, "")

    rtd_ds.to_netcdf('classic_rtd.nc')

    log_message(stdout_file, "pyRTD done.")
