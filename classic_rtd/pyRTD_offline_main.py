"""Python run time diagnostics (RTD) main script."""
import argparse
import xarray as xr

# import cccbuffer
from operations import call_operation, variable_combination
from file_management_nccrip import load_annual_file_nccrip_offline
from common import generate_grid_area, load_json, adjust_annual_ds, combine_previous_dataset

def _main(runid, year, run_path, previous_data=None):

    file_type = 'gs'
    print('Loading json file.')
    rtd_config, variables = load_json()
    print("variables", variables)

    print('Converting annual gs files to nc files using nccrip.')
    annual_gs, land_fractions = load_annual_file_nccrip_offline(variables[file_type], 
                                                                year, 
                                                                file_type, 
                                                                runid, 
                                                                run_path)

    print('Reading grid area.')
    area = generate_grid_area(land_fractions['FLND'])

    print('Variable loop.')
    rtd_dataset = None
    for file_type, var in variables.items():
        if file_type == 'tm':
            del annual_gs
            annual_tm, _ = load_annual_file_nccrip_offline(variables[file_type], year, 
                                                            file_type, runid, run_path)

        for v in var:
            var_list = v.split(',')
            print(var_list)
            if file_type == 'tm':
                annual_ds = annual_tm
            else:
                annual_ds = annual_gs

            variables_present = [var for var in var_list if var in annual_ds.variables]
            if len(variables_present) == len(var_list):
                annual_ds = annual_ds[var_list]
                annual_ds = adjust_annual_ds(annual_ds, v)
                for var_key, var_values in rtd_config[v]['ncdf_name'].items():
                    print(var_key)
                    if len(var_list) > 1:
                        annual_ds = variable_combination(annual_ds,
                                                         var_list,
                                                         var_values['variable_combination']
                                                         )

                    operation_ds = call_operation(annual_ds, v, var_key,
                                                  var_values, area, land_fractions)
                    if rtd_dataset is None:
                        rtd_dataset = operation_ds
                    else:
                        rtd_dataset = xr.merge([rtd_dataset, operation_ds])

                del annual_ds

    print('Combining final file.')
    final_ds = combine_previous_dataset(rtd_dataset, previous_data)

    return final_ds


if __name__ == '__main__':

    parser = argparse.ArgumentParser(
        description="offline python run time diagnostics (RTD).",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    parser.add_argument("runid", help="Unique indentifier of the run")
    parser.add_argument("year", help="Year of the run")
    parser.add_argument("run_path", help="Path where the run has the saved files")
    parser.add_argument("previous_ncdf_file", help="Previous NCDF file if exists",
                        nargs='?', const=None)

    args = vars(parser.parse_args())

    print('Arguments received. Starting RTD.')
    rtd_ds = _main(args['runid'], 
                   int(args['year']),
                   args['run_path'],
                   args['previous_ncdf_file'])

    # runid = 'ral-canesm-24jan-04'
    # year = 6000
    # run_path = '/fs/homeu2/eccc/crd/ccrn_shr/ral003/hall6/canesm_runs'
    # rtd_ds = _main(runid, year, run_path)

    print('Saving RTD file.')
    print(rtd_ds)
    rtd_ds.to_netcdf('classic_rtd.nc')
    print('pyRTD done.')
