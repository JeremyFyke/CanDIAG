"""Python run time diagnostics (RTD) main script."""
import argparse
import xarray as xr
import os
from datetime import datetime
import sys

# import cccbuffer
from operations import call_operation, variable_combination
from file_management_nccrip import load_annual_file_nccrip
from common import generate_grid_area, load_json, adjust_annual_ds, combine_previous_dataset


def _main_nccrip(stdout_file, year, previous_data=None):

    print('Loading json file.')
    rtd_config, variables = load_json()

    # removing hefty layered variables
    vars_to_remove = ['TG', 'WGL', 'WGF']
    variables['gs'] =  [v for v in variables['gs'] if v not in vars_to_remove]

    print('Converting annual gs files to nc files using nccrip.')
    annual_gs, land_fractions = load_annual_file_nccrip(stdout_file,variables['gs'], year, 'gs')

    with open(stdout_file, 'a') as f:
        print('',file=f)
    with open(stdout_file, 'a') as f:
        print(
            annual_gs,
            file=f
        )
    with open(stdout_file, 'a') as f:
        print('',file=f)        

    print('Reading grid area.')
    area = generate_grid_area(land_fractions['FLND'])

    print('Variable loop.')
    rtd_dataset = None
    for file_type, var in variables.items(): # starts with gs, then tm
        if file_type == 'tm':
            del annual_gs

            with open(stdout_file, 'a') as f:
                print('',file=f)            
            with open(stdout_file, 'a') as f:
                print(
                    'attempting load_annual_file_nccrip for tm case',
                    file=f
                )
            with open(stdout_file, 'a') as f:
                print('',file=f)                

            annual_tm, _ = load_annual_file_nccrip(stdout_file,variables[file_type], year, file_type)

        for v in var:

            with open(stdout_file, 'a') as f:
                print('',file=f)            
            with open(stdout_file, 'a') as f:
                print(
                    'Variable Loop: {}'.format(v),
                    file=f
                )
            with open(stdout_file, 'a') as f:
                print('',file=f)

            var_list = v.split(',')
            print(var_list)
            if file_type == 'tm':
                annual_ds = annual_tm
            else:
                annual_ds = annual_gs

            variables_present = [var for var in var_list if var in annual_ds.variables]
            with open(stdout_file, 'a') as f:
                print('',file=f)            
            with open(stdout_file, 'a') as f:
                print(
                    'variables_present: {}'.format(variables_present),
                    file=f
                )
            with open(stdout_file, 'a') as f:
                print('',file=f)     

            if len(variables_present) == len(var_list):
                annual_ds = annual_ds[var_list]
                annual_ds = adjust_annual_ds(annual_ds, v)

                with open(stdout_file, 'a') as f:
                    print('',file=f)            
                with open(stdout_file, 'a') as f:
                    print(
                        'running variable combination loop for {} under {}'.format(v,file_type),
                        file=f
                    )
                with open(stdout_file, 'a') as f:
                    print('',file=f)       

                for var_key, var_values in rtd_config[v]['ncdf_name'].items():

                    with open(stdout_file, 'a') as f:
                        print('',file=f)            
                    with open(stdout_file, 'a') as f:
                        print(
                            'var_key: {}'.format(var_key),
                            file=f
                        )
                    with open(stdout_file, 'a') as f:
                        print('',file=f)    

                    if len(var_list) > 1:
                        try:
                            annual_ds = variable_combination(annual_ds,
                                                            var_list,
                                                            var_values['variable_combination']
                                                            )
                        except Exception as e:
                            with open(stdout_file, 'a') as f:
                                print(
                                    'error in variable_combination : {}'.format(e),
                                    file=f
                                )                                

                    try:
                        operation_ds = call_operation(annual_ds, v, var_key,
                                                    var_values, area, land_fractions)
                    except Exception as e:
                        with open(stdout_file, 'a') as f:
                            print(
                                'error in call_operation : {}'.format(e),
                                file=f
                            )                          

                    if rtd_dataset is None:
                        rtd_dataset = operation_ds
                    else:
                        rtd_dataset = xr.merge([rtd_dataset, operation_ds])


                    with open(stdout_file, 'a') as f:
                        print('',file=f)            
                    with open(stdout_file, 'a') as f:
                        print(
                            'rtd_dataset:',
                            file=f
                        )
                    with open(stdout_file, 'a') as f:
                        print(
                            rtd_dataset,
                            file=f
                        )            
                    with open(stdout_file, 'a') as f:
                        print(
                            'size of rtd_dataset in GB: {}'.format(str(rtd_dataset.nbytes/(1024**3))),
                            file=f
                        )                                           
                    with open(stdout_file, 'a') as f:
                        print('',file=f)                            

                del annual_ds

        # # added by Luke to remove these from memory to see if we can manage at 1deg resolution
        # if file_type == 'gs':
        #     del annual_gs
        # else:
        #     del annual_tm

    print('Combining final file.')
    with open(stdout_file, 'a') as f:
        print('',file=f)            
    with open(stdout_file, 'a') as f:
        print(
            'Combining final file',
            file=f
        )
    with open(stdout_file, 'a') as f:
        print('',file=f)         
    final_ds = combine_previous_dataset(rtd_dataset, previous_data)

    return final_ds

if __name__ == '__main__':

    parser = argparse.ArgumentParser(
        description="python run time diagnostics (RTD).",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    parser.add_argument("WRK_DIR", help="WRK_DIR location for run settings")
    parser.add_argument("year", help="Year of the run")
    parser.add_argument("previous_ncdf_file", help="Previous NCDF file if exists",
                        nargs='?', const=None)

    args = vars(parser.parse_args())
    
    print('Arguments received. Starting RTD.')

    stdout_file=os.path.join(args['WRK_DIR'],'pyrtd_stdout.txt')
    with open(stdout_file, 'a'):
        pass

    current_datetime = datetime.now()

    with open(stdout_file,'a') as f:
        print('',file=f)
        print('',file=f)            
    with open(stdout_file,'a') as f:
        print(
            'testing diagnostic loop at {}'.format(current_datetime),
            file=f
        )

    rtd_ds = _main_nccrip(stdout_file,int(args['year']), args['previous_ncdf_file'])

    with open(stdout_file,'a') as f:
        print(
            'End of testing \n \n',
            file=f
        )    
        print('Saving RTD file.',file=f)
        print(rtd_ds,file=f)

    rtd_ds.to_netcdf('classic_rtd.nc')

    with open(stdout_file,'a') as f:    
        print('pyRTD done.',file=f)
