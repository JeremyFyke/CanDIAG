"""Python run time diagnostics (RTD) post processing script."""
import argparse
import xarray as xr
import json
from os.path import join, dirname

from operations import variable_combination

def _main_post_processing(original_ncdf):

    print('Loading json file.')
    script_dir = dirname(__file__)  # <-- absolute dir the script is in
    with open(join(script_dir, 'rtd_post_processing.json')) as f:
        rtd_post_processing = json.load(f)

    # load in  ncdf
    original_ds = xr.load_dataset(original_ncdf)

    # loop throughout the dictionary
    for var_key, var_values in rtd_post_processing.items():

        # produce check to make sure that variables in json exist in ds
        component_vars_present = all(v in list(original_ds.data_vars) for v in var_values['variables'])

        if component_vars_present:

            # combining variables
            combined_ds = variable_combination(
                original_ds,
                var_values['variables'],
                var_values['variable_combination'],                             
            )

            # Apply scale and offset (with default offset of 0 if not present)
            scale = var_values.get('scale', 1)  # Default scale to 1 if not present
            offset = var_values.get('offset', 0)  # Default offset to 0 if not present
            combined_ds = combined_ds * scale + offset

            # adding atributes
            ncdf_attributes = {'unit', 'description', 'comment', 'short_description'}
            attributes = {k: var_values[k] for k in var_values.keys() & ncdf_attributes}
            if 'short_description' not in attributes:
                attributes['short_description'] = attributes["description"]

            combined_ds = combined_ds.assign_attrs(attributes)

            # adding variables to the original ncdf
            original_ds[var_key] = combined_ds

        else:

            print('Failure on {}'.format(var_key))
            print('')
            print(
                'The following variables required for post-processing {} are not \n\
            available in the classic rtd and must be included in rtd.json:'.format(var_key)
            )
            print('')
            for v in var_values['variables']:
                if v not in list(original_ds.data_vars):
                    print(v)
            print('')
            print('')



    print('Returning modified NCDF.')

    return original_ds

if __name__ == '__main__':

    parser = argparse.ArgumentParser(
        description="python run time diagnostics (RTD) post processing.",
        formatter_class=argparse.ArgumentDefaultsHelpFormatter)
    parser.add_argument("ncdf_file", help="RTD NCDF file")

    args = vars(parser.parse_args())
    
    print('Arguments received. Starting post processing RTD.')
    rtd_ds = _main_post_processing(args['ncdf_file'])
    print('Saving RTD file.')
    rtd_ds.to_netcdf('classic_rtd_postproc.nc') # add option for overwrite    
    print('pyRTD done.')
