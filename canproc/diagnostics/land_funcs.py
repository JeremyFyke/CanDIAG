"""Functions for land pipelines."""
import xarray as xr
from canproc.processors.xarray_ops import to_array

# removes the valid soil permeable depth from glaciers in DZG
def fix_DZG(data, DPTH):

    if isinstance(data, xr.Dataset):
        data = to_array(data)

    if isinstance(DPTH, xr.Dataset):
        DPTH = to_array(DPTH)

    mask_for_glaciers = DPTH.where(DPTH<-3.5).notnull()

    # mask out glaciers at all sdepth levels
    data = xr.where(
        mask_for_glaciers,
        0,
        data
    )
    return data

# landCoverFrac
def generate_landCoverFrac(FLND_single_field, CURF, FLKU_single_field):

    # land ocean lakes = 1 to start with, then consider others
    FLND_single_field = to_array(FLND_single_field)
    CURF = to_array(CURF)
    FLKU_single_field = to_array(FLKU_single_field)

    # Adjust PFT frac to be per grid-cell, not per land area
    CURF_gridcell = CURF * FLND_single_field

    # Sum PFTs across level and calculate bare ground (results in time,lat,lon)
    PFT_total = CURF_gridcell.sum(dim="level")
    BARE = FLND_single_field - PFT_total

    # If CURF has 'time', broadcast BARE and FLKU to match (add time dim)
    if 'time' in CURF.dims:
        # BARE: (time, lat, lon)
        BARE = BARE
        # Lakes: broadcast along time
        lakes = FLKU_single_field.expand_dims(time=CURF['time']).transpose("time", "lat", "lon")
    else:
        lakes = FLKU_single_field

    bare = BARE.expand_dims(vegtype=["Bare ground"])
    lakes = lakes.expand_dims(vegtype=["Lakes"])

    pft_labels = [
        'NdlEvgTr','NdlDcdTr','BdlEvgTr','BdlDCoTr','BdlDDrTr',
        'CropC3','CropC4','GrassC3','GrassC4'
    ]
    pfts = CURF_gridcell.copy()
    pfts['level'] = pft_labels
    pfts = pfts.rename({"level": "vegtype"})

    # Concatenate: ensure all have same dims (vegtype, time, lat, lon)
    all_veg = xr.concat([bare, lakes, pfts], dim="vegtype")
    ds = xr.Dataset({"landCoverFrac": all_veg})

    # found in checks that some cells sum to 1.00000012 when summing Bare, Lakes and PFTs
    # control for this with a mask and lower values a bit
    gcell_max = 0.99999
    exceedence_mask = xr.where(ds['landCoverFrac'].sum(dim='vegtype') > gcell_max, True, False)
    fixed_fractional_cvg = ds['landCoverFrac'] / ds['landCoverFrac'].sum(dim='vegtype') * gcell_max
    ds_fixed = xr.full_like(ds,fill_value=0)
    ds_fixed['landCoverFrac'] = xr.where(
        exceedence_mask,
        fixed_fractional_cvg * 100,
        ds['landCoverFrac'] * 100
    )
    return ds_fixed    
