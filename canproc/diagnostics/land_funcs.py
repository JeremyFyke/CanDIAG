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
def generate_landCoverFrac(LAND: xr.Dataset | xr.DataArray, CURF: xr.Dataset | xr.DataArray, LAKE: xr.Dataset | xr.DataArray):

    # land ocean lakes = 1 to start with, then consider others
    LAND = to_array(LAND)
    CURF_arr = to_array(CURF)
    LAKE = to_array(LAKE)

    # Adjust PFT frac to be per grid-cell, not per land area
    CURF_gridcell = CURF_arr * LAND

    # Sum PFTs across level and calculate bare ground (results in time,lat,lon)
    PFT_total = CURF_gridcell.sum(dim="vegtype")
    BARE = LAND - PFT_total

    bare = BARE.expand_dims(vegtype=["Bare ground"])
    lakes = LAKE.expand_dims(vegtype=["Lakes"])

    # Concatenate: ensure all have same dims (vegtype, time, lat, lon)
    all_veg = xr.concat([bare, lakes, CURF_gridcell], dim="vegtype")
    ds = xr.Dataset({"landCoverFrac": all_veg})

    # found in checks that some cells sum to 1.00000012 when summing Bare, Lakes and PFTs
    # control for this with a mask and lower values a bit
    gcell_max = 0.99999
    new_PFT_total = ds['landCoverFrac'].sum(dim='vegtype')
    exceedence_mask = xr.where(new_PFT_total > gcell_max, True, False)
    fixed_fractional_cvg = ds['landCoverFrac'] / new_PFT_total * gcell_max
    ds_fixed = xr.full_like(ds,fill_value=0)
    ds_fixed['landCoverFrac'] = xr.where(
        exceedence_mask,
        fixed_fractional_cvg * 100,
        ds['landCoverFrac'] * 100
    )
    ds_fixed_out = xr.merge([ds_fixed, CURF[["lat_bnds", "lon_bnds"]]])
    return ds_fixed_out
