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
