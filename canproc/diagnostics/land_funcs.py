"""Functions for land pipelines."""
import xarray as xr
from canproc.processors.xarray_ops import to_array
import pandas as pd
import numpy as np

# removes the valid soil permeable depth from glaciers in DZG
def fix_DZG(data, DPTH):

    if isinstance(data, xr.Dataset):
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/xarray_ops.py?ref_type=heads
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/base.py?ref_type=heads
        data = to_array(data)

    if isinstance(DPTH, xr.Dataset):
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/xarray_ops.py?ref_type=heads
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/base.py?ref_type=heads
        DPTH = to_array(DPTH)
    # get glacier mask from DPTH
    # dv = list(DPTH.data_vars)[0]
    # DPTH = DPTH[dv]
    # DPTH = DPTH['DPTH]

    mask_for_glaciers = DPTH.where(DPTH<-3.5).notnull()

    # before applying glacier mask, use max at each DZG level to fix sdepth coords like in level_to_sdepth
    data = data.rename(
        {"level": "sdepth"}
    )
    new_sdepth_vals = np.squeeze(data.max(dim=("lat","lon")).values)
    data = data.assign_coords({"sdepth":np.round(np.cumsum(new_sdepth_vals),1)})    

    # mask out glaciers at all sdepth levels
    data = xr.where(
        mask_for_glaciers,
        0,
        data
    )
    return data

# manages sdepth coordinate replacement of level coming out of model
def level_to_sdepth(data, DZG):

    if isinstance(DZG, xr.Dataset):
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/xarray_ops.py?ref_type=heads
        # https://gitlab.com/LandonRieger/canesm-processor/-/blob/main/src/canproc/processors/base.py?ref_type=heads
        DZG = to_array(DZG)

    # use max at each DZG level to fix sdepth coords like in level_to_sdepth
    data = data.rename(
        {"level": "sdepth"}
    )
    new_sdepth_vals = np.squeeze(DZG.max(dim=("lat","lon")).values)
    data = data.assign_coords({"sdepth":np.round(np.cumsum(new_sdepth_vals),1)})

    return data