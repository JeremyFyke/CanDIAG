# Naming Convention for RTD variables

The name convention for a variable \$var is as follows: `$var_$misc_$space_$time`, where the
misc, space, and time tags are optional indicators for what processing has been done to the variable.
The `time` tag includes an indicator for any time averaging. The `space` tag includes an indicator for any
spatial averaging and if any masks were applied. The `misc` tag is a general tag that can be added to
describe other operations if desired.

For example:

- `st_l_mon` would be the monthly screen temperature ST over land.

- `bco_vi_g_ac` would be the annual cycle of hydrophobic black C burden BCO (VI03 selected from VSXX)

- `pcpc_nh_an` would be the monthly conv. precipitation rate in NH(30N-90N)

Misc
---

`vi`: selected level from VSXX variable (vertically-integrated tracer amount)


Spatial Averaging
---

`g`: spatial average taken over global grid

`w`: spatial average over ocean sea water tile

`dl`: spatial average over land tile (dry)

`u`: spatial average over unresolved lake tile

`i`: spatial average over sea ice tile

`ll`: spatial average over land plus lakes

`l`: spatial average over land (includes unresolved lakes)

`oi` spatial average over ocean sea water + ice tiles

`a`: spatial average over land without Antarctica

`n`: spatial average over land without glaciers

`nh`: spatial average over NH extratropics (30N-90N)

`tr`: spatial average over tropics (30S-30N)

`sh`: spatial average over SH extratropics (30S-90S)

`nino3`: spatial average over Nino3 index region (5S-5N; 90W-150W =210E-270E)

`nino34`: spatial average over Nino3.4 index region (5S-5N; 170W-120W=190E-240E)

`nino3`: spatial average over Nino4 index region (5S-5N; 160E-150W =160E-210E)

Time Averaging
---

`mon`: monthly average

`ac`: annual cycle (average over each month)

`an`: annual average
