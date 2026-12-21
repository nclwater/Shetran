# Snow finding: no evapotranspiration at or below 0 °C on snow-free ground

Covers decision D7 in `docs/time_control/snow/proposal.md`. Check it with
`check_changes_findings.py`.

With the snow component on, `SMET` skips ET whenever `TA` ≤ 0 °C, also where
there is no snow. This is a design decision and not a coding defect. Deciding
D7 (ET on snow-free elements as without the snow component) changes the
result.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 mm → 0 |
| `input_rain.txt` | No rain (40 daily values of 0) |
| `input_PE.txt` | Constant 3 mm/day |
| `input_slap_tmax.txt` / `input_slap_tmin.txt` | −1 / −3 °C (`TA` = −2 °C); 40 values |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-31 (720 h) |

## Expected signature

* No snow, potential evaporation 90 mm, actual evapotranspiration 0. With ET
  on snow-free ground: transpiration 85.2 mm.

The run finishes normally (exit code 0).
