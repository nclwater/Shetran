# Timestep finding: snow cap with warm temperature input (reference)

Reference run for observations 12 and 13 in
`docs/time_control/overview_current.md`. It shows how the snow cap behaves
when `TA` is read from data and is above 0 °C.

Base model: `Slapton-1D-1year-nitrate`. Same as `timestep-snow-ta-missing`,
plus temperature files.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_frd.txt` FR6 | End time 1991-01-01 → 1990-02-01 (744 h) |
| `input_slap_frd.txt` FR24 | `T F F T`: snowmelt component on |
| `input_slap_smd.txt` | New: degree-day snow model, uniform initial snow depth 200 mm (130 mm water equivalent) |
| `rundata_slap.txt` entry 15 | `input_slap_smd.txt` |
| `rundata_slap.txt` entries 45/46 | `input_slap_tmax.txt` / `input_slap_tmin.txt` |
| `input_slap_tmax.txt`, `input_slap_tmin.txt` | New: constant 10 °C / 0 °C, one value per EPD record (24 h), so `TA` = 5 °C |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate (MN) component off; the `input_slap_mn*.txt` files are removed |

## Expected behaviour

* While there is snow, the step is capped at 0.5 h (156 of 885 steps).
* The snow store is empty from the 96.4 h mass-balance row on. After that,
  the steps grow to `TMAX` = 1 h.

The run finishes normally (exit code 0).
