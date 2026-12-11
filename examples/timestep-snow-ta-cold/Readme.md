# Timestep finding: snow cap with cold temperature input (reference)

Reference run for observations 12 and 13 in
`docs/time_control/overview_current.md`. It shows that the snow cap does not
trigger when `TA` is read from data and is below 0 °C. It is also the
comparison run for `timestep-snow-ta-missing` and
`timestep-snow-ta-cold-nitrate`.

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
| `input_slap_tmax.txt`, `input_slap_tmin.txt` | New: constant −5 °C / −10 °C, one value per EPD record (24 h), so `TA` = −7.5 °C |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate (MN) component off; the `input_slap_mn*.txt` files are removed |

## Expected behaviour

* No step is capped at 0.5 h. The steps grow to `TMAX` = 1 h (814 steps).
* No snow melts. The snow store grows from 130.0 to 172.0 mm water
  equivalent.

The run finishes normally (exit code 0).
