# Hotstart: spin-up run for an initial state

Writes a hotstart file with water, snow and meltwater in transit. `timestep-hotstart-initial-date` and
`timestep-hotstart-initial-start` use its dump at 480 h as their initial state.

Base model: `change-met-date-gap-ref` (`Cobres1D` with dated met files).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR6 | End time 1977-12-01 → 1977-10-24 (552 h) |
| `input_cob_frd.txt` FR24 | Snow component on |
| `input_cob_frd.txt` FR26 | Writes dumps every 240 h |
| `input_cob_smd.txt` | New: degree-day snow model, initial snow depth 300 mm |
| `input_cob_tmax.txt`, `input_cob_tmin.txt` | New: dated; daily mean −3 °C until 14 October, 4 °C until 21 October, then between −4 and 6 °C |
| Visualisation plan | New items `snow_dep` and `psi` |
| `rundata_cob.txt` entries 15, 28, 45, 46 | The new files, and the hotstart file `output_cob_hot.txt` |

## Expected signature

* Dumps at 240 h, 480 h and the end. At 480 h: 338.3 mm of snow and two slugs of meltwater in transit.

The run finishes normally (exit code 0).
