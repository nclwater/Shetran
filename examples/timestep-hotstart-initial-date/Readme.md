# Hotstart: initial state at a date (mode 2)

Starts at 1977-10-26 with the water and the snow of a dump of another date (1977-10-21). The start of the
simulation (FR4) does not change, so input files without dates would also be read at the right
place.

Base model: `change-met-date-gap-ref` (`Cobres1D` with dated met files).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR6 | End time 1977-12-01 → 1977-11-15 (1080 h) |
| `input_cob_frd.txt` FR24 | Snow component on |
| `input_cob_frd.txt` FR26 | Hotstart read, first dump after 480 h, mode 2 with the date 1977-10-26 |
| `input_cob_smd.txt`, `input_cob_tmax.txt`, `input_cob_tmin.txt`, visualisation plan | As in `timestep-hotstart-initial-write`, but without initial snow |
| `hot.txt` | New: written by `timestep-hotstart-initial-write` |
| `rundata_cob.txt` entries 15, 28, 45, 46 | The new files |

## Expected signature

* The run starts at 600 h.
* The first record of the visualisation has the state of the dump: 338.3 mm of snow (the input
  file has none) and 0.0658 m of water on the surface.
* The totals of the balance start at zero.
* The results are those of `timestep-hotstart-initial-start`, apart from the time (600 h).
  `check_hotstart.py -c initial-state` compares them.

The run finishes normally (exit code 0).
