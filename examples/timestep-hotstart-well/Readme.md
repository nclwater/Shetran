# Hotstart: irrigation from a well

Small model for the restart test `check_hotstart.py` (case `well`). A well pumps water that is
spread on the surface in the *next* step, so the pumped flow is part of the state.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_vsd.txt` VS11, VS12 | One well in element 1, screen 3 to 5 m below ground; the water goes to the same element |
| `input_cob_wld.txt` | New: abstraction 0, 0.010, 0.030 and 0.015 m³/s until 1, 3 and 8 October and to the end |
| `rundata_cob.txt` entry 31 | `input_cob_wld.txt` |
| `input_cob_frd.txt` FR6 | End time 1977-12-01 → 1977-10-21 (480 h) |

## Expected signature

* Restarted runs are exact. Without the item `vss/well_flow` in the hot file, all values differ
  from the first step on.

The run finishes normally (exit code 0).
