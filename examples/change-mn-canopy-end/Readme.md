# Nitrate: canopy table that ends before the run

Tests the end of the canopy table for the nitrate uptake (`MNP11`), see commit 3.13 in
`docs/time_control/work_plan01/3.13_canopy_table_end.md`.

After its last row the last value holds, with a warning. Before the commit, the canopy
factor jumped to 1, which caused uptake in a single step.

Base model: `Slapton-1D-1year-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_mnpl.txt` MNP11 | Table ends at day 140. The factor is 0.80 at days 135 and 140, so there is no uptake just before the end |
| `input_slap_frd.txt` FR6 | End time → 1990-06-10 (160 days) |

## Expected signature

* One warning 1075 for vegetation type 1.
* Nitrogen lost (`mn-extraN`) at 3360.3 h, just after day 140: 0.01370681 kg/m². Before the
  commit 0.01370724 kg/m², because the uptake in the step after day 140 was 4.3·10⁻⁷ kg/m²
  too high.

The run finishes normally (exit code 0).
