# Gap in dated met files, reference

Reference for `change-met-date-gap`, see commit 3.3 in
`docs/time_control/work_plan01/3.03_time_stamps.md`. The check is `met-date-gap` in
`check_changes_findings.py`.

Base model: `change-met-date-gap`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_wet_prd.txt` | The 48 missing records are written out, with zero rain |
| `input_wet_epd.txt` | The 2 missing records are written out, with values interpolated between the records on both sides: 2.5648 mm on 1977-10-10 and 3.0032 mm on 1977-10-11 |

## Expected signature

* Rain 297.009 mm, transpiration 42.818 mm, soil evaporation 17.081 mm, aquifer flow
  −113.574 mm.
* `change-met-date-gap` gives the same results. Only its PRI file has two more
  warnings (1079) and the number of gaps.

The run finishes normally (exit code 0).
