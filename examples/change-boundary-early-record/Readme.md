# Boundary series with a record before the start of the run

Tests the reader of boundary series, see commit 3.5 in
`docs/time_control/work_plan01/3.05_boundary_series.md` (problem 14 in
`docs/time_control/changes_hotstart.md`).

The time stamp of a boundary record is the end of its interval, so a record before the
start of the run has no effect on the run.

Base model: `change-sy-boundary-zero`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_bfb.txt` | One earlier record: 1979-12-31 00:00, 1.0E-6 m/s in all categories |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1980-01-13 → 1980-01-06 (120 h) |

## Expected signature

* Discharge 40.356 mm, aquifer flow 1.009 mm. The run without the earlier record gives
  exactly the same results.
* Before the commit, the first step got the base flow of the 24 h before the start with
  the wrong sign: discharge 28.851 mm, aquifer flow −84.199 mm.

The run finishes normally (exit code 0).
