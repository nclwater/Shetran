# Vegetation tables that end before the run

Tests the check of the time-varying vegetation tables, see commit 1.2 in
`docs/time_control/work_plan01/1.02_vegetation_tables.md`.

Base model: `change-met-vegetation`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET11, ET13 | The `PLAI` and `CLAI` tables end on day 20 (relative values 0.7 and 4.0, the first row is unchanged); the run is 31 days long |

## Expected signature

* The run stops at input with fatal error 1075, which names the table, the
  vegetation type, the days it covers and the length of the run.
* Before the commit, the run went on. After the last row, the values were
  interpolated with rows that were not read.

The run stops with an error (exit code 1).
