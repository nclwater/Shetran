# Meteorological series that ends before the run

Tests the end of input series, see commit 1.1 in
`docs/time_control/work_plan01/1.01_series_end.md`.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_wet_prd.txt` | Only the first 720 of the hourly records (30 days); the run is 1464 h long |

## Expected signature

* The run stops at 720 h with fatal error 1075, which names the file, the time of
  its end, the number of records, the record interval and the end of the run.
* Before the commit, rain was 0 from 720 h on, with one line in the PRI file.

The run stops with an error (exit code 1).
