# Meteorological and boundary series that end exactly with the run

Tests the end of input series, see commit 1.1 in
`docs/time_control/work_plan01/1.01_series_end.md`.

A series that covers the run exactly must be accepted. The difference of the two
dates is 1464.000000000029 h, because the hour count passes 2^18 on 1979-11-27.
So the test needs the tolerance `TIME_TOLERANCE` (0.01 h) of the series.

It also tests the rounding of dates (`time_since_start` in `mod_time_control`).
Without it, 0:00 of a day is slightly after the end of the step at this hour,
and from 1979-11-27 on the daily balance has the storages of the day before.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR6 and output times | All dates two years later: 1979-10-01 to 1979-12-01 (1464 h) |
| `input_cob_bhb.txt` | Dates two years later; the last record is 1979-12-01 |
| `input_wet_prd.txt` | 1464 hourly records, exactly the length of the run |
| `input_wet_epd.txt` | 61 daily records, exactly the length of the run |

## Expected signature

* The run ends normally. The water balance is that of `Cobres1D` in all rows
  (`check_changes_findings.py -f met-end-exact`).
* Before the commit, the run stopped with error 1046 (end of the `BHB` file) in the
  last step.

The run finishes normally (exit code 0).
