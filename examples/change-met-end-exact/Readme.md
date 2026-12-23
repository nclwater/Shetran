# Meteorological and boundary series that end exactly with the run

Tests the end of input series, see commit 1.1 in
`docs/time_control/work_plan01/1.01_series_end.md`.

The last step of a run ends after the end of the run. A series that covers the
run exactly must be accepted all the same. The run is
1464.000000000029 h long, because times are computed from dates, so the test
also needs the tolerance `TIME_TOLERANCE` (0.01 h).

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR6 and output times | All dates two years later: 1979-10-01 to 1979-12-01 (1464 h) |
| `input_cob_bhb.txt` | Dates two years later; the last record is 1979-12-01 |
| `input_wet_prd.txt` | 1464 hourly records, exactly the length of the run |
| `input_wet_epd.txt` | 61 daily records, exactly the length of the run |

## Expected signature

* The run ends normally. The water balance is that of `Cobres1D` up to the last
  full hour.
* Before the commit, the run stopped with error 1046 (end of the `BHB` file) in the
  last step.

The run finishes normally (exit code 0).
