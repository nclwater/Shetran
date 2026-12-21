# Code review finding: gap in a dated meteorological file

Covers 1.5 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

The dates of dated files are read and checked for their format, but they are
not used. A gap in the file shifts all later records to earlier times.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_etd.txt` ET1 | Dated rain and PE files (fourth flag T) |
| `input_wet_prd.txt`, `input_wet_epd.txt` | Dated; the rows for 1977-10-10 and 1977-10-11 are missing |

## Expected signature

* No message. All rain after day 9 comes two days early. Transpiration 41.568
  mm (42.878 mm without the gap, as in `Cobres1D`), aquifer flow −119.542 mm
  (−112.757 mm).
* The fix is a fatal input error or an interpretation of the date. The first
  needs the expected exit code 1.

The run finishes normally (exit code 0).
