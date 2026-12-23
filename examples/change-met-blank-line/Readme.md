# Code review finding: blank line at the end of a dated file

Covers 1.6 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

Fixed: blank lines at the end of a dated file mean the end of the data. Before, they
were treated as an invalid date.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_etd.txt` ET1 | Dated rain and PE files (fourth flag T) |
| `input_wet_prd.txt`, `input_wet_epd.txt` | Dated; the rain file ends with a blank line |

## Expected signature

* The water balance is the one of `Cobres1D`.
* Before the fix, the run stopped with fatal error 4820.

The run finishes normally (exit code 0).
