# Code review finding: blank line at the end of a dated file

Covers 1.6 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

A blank last line of a dated file is treated as an invalid date, not as the
end of the data.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_etd.txt` ET1 | Dated rain and PE files (fourth flag T) |
| `input_wet_prd.txt`, `input_wet_epd.txt` | Dated; the rain file ends after 20 days with a blank line |

## Expected signature

* The run stops at about 479 h with fatal error 4820. With the fix it goes on
  to the end (1464 h), with no rain after the last record.

Expected exit code 1 (fatal SHETRAN error 4820); see `expected_exit_codes` in
`_methods/settings.py`.
