# Code review finding: soil evaporation without roots

Covers C2 in `docs/code_analysis/analysis_etmod.md`. Check it with
`check_changes_findings.py`.

With no root cells (`NRD` = 0), `ET` skips the cell loop that also calculates
the soil evaporation. The previous value stays in place.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_etd.txt` ET7 | Number of root cells `NRD` 20 → 0 |

## Expected signature

* Cumulative soil evaporation 15.771 mm; with the fix 18.383 mm. Transpiration
  is zero in both.

The run finishes normally (exit code 0).
