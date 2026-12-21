# Code review finding: specified sediment inflow of zero (reference)

Covers 1.1 in `docs/code_analysis/analysis_symod.md`. Check it with
`check_changes_findings.py`.

Reference run for `change-sy-boundary`.

Base model: `Aire_at_Kildwick_Bridge-AllOptions-withdates`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_syd.txt` SY61–SY63 | Two boundary elements (322, 323) of type 1 (steady flux), 0 for all size classes |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1981-01-01 20:00 → 1980-01-13 (288 h) |
| `TimeSeries_*.csv` | Cut to the simulated period |

## Expected signature

* See `change-sy-boundary`.

The run finishes normally (exit code 0).
