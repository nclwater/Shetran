# Code review finding: non-linear adsorption uses the wrong adsorption factor

Covers 1.14 in `docs/code_analysis/analysis_cmmod.md`. Check it with
`check_changes_findings.py`.

`LINKSM` reads `FCPSW1`, an array over cells, with the contaminant number. The
branch is only active with non-linear adsorption.

Base model: `Aire_at_Kildwick_Bridge-AllOptions-withdates`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM13 | Non-linear adsorption on |
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM43 | Exponent 1.0 → 1.8 |
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM51 | `Kd` 1 → 10 |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1981-01-01 20:00 → 1980-01-13 (288 h) |
| `TimeSeries_*.csv` | Cut to the simulated period |

## Expected signature

* Last outlet concentration 17.15480; with the fix 17.15399 (5·10⁻⁵ relative).
  The effect is small but above the comparison tolerance.

The run finishes normally (exit code 0).
