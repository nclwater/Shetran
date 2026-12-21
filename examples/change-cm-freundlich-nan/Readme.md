# Code review finding: non-linear adsorption with an exponent below 1

Covers a new finding, see `docs/code_analysis/_changes_results.md` (N1). Check
it with
`check_changes_findings.py`.

`FRET` computes `C**(GN-2)`. With an exponent below 1 and a slightly negative
link concentration the result is NaN. Link concentrations have no lower limit.

Base model: `Aire_at_Kildwick_Bridge-AllOptions-withdates`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM13 | Non-linear adsorption on |
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM43 | Exponent 1.0 → 0.8 |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1981-01-01 20:00 → 1980-01-06 (120 h) |
| `TimeSeries_*.csv` | Cut to the simulated period |

## Expected signature

* The outlet concentration is NaN from the first hour on. The run ends with
  "Normal completion".

The run finishes normally (exit code 0).
