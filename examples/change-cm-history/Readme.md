# Code review finding: history of more than one contaminant

Covers 1.3 in `docs/code_analysis/analysis_cmmod.md`. Check it with
`check_changes_findings.py`.

Two contaminants with the same data must give the same result.

Fixed: `COLMSM` and `LINKSM` keep the sediment composition of the previous step for all
contaminants. Before, they overwrote it inside the contaminant loop, so the second
contaminant saw no change of the composition.

Base model: `Aire_at_Kildwick_Bridge-AllOptions-withdates`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM3, CM19 | Two contaminants instead of one |
| `input_Aire_at_Kildwick_Bridge_cmd.txt` CM25–CM61 | Data blocks and columns duplicated; `Kd` (CM51) = 10 for both |
| `input_Aire_at_Kildwick_Bridge_visualisation_plan.txt` | Items 19 and 20: concentrations of contaminant 2 |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1981-01-01 20:00 → 1980-01-13 (288 h) |
| `TimeSeries_*.csv` | Cut to the simulated period |

## Expected signature

* Highest river concentration in the HDF5 file: 18.21 for both contaminants. Before the
  fix, contaminant 2 had 37.65.

The run finishes normally (exit code 0).
