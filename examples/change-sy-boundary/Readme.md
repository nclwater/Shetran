# Code review finding: specified sediment inflow is ignored

Covers 1.1 in `docs/code_analysis/analysis_symod.md`. Check it with
`check_changes_findings.py`.

`QSEDB` is read in the transport equation but never assigned. A specified
sediment flux at the boundary is read from the input and then ignored.

Base model: `Aire_at_Kildwick_Bridge-AllOptions-withdates`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Aire_at_Kildwick_Bridge_syd.txt` SY61–SY63 | Two boundary elements (322, 323) of type 1 (steady flux), 10⁻² for all size classes |
| `input_Aire_at_Kildwick_Bridge_frd.txt` FR6 | End time 1981-01-01 20:00 → 1980-01-13 (288 h) |
| `TimeSeries_*.csv` | Cut to the simulated period |

## Expected signature

* All sediment and contaminant outputs are identical to
  `change-sy-boundary-zero`, which specifies no inflow.
* With an implemented boundary condition the two must differ.

The run finishes normally (exit code 0).
