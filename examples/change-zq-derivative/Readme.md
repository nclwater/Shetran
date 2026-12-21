# Code review finding: reservoir outflow: derivative of the ZQ table

Covers A6 in `docs/code_analysis/analysis_ocmod2.md`. Check it with
`check_changes_findings.py`.

The implicit solution uses a constant for dQ/dZ of the ZQ table. The true
slope is much larger, so the outflow is too high and depends on the step.

Base model: `reservoir-ZQmodule-example`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cockeratscalehill-500m_customZQs.txt` | Every 100th row of the three tables (100 mm between rows instead of 1 mm) |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time → 2010-01-21 (480 h) |
| `timeseries-P.csv`, `timeseries-PE.csv` | Cut to the simulated period |
| `temporary.txt` | Removed (not used) |

## Expected signature

* Cumulative discharge at 480 h: 0.605 mm. With the slope of the table: 0.427
  mm.
* The current code approaches the fixed result with shorter steps (1 mm table:
  0.605 mm at 1 h, 0.518 mm at 0.2 h, 0.415 mm at 0.05 h; with the fix 0.41 mm
  at every step).

The run finishes normally (exit code 0).
