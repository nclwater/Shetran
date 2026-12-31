# Code review finding: reservoir outflow: derivative of the ZQ table

Covers A6 in `docs/code_analysis/analysis_ocmod2.md`. Check it with
`check_changes_findings.py`.

Fixed: the implicit solution uses the slope of the ZQ table, which is
interpolated linearly. Before, it used a constant for dQ/dZ. The true slope is
much larger, so the outflow was too high and depended on the step.

Base model: `reservoir-ZQmodule-example`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml`, `zq_tables/` | Old tables of the base model, every 100th row (100 mm between levels at Crummock, 1 m at the two others). Converted to the present format, one state per different column |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time → 2010-01-21 (480 h) |
| `timeseries-P.csv`, `timeseries-PE.csv` | Cut to the simulated period |
| `temporary.txt` | Removed (not used) |

## Expected signature

* Cumulative discharge at 480 h: 0.41 mm.
* Before the fix: 0.605 mm. The old code approached the correct result with
  shorter steps (1 mm table: 0.605 mm at 1 h, 0.518 mm at 0.2 h, 0.415 mm at
  0.05 h; with the slope of the table 0.41 mm at every step).

The run finishes normally (exit code 0).
