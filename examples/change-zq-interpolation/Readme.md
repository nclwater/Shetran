# Code review finding: reservoir outflow: no interpolation in the ZQ table

Covers A6 in `docs/code_analysis/analysis_ocmod2.md` and the notes in
`docs/code_analysis/_changes_results.md`. Check it with
`check_changes_findings.py`.

Fixed: the ZQ table is interpolated linearly between its rows. Before, it was
used as a step function, which matters with coarse rows.

Base model: `reservoir-ZQmodule-example`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml`, `zq_tables/` | Old tables of the base model, every 500th row (0.5 m between levels at Crummock, 5 m at the two others). Converted to the present format. The table of Buttermere starts at the bed of link 10 (103 m), because a table must not start below it. In the old file, the discharge began at 102 m |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR20 | `TMAX` 1 → 0.1 h, so that the derivative (`change-zq-derivative`) does not mask the effect |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time → 2010-01-21 (480 h) |
| `timeseries-P.csv`, `timeseries-PE.csv` | Cut to the simulated period |
| `temporary.txt` | Removed (not used) |

## Expected signature

* Cumulative discharge at 480 h: 0.46 mm.
* Before the fix: 0.556 mm. With linear interpolation alone, without the slope of
  the table in the implicit solution, 0.492 mm.

The run finishes normally (exit code 0).
