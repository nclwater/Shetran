# Code review finding: reservoir level above the ZQ table

Covers finding N2 in `docs/code_analysis/_changes_results.md`. Check it with
`check_changes_findings.py`.

Fixed: a level above the last row of the table is a fatal error. Before, the flow
was set to −999 m³/s. The overland flow correction then produced oscillating
flows and warnings.

Base model: `reservoir-ZQmodule-example`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cockeratscalehill-500m_customZQs.txt` | Every 100th row, and only the first 6 of them, so the tables end 0.5 m above their first level |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time → 2010-01-21 (480 h) |
| `timeseries-P.csv`, `timeseries-PE.csv` | Cut to the simulated period |
| `temporary.txt` | Removed (not used) |

## Expected signature

* The run stops in the first step, at 0.05 h, with fatal error 1074: `Water level
  above ZQ table 3: level 103.000 m, last table row 97.000 m`.
* Before the fix, the run ended normally with a cumulative discharge of 5.571 mm
  (0.605 mm with the last row of the table used above its end), more than 10000
  steps, and warnings 1024, 1030 and 1060. It was the only example with error 1060.

The run stops with an error (exit code 1).
