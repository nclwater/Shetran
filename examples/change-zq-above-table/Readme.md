# Code review finding: reservoir level above the ZQ table

Covers a new finding, see `docs/code_analysis/_changes_results.md` (N2), and
observation 2 in `docs/time_control/overview_current.md`. Check it with
`check_changes_findings.py`.

Above the last row of the table, the flow is set to −999 m³/s. The overland
flow correction then produces oscillating flows and warnings. The model also
reaches the step reduction after error 1060, so it shows the effect of ÷10
against ÷100 (observation 2).

Base model: `reservoir-ZQmodule-example`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cockeratscalehill-500m_customZQs.txt` | Every 100th row, and only the first 6 of them, so the tables end 0.5 m above their first level |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time → 2010-01-21 (480 h) |
| `timeseries-P.csv`, `timeseries-PE.csv` | Cut to the simulated period |
| `temporary.txt` | Removed (not used) |

## Expected signature

* Cumulative discharge 5.571 mm; 0.605 mm with the last row of the table used
  above its end. Highest discharge 3.37 m³/s instead of 0.02 m³/s.
* More than 10000 steps, and warnings 1024, 1030 and 1060 in the PRI file.
  With ÷100 after error 1060 the discharge is 5.578 mm and error 1060 occurs 2
  times instead of 6.

The run finishes normally (exit code 0).
