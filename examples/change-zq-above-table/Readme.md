# Code review finding: reservoir level above the ZQ table

Covers finding N2 in `docs/code_analysis/_changes_results.md`. Check it with
`check_changes_findings.py`.

Fixed: above its last level, a table is continued as a straight line, with one
warning 1087 per table. Before the first fix, the flow was set to −999 m³/s there. The
overland flow correction then produced oscillating flows and warnings. Between
the two, such a level was a fatal error.

Base model: `change-zq-derivative`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `crummock.txt`, `loweswater.txt`, `buttermere.txt` | Two levels per table: the last one without discharge, and one inside the next interval of the base tables. So the straight line above the end is that of the base table |
| `zq_connections.yaml` | The three outlets, without gates |

## Expected signature

* Levels, discharges and total are those of `change-zq-derivative`: 0.41 mm, 942 steps.
* Three warnings 1087: Crummock at 364.25 h, Loweswater at 365.81 h, Buttermere at 368.38 h.

The run finishes normally (exit code 0).
