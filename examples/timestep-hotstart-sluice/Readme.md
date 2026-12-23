# Hotstart: sluice that changes its table column

Small model for the restart test `check_hotstart.py` (case `sluice`). A sluice is operated once a
day: the water level then selects the column of its (ZQ) table, which holds until the next day.
The column is therefore part of the state.

Base model: `change-zq-derivative`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cockeratscalehill-500m_customZQs.txt` | Table 1: thresholds 96.00, 96.06, 96.09 and 96.20 m, and flows of 0, 0.03, 0.12 and 0.20 m³/s below 97 m |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time 2010-01-21 → 2010-01-16 (360 h) |

## Expected signature

* The level at link 37 stays near 96.06 m, and the sluice changes between columns 2 and 3 on most
  days.
* Restarted runs are exact. Without the item `sluice/table_column` in the hot file, a restart
  begins with column 2 and differs.

The run finishes normally (exit code 0).
