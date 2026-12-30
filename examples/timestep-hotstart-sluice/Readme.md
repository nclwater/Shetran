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

* On the second day, the sluice changes from column 2 to column 4. The table has the same flow down to
  the bed of link 37, so the link runs empty, and the level stays at 96.00 m. This is not above the lowest
  threshold, so the column stays as it is, with a warning 1074 on each day (13 warnings).
* For the same reason, the discharge at the outlet jumps in every step: the solver uses the flow of the table,
  and the correction afterwards takes it back, because the link has no water. With a flow of 0 at 96.00 m, both
  disappear.
* Until December 2026, the solution used a wrong slope of the table, which throttled the flow. The level stayed near
  96.06 m, and the sluice changed on most days.
* Restarted runs are exact. Without the item `sluice/table_column` in the hot file, a restart
  begins with column 2 and differs (tested at 72 h).

The run finishes normally (exit code 0).
