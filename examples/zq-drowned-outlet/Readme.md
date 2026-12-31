# ZQ connection: outlet that drowns

The rows of a ZQ table cannot describe an outlet whose discharge falls with a rising level below it. A controlled connection
can: it checks the level of the **target**, and each state has the table for one range of this level.

Base model: `change-zq-derivative` (20 days, 43 links, water flow only, ≈ 3 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: link 10 to link 9 (outlet of the lake, 9 states, checked every hour), link 9 to link 11 (narrow place in the river, which raises the level of link 9) |
| `free.txt` | Q = 2·h^1.5 above 103 m. **Invented values**, as in all tables here |
| `drowned_103.00.txt` to `drowned_104.40.txt` | The same outlet, drowned (Villemonte): Q = 2·h^1.5·(1 − (h₂/h)^1.5)^0.385, with h₂ in the middle of a range of 0.2 m |
| `narrow.txt` | Q = 1·h^1.5 above 102.5 m |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR20 | `TMAX` 1 → 0.1 h |

`opening` is only the axis between the tables here, not the position of a gate. `value_return` is 0.1 m below `value`. Without it, the outlet goes back and forth between two states.

## Expected signature

| Quantity | Value |
|:---------|:------|
| Total discharge | 0.72 mm, 4979 steps, 1 repeat |
| Changes of the state | 15, never two in opposite directions within 2 checks |
| Opening | Falls from 1 to 0.22 in the flood at 372 h while link 9 rises to 104.38 m, and rises again after it |
| Discharge against the formula with the present levels, drowned hours | Mean difference 0.045 m³/s, mean discharge 0.49 m³/s |
| Warnings about the connections | None |

The run finishes normally (exit code 0).
