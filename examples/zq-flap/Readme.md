# ZQ connections with one definition for each direction: a flap

Tests `mode: asymmetric`: a flap that lets water out of a lake but not back, and two independent gates in one connection.

Base model: `zq-reversing-flow` (20 days, 43 links, water flow only, ≈ 3 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | Both connections are `asymmetric`. Link 10 to link 9: the same table forward, closed in reverse. Link 9 to link 11: forward the gate of the base model; in reverse a second gate, checked every 2 h by the level of link 11 |
| `flap_closed.txt` | New: discharge 0 for all levels |

## What happens

1. The gate in the river is closed, and links 9 and 10 fill up to the level of the lake, as in the base model.
2. Link 9 rises above link 10, by up to 1.16 m. The flap closes, so the water from the land beside link 9 stays in the river.
3. The gate opens, link 9 empties, and the flap opens again.

In the steps in which link 9 rises above link 10, the linearised discharge becomes negative. The program sets it to that of the table for the way back, here 0, and solves the step again (`zq_limit_turned_flows`).

## Expected signature

| Quantity | Value |
|:---------|:------|
| Total discharge | 0.72 mm, 4979 steps, 1 repeat |
| Link 10 to 9, forward and backward | 564 600 and **0 m³**. Without the limit: 118.8 m³ backward in 10 steps, at most 0.13 m³/s |
| Movements of the gates, forward and reverse | 19 and 16. Warning 1086 at 276 h for `forward`: the gate goes back and forth |
| Applied discharge against the table at the final levels, `check_zq_connections.py` | 2.3 % for the flap, above the limit of 1 %; 0.05 % for the gate |

The difference of the flap to its table comes from the steps in which it opens or closes; with 0.0125 h it is 0.2 %. The discharge itself is accurate: against a run with 0.005 h, hourly 1−NSE 2·10⁻⁴, mean −0.06 %.

The test `zq_flap.model` (see `test/README.md`) runs this model and checks that no step has backward flow. It is also used by `check_hotstart.py`.
