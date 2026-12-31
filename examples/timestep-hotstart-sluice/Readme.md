# Hotstart: gate that changes its state every day

Small model for the restart test `check_hotstart.py` (case `sluice`). The level of link 37 is checked once a
day and selects the state of the gate, which holds until the next day. Opening and goal of the gate are therefore part of
the state of the model.

Base model: `change-zq-derivative`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | Crummock: four states, with thresholds 96.00, 96.06, 96.09 and 96.10 m and a travel time of 1800 s. The two other lakes have no gates |
| `crummock_1.txt` to `crummock_4.txt` | 0, 0.03, 0.12 and 0.20 m³/s from 5 cm above the bed (96 m). Invented values |
| `loweswater.txt`, `buttermere.txt` | Tables of the base model |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR6 | End time 2010-01-21 → 2010-01-16 (360 h) |

## Expected signature

* The state changes at each of the 14 checks from 36 h on, and all four states occur: the link empties within a day, then the gate closes and it fills again.
* Warning 1086 at 276 h, because the gate goes back and forth. This is wanted here.
* Total discharge 0.51 mm, 663 steps.
* Restarted runs are exact. Without the opening or the goal of the gate in the hot file (`zq/1/gate_1/…`), the one from 144 h differs.
* `check_zq_connections.py`: the applied discharge of Crummock differs by 1.2 % from that of the table, more than the limit of 1 %. This comes from a few steps of 1 h in which the level passes the bend of the table at 96.05 m.

The run finishes normally (exit code 0).
