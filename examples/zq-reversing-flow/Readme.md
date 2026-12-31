# ZQ table with flow in both directions

Tests a `symmetric` ZQ connection in which the flow reverses, and a controlled one that opens and closes every day.

Base model: `change-zq-derivative` (20 days, 43 links, water flow only, ≈ 4 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: link 10 to link 9 (open outlet of the lake), link 9 to link 11 (gate, daily check at 12:00, travel time 4 h) |
| `lake_outlet.txt`, `gate_open.txt`, `gate_closed.txt` | New: Q = 2·h^1.5 above the bed, or 0. **Invented values** |
| `rundata_cockeratscalehill-500m.txt` entry 51 | `zq_connections.yaml` |
| `input_cockeratscalehill-500m_customZQs.txt` | Removed. The outlets of the two other lakes have the normal channel flow |
| `input_cockeratscalehill-500m_frd_hollow.txt` FR20 | `TMAX` 1 → 0.1 h |

## What happens

1. The gate is closed. Links 9 and 10 fill within a day, up to the level of the lake (104.5 m).
2. From then on, the water from the land beside link 9 flows back through link 10 into the lake.
3. At the next check, the level is above 104.50 m and the gate opens. Both links empty, and the flow turns again.
4. At the check after that, the level is below 103.00 m and the gate closes.

## Expected signature

| Quantity | Value |
|:---------|:------|
| Total discharge | 0.72 mm, 4979 steps, 1 repeat |
| Link 10 to 9, forward and backward | 576 000 and 19 200 m³; backward in 1001 steps, at most 0.40 m³/s |
| Discharge against the direction of the levels | Never |
| Changes of the goal of the gate | 19, one at each check. So there is warning 1086 at 276 h: the gate goes back and forth |
| Applied discharge against the table at the final levels, `check_zq_connections.py` | 0.5 % |

`TMAX`: links 9 and 10 are small and empty by some decimetres per hour. With 0.25 h, the difference to the table is 1.7 %. With 0.0125 h, the discharge is the same as with 0.1 h (hourly 1−NSE 6·10⁻⁵).
