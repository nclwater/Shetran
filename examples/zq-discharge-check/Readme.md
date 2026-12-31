# ZQ connection that is controlled by a discharge

The outlet of a lake is reduced while another valley has a flood: the checked quantity is the discharge of link 4, the sum of all its outflows in the last completed step.

Base model: `change-zq-derivative` (20 days, 43 links, water flow only, ≈ 1 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: outlet of Buttermere, link 10 to link 9, controlled by the discharge of link 4. `opening_order: decreasing`, explicit `value_return` |
| `outlet_open.txt`, `outlet_reduced.txt` | New: the rating of the base model from 104 m on, and 0.3 of it. **Invented operation** |
| `rundata_cockeratscalehill-500m.txt` entry 51 | `zq_connections.yaml` |
| `input_cockeratscalehill-500m_customZQs.txt` | Removed. The outlets of the two other lakes have the normal channel flow |

## Expected signature

| Quantity | Value |
|:---------|:------|
| Total discharge | 0.72 mm, 942 steps, 1 repeat |
| Outlet reduced (link 4 above 1.0 m³/s, until 0.7 m³/s) | From 356 to 363 h, and from 366 to 379 h |
| Highest level of link 10 | 104.50 m. It rises while the outlet is reduced |

`check_hotstart.py` restarts this model at 356 h. The check at this time needs the discharge of the step before, which is in the hotstart file.
