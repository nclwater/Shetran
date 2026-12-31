# ZQ connection that is checked more often than `TMAX`

An outlet is checked every 900 s, but the longest step in the input file is 1 h. The program reduces `TMAX` to 0.25 h for the whole simulation and says so (warning 1085).

Base model: `change-zq-derivative` (20 days, 43 links, water flow only, ≈ 1 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: outlet of Buttermere, link 10 to link 9, controlled by its own level |
| `outlet_open.txt`, `outlet_reduced.txt` | New: the rating of the base model from 104 m on, and 0.3 of it. **Invented operation** |
| `rundata_cockeratscalehill-500m.txt` entry 51 | `zq_connections.yaml` |
| `input_cockeratscalehill-500m_customZQs.txt` | Removed. The outlets of the two other lakes have the normal channel flow |

## Expected signature

| Quantity | Value |
|:---------|:------|
| Warning 1085, in the PRI file and on the command line | `TMAX` 1.0000 → 0.2500 h, up to 4 times as many steps, connection Buttermere |
| Total discharge | 0.72 mm, 2228 steps |
| Changes of the goal | 356.75 h (opens), 396.00 h, 415.50 h (opens), 428.50 h. The first and the last two are not at full hours |

With `TMAX` = 0.25 h in FR20, all results are identical, and there is no warning.
