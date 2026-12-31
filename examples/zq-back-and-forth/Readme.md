# ZQ connection that goes back and forth

A gate that reacts to its own effect: it opens, the level in the link above it falls below the threshold, it closes at the next check, and so on. The program warns (1086), but does not prevent it.

Base model: `change-zq-derivative` (20 days, 43 links, water flow only, ≈ 1 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: outlet of Buttermere, link 10 to link 9, checked every hour, one threshold for both directions |
| `outlet_open.txt`, `outlet_reduced.txt` | New: the rating of the base model from 104 m on, and 0.3 of it. **Invented operation** |
| `rundata_cockeratscalehill-500m.txt` entry 51 | `zq_connections.yaml` |
| `input_cockeratscalehill-500m_customZQs.txt` | Removed. The outlets of the two other lakes have the normal channel flow |

## Expected signature

| Quantity | Value |
|:---------|:------|
| Warning 1086, in the PRI file and on the command line | Once, at 16 h: 10 reversals in a row |
| End of the PRI file | 449 movements, at most 358 reversals in a row, moving in 10.9 % of the time |
| Steps | 2161 instead of about 940, because each movement shortens them |

`zq-short-interval` has the same outlet with two thresholds that are far enough apart: 4 movements.
