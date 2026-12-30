# ZQ table in the place of a channel

A ZQ connection replaces the channel flow between two links. The table is computed from the channel itself, so **the results must be those of the base model**.

Base model: `Aire_at_Kildwick_Bridge-simple` (1 year, 72 links, water flow only, ≈ 6 s).

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: link 18 to link 14, `symmetric`, uncontrolled |
| `link18_to_link14.txt` | New: 2 equal rows, 50 levels from the bed of link 18 (107.15 m) to 1.5 m above it |
| `rundata_Aire_at_Kildwick_Bridge.txt` entry 51 | `zq_connections.yaml` |

The table is made with [`make_link_table.py`](../../docs/time_control/questions_zq/scripts/make_link_table.py), from the bed levels, the width (43.4 m) and the Strickler coefficient (50) in the `ocd` file, and the distance of 1000 m:

```
python make_link_table.py input_Aire_at_Kildwick_Bridge_ocd.txt 18 14 1000 1.5 link18_to_link14.txt
```

## Expected signature

Against the base model, both with hourly output of the channels, without the first 200 h:

| Quantity | Difference |
|:---------|:-----------|
| Discharge from link 18 to 14, 1−NSE | 7.6·10⁻⁹. Highest discharge 23.12 m³/s in both |
| Level of link 18, largest | 0.45 mm |
| Number of steps | 9370 in both |
| Total discharge at the outlet | 388.62 mm in both |

With the code before 2026-12-30 (old format, no interpolation, fixed slope), the same table gives 6·10⁻⁴ and 54 mm. So the test can fail.

## Why here

The bed falls by 1 m between the two links, so the lower level has almost no influence on the flow. In a flat channel, the discharge falls with a higher lower level. A ZQ table cannot describe this.
