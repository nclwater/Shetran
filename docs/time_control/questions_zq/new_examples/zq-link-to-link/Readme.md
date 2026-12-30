# ZQ table in the place of a channel

A ZQ connection replaces the channel flow between two links. The table is computed from the channel itself, so **the results must be those of the base model**.

Base model: `Aire_at_Kildwick_Bridge-simple` (1 year, 72 links, water flow only, ≈ 12 s).

**Copied to [`examples/zq-link-to-link`](../../../../../examples/zq-link-to-link/Readme.md) in step [3.1](../../../work_plan02_zq/3.01_network.md) of the plan.** The numbers below are those of the prototype.

## Changes from the base

| File | Change |
|:-----|:-------|
| `zq_connections.yaml` | New: link 18 to link 14, `symmetric`, uncontrolled |
| `link18_to_link14.txt` | New: 2 equal rows, 50 levels from the bed of link 18 (107.15 m) to 1.5 m above it |
| `rundata_Aire_at_Kildwick_Bridge.txt` entry 51 | `zq_connections.yaml` |

The table is made with [`make_link_table.py`](../../scripts/make_link_table.py), from the bed levels, the width (43.4 m) and the Strickler coefficient (50) in the `ocd` file, and the distance of 1000 m:

```
python make_link_table.py input_Aire_at_Kildwick_Bridge_ocd.txt 18 14 1000 1.5 link18_to_link14.txt
```

## Expected signature

Measured with the prototype, against the base model, without the first 200 h:

| Quantity | Difference |
|:---------|:-----------|
| Discharge from link 18 to 14, hourly, 1−NSE | 8·10⁻⁹. Highest discharge 23.12 m³/s in both |
| Level of link 18, largest | 0.5 mm |
| Discharge at the outlet, daily, 1−NSE | 8·10⁻¹¹ |
| Number of steps | 9370 in both |

With the code before the plan (old format, no interpolation, fixed slope), the same table gives 6·10⁻⁴ and 54 mm. So the test can fail.

## Why here

The bed falls by 1 m between the two links, so the lower level has almost no influence on the flow. In a flat channel, the discharge falls with a higher lower level. A ZQ table cannot describe this.
