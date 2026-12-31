# Reservoir ZQ module and well abstraction

Cocker at Scalehill (500 m grid) with three lakes. At each lake outlet the
channel flow is prescribed by stage–discharge (ZQ) tables instead of
the channel hydraulics, and a gate changes with the level of the lake. Groundwater abstraction from one well is also
included. This is the longest simulated period in the set.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 30 × 30 grid, 500 m; 254 grid elements, 43 channel links |
| Period | 2010-01-01 to 2017-10-01 (67 920 h, ≈ 172 000 steps) |
| Forcing | 4 rain gauges, hourly; daily measured PE, 1 station; 7 vegetation types |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults; well abstraction (WLD, entry 31): 1 well element (247), daily abstraction series, water removed from the model |
| Timestep (FR20) | `PMAX` 0.5 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 270 s (release build); list `medium` |

## Tested

- ZQ connections ([`mod_zq_network`](../../src/overland_channel/zq/mod_zq_network.f90)), with the three lake outlets in
  `zq_connections.yaml` (entry 51) and their tables in `zq_tables/`:

  | Lake | Source link | Target link | States |
  |:-----|-----:|-----:|:-----|
  | Crummock | 37 | 39 | Low outlet open; closed to one third above 98.56 m |
  | Loweswater | 38 | 36 | Closed at or below the crest (120.90 m); open |
  | Buttermere | 10 | 9 | Closed at or below the crest (104.50 m); open |

  The level of the source link is checked every day at 12:00. A gate needs 1800 s from closed to open (assumed value).
  The tables come from the old format of this example. Differences to its results: see
  `docs/time_control/implementation_record_zq/`.
- Well abstraction (WLD) over several years.
- Long-run stability (multi-year, about 172 000 steps).

## Using ZQ connections in other models

Name the connection file in the rundata file as entry 51:

```text
51: ZQ connections
zq_connections.yaml
```

Both file formats are described in the user manual, section "Further files".
