# Reservoir ZQ module and well abstraction

Cocker at Scalehill (500 m grid) with three lakes. At each lake outlet the
channel flow is prescribed by a stage–discharge (ZQ) lookup table instead of
the channel hydraulics. Groundwater abstraction from one well is also
included. This is the longest simulated period in the set.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 30 × 30 grid, 500 m; 254 grid elements, 43 channel links |
| Period | 2010-01-01 to 2017-10-01 (67 920 h, ≈ 161 000 steps) |
| Forcing | 4 rain gauges, hourly; daily measured PE, 1 station; 7 vegetation types |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults; well abstraction (WLD, entry 31): 1 well element (247), daily abstraction series, water removed from the model |
| Timestep (FR20) | `PMAX` 0.5 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 270 s (release build); list `medium` |

## Tested

- The ZQ module (`src/overland_channel/ZQmod.f90`), with 3 tables read from
  entry 51:

  | Table | Lake | Link | Face | Rows |
  |:-----:|:-----|-----:|-----:|-----:|
  | 1 | Crummock | 37 | 2 | 4001 |
  | 2 | Loweswater | 38 | 4 | 7501 |
  | 3 | Buttermere | 10 | 3 | 1801 |

  The outflow is taken from the first table row whose stage is not below the
  upstream stage, without interpolation. The active discharge column is chosen
  from the `ZQ>threshold` headers once a day, at the operation hour (12). The
  tables as read are echoed to `output_readZQTable.txt`, which is compared.
- Well abstraction (WLD) over several years.
- Long-run stability (multi-year, about 161 000 steps).

## Using the module in other models

Create a ZQ file in the format of `input_cockeratscalehill-500m_customZQs.txt`
and add it to the rundata file as entry 51:

```text
51: Weir data
input_cockeratscalehill-500m_customZQs.txt
```

Further details are in the
[SHETRAN documentation](https://research.ncl.ac.uk/shetran/Documentation.htm).
