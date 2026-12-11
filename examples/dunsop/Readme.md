# Dunsop: water flow, 100 m grid, sub-hourly rain

Upland catchment on a 100 m grid with 15-min rainfall. It is the continuous
reference for the hotstart pair `dunsop-hot1` / `dunsop-hot2`.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 61 × 69 grid, 100 m; 2466 grid elements, 826 channel links |
| Period | 2003-01-01 to 2003-03-01 (1416 h); the forcing files cover 2003–2005 |
| Forcing | 3 rain gauges (Footholme, Brennand, Baxton) at 15 min (`DTMET2` = 0.25 h); daily measured PE, 1 station; 2 vegetation types |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults |
| Timestep (FR20) | `PMAX` 1 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 85 s (release build); list `short` |

## Tested

- Sub-hourly rainfall records combined with hourly-or-longer steps.
- A fine grid with a dense channel network. No OC errors occur (minimum step
  0.05 h).
