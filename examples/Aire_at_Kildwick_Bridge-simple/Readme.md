# Aire at Kildwick Bridge, simple

Minimal water-flow set-up of the Aire catchment: one station, undated plain
text forcing, no optional components.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 20 × 29 grid, 1 km; 284 grid elements, 72 channel links |
| Period | 1980-01-01 to 1981-01-01 (8784 h) |
| Forcing | 1 station; daily sample rain and measured PE, plain text without dates (`BMETAL`, `BMETDATES` = F) |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults |
| Timestep (FR20) | `PMAX` 0.5 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 12 s (release build); list `short` |

## Tested

- The basic ET/VSS/OC coupling on a coarse 2-D grid over a full year, with
  the simplest forcing format.

## Notes

- The channel network differs from that of
  `Aire_at_Kildwick_Bridge-AllOptions-withdates` (72 vs 107 links), so
  differences between the two are not solely due to the optional components.
