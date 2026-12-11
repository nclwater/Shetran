# Cobres: water flow and sediment yield

Cobres basin (2 km grid). The SV4.4.0 example dataset for the sediment yield
(SY) component.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 17 × 29 grid, 2 km; 176 grid elements, 132 channel links |
| Period | 1977-10-01 to 1977-12-01 (1464 h); SY starts 1977-10-02 |
| Forcing | 5 rain stations, hourly breakpoint rain (PRD); daily measured PE (EPD); 1 met station |
| Components | SY (7 size fractions, 1 sub-step per step); SM, BK, CM off |
| Boundary / initial conditions | Defaults |
| Timestep (FR20) | `PMAX` 1 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 6 s (release build); list `short` |

## Tested

- Hillslope erosion and channel sediment transport, coupled to OC flow
  (`sediment_all.csv`, `sediment_fine.csv`, `spr`).
- Hourly multi-station rainfall on a coarse grid.
