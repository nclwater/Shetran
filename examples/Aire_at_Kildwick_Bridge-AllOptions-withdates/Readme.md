# Aire at Kildwick Bridge, all options with dated forcing

Feature-coverage model. All four optional components run together on one
catchment, with date-stamped forcing files and every optional output.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 20 × 29 grid, 1 km; 284 grid elements, 107 channel links with bank elements on both sides |
| Period | 1980-01-01 to 1981-01-01 20:00 (8804 h) |
| Forcing | 24 rain/met stations, daily rain and measured PE, daily max/min air temperature (TAH/TAL, entries 45/46). All are CSV files with ISO dates (`BMETDATES` = T, fourth ET1 flag) |
| Components | SM (degree-day, no initial snow), BK, SY (7 size fractions), CM (1 contaminant) |
| Boundary / initial conditions | Column base flux (BFB, entry 35); VSD initial state |
| Timestep (FR20) | `PMAX` 0.2 mm, `PALFA` 0.15, `TMAX` 2 h, soft start |
| Runtime | ≈ 140 s (release build); list `short` |

## Tested

- Reading of date-stamped forcing (`BMETDATES`), including temperature files
  that drive the snow component.
- Coupling of SM, BK, SY and CM in one run.
- Optional outputs: extra discharge points (entry 47, 6 points, added to
  `discharge_sim_regulartimestep.csv`), water-table depth at 4 elements
  (entry 52), and sediment (`sediment_all.csv`, `sediment_fine.csv`, `spr`)
  and contaminant (`contaminant.csv`, `cpr`) outputs.

## Notes

- This model's channel network (107 links) differs from that of
  `Aire_at_Kildwick_Bridge-simple` (72 links). The two are not a controlled
  pair.
- The only BFB breakpoint is dated 1982, after the simulation end.
