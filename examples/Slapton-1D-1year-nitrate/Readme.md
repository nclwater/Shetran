# Slapton-1D-1year-nitrate: nitrate component in a single column

A single Slapton soil column with synthetic forcing, running the contaminant
(CM) and nitrate (MN) components for one year. It is the base for the
`timestep-snow-*` examples.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 3 × 3 grid, 50 m; 1 grid element, no channels |
| Period | 1990-01-01 to 1991-01-01 (8760 h) |
| Forcing | Synthetic: rain 2 mm/day except days 10–20 (no rain), PE 1 mm/day (daily PRD/EPD, `BMETAL`); 4 soil types, 3 layer categories |
| Components | CM (1 contaminant, flux boundary at the column base), MN (entries 53–60: nitrate data, external C and N inputs, plant uptake); SM, BK, SY off |
| Boundary / initial conditions | Column base head (BHB, entry 36), constant 98 m AOD; VSD initial state |
| Timestep (FR20) | `PMAX` 5 mm, `PALFA` 0.25, `TMAX` 1 h, soft start |
| Runtime | ≈ 2 s (release build); list `short` |

## Tested

- The MN carbon/nitrogen cycle and plant uptake, coupled to CM, without
  lateral flow (`mn`, `mn-extraC`, `mn-extraN`, `mn-plant` outputs).
- Water-table depth output for one element (entry 52).
- A one-year run with a dry spell under a fixed base head.

## Notes

- CM57–CM61 are read but discarded (`src/contaminant/CMmod.f90:556-562`). The
  mobile-water fraction is fixed at 0.5 (`PHI`) and the dispersion term at
  3.0·10⁻⁸ (`DISP`).
- MN sets `TA` to 10 °C at every contaminant step. With snow active, this
  forces the 0.5 h snow cap (see `timestep-snow-ta-cold-nitrate`).
