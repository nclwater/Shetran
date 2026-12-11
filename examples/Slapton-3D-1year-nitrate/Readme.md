# Slapton-3D-1year-nitrate: nitrate component, full catchment

The Slapton Wood catchment (grid as in `Slapton`) with the synthetic one-year
forcing of `Slapton-1D-1year-nitrate`, running banks, contaminant (CM) and
nitrate (MN) components.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 22 × 34 grid, 50 m; 376 grid elements, 27 channel links with bank elements on both sides |
| Period | 1990-01-01 to 1991-01-01 (8760 h) |
| Forcing | Synthetic: rain 2 mm/day except days 10–20 (no rain), PE 1 mm/day (daily PRD/EPD, `BMETAL`); 3 vegetation types, 4 soil types, 3 layer categories |
| Components | BK, CM (1 contaminant, flux boundary at the column base), MN (entries 53–60); SM, SY off |
| Boundary / initial conditions | VSS initial conditions from file (VSI, entry 29) |
| Timestep (FR20) | `PMAX` 5 mm, `PALFA` 0.25, `TMAX` 1 h, soft start |
| Runtime | ≈ 160 s (release build); list `short` |

## Tested

- MN coupled to CM, with lateral subsurface flow, channels and banks.
- A spatially varying MN element-category map (MN15b; it is the only MN input
  that differs from the 1D model).
- Water-table depth output for one element (entry 52).

## Notes

- CM57–CM61 are read but discarded (`src/contaminant/CMmod.f90:556-562`). The
  mobile-water fraction is fixed at 0.5 (`PHI`) and the dispersion term at
  3.0·10⁻⁸ (`DISP`).
