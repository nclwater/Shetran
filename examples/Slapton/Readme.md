# Slapton: full met data, banks and contaminant transport

Slapton Wood catchment (50 m grid). The SV4.4.0 example dataset for the
contaminant (CM) and bank (BK) components. It is the only model driven by
full meteorological data, with PE computed from it.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 22 × 34 grid, 50 m; 376 grid elements, 27 channel links with bank elements on both sides |
| Period | 1989-11-16 to 1989-12-16 (720 h) |
| Forcing | Hourly full met data (MED, entry 19, `BMETAL` = F): 1 met station, 3 rain stations; PE computed (`MEASPE` = 0); 3 vegetation types, 4 soil types |
| Components | BK, CM (2 contaminants, flux boundary at the column base); SM, SY off |
| Boundary / initial conditions | VSS initial conditions from file (VSI, entry 29) |
| Timestep (FR20) | `PMAX` 5 mm, `PALFA` 0.25, `TMAX` 1 h, soft start |
| Runtime | ≈ 10 s (release build); list `short` |

## Tested

- The MED forcing path and PE computed from meteorological data (the other
  models read PRD/EPD and measured PE).
- Bank elements and their exchange with channel and grid.
- Transport of two contaminants (`contaminant.csv`, `cpr`).
- Initialising VSS from a VSI file.

## Notes

- CM57–CM61 are read but discarded (`src/contaminant/CMmod.f90:556-562`). The
  mobile-water fraction is fixed at 0.5 (`PHI`, `CMmod.f90:2657`), and the
  dispersion term at 3.0·10⁻⁸ (`DISP`, `CMmod.f90:1815`).
