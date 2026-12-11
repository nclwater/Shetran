# Cobres1D: single column with a base head boundary

A single subsurface column with Cobres forcing and a time-varying head at the
column base. It is the fastest model in the set, and the base for the
`timestep-hotstart-rain-*` examples.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 3 × 3 grid, 1 km; 1 grid element, no channels |
| Period | 1977-10-01 to 1977-12-01 (1464 h) |
| Forcing | Hourly breakpoint rain (PRD; only the first of its 5 columns is used, `NRAIN` = 1); daily measured PE (EPD) |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Column base head (BHB, entry 36): rises linearly from 98 m AOD (1977-10-01) to 99 m AOD (1977-11-01), then constant. The breakpoints are interpolated linearly to the step midpoint (`HINPUT`, `src/util/utilsmod.f90:279`) |
| Timestep (FR20) | `PMAX` 1 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | < 1 s (release build); list `short` |

## Tested

- The VSS column solution with a time-varying head-type base boundary.
- Rain-driven timestep control (`PMAX`) without OC feedback. Steps fall to
  0.05 h during 20 mm/h rain.
