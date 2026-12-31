# 38014-100m-SurfaceErrors: overland/channel error feedback

Water-flow-only catchment whose overland/channel solution repeatedly needs
`OCFIX` corrections. It is the reference case for the timestep reduction after
OC errors 1024/1030/1060. Before that feedback was added (2020-07), the run
crashed after about 828 h. It now completes.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 94 × 70 grid, 100 m; 2456 grid elements, 1086 channel links |
| Period | 2002-01-01 to 2003-01-01 (8760 h) |
| Forcing | 6 rain/met stations, daily rain and measured PE (CSV, `BMETAL`) |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults (no boundary-condition files; VSD initial state) |
| Timestep (FR20) | `PMAX` 0.5 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 800 s (release build); list `medium` |

## Tested

- OC error feedback (`docs/time_control/overview_current.md`, sections 4.4
  and 5). Before commit 5.5 of `docs/time_control/work_plan01/` it had 89 × warning 1024, and
  772 of 12 959 steps were below 0.02 h, because each warning cut the next step ÷100. Now the failed steps are
  repeated: 97 repeats in 10 368 steps. The one warning 1027, at 769 h, is a false alarm: the iteration of a junction
  has hit the solution exactly, but its bracket is still 0.115 mm wide (limit 0.1 mm). ifx does not give it.
- Robustness of a large 100 m grid with a dense channel network over a full
  year.

## Notes

- `OCFIX` (`src/overland_channel/OCmod2.f90`) reports the failed step to `src/core/mod_time_control.f90`, and
  `src/driver/run_sim.f90` repeats it.
- `rundata_38014.txt` entry 15 points to `input_38014_smd.txt`, which is
  empty. SM is off, so the file is not read.
