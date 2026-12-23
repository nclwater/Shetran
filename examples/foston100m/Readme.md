# foston100m: large 100 m grid

Foston Beck at Foston Mill on a 100 m grid, the largest domain in the set. It
serves as a performance benchmark and the base for the
`timestep-hotstart-ocflag-*` examples.

## Set-up

| Item | Value |
|:-----|:------|
| Domain | 122 × 152 grid, 100 m; 5839 grid elements, 451 channel links |
| Period | 1980-01-01 to 1980-03-01 (1440 h) |
| Forcing | 9 rain/met stations, daily rain and measured PE (CSV, `BMETAL`) |
| Components | Water flow only (SM, BK, SY, CM off) |
| Boundary / initial conditions | Defaults |
| Timestep (FR20) | `PMAX` 0.5 mm, `PALFA` 0.05, `TMAX` 1 h, soft start |
| Runtime | ≈ 530 s (release build); list `medium` |

## Tested

- Runtime and memory behaviour on a large grid.
- Repeated time steps under real conditions, after corrections of the overland flow and without
  convergence of the subsurface: 36 repeats in 2000 steps (commit 5.6 of `docs/time_control/work_plan01/`).

## Notes

- `input_Foston_Beck_at_Foston_Mill_log.txt` is the log of the set-up tool
  that generated the inputs. SHETRAN does not read it.
