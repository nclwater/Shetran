# Questions on the time control

Eight questions and two follow-ups on the changes in [`proposed_MR.md`](../proposed_MR.md) and [`proposed_MR_fac2.md`](../proposed_MR_fac2.md), one
document each. Analysis only: nothing in `src/` or `examples/` was changed. State of the code: `1d992b6` (`time_step_fac2`).

| # | Question | Short answer |
|:--|:---------|:-------------|
| [1](01_step_log_levels.md) | Debug levels for the time step | Yes: levels 0, 1 and 2 as proposed. A prototype does not change results. It shows that `PMAX` causes most short steps |
| [2](02_iteration_limits.md) | Iteration limit of the soil column | The iteration jumps between two rows of the soil table, because the storage coefficient is not interpolated. Interpolating removes nearly all cases. A shorter step does not |
| [3](03_soft_start.md) | Is the slow ramp-up still necessary? | Now yes: without it, `Slapton` gets a false peak. With an error control no |
| [4](04_error_control.md) | Proposal for error control | Works in a prototype with moderate tolerances: 14 to 46 % fewer steps for the same error in five of seven models. With tight tolerances one model needs six times the steps; two weak points must be solved first |
| [5](05_rain_limit.md) | Remove the rain limit, check the routing instead? | Not alone: the peak of `Cobres` would be 15 % too low, with a routing check still 6 %. With the error control of question 4, yes, once that is ready |
| [6](06_compiler_differences.md) | Results depend on the compiler | `strict` has no effect. The cause is the maths library (`exp`, `log`, `pow`). The error is at most 0.14 mm in the balance at the end, and a tenth of the error of the time step |
| [7](07_nitrate_time_step.md) | `MNmod` with 24 h steps only? | No. It is made for the step of SHETRAN, usually 1 h or less |
| [8](08_overland_channel_solution.md) | Overland and channel flow without iteration | A valid method. Iterating gives no measurable gain. Better to control the error through the step |
| [9](09_slapton_contaminants.md) | Cause of the contaminant difference in `Slapton` | The compilers treat `-0.0` differently in `SIGN`. Behind it is a small defect in `COLM` at the start of a flow. Three lines to fix |
| [10](10_run_on_infiltration.md) | Error from the infiltration of run-on; halve the step? | Small for discharge. With bank elements and large cells, 11 to 30 % of the infiltration is missing and contaminants can be far off. Correct the coupling, do not halve the step |

## Recommended order

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Step log (question 1). Compiler flag for FMA in `ReleaseNative` (6). Messages of `SNL3` and `SLVCLM` (2). Choice of the ZQ column separated from the lookup (8) | No |
| 2 | Flow direction in `COLM` (9) | Yes, slightly, contaminants only |
| 3 | Storage coefficient interpolated; 1036 and 1028 reject the step (2) | Yes, slightly, all models |
| 4 | Infiltration of run-on (10) | Yes. Strongly with banks and contaminants |
| 5 | Error estimate, first as a log only, then as an option (4) | Only if switched on |
| 6 | If the weak points of question 4 are solved: error control as default; `PMAX` and soft start without effect (3, 5) | Yes, all models |

## Decisions needed

1. **May the results of all models change for the interpolated storage coefficient?** Everything on accuracy depends on it.
2. **Error control:** go ahead with the log and then the option, at about the accuracy of now?
3. `PMAX` after that: ignore it, or keep it as an additional limit?
4. Are identical results with gfortran and ifx a goal, or is agreement within tolerances enough?
5. Step log: environment variable (recommended) or input value?
6. Infiltration of run-on: develop the correction as a separate task (recommended), and before the error control?

The open decision of [record B](../implementation_record/5.99_final_check_B.md) (limit of the level change 0.05 or 0.01 m) becomes unnecessary with
the error control. Until then, 0.01 m is better in `dunsop` and `reservoir-ZQmodule-example` (1−NSE 0.0025 → 0.0016 and 0.0027 → 0.0017, for 6 and 3 %
more steps).

## Findings beyond the questions

* **The accuracy table of the merge request has a wrong reference for `Aire_at_Kildwick_Bridge-simple`.** The runs with 1/10 of the step are affected
  by the storage coefficient (question 2). The NSE is about 0.99991, not 0.99931. So the table cannot show whether this model became better (0.99929 →
  0.99931). In the other models tested (`Cobres`, `Slapton`, `dunsop`), the reference is off by a 1−NSE of 0.0001 to 0.0013.
* **Column failures are silent** in the global iterations 1 to 9 (question 2).
* **Water that runs onto a cell can only infiltrate in the next step.** This is the largest error found, in models with bank elements and large cells
  (document 10).

## How it was tested

* Copies of the source outside the repository, with switches for each variant. With all switches off, the copy gives the same results as the current
  code (six models compared, all output files).
* gfortran Release flags, ifx 2025.2 for question 6. Linux only.
* **1−NSE** (Nash–Sutcliffe efficiency) of the discharge at the outlet against a run with fine steps; 0 is perfect. Discharge is compared at the
  regular output times: hourly in most models, daily in `Aire_at_Kildwick_Bridge-simple`, `foston100m` and `38014-100m-SurfaceErrors`.

| Reference | Models |
|:----------|:-------|
| 1/16 of `TMAX` and `PMAX`, interpolated storage coefficient, iteration tolerance 10⁻⁶ m | `Cobres`, `Slapton`, `Aire_at_Kildwick_Bridge-simple`, `change-cm-history`. `dunsop`: 1/8 in questions 4 and 5 (test 2) |
| 1/16, 1/8 and 1/4, code as now | `dunsop` in the other tables (1/16), `Aire_at_Kildwick_Bridge-AllOptions-withdates` (1/8), `foston100m`, `38014-100m-SurfaceErrors`, `reservoir-ZQmodule-example` (1/4) |
| 1/4, interpolated storage coefficient | `reservoir-ZQmodule-example` in questions 4 and 5 (test 2) |

* Runs were made in parallel on a busy machine, so run times are only given where they matter, and only roughly.
* Not tested: Windows, sediment accuracy (contaminants only in document 10), models with wells or reservoirs other than the examples.
