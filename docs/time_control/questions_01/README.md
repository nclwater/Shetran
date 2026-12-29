# Questions on the time control

Questions on the changes in [`proposed_MR.md`](../proposed_MR.md) and [`proposed_MR_fac2.md`](../proposed_MR_fac2.md), one document each. Analysis
only: nothing in `src/` or `examples/` was changed. State of the code (`time_step_fac2`): `1d992b6` for questions 1 to 10, `dc424e8` for 11 to 14.

| # | Question | Short answer |
|:--|:---------|:-------------|
| [1](01_step_log_levels.md) | Debug levels for the time step | Yes: levels 0, 1 and 2 as proposed. A prototype does not change results. It shows that `PMAX` causes most short steps |
| [2](02_iteration_limits.md) | Iteration limit of the soil column | The iteration jumps between two rows of the soil table. A shorter step does not help. **The recommendation to interpolate the storage coefficient is withdrawn, see 11** |
| [3](03_soft_start.md) | Is the slow ramp-up still necessary? | Now yes: without it, `Slapton` gets a false peak. With an error control no |
| [4](04_error_control.md) | Proposal for error control | Works in a prototype with moderate tolerances: 14 to 46 % fewer steps for the same error in five of seven models. With tight tolerances one model needs six times the steps; two weak points must be solved first |
| [5](05_rain_limit.md) | Remove the rain limit, check the routing instead? | Not alone: the peak of `Cobres` would be 15 % too low, with a routing check still 6 %. With the error control of question 4, yes, once that is ready |
| [6](06_compiler_differences.md) | Results depend on the compiler | `strict` has no effect. The cause is the maths library (`exp`, `log`, `pow`). The error is at most 0.14 mm in the balance at the end, and a tenth of the error of the time step |
| [7](07_nitrate_time_step.md) | `MNmod` with 24 h steps only? | No. It is made for the step of SHETRAN, usually 1 h or less |
| [8](08_overland_channel_solution.md) | Overland and channel flow without iteration | A valid method. Iterating gives no measurable gain. Better to control the error through the step |
| [9](09_slapton_contaminants.md) | Cause of the contaminant difference in `Slapton` | The compilers treat `-0.0` differently in `SIGN`. Behind it is a small defect in `COLM` at the start of a flow. Three lines to fix |
| [10](10_run_on_infiltration.md) | Error from the infiltration of run-on; halve the step? | Small for discharge. With bank elements and large cells, 11 to 30 % of the infiltration is missing and contaminants can be far off. Correct the coupling, do not halve the step |
| [11](11_column_flip_flop.md) | Flip-flop in the soil column | The boundaries are not the cause. The cycles are hidden by the even iteration limit. Behind them, the storage term creates up to 179 mm of water. Solution: mixed form **with** safeguards; alone it stops four models |
| [12](12_example_groups.md) | Groups for `-l` in the examples | One table of models, new groups `complete`, `checks` and `snow`, several `-l` at once. One decision: does `all` contain the checks? |
| [13](13_step_dependence.md) | Other wrong dependence on the step | Yes: channel evaporation is 25 to 48 % of the correct value, because a length is missing. Four more cases, all known or solved with 10 and 11 |
| [14](14_bed_layers.md) | DBS and DBDI in the stream bed | Confirmed, and more: `DBDI > 2·DBS` is not sufficient with loose sediment, and the bed can be one cell too thin. About 10 lines |

## Recommended order

| Step | Content | Results change? |
|:-----|:--------|:--|
| 0 | Groups of the examples (12) | No |
| 1 | Step log (question 1). Net error of the water balance in the summary (11). Compiler flag for FMA in `ReleaseNative` (6). Messages of `SNL3` and `SLVCLM` (2). Choice of the ZQ column separated from the lookup (8) | No |
| 2 | Flow direction in `COLM` (9). Bed layers (14). Slope of the (ZQ) table (13) | Yes: contaminants slightly, reservoir models |
| 3 | Mixed form with all safeguards; unfinished columns and 1028 reject the step (11, 2). Channel evaporation (13) | Yes, all models. `foston100m`: −7.8 % discharge |
| 4 | Infiltration of run-on (10) | Yes. Strongly with banks and contaminants |
| 5 | Error estimate, first as a log only, then as an option (4) | Only if switched on |
| 6 | If the weak points of question 4 are solved: error control as default; `PMAX` and soft start without effect (3, 5) | Yes, all models |

## Decisions needed

1. **May the results of all models change for the mixed form (11)?** Everything on accuracy depends on it.
2. **Error control:** go ahead with the log and then the option, at about the accuracy of now?
3. `PMAX` after that: ignore it, or keep it as an additional limit?
4. Are identical results with gfortran and ifx a goal, or is agreement within tolerances enough?
5. Step log: environment variable (recommended) or input value?
6. Infiltration of run-on: develop the correction as a separate task (recommended), and before the error control?
7. Examples: does the group `all` contain the single-issue models (12)?
8. Bed layers: fatal error or warning for unusable depths (14)?

The open decision of [record B](../implementation_record/5.99_final_check_B.md) (limit of the level change 0.05 or 0.01 m) becomes unnecessary with
the error control. Until then, 0.01 m is better in `dunsop` and `reservoir-ZQmodule-example` (1−NSE 0.0025 → 0.0016 and 0.0027 → 0.0017, for 6 and 3 %
more steps).

## Findings beyond the questions

* **The accuracy table of the merge request has a wrong reference for `Aire_at_Kildwick_Bridge-simple`.** The runs with 1/10 of the step are affected
  by the storage coefficient (questions 2 and 11). The NSE is about 0.99991, not 0.99931. So the table cannot show whether this model became better
  (0.99929 → 0.99931). In the other models tested (`Cobres`, `Slapton`, `dunsop`), the reference is off by a 1−NSE of 0.0001 to 0.0013.
* **Column failures are silent** in the global iterations 1 to 9, and steps with them are accepted (questions 2 and 11).
* **The balance table of `foston100m` does not close by 177 mm** (question 11). This can be seen in the output of the current code.
* **The sign of a derivative in `VSBC`** (prescribed head at the side) is wrong, and `VSSPR` (springs) lacks the main term (question 11). No example
  uses them.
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
| 1/8, **mixed form**, tolerance 10⁻⁶ m | Questions 11 and 13 |

* Runs were made in parallel on a busy machine, so run times are only given where they matter, and only roughly.
* Not tested: Windows, sediment accuracy (contaminants only in document 10), models with wells or reservoirs other than the examples.
