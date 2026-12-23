# Work plan 01

One file per commit, to be done in order. Read before starting: this file, the
step file with the design sections it links to, `AGENTS.md`, `CODING.md`. Scope
and decisions are in [`../work_plan_basis.md`](../work_plan_basis.md).

## Procedure for every commit

1. **Check the start.** Correct branch, no uncommitted changes to tracked files,
   previous commit marked as done below. Untracked files that are already there do
   not matter.
2. **Coverage.** List the examples that reach the changed code. Create the new
   examples or unit tests named in the step file (examples ≤ 30 s, listed in
   `short`, with a `Readme.md`).
3. **Change.** Only what the step file asks for. Other defects found on the way
   go into the record, not into the code.
4. **Build** with gfortran, without new compiler warnings, and run the unit tests
   (`SHETRAN_BUILD_TESTS=ON`).
5. **Run** the test level and compare with `--exact` (from commit 0.2 on). Run
   one model at a time, so that the run times are usable.
6. **Gate.** Only the differences named in the step file may occur. Otherwise
   stop and report. Do not adapt baselines to make a gate pass.
7. **Baselines.** Then update `output_should/` for the models named under
   "Baselines", and only those. This is the permission `AGENTS.md` asks for. New
   examples get theirs from the build that contains the commit. `output_should/` is
   git-ignored: baselines stay on this machine and are never committed.
8. **Findings.** Where a finding is fixed, adapt `check_timestep_findings.py`,
   `check_changes_findings.py`, `expected_exit_codes`, the example's `Readme.md`
   and `examples/README.md`.
9. **Record** in `../implementation_record/<name of the step file>`: what was
   changed; results that changed, before → after; run time of each example used,
   before → after; deviations from the plan; defects found but not fixed.
10. **Commit** with a concise message, including the record and the tick in the
    table below. Stage files by name: tracked files changed in this step, and files
    created in it. Ignore all other untracked files, except
    `docs/code_analysis/_changes_results.md`, which commit 0.1 adds. No `git add -A` or
    `git add .`, and never add `output_should/`. Do not push.

| Test level | Models | Run time |
|:-----------|:-------|:---------|
| T1 | Those named in the step file | seconds to minutes |
| T2 | `short` list | ≈ 12 min |
| T3 | All (`-l all`) | ≈ 40 min |

The last commit of each step uses T3. *Identical* means: text outputs
byte-identical, all HDF5 values equal.

Python on this machine: environment `shetran` in `~/Apps/miniforge3`.

This machine has gfortran only, and all gates and baselines refer to it. The ifx
build and test that `AGENTS.md` requires are done elsewhere, outside this plan.

## Rules for several steps

* **Line numbers** refer to `49beddd`. After commit 1.1, use the routine names.
* **The last step overshoots the end of the run** until step 5. Compare needed
  data with `MIN(step end, run end)`, never with the step end alone.
* **No exact comparison of input times.** Times from `HOUR_FROM_DATE` are not exact:
  the run 1979-10-01 to 1979-12-01 is 1464.000000000029 h long, and two thirds of
  all 5-minute stamps are off by up to 4·10⁻¹¹ h. Every test of whether input covers
  the run, or of whether a stamp is regular, allows `TIME_TOLERANCE` = 0.01 h
  (`utilsmod`, since commit 1.1). `TMSTEP` uses the same value today. It is smaller
  than the resolution of the stamps (1 min = 0.0167 h). The tolerance only decides
  which case applies; it never drops or adds a depth.
* **Before commit 2.2, no new non-fatal message between `OCFIX` and the next
  `TMSTEP`** (sediment, contaminants, nitrate, output). Every `RAISE_ERROR` call
  clears a pending step cut there, so results would change.
* **Errors go through `RAISE_ERROR`** and name the file, element or table, the
  value and the limit.

| Code | Use | | Code | Use |
|:-----|:----|:-|:-----|:----|
| 1070 | Invalid step settings | | 1077 | Input combination that cannot work |
| 1071 | Time control called out of sequence | | 1078 | Snow state invalid |
| 1072 | Questionable step settings (warning) | | 1079 | Time stamps invalid; gap or skipped addition (warning) |
| 1073 | Smallest step failed | | 1080 | Hotstart not possible |
| 1074 | Level outside the ZQ table | | 1081 | Hotstart not exact (warning) |
| 1075 | Series or table too short, or value missing | | 1082 | Hotstart of a component not supported (interim) |
| 1076 | Array size exceeded | | | |

## Status

Tick when the commit is done.

| Done | Commit | Content |
|:-----|:-------|:--------|
| [x] | [0.1](0.01_documents.md) | Documents and branch |
| [x] | [0.2](0.02_exact_comparison.md) | Exact comparison and run times |
| [x] | [0.3](0.03_baselines.md) | Baselines of the unmodified code |
| [x] | [1.1](1.01_series_end.md) | End of met and boundary series |
| [x] | [1.2](1.02_vegetation_tables.md) | Vegetation tables |
| [x] | [1.3](1.03_zq_table.md) | Sluice (ZQ) table |
| [x] | [1.4](1.04_array_sizes.md) | Fixed array sizes |
| [x] | [1.5](1.05_input_combinations.md) | Input combinations that cannot work |
| [x] | [1.6](1.06_snow_state.md) | Snow state |
| [x] | [1.7](1.07_hotstart_interim.md) | Hotstart, interim checks |
| [x] | [2.1](2.01_time_as_argument.md) | Simulation time as an argument of the error routines |
| [x] | [2.2](2.02_mod_time_control.md) | New module `mod_time_control` |
| [x] | [2.3](2.03_cut_after_1060.md) | Step cut after error 1060 |
| [x] | [2.4](2.04_fr20_checks.md) | Checks of the step settings (FR20) and the run window |
| [x] | [2.5](2.05_remove_earray.md) | Remove `EARRAY` |
| [x] | [2.6](2.06_clean_up_and_docs.md) | Dead variables and documentation |
| [x] | [3.1](3.01_mn_temperature.md) | Nitrate must not write the global `TA` |
| [x] | [3.2](3.02_reader.md) | Reader for met series |
| [x] | [3.3](3.03_time_stamps.md) | Time stamps determine the record times |
| [x] | [3.4](3.04_blank_lines.md) | Blank lines at the end of a dated file |
| [ ] | [3.5](3.05_boundary_series.md) | Boundary series |
| [ ] | [3.6](3.06_vegetation_every_step.md) | Vegetation tables in full-met mode |
| [ ] | [3.7](3.07_et_outputs_under_snow.md) | ET outputs when snow or frost skips ET |
| [ ] | [3.8](3.08_thin_pack.md) | Thin snow pack in the energy budget |
| [ ] | [3.9](3.09_snow_mass_balance.md) | Snow in the mass balance |
| [ ] | [3.10](3.10_fertiliser_timing.md) | Nitrate: time of additions |
| [ ] | [3.11](3.11_plant_table.md) | Nitrate: plant table per vegetation type |
| [ ] | [3.12](3.12_mn_first_contaminant.md) | Nitrate sources only for contaminant 1 (clean-up) |
| [ ] | [3.13](3.13_canopy_table_end.md) | Nitrate: end of the canopy table |
| [ ] | [3.14](3.14_contaminant_history.md) | Contaminants: history of the sediment fractions |
| [ ] | [4.1](4.01_prepare_state.md) | Prepare the state for the hot file |
| [ ] | [4.2](4.02_state_store.md) | Module `mod_state_store` |
| [ ] | [4.3](4.03_hotstart_water_snow.md) | Hotstart: clock, ET, snow, subsurface, channels |
| [ ] | [4.4](4.04_hotstart_balance_output.md) | Hotstart: water balance and output |
| [ ] | [4.5](4.05_hotstart_sediment.md) | Hotstart: sediment |
| [ ] | [4.6](4.06_hotstart_contaminants.md) | Hotstart: contaminants |
| [ ] | [4.7](4.07_hotstart_nitrate.md) | Hotstart: nitrate |
| [ ] | [4.8](4.08_hotstart_modes.md) | Hotstart: use as an initial state |
| [ ] | [4.9](4.09_hotstart_docs.md) | Hotstart: documentation |
| [ ] | [A](4.99_final_check_A.md) | Final check, first merge request |
| [ ] | [5.1](5.01_output_exact_times.md) | Output at exactly reached times |
| [ ] | [5.2](5.02_factor_two_steps.md) | Steps in factors of two |
| [ ] | [5.3](5.03_save_restore.md) | Save and restore a step |
| [ ] | [5.4](5.04_status_values.md) | Status values and held messages |
| [ ] | [5.5](5.05_repeat_steps.md) | Repeat failed steps |
| [ ] | [5.6](5.06_vss_trigger.md) | Repeat steps when VSS does not converge |
| [ ] | [5.7](5.07_doubling_by_values.md) | Double the step by computed values |
| [ ] | [5.8](5.08_fac2_docs.md) | Factor-of-two steps: documentation |
| [ ] | [B](5.99_final_check_B.md) | Final check, second merge request |
