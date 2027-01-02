# Work plan 03: Contaminants, water balance, mixed form, error control

Implements the decisions in [`work_plan_03.md`](../work_plan_03.md) on the [third question series](../questions_03/README.md). One file per commit, in this order; 3.4 has two commits.

Read before starting: this file, the step file with the sections it links to, `AGENTS.md`, `CODING.md`.

**Prototype:** `~/.cache/shetran_questions03/`. `scripts/patch_proto.py` contains a tested version of nearly every change, `scripts/runner.py` runs it, `score.py`, `sed.py` and `peakl.py` compare. It is a source of numbers and formulas, not of code: it has environment
variables and no documentation. Run its scripts with `bash`. If the directory is gone, the question documents are sufficient.

## Phases

| Phase | Content | Results change? |
|:------|:--------|:----------------|
| 0 | Documents, baselines | No |
| **1** | **Contaminants with sediment.** Own merge request (**A**) | Strongly, models with sediment and contaminants |
| 2 | Example groups, compiler problems, gate step, balances, layout of the ZQ tables, lake outlets | ZQ models with moving gates, lake outlets of the ZQ example; otherwise only the first step |
| 3 | Mixed form, evaporation from channels | **All models** |
| 4 | Run-on at the banks | Models with banks strongly, others slightly |
| 5 | Error control with short first step | **All models** |
| 6 | Soil temperature | Nitrate models with temperature data |
| 7 | Manuals, remaining defects, final check. Merge request **B** | No |

**Why run-on before error control?** Error control takes longer steps. Without the correction of the run-on, the error of fine sediment in `Aire…AllOptions` rises from +29 to +67 %.

## Start

**Sven first makes an initial commit by hand.** Nothing of this plan starts before that, 0.1 included. The branches below start from this commit.

## Procedure for every commit

As in [work plan 01](../work_plan01/README.md#procedure-for-every-commit), with the test levels T1 to T3 and the meaning of *identical* given there. Differences:

* **Branch:** `dev_contaminants` from the initial commit for phases 0 and 1, then `dev_error_control` from it. **Record:** `../implementation_record_03/<name of the step file>`.
* **Compilers:** gfortran for every commit. At steps marked **ifx**, also build and run the unit tests and the models of the step with ifx. Results of the two compilers differ in the last digits; the limits are those of
  [work plan 02](../work_plan02_zq/README.md#limits-for-two-solutions).
* **A refactoring is a commit of its own**, before the change that needs it, with identical results. Nothing else goes into it.
* **Manuals:** a new record, output file or message is described in `manual_user` in the same commit. Phase 7 only adds the sections that cover several steps.
* **Hotstart:** everything that decides the next step or adds up over the run belongs in the state, for the hotstart file and for repeated steps. Older hotstart files: warning 1081 and a sensible start value. Check with `check_hotstart.py` and `SHETRAN_TEST_UNDO=1`.

## Before a baseline is updated

Permitted for the models named in the step, and only in this order (as in work plan 02):

1. **Prediction first**, written into the record: which outputs change, in which direction, by how much, and why.
2. **Compare** with the prediction and with the numbers in the step file. Every change that was not predicted is a finding.
3. **Plausible?** Water balance, number of steps and repeats, warnings.
4. **Look at the time series**, not only at sums and 1−NSE.
5. **Only then** update `output_should/` of this model. The frozen copy of 0.2 is never touched.

If one point is not explained: stop and report.

## Start of a run

The first hours to days of a run show the initial condition, not the model: dry channels fill, wet ground drains, loose sediment is washed out. So for **every** comparison:

* Give the numbers **twice:** whole run, and without the settling-in period. Conclusions come from the second.
* **Settling-in period:** 1 day for sediment peaks in the short models, 2 years for levels in the reservoir models. For others, take the time after which two runs with different initial water tables agree, or 10 % of the run if this is unknown. Write it down.
* **Name the time of each extreme value.** A maximum in the first day is not an event.
* Changes of the start itself (2.4, 5.3) are judged by the start, but separately.

Reason: the "14 % too low peak" in the [third series](../questions_03/12_fine_sediment.md#additional-answer-why-is-the-peak-too-low-and-why-does-neps-help) was hour 5 of the run.

## New settings

All optional. A record is read only if its heading is the next line (`is_next_heading`), so old files work unchanged.

| Record | File, position | Content | Default | Step |
|:-------|:---------------|:--------|:--------|:-----|
| `:FR21a` | Frame, after FR21 | Error control: overall, channels, land, soil | 1, 1, 1, 1 | 5.3 |
| `:VS04a` | VSD, after VS04 | Old storage term | F | 3.2 |
| `:ET6a` | ETD, after ET6 | Evaporation from channels: mode, film [mm] | 1, 0.1 | 3.4 |
| `:MN36` | MND, after MN35/MN35a | Soil temperature: source, air temperature, offset | see 6.2 | 6.2 |

## New messages

| Code | Use | Step |
|:-----|:----|:-----|
| 1088 | Water balance error above the limit (warning) | 2.5 |
| 1089 | A result is not finite, or a concentration is negative with linear adsorption (fatal) | 1.4 |
| 1090 | Depths of the bed layers cannot work, or the deep layer is eroded (fatal) | 1.2 |
| 1091 | Concentration implausibly high (warning, once per contaminant) | 1.4 |
| 1092 | `PMAX` or `BSOFT` of the file is ignored by the error control (warning) | 5.3 |
| 1093 | Old option in use: storage term, evaporation from channels (warning) | 3.2, 3.4 |
| 1094 | Nitrate without temperature data: constant temperature (warning) | 6.2 |
| 1095 | Negative concentration with non-linear adsorption (warning, once per contaminant) | 1.4 |
| 1096 | ZQ table rises too steeply at equal levels (warning) | 2.7 |

Invalid values in `:FR21a` use 1070, as for the other step settings. Check with `grep` that a code is still free before using it.

## Status

| Done | Commit | Content | ifx |
|:-----|:-------|:--------|:----|
| [ ] | [0.1](0.01_documents.md) | Documents, `AGENTS.md` | |
| [ ] | [0.2](0.02_baselines.md) | Baselines, script for comparisons | ifx |
| [ ] | [1.1](1.01_link_flow.md) | Contaminants: flow between links, exchange with the bed | |
| [ ] | [1.2](1.02_bed_layers.md) | Bed layers | |
| [ ] | [1.3](1.03_flow_direction.md) | Direction of a flow that starts | |
| [ ] | [1.4](1.04_not_finite.md) | Stop if a result is not finite or negative | |
| [ ] | [A](1.99_final_check_A.md) | Final check, merge request A | ifx |
| [ ] | [2.1](2.01_example_groups.md) | Groups of the example models | |
| [ ] | [2.2](2.02_compiler_problems.md) | ifx 2025.2: guard, documentation | ifx |
| [ ] | [2.3](2.03_gate_step.md) | Step while a gate moves | |
| [ ] | [2.4](2.04_start_storage.md) | Water content and channel storage before the first step | |
| [ ] | [2.5](2.05_water_balance.md) | Water balance | |
| [ ] | [2.6](2.06_transport_balance.md) | Balance of sediment and contaminants | |
| [ ] | [2.7](2.07_table_layout.md) | ZQ tables with the level difference | ifx |
| [ ] | [2.8](2.08_lake_outlets.md) | Lake outlets of the ZQ example: computed weir tables | |
| [ ] | [3.1](3.01_split_subsurface.md) | Refactoring: soil tables and soil column as modules | |
| [ ] | [3.2](3.02_mixed_form.md) | Mixed form, old form as an option | ifx |
| [ ] | [3.3](3.03_boundaries.md) | Mixed form with boundaries, wells and springs | |
| [ ] | [3.4](3.04_channel_evaporation.md) | Evaporation from channels: length, film, option | |
| [ ] | [3.5](3.05_open_water.md) | Evaporation from channels without measured values | |
| [ ] | [4.1](4.01_run_on_prototype.md) | Run-on: prototype of the limit, choice of the version | |
| [ ] | [4.2](4.02_run_on_refactoring.md) | Refactoring: water supply of the soil | |
| [ ] | [4.3](4.03_run_on.md) | Run-on at the banks | ifx |
| [ ] | [5.1](5.01_step_error.md) | `mod_step_error` | |
| [ ] | [5.2](5.02_control.md) | Control by the error, switched off | |
| [ ] | [5.3](5.03_settings.md) | Short first step, record `:FR21a`, messages | |
| [ ] | [5.4](5.04_default.md) | Error control as the default | ifx |
| [ ] | [6.1](6.01_heat_equation.md) | Soil temperature: grid, profile per station | |
| [ ] | [6.2](6.02_soil_temperature.md) | Soil temperature: weather data, option, example | |
| [ ] | [7.1](7.01_manual_accuracy.md) | Manual: run time and accuracy, start of a run | |
| [ ] | [7.2](7.02_ongoing_defects.md) | Defects that remain, ZQ example | |
| [ ] | [B](7.99_final_check_B.md) | Final check, merge request B | ifx |

## Not in this plan

* `dano100m` as an example, the PGO build, faster solver for the surface water.
* Windows: built and tested separately, no step waits for it.
* `dev_rename`: 3.1 and 4.2 move code out of `VSmod.f90`. Its merge has to follow.
* Limits for prescribed outflow, derivatives of boundaries: written up in 7.2, unless 3.3 shows that they are needed.

## Decisions

| # | Point | Decision |
|:--|:------|:---------|
| D1 | Contaminants | First, as a merge request of its own |
| D2 | Error control | Default for all models; factor 1; `PMAX` of old files is ignored, with a warning in the PRI file |
| D3 | Short first step | Yes; also after a hotstart file without stored rates |
| D4 | Soil temperature | Weather data if they exist. Option: constant temperature, default as now |
| D5 | Water balance | With sediment and contaminants; old list of totals removed |
| D6 | Bed depths that cannot work | Fatal error |
| D7 | Mixed form | New default, old form as an option. Elastic storage only under pressure. Results may change |
| D8 | Evaporation from channels | Film of 0.1 mm, default on. Option for the old behaviour. Models without measured values: Penman for open water |
| D9 | Run-on | Clean limit; the simple version if its prototype fails. Refactoring first, as a commit of its own |
| D10 | `NEPS` | Recommended in the manual where it helps, see 7.1. Not changed in the example files |
| D11 | Example groups | Yes. `all` contains the single-issue models. ZQ example: see 7.2 |
| D12 | Baselines | May be updated, [with this check](#before-a-baseline-is-updated) |
| D13 | Other defects | One file per issue in `docs/code_analysis/_ongoing_defects/` |
| D14 | Negative concentrations | Linear adsorption: fatal. Non-linear: warning, until the cause is corrected. See [1.4](1.04_not_finite.md) |
| D15 | Loweswater, Buttermere | Uncontrolled broad-crested weirs with tables computed by a script, 0.1 m steps with 0.001, 0.005 and 0.01 m as first differences, Loweswater 1 m and Buttermere 3 m high. Widths from the highest discharge of the old tables. See [2.8](2.08_lake_outlets.md) |
| D16 | ZQ tables | Level upstream and level **difference**, as in HDWAM. Starts at a difference of 0; anything below is an error. Above the last level or difference: continued as a straight line. Replaces the old layout, and C5 and C10 of work plan 02. See [2.7](2.07_table_layout.md) |

## Interpretations

Where the notes leave room, the plan assumes the following. Please object before the step is reached.

| Step | Assumption |
|:-----|:-----------|
| 6.2 | "10 °C as is now": now the **air** has 10 °C and the **soil** 12 °C, because 2 °C are added. The option keeps this, so that results do not change. A soil of 10 °C is the option with offset 0 |
| 7.1 | `NEPS` is recommended for steep floods only. In the other tests it had no effect after the first day |
| 2.8 | Weir widths: the formula gives the highest discharge of the old tables at the level where they reach it (4 m³/s at 121.0 m, 50 m³/s at 106.0 m). Coefficient 1.7. Above these levels, the discharge now rises further |
| 2.8 | Loweswater: differences up to 2 m, 1 m more than its height, as for Buttermere |
| 2.7 | The sum of the slopes may also be 0, not only > 0: it is always 0 at the crest with equal levels, and for closed gates |
| 2.7 | At least three columns, and the first interval is at least 0.001 m. Warning if a table reaches most of its discharge within 0.005 m |
| 2.7 | The old layout is no longer read |
| 2.2 | The guard is for ifx on Linux. On Windows, the same error is likely but not tested, so it is only documented |
