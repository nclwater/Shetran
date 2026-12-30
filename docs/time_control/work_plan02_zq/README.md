# Work plan 02: ZQ connections

Replaces the ZQ tables (`ZQmod`) by connections with 2D tables, read from a YAML file. One file per commit, to be done in order.

Read before starting: this file, the step file, `AGENTS.md`, `CODING.md`, and

| Document | Content |
|:---------|:--------|
| [`zq_file_formats.md`](../questions_zq/zq_file_formats.md) | **What the input means.** Binding for every step |
| [`implementation_notes.md`](../questions_zq/implementation_notes.md) ("notes") | Decisions D1 to D14, structure of the code, measurements |
| [`review.md`](review.md) | Two critical checks of this plan: what was found, tested and changed |

The prototypes `~/.cache/shetran_questions_zq/proto5` and `proto6` (`mod_yaml`, patches for 0.4, scripts of the comparisons) are a source of tested code, not to be copied as they are: they have environment variables, `STOP`, short names and no FORD documentation. If the directory is gone, the notes are sufficient.

## Procedure for every commit

The procedure, the test levels and the meaning of *identical* are those of [work plan 01](../work_plan01/README.md#procedure-for-every-commit), with these differences:

* **Branch:** `dev_zqrework`. **Record:** in `../implementation_record_zq/<name of the step file>`.
* **Compilers:** gfortran for every commit. This machine now also has ifx: build and run the unit tests and the ZQ models with it at the steps marked **ifx**. Results of the two compilers differ in the last digits, so compare
  them with the [limits for two solutions](#limits-for-two-solutions), not exactly.
* **Models without ZQ tables stay identical in every step except 0.4.** This is a gate everywhere and not repeated in the step files. 0.4 corrects the solver for all models and changes 20 of 62. Until then, the reference is the frozen copy of 0.2, afterwards that of 0.4.
* **Unit tests:** one folder and one CMake target per new module, as the existing ones in `test/`.

## Limits for two solutions

The discharge at the catchment outlet alone is not a sufficient test: 1−NSE = 10⁻⁴ there permits 0.05 m³/s, 14 % of the mean discharge of Loweswater. So compare **each connection**, for the sample without the first two years:

| Quantity | Limit | Difference between gfortran and ifx |
|:---------|:------|:------------------------------------|
| Discharge of each connection, hourly, 1−NSE | 5·10⁻⁵ | 0.6 to 1.4·10⁻⁵ |
| Mean discharge of each connection | 10⁻⁴ (relative) | 10⁻⁵ |
| Level of each source link, hourly, root mean square | 0.5 mm | 0.1 to 0.3 mm |
| Discharge at the catchment outlet, hourly, 1−NSE | 5·10⁻⁵ | 1.4·10⁻⁵ |
| **Applied discharge against the table at the levels of the end of the step**, mean of the absolute difference | 1 % of the mean discharge | 0.03 to 0.3 % (from 0.4 on) |

The last line is a test of one run, not a comparison. Measured only with the sample; for the short models, record the value and explain it if it is above the limit. "Identical" always means exactly identical, not these limits. The script for this check is written in 0.3 (from `proto6/ana.py` and
`ana3.py`) and kept in `examples/`; until 3.5, it reads an output for tests that is switched on like `SHETRAN_TEST_UNDO`.

## Before a baseline is updated

A changed result is not accepted because a change was expected. For each model, first check and write into the record:

1. **Prediction first:** which outputs change, in which direction and by how much, and why. Written down before the run.
2. **Compare** the new result with this prediction and with the numbers in the step file. Everything that changes without being predicted is a finding.
3. **Is it plausible?** Water balance closed; levels of source and target; discharge against the table at the same levels ([limit](#limits-for-two-solutions), from 0.4 on); openings and times of the movements against the thresholds; warnings, repeated steps and number of steps.
4. **Look at the time series** of level, opening and discharge, not only at sums and 1−NSE.
5. **Only then** update `output_should/`, and only for this model. The frozen copy of 0.2 stays.

If one point is not explained: stop and report, do not update.

## Rules for several steps

* **The old tables work until step 4.3.** Until then, a file name with the ending `.yaml` or `.yml` for entry 51 selects the new code. This way, every commit runs and both can be compared in the same program.
* **Generic modules stay generic:** `mod_table2d`, `mod_field_rules` and `mod_yaml` do not contain the words level, discharge or ZQ.
* **Collect, then stop:** all errors of the input are reported in one run, then one fatal error.
* **Names** in the code base must be unique, except type-bound names. Check with `grep` before adding a public name.
* **Messages of an attempt:** the messages of a rejected step are dropped. So "once per run" may only be noted after the step is accepted, never in the lookup.
* **Everything that decides the next step belongs in the state** (`oc_state`): for the hotstart file and for repeated steps.

| Code | Use |
|:-----|:----|
| 1074 | Only for the old tables, removed in 4.3. A level below a new table is no error any more: no discharge, or the first row |
| 1083 | Connection file not valid (fatal) |
| 1084 | Table file not valid (error for each table, then one fatal 1083) |
| 1085 | Time of a check does not fit `TMAX` (fatal); `TMAX` reduced (warning) |
| 1086 | Gate goes back and forth (warning) |
| 1087 | Table: continued above its end, or the discharge falls outside (warning, once per table) |

## Status

| Done | Commit | Content | ifx |
|:-----|:-------|:--------|:----|
| [x] | [0.1](0.01_documents.md) | Documents | |
| [x] | [0.2](0.02_baselines.md) | Baselines of the unmodified code | ifx |
| [x] | [0.3](0.03_zq_slope.md) | Old `ZQmod`: interpolation and real slope | |
| [x] | [0.4](0.04_lake_levels.md) | Levels in lakes, **all models**: applied discharge = table | ifx |
| [x] | [1.1](1.01_table2d.md) | `mod_table2d` | |
| [x] | [1.2](1.02_field_rules.md) | `mod_field_rules` | |
| [x] | [1.3](1.03_mod_yaml.md) | `mod_yaml` | ifx |
| [ ] | [2.1](2.01_gate.md) | `mod_zq_gate`: states, return value, movement | |
| [ ] | [2.2](2.02_connection.md) | `mod_zq_connection`: modes, transition at equal levels | |
| [ ] | [2.3](2.03_input.md) | `mod_zq_input`: reading and checks | |
| [ ] | [2.4](2.04_time_control.md) | `mod_time_control`: step limit, shorter `TMAX` | ifx |
| [ ] | [3.1](3.01_network.md) | `mod_zq_network`: link to link. **First run of a model** | ifx |
| [ ] | [3.2](3.02_hotstart.md) | Hotstart with gates | |
| [ ] | [3.4](3.04_checks.md) | Checks of a discharge, intervals below `TMAX` | |
| [ ] | [3.5](3.05_warning_output.md) | Warning for back and forth, output | ifx |
| [ ] | [4.1](4.01_converter.md) | Conversion of the five old files, once | |
| [ ] | [4.2](4.02_examples.md) | Examples | |
| [ ] | [4.3](4.03_remove_old.md) | Remove `ZQmod` | ifx |
| [ ] | [4.4](4.04_manuals.md) | Manuals, change notes | |
| [ ] | [A](4.99_final_check.md) | Final check, merge request | ifx |

**Later, after this plan:** [3.3](3.03_other_faces.md) `one_way`, `replace_existing: false`, grid cells. Until then the program refuses them (1083, "not supported yet"). The number stays free, 3.4 follows 3.2.

## Not in this plan

* **Connections without a common face** (step 8 of the notes). The format allows them, the program stops with a clear error (1083). Needs its own plan: water balance, sediment, output.
* **Links at a junction** with `replace_existing: true`: fatal error (1083), because the junction is solved as a whole.
* `format_version` or an implicit version check. `mod_field_rules` is ready for it.

## Confirmed on 30 December 2026

| # | Point | Decision |
|:--|:------|:---------|
| C1 | New `output_should/` for the ZQ models, and for the 20 models that 0.4 changes (follows from C9) | **Permitted**, only for the models named under "Baselines", and only after the [check of the behaviour](#before-a-baseline-is-updated) |
| C2 | Hotstart files with the old item `sluice/table_column` | Warning 1081; the gates start from the levels in the file, see [3.2](3.02_hotstart.md) |
| C3 | Windows | **Built later and separately**, not part of this plan. No step waits for it, also not 4.3: the old `ZQmod` can be taken from git for comparisons |
| C4 | Warning for back and forth: 10 reversals in a row, each at most 2 checks after the last | Fixed in the code, no input field, see [3.5](3.05_warning_output.md) |
| C5 | Tables | Increase in both directions, equal neighbours permitted. The order is a separate setting for rows and columns. **Drowning is described by controlled tables** with the level of the target as checked quantity, see the notes, [Drowned outlet](../questions_zq/implementation_notes.md#drowned-outlet) |
| C6 | Old files | Only the five examples exist. Converted once with a script, no tool for users |
| C7 | YAML | Own reader `mod_yaml`, no library |
| C8 | Order | 0.3 and 0.4 first; 3.3 later |
| C9 | Levels in lakes | The full correction for all models at once, in 0.4 |
| C10 | Start of a table | If water can flow in both directions through a table, its first header **and** its first row title are at or above the **higher** bed of the two elements. For one direction, each is compared with the bed of its own side |
| C11 | Gate that goes back and forth | A second threshold for each state, `value_return`, instead of a `deadband`. Without it: `value` − 0.001 m, or − 10⁻⁶ m³/s |
| C12 | Test | New example `zq-link-to-link`: a table in the place of the channel flow between two links, computed from the model |
