# Critical check of the plan

Two checks on 30 December 2026, before any code was written: the first draft against the code (`438a460`), the format description sentence by sentence, and with new tests; then the [complete plan again](#second-check), and the [answers of the user](#third-round) with new tests. **All findings are worked into the step files**, except those under "Remaining risks".

## Findings from tests

| # | Tested | Result | Changed |
|:--|:-------|:-------|:--------|
| 1 | **Flow that reverses**, never tested before: two basins with the linearised step of the solver ([`two_basins.py`](../questions_zq/scripts/two_basins.py)) | Works with the transition. **The transition alone is not sufficient, it needs `OCFIX`:** without the cut of uphill flow, the direction changes in nearly every step, with any width | 2.2: the unit test must contain this cut |
| 2 | Why does a width of 0.001 m fail? | `OCFIX` leaves the two sides `DZMIN` = 0.001 m apart. The next step must start inside the transition, so the width must be larger than `DZMIN`. 0.005 m is five times that | 2.2: rule next to the constant |
| 3 | **`one_way` flows backwards**: volume in the basins | 3 % at steps of 1 h, 0.2 % at 15 min. With the planned correction 0, volume kept | 3.3: correction with a place in the code and numbers |
| 4 | Old examples converted and run in the prototype | 0.41 mm and 0.46 mm. Their Readmes predicted 0.41 and 0.458 for the correct solution, long before this work | 3.1 and 4.2: **independent gates** |
| 5 | The same for `timestep-hotstart-sluice` | **Not possible:** its table falls from 0.200 to 0.009 m³/s | 4.1 must refuse it, 4.2 writes it new |
| 6 | The same for `change-zq-above-table` | Its table ends below the crest with zeros. Continued as a straight line it never releases water, so the example would test nothing | 4.2: cut above the crest |
| 7 | Rule for the warning against all recorded runs | Separates with 2 checks and 10 reversals; false alarm with 3 checks | 3.5 |

## Findings from the code

| # | Finding | Changed |
|:--|:--------|:--------|
| 8 | **A converter cannot work with the old file alone:** it names a face, the new file needs the target element | 4.1: target and bed are arguments |
| 9 | The notes asked for a limiter for the available water. `OCFIX` already does this and keeps the volume | 3.3: nothing to do; notes corrected |
| 10 | The notes asked for a fatal error with old hotstart files. `mod_hotstart` warns about missing items and continues | 3.2, point C2; notes corrected |
| 11 | Hotstart modes 1 and 2 read only the water, not the state of the channels. The draft did not mention them | 3.2: first choice in the first `TMSTEP` |
| 12 | `TMSTEP` runs before the state of the step is saved, and is not repeated. So goals and the counters of the warning are safe, and only the movement is undone. Tested in the prototype with `SHETRAN_TEST_UNDO=1`: identical | 3.1: no change of the step loop |
| 13 | Reducing only `TMAX` is not enough: `time_configure` derives the first step from it | 2.4 |
| 14 | Unit 51 stays open today. The library would open the file a second time, which fails on some systems | 3.1: close it, open it once |
| 15 | At the start, the element has no discharge yet, so a check of a discharge has no value | 3.4: 0, first state |

## Findings about the plan itself

| # | Finding | Changed |
|:--|:--------|:--------|
| 16 | 3.1 contained the solver, the checks of the position **and** the hotstart | Split into 3.1 and 3.2 |
| 17 | The library was wrongly said to block nearly everything. Obsolete: no library any more | – |
| 18 | Unit tests without a case that must fail prove little | 2.2, 3.2: tests must differ without the feature |
| 19 | Order of the checks: a shorter `TMAX` can make a daily check valid that was not before | 3.4 |

## Second check

| # | Finding | Tested | Changed |
|:--|:--------|:-------|:--------|
| 20 | **The applied discharge is not that of the table at the final level**, also with the new code: +5, +39 and +3 %. The solver lifts the outlet link above the lake, and `OCFIX` lowers it again | Secant instead of tangent: 0.02, 0.31 and 0.03 % | New step 0.4, see also finding 29 |
| 21 | **Drowning cannot be described with increasing tables.** Not a problem: controlled tables with the level of the target | Highest discharge 73.6 against 73.3 m³/s of the reference; needs an hourly check | 4.2: new example; 4.4: manual |
| 22 | **The converter shifts the time of the check:** H is not a time of the day. All five examples have H = 12, so none of them shows it | H = 6: within the limits, at 18:00 | 4.1: script and tests |
| 23 | **Warning 1087 could get lost:** messages of a rejected attempt are dropped, but "already given" was noted in the lookup | Code reading | 2.2, 3.1: given after the step is accepted |
| 24 | **The limits were too wide:** 1−NSE = 10⁻⁴ at the catchment outlet permits 14 % of the mean discharge of Loweswater | Difference between two compilers: at most 1.4·10⁻⁵ for each connection | README: [limits for each connection](README.md#limits-for-two-solutions), and applied discharge against the table |
| 25 | **The correction for `one_way` loses volume** if a link gets narrower towards its bed, because `cellarea` is not its area there | 0.43 to 0.78 % at 1 h; 0 with the real width. `symmetric`: at most 0.003 % | 3.3: by-passes `OCFIX`, real width |
| 26 | Interpolation and slope can be corrected in the old `ZQmod` first. Then the new code is compared with a correct solution, not with a known defect | Expected values of two Readmes: 0.41 and 0.46 mm | New step 0.3 |
| 27 | An own reader is about as long as the code around the library | Prototype: 204 lines, same tree as PyYAML for 42 files | 1.3; the step with the library is deleted |
| 28 | A table that rises steeply down a column can make the matrix singular | Analysis with two elements | Solved, see finding 32 |

## Third round

| # | Finding | Tested | Changed |
|:--|:--------|:-------|:--------|
| 29 | **The secant only at the links with tables is not sufficient** | Still 4.3, 23.4 and 2.5 % too much | 0.4 corrects **all** models. [Question 19](../questions_02/19_small_level_differences.md) has the complete information |
| 30 | **A table that starts below the bed makes the model unstable** | 0.1 m: 4 times the steps; 0.3 m: 61 times; 1 m: stops. 0.02 m: nothing. One of the old examples has such a table | Rule in the format, check in 3.1, first column always 0. Levels below a table are no error any more |
| 31 | The rule for `symmetric` moved the first row title of all tables of the sample from the bed of the target to that of the source | Results unchanged within the limits | Sample and both scripts |
| 32 | **The check proposed for finding 28 was not sufficient:** the limit depends on the areas and on the step, not only on the table | Model with such a table: jumps of 5 m³/s and 126 mm in one step; with the new rule 0.36 m³/s and 9 mm | 2.2: no positive slope for the other side. No check, no table refused |
| 33 | **A table can replace a channel** and be compared with the model without a table | 1−NSE 8·10⁻⁹, level 0.5 mm | New example `zq-link-to-link` in 3.1, input files ready |
| 34 | `value_return` instead of `deadband` | Default and 0.05 m identical to the corresponding `deadband` | Format, 2.1, 2.3 |

## Every decision has a step

| Decisions | Step | | Decisions | Step |
|:----------|:-----|:-|:----------|:-----|
| D1, D6 Tables | 1.1, 2.2 | | D9 Replacement | 4.3 |
| D2, D7, D13 Order, travel, return value | 2.1, 2.3 | | D10 Other links | 4.4 |
| D16 Start of a table | 1.1, 3.1 | | D17 Slope for the other side | 2.2 |
| D3 Intervals | 3.1, 3.4 | | D11 Transition | 2.2 |
| D4 Reader for YAML | 1.3 | | D12 Fields | 1.2, 1.3, 2.3 |
| D5 Modes | 2.2 | | D14 Discharge of an element | 3.4 |
| D8 Three dimensions | 2.1 | | D15 Secant | 0.4 |

## Remaining risks

| Risk | Where it shows | Then |
|:-----|:---------------|:-----|
| **Windows:** nothing was built there | Separate build, later (C3) | Small risk: no library any more, and ifx on Linux is tested |
| **Reversing flow in a model:** the two basins have no channel equation, no matrix by rows, no repeated steps | 3.1 | Stop and ask |
| No small model with reversing flow is at hand | 3.1 | Stop and ask |
| **Results of all reservoir models change** (1−NSE 0.007 in the sample; other models can change more, because the old solver released 18 to 24 % more than the table) | 4.2 | Intended. Has to be in the change notes. Calibrated models need a new calibration |
| **The secant acts in all models.** Tested with the ZQ models and 62 others (with sediment, contaminants and nitrate), but only on Linux, and without tables only with gfortran | 0.4 | ifx in 0.4 |
| Gates that react to their own effect: warning only, up to 2.6 times the steps | 3.5 | Task of the user |
| Sediment and contaminants through a connection | A | Never tested with the old tables either |

## Assessment

* **Feasible, and in the right order:** the solver is corrected first, so the new code has an exact reference. The modules can be tested without a model, and old and new code run side by side until 4.3.
* **The most difficult step is 3.1.** All others are reading, checking, or have been tried in the prototype.
* **3.3 comes later.** `one_way`, grid cells and `replace_existing: false` are not needed for the present examples. Until then the program refuses them, `one_way` too, because it would flow backwards.
