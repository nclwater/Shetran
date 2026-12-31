# Implementation notes for ZQ connections

**Status: implemented** in steps 0.1 to 4.4 of the [work plan](../work_plan02_zq/README.md), December 2026; results in the [records](../implementation_record_zq/). These notes give the reasons and measurements for the formats in
[`zq_file_formats.md`](zq_file_formats.md). They describe the state before the implementation, with a [prototype](#prototype) outside of the repos, and are not updated any more.

## Assessment

**Feasible.** The largest part of the work is reading and checking the input, not the solver.

| # | Point | Consequence |
|--:|:--|:--|
| 1 | **Only a part of YAML is needed** | List layout without quotes and `[ ]`, read by a [module of our own](#reader-for-yaml-mod_yaml) with about 200 lines. A second one for [completeness](#completeness-mod_field_rules) |
| 2 | **The discharge jumps at equal levels**, from +Q to −Q with `symmetric`, from Q to 0 with the other modes | False flood peaks if a large outlet drowns. [Transition over 0.005 m](#transition-at-equal-levels) |
| 3 | **"Increasing down the column" has no use for weirs.** A higher level on the other side can only reduce the flow | All rows of the sample are equal. Drowning is described by a [controlled connection](#drowned-outlet) with several states |
| 4 | **Short travel times and short intervals cost steps** for the whole model | See [Gate control](#gate-control) and [Time of the check](#time-of-the-check) |
| 5 | **The applied discharge is not that of the table at the final level**, up to 39 % more on average, also with the correct slope | The cause is the flow *into* the source link, not the table. [Applied discharge and `OCFIX`](#applied-discharge-and-ocfix) |

## Decisions

| # | Decision |
|:--|:--|
| D1 | The rows are the level on the other side, cells increasing in both directions, equal neighbours permitted. The wanted order is a separate setting for rows and columns in `mod_table2d`. Where an outlet has to stop or drowns, the control reduces its opening, see [Drowned outlet](#drowned-outlet) |
| D2 | The opening may decrease from state to state. Direction explicit: `opening_order` |
| D3 | An interval may be a multiple of `TMAX` |
| D4 | YAML is read with our own `mod_yaml`, with the names of `fortran-yaml`, so that a library can replace it later, see [Reader for YAML](#reader-for-yaml-mod_yaml) |
| D5 | Three modes: `symmetric`, `asymmetric`, `one_way`, also for controlled connections |
| D6 | At least 2 × 2 values, first column 0, linear continuation above the table. Below the first header no discharge, below the first row title the first row. Spaces only |
| D7 | Travel time at least 60 s, for a change of the opening from 0 to 1. The step is shorter than it during a movement |
| D8 | The discharge is interpolated in three dimensions: both levels and the present opening |
| D9 | `ZQmod` is replaced completely, see [Structure of the code](#structure-of-the-code) |
| D10 | Other links at the source link are there on purpose. Documented, not checked |
| D11 | At equal levels, the discharge goes linearly to 0 over the last 0.005 m of level difference, see [Transition at equal levels](#transition-at-equal-levels) |
| D12 | Repeated fields are found by `mod_yaml` while it reads, required and optional fields by a module of its own with a derived type |
| D13 | Second threshold for each state, `value_return`, for the way back. Default: `value` − 0.001 m for `water_level`, − 10⁻⁶ m³/s (1 ml/s) for `discharge`, see [Return value](#return-value) |
| D14 | The discharge of an element is the sum of all its outflows in the last completed step, including connections |
| D15 | Small level differences are linearised with the secant instead of the tangent, in **all** models, see [Applied discharge and `OCFIX`](#applied-discharge-and-ocfix) |
| D16 | A table for both directions starts at or above the higher bed of the two elements, a table for one direction at or above the bed of each side, see [Start of a table](#start-of-a-table) |
| D17 | The solver gets no positive slope for the level on the other side, see [Tables that rise down a column](#tables-that-rise-down-a-column) |

## Transition at equal levels

The table gives the full discharge as long as the other side is lower by any amount. The solver takes this discharge and its slope from the start of the step, and overshoots the equal level. Therefore, with the
level difference Δ and the width δ:

> Q = w · Q_table, with w = min(1, Δ/δ)

Both slopes need the derivative of w as well: ∂Q/∂up = w·∂Q_table/∂up + Q_table/δ, ∂Q/∂down = w·∂Q_table/∂down − Q_table/δ. The target value is 0 in all modes, because water flows only downhill. So the two directions
of `symmetric` and `asymmetric` meet without a jump, whatever their tables are.

**Width.** Buttermere with a large outlet, so that the levels are within 0.05 m of each other in more than half of the steps:

| Width δ [m] | Highest discharge through the outlet [m³/s] | Highest discharge at the catchment outlet [m³/s] | 1−NSE against 0.01 m | Steps |
|:--|--:|--:|--:|--:|
| **Outlet with 100 m³/s at 104 m** | | | | |
| 0 (jump) | 133.6 | **119.9** | 0.017 | 173234 |
| 0.001 | 150.7 | **108.7** | 0.011 | 173082 |
| 0.002 | 65.7 | 88.7 | 2·10⁻⁵ | 173298 |
| **0.005** | 65.6 | 88.6 | 2·10⁻⁵ | 173032 |
| 0.01 | 65.6 | 88.6 | – | 173148 |
| 0.02 | 65.6 | 88.5 | 2·10⁻⁵ | 173079 |
| **Outlet with 500 m³/s at 104 m** | | | | |
| 0 (jump) | 210.6 | **110.9** | 0.016 | 173544 |
| 0.002 | 65.6 | 88.6 | 2·10⁻⁵ | 173338 |
| **0.005** | 65.6 | 88.6 | 2·10⁻⁵ | 173213 |
| 0.01 | 65.6 | 88.6 | – | 172982 |
| 0.05 | 65.6 | 88.6 | 2·10⁻⁵ | 173043 |

* **0.005 m is as good as 0.01 m.** The difference is as small as that between two compilers. The table is then changed over a smaller range.
* **Not below 0.002 m:** `OCFIX` cuts uphill flow after the solution and leaves the two sides `DZMIN` = 0.001 m apart. The next step must start inside the transition, so δ must be larger than `DZMIN`. With 0.001 m, the false peak is back.
* **The transition needs `OCFIX`.** Without its cut, the direction of the flow would change in nearly every step, with any width ([`two_basins.py`](scripts/two_basins.py)).
* **The sample is identical with every width**, because its levels never come closer than 0.66 m while water flows.
* Tested with one model and `TMAX` = 1 h. The flow never reversed during these runs. In the two basins, it reverses twice a day, with the same result: 0.002 to 0.01 m are equally good.
* `PARAMETER` in `mod_zq_connection`, not a field of the input file.

**No exception for tables with fine steps.** The idea was to leave out the transition where the steps of the table are already as small as δ. This does not work, because the two are different things:

* A step of the table is a difference between two levels on the *same* side. The jump is where the levels of the *two* sides are equal. This line runs diagonally through the table.
* The cells may only increase down a column. So no table can go to 0 there, however fine its steps are.
* The exception would bring the jump back exactly where a table is detailed: Crummock has a step of 0.002 m at its lowest outlet (96.920 → 96.922).
* It is also not needed. Where the table already gives 0, the transition changes nothing.

## Applied discharge and `OCFIX`

With the slope of the table, more still flows out than the table gives for the level at the end of the step: 5 % at Crummock, **39 % at Loweswater**, 3 % at Buttermere (mean).

**Cause.** Not the table, but the flow from the lake into the source link, one element upstream:

1. Between lake and link, and between the cells of a lake, the flow is Q = C·√Δz with a very large C. The exact difference is only about 10⁻⁶ m.
2. The solver replaces the root by its **tangent** at the start of the step. From Δz = 1 mm, one step then ends at Δz = 1 mm · (2·Q/Q<sub>1mm</sub> − 1). This is negative as soon as Q is below half of the flow at 1 mm, i.e. for every exact Δz
   below 0.25 mm. So the solution puts the link up to 1 mm **above** the lake, and more if several cells follow each other.
3. `OCFIX` finds water that flows uphill, takes it back, and leaves the levels `DZMIN` = 1 mm apart: **the link is lowered.** `OCFIX` is right to do so.
4. The outflow through the table belongs to the level *before* the correction, and is not computed again.
5. The next step starts at Δz = 1 mm again, so this repeats in **every** step and never averages out. The effect is largest where 2 to 6 mm matter: Loweswater has a steep table and a small discharge.

[`lake_and_link.py`](scripts/lake_and_link.py) shows it with one lake cell and one link: uphill flow in 400 of 400 steps, and 3 % (Crummock) and 30 % (Loweswater) too much.

**Correction, for all models** ([step 0.4](../work_plan02_zq/0.04_lake_levels.md)): if Δz < 4·`DZMIN`, use the **secant**, S = C/√max(Δz, 10⁻⁶) and Q = S·Δz, in `OCQGRD` and in the drowned weir of `OCQBNK`. The flow at the end of the step is then
S·Δz<sub>end</sub>, so it always has the direction of its levels, and `OCFIX` has nothing to correct. The applied discharge is then 0.02, 0.31 and 0.03 % above the table.

* **Only at the links with tables is not sufficient:** it still leaves 4.3, 23.4 and 2.5 %. The difference builds up over all cells of a lake.
* The table does not by-pass `OCFIX`, because it does not need to: while it flows downhill and the link has water, `OCFIX` does not change its flow, only the level it was computed for. For `one_way` a by-pass is needed for another reason, see
  [Position in the solver](#position-in-the-solver).
* All measurements, the effect on models without tables and the alternatives: [question 19](../questions_02/19_small_level_differences.md).

## Start of a table

Test: a table in the place of the channel flow from link 20 to link 18 of `Aire_at_Kildwick_Bridge-simple`, `symmetric`, started at different levels (link 20 has the higher bed):

| First header, compared with the higher bed | Steps | Repeats | Discharge of the link, 1−NSE | Largest discharge [m³/s] |
|:--|--:|--:|--:|--:|
| At the bed | 9 370 | 0 | 5·10⁻⁹ | 23.1 |
| 0.02 m below | 9 370 | 0 | 7·10⁻⁹ | 23.1 |
| 0.1 m below | 37 913 | 3 507 | 0.006 | 31.6 |
| 0.3 m below | 571 849 | 43 647 | 0.52 | 1 526 |
| 1 m below | Stops after 124 h, error 1073 | | | 394 |

* **Cause:** the table gives a discharge for an element without water. The element empties within the step, `OCFIX` takes the rest back, it fills again, and so on. The time control sees large changes of the level and shortens the step.
* With `symmetric`, water can come from both sides, so the first header must not be below either bed, i.e. not below the higher one. The old file has no such check: in `change-zq-interpolation`, the discharge begins 1 m below the bed of link 10.
* **The first column must be 0**, otherwise the discharge would jump at the first header.
* Levels below the start of the table are then normal, e.g. at the target link of all three lakes. So they are no error, but give no discharge or the first row.

## Tables that rise down a column

Such a table says: the higher the water **behind** the outlet, the more flows. This is a feedback:

1. More water arrives, so the target rises. Then the table gives more, and the target rises further.
2. In the real system, this grows until the table becomes flat or the target runs off faster. This is a property of the table, not an error of the solver.
3. **In the implicit solution it is worse.** Per metre of level, the target can take A/Δt (storage) + S<sub>out</sub> (it runs off faster), and gets S<sub>table</sub> more. If S<sub>table</sub> is larger, the solver finds the **wrong direction**: water flows in, and the
   level falls. At the limit itself, the matrix is singular and the run stops (error 1018). Just below it, small changes are strongly amplified.

The exact limit for two elements, because the source falls at the same time:

> S<sub>table</sub> = (A<sub>target</sub>/Δt + S<sub>out</sub>) · (1 + S<sub>source</sub>·Δt/A<sub>source</sub>)

With a lake as source, the second factor is almost 1. With A = 43 400 m² and Δt = 1 h, A/Δt is only 12 m³/s per metre. So small links and long steps are the critical case. A comparison of the two slopes of the table alone, as proposed first, is **not** a
sufficient check, because the limit depends on the elements and on the step.

**Test:** link 18 to 14 of the same model, table with 3 times the discharge if the target rises by 0.02 m:

| | Largest change of the discharge in one step [m³/s] | Largest change of the level of the target in one step [mm] |
|:--|--:|--:|
| Channel, without a table | 0.37 | 8 |
| Table, with its slope | **5.05**, down to 0 | **126** |
| Table, positive slope for the target set to 0 | 0.36 | 9 |

**Decision: use MIN(slope, 0) for the other side.** The influence of the target then acts one step later, the factor is always positive, and no table has to be refused. Tables with equal rows, like the sample, are not affected. The transition at equal levels keeps
its slope, because it is negative and makes the solution more stable.

## Table for a channel

[`make_link_table.py`](scripts/make_link_table.py) computes a table for the flow between two links from bed, width and Strickler coefficient. In the test model [`zq-link-to-link`](new_examples/zq-link-to-link/) (link 18 to 14, 1 year, up to 23 m³/s), it replaces the channel:

| Compared with the model without a table | Discharge of the link, 1−NSE | Level of link 18, largest difference [mm] | Outlet, 1−NSE |
|:--|--:|--:|--:|
| **New format** | 8·10⁻⁹ | 0.5 | 8·10⁻¹¹ |
| Old format, interpolated with real slope (steps 0.3 and 0.4) | 8·10⁻⁹ | 0.5 | 8·10⁻¹¹ |
| Old format, present code | 6·10⁻⁴ | 54 | 3·10⁻⁷ |

* A strong test, because the expected result is known without a table: small element, steep table, both sides part of the channel network.
* It works because the bed falls by 1 m, so the lower level has almost no influence. **A flat channel with backwater cannot be described:** there the discharge falls with a higher lower level.

## Drowned outlet

The rows cannot describe an outlet that drowns (D1). A **controlled connection** can: the checked quantity is the level of the **target**, `opening_order: decreasing`, and each state has the table for one range of this level.

```yaml
  check:
    element: 9                # the target
    quantity: water_level
    interval_s: 3600
  full_travel_s: 1800
  opening_order: decreasing
  states:
    - opening: 1.0
      value: 102.50           # bed of the target
      table: free.txt
    - opening: 0.8            # one of several states
      value: 104.50           # crest: here the drowning begins
      table: drowned_104.50.txt
```

Buttermere, outlet that drowns according to Villemonte. Reference: a table with falling columns, permitted only in the prototype:

| Description | Highest discharge at the catchment outlet [m³/s] | Level of the source while drowned, root mean square difference [mm] |
|:--|--:|--:|
| Reference | 73.3 | – |
| **States every 0.4 m, checked every hour** | 73.6 | 13 |
| States every 0.1 m, checked every hour | 73.5 | 13 |
| States every 0.1 m, checked daily | 74.8 | 45 |
| Without drowning | 77.0 | 99 |

* **Check often, not fine:** the interval matters, the number of states hardly does.
* **Several states, not only open and closed.** Closing in one step gave a wrong flood peak (53 to 63 instead of 73 m³/s, see [Closing point](#closing-point), last two rows).
* `opening` is only the axis between the tables here, not the position of a real gate.

## Reader for YAML: `mod_yaml`

**Decision: our own reader.** A prototype has 204 lines without comments. It replaces the 85 lines of `mod_yaml_tools`, which would be needed with every library, and the 741 lines of `fortran-yaml`. So it costs about 120 lines more of our own, and
saves the archive, the CMake part, a second licence and the build on Windows.

* **Interface as in `fortran-yaml`:** `parse(path, unit, error)`, `get`, `get_string`, `get_real`, `get_integer`. One type `type_node` with allocatable children instead of a tree of pointers, so there is nothing to free. Only `mod_zq_input` uses it, so
  only this module changes if a library replaces it.
* **Better than the library for this purpose:** finds repeated fields while reading, with the lines of both. Numbers are strict (`96,5` and `3x8` are refused). Several errors in one run.
* **Tested** with gfortran and ifx, same output: all 42 valid files give the same tree as PyYAML, and the 7 files with a wrong syntax or repeated fields are reported.
* **Known gap of the prototype:** `a: b: c` is accepted, although it is not valid YAML. To be corrected in [step 1.3](../work_plan02_zq/1.03_mod_yaml.md).
* Two connections with the same `name` are not a repeated field. `mod_zq_input` checks this.
* Reads only what [Permitted YAML](zq_file_formats.md#permitted-yaml) lists. If quotes or `[ ]` are wanted one day, take a library instead of extending the reader.

**Libraries, if one is needed later.** All were built and tested with the same files, gfortran 16.2 and ifx 2025.2 on Linux:

| | [fortran-yaml](https://github.com/BoldingBruggeman/fortran-yaml) | [Fyaml](https://github.com/noaa-oar-arl/Fyaml) | [yaFyaml](https://github.com/Goddard-Fortran-Ecosystem/yaFyaml) | [yaml-fortran](https://github.com/mmasciol/yaml-fortran) |
|:--|:--|:--|:--|:--|
| Result | **First choice** | Not suitable | Possible | Not suitable |
| Reason | Small, both compilers, errors with line and reason | Mixes up a list of connections and accepts wrong syntax, without an error | Reads quotes and `[ ]`, but 12000 lines plus `gFTL`, which is known to fail with ifx 2026.1. Endless loop if a quote is not closed | ifx fails when linking |
| Limits | No quotes, no `[ ]`; `96,5` is read as 96 | | | Needs `yaml-cpp` (C++) |
| Licence | LGPL-2.1 | GPL-3.0 | Apache-2.0 | MIT |

None of them reports repeated fields (not tested for `yaml-fortran`).

## Tables of the sample

| File | Old rows | New rows × columns | Largest error of the free flow |
|:--|--:|--:|--:|
| `crummock_from_96.00.txt`, `…98.10.txt`, `…98.50.txt` | 4001 | 2 × 38 | 0.5 % |
| `crummock_from_98.56.txt` | 4001 | 2 × 36 | 0.5 % |
| `loweswater_open.txt` | 7501 | 2 × 3 | 0 |
| `buttermere_open.txt` | 1801 | 2 × 3 | 0.005 m³/s |
| `loweswater_closed.txt`, `buttermere_closed.txt` | – (new) | 2 × 2 | – |

* **All rows are equal**, because the old file has no influence of the other side. First row title: the higher one of the two beds, here always the source link. Second: crest or lowest outlet, from which the other side would begin to matter.
* **The first three columns of Crummock are identical.** Each has its file, but the sample uses only the first. Three states with the same table have no different opening.
* **What the opening of Crummock means:** the old columns are the sum of a low outlet, 0.0973·√(Z − 96.92), and a fish pass and weir that do not change. In the fourth column, the low outlet has exactly
  one third of its discharge. So the opening is 1/3 there.
* **Crummock never closes completely**, as in the old file. Its target link stays 3.3 m below the low outlet, so it cannot drown in this model.
* **`mode: symmetric`** corresponds to the present code. The flow never reverses here: `one_way` gives identical results.
* **Values that are not from the old file:** the travel time (1800 s) and the closed state with its closing point, see below.
* **Old and new levels:** the old tables began at 96, 50 and 92 m. The new ones begin where the outflow begins, with a column of zeros.

### Closing point

Loweswater and Buttermere close when the source link is **at or below the crest** (120.90 and 104.50 m) at the daily check. Other points were tested in the prototype, with one row per table, without a shorter step during the movement and with one threshold for both ways. Values without the first two years,
1−NSE against the old tables; "closed" = share of the time with the outlet closed although the lake is above the crest:

| Closed if | Check | Highest discharge at the outlet [m³/s] | 1−NSE | Movements Loweswater / Buttermere | Closed Loweswater / Buttermere |
|:--|:--|--:|--:|--:|--:|
| Never | – | 76.9 | 2·10⁻⁵ | 0 / 0 | 0 / 0 % |
| **Source ≤ crest (sample)** | daily | 76.9 | 2·10⁻⁵ | 160 / 0 | 4 / 0 % |
| Source ≤ crest | 1 h | 76.9 | 2·10⁻⁵ | 4088 / 0 | 0.1 / 0 % |
| Source ≤ crest + 0.02 m | daily | 77.1 | 0.002 | 1671 / 318 | 53 / 7 % |
| Source ≤ crest + 0.05 m | daily | 77.1 | 0.011 | 1261 / 1220 | 68 / 30 % |
| Source ≤ crest + 0.10 m | daily | 75.9 | 0.040 | 879 / 1506 | 78 / 44 % |
| Target > crest | daily | **53.1** | **0.10** | 0 / 12 | 0 / 0.3 % |
| Target > crest | 1 h | 62.7 | 0.03 | 0 / 234 | 0 / 0.1 % |

* **At the crest, closing changes nothing**, because nothing flows there anyway. It works while the lakes fill up at the start: Buttermere opens after 0.5 days, Loweswater after 8.5 days. Later Buttermere
  never closes. Loweswater does, because its level stays within a few millimetres of the crest.
* **Above the crest, the lake holds water back**, but the outlet opens and closes all the time, because its own discharge moves the level across the threshold. The default `value_return` is too close for this, see [Return value](#return-value).
* **A high target level is a real flood control**, not a conversion of the old file: Buttermere stops during floods and rises 1.8 m higher (108.17 instead of 106.37 m, daily check). It needs
  `opening_order: decreasing`.

## Structure of the code

`ZQmod` is replaced completely. One module per file, names as in `CODING.md`. CMake finds new folders by itself.

```
src/util/mod_table2d.f90                      TYPE table2d: table with two axes
src/util/mod_field_rules.f90                  TYPE field_rules: required and optional fields
src/util/mod_yaml.f90                         TYPE type_node: reads a part of YAML, strict numbers
src/overland_channel/zq/mod_zq_gate.f90       TYPE zq_gate: states, check, opening; layers of table2d
src/overland_channel/zq/mod_zq_connection.f90 TYPE zq_connection: elements, mode, one or two zq_gate
src/overland_channel/zq/mod_zq_input.f90      reads the YAML file, all checks of the input
src/overland_channel/zq/mod_zq_network.f90    all connections of the model; the only module that others use
test/table2d/, test/field_rules/, test/yaml/, test/zq_connections/   unit tests
```

Each module uses only those above it. The three modules in `src/util/` know nothing about ZQ, and only `mod_zq_input` uses `mod_yaml`. The types are derived types with type-bound procedures and `PRIVATE`
components:

| Type | Type-bound procedures | Changes the state |
|:--|:--|:--|
| `table2d` | `read`, `check`, `evaluate` | Only `read` |
| `field_rules` | `add_required`, `add_optional`, `add_one_of`, `add_rules`, `compare`, `matches` | The four `add_…` |
| `zq_gate` | `choose_goal(value, time)`, `move(dt)`, `step_limit()`, `evaluate(level_from, level_to, …)` | `choose_goal`, `move` |
| `zq_connection` | `evaluate(level_source, level_target, …)`: mode, sign, transition at equal levels | No |

```fortran
TYPE, PUBLIC :: table2d
   PRIVATE
   CHARACTER(LEN=:), ALLOCATABLE :: filename    !! For messages.
   REAL(KIND=R8P), ALLOCATABLE   :: row(:)      !! Row titles, strictly increasing.
   REAL(KIND=R8P), ALLOCATABLE   :: column(:)   !! Column headers, strictly increasing.
   REAL(KIND=R8P), ALLOCATABLE   :: cell(:, :)  !! Values, `cell(column, row)`.
CONTAINS
   PROCEDURE, PUBLIC :: read     => table_read     !! Reads the file; returns errors, does not stop.
   PROCEDURE, PUBLIC :: check    => table_check    !! Lists all violations of the order.
   PROCEDURE, PUBLIC :: evaluate => table_evaluate !! Value and both slopes. PURE.
END TYPE table2d
```

**Interpolation in three dimensions:** `zq_gate%evaluate` finds the two states whose openings enclose the mean opening of the step, evaluates both tables at the same two levels, and weights the two discharges **and slopes** linearly.
`table2d` stays two-dimensional: the tables of the states may have different axes, so a real table with three axes would not work.

**Interface of `mod_zq_network`**, with the places that use it:

| Procedure | Called from | Replaces |
|:--|:--|:--|
| `zq_open(filename)` | `FRINIT` | `ReadZQTable` |
| `zq_choose_goals()`, `zq_step_limit()` | `TMSTEP`, before `time_start_step` | `zcol` in `get_ZQTable_value` |
| `zq_move_gates()` | `OCQDQ`, once per attempt of a step | – |
| `zq_find(element, face)`, `zq_discharge(…)` | `OCQDQ`, for each face | `NTYPE = 12`, `get_ZQTable_value` |
| `zq_state(store)` | `oc_state` | `sluice_state` |

**What is removed**

| Place | Content |
|:--|:--|
| `ZQmod.f90` | Complete file |
| `AL_D.f90` | `NoZQTables`, `ZQTableRef`, `ZQTableLink`, `ZQTableFace`, `ZQweirSill`, unit `zqd` |
| `OCmod2.f90`, `OCQLNK` | Branch for type 12 with the fixed slope |
| `OCQDQMOD.F90:264-271` | Search for the table |
| `FRmod.f90:2011` | Opening unit 51. Only the name is kept. Also, the name is not joined with the folder of the rundata file, unlike all others: correct this |
| Output | `output_readZQTable.txt` |

* `iszq` stays, with the meaning "there are connections" (also in the header of the hotstart file).
* **Hotstart:** `sluice/table_column` is replaced by opening and goal. Old hotstart files do not contain these items: warning 1081 and first choice from the levels in the file, as for every missing item.
* **Old table files** are not read any more. If entry 51 names one, stop with a fatal error that names the section of the manual. Only the five examples have such files. [`convert_old_zq.py`](scripts/convert_old_zq.py) converts them once, there is no tool for users.
* **Examples:** five models have old tables. `reservoir-ZQmodule-example`, `change-zq-derivative` and `change-zq-interpolation` are converted. `change-zq-above-table` expects a stop that no longer happens, and the table of
  `timestep-hotstart-sluice` falls along a row: both are written new.
* **Manuals:** `manual_user` (14-further-files), `manual_setup` (08-reservoirs), `manual_theory` (11-reservoir). They must also say that links at the source link are there on purpose.

## Reading the tables: `mod_table2d`

Knows nothing about water levels, so it can be tested alone.

* **Order of the cells**, one setting for each direction: `ORDER_FREE`, `ORDER_RISING` (equal neighbours permitted), `ORDER_STRICT`. For ZQ tables: `ORDER_RISING` in both. Row titles and column headers are always strictly increasing.
* **Collecting errors:** `check` only counts and reports. The caller reads and checks *all* tables and stops afterwards. One message per table (`ERRLVL_error`) with one line per violation
  (selector 0 of `RAISE_ERROR` writes such lines), then one fatal error. Output of the prototype:

```
t2_0.txt: down the column row 3 column 2: 8.33300 -> 0.00000
t2_0.txt: down the column row 4 column 3: 16.6650 -> 0.00000
```

* A file that cannot be read (wrong number of values, tab) also counts as a violation, so that the other tables are still checked.
* **Do not read rows with `READ (u, *)`.** With too few values, Fortran silently continues in the next line. Read the line, count the values, then convert. The lines are longer than
  `LENGTH_LINE` (256), so read them in parts.
* **Continuation above the table:** beyond one border, continue the last two entries. Beyond both, add the two increases to the last value. The bilinear formula itself is worse there (−9 instead of 12 m³/s in a test table).
* **The discharge can still fall outside**, although all cells increase. Condition for a border cell with the corners a, b (upper row) and c, d (lower row): d − c < b − a. Warning at the start.
* **Below the first column:** return 0, do not continue the line, otherwise the discharge becomes negative.
* Search by bisection. The slope in one direction depends on the position in the other, also outside of the table. It jumps at the border of a cell.

## Completeness: `mod_field_rules`

Compares a list of names with rules. It knows neither YAML nor ZQ, so other input files can use it, too.

```fortran
TYPE, PUBLIC :: field_rules
   PRIVATE
   CHARACTER(LEN=LENGTH_FIELD), ALLOCATABLE :: name(:)      !! All permitted fields.
   INTEGER, ALLOCATABLE                     :: need(:)      !! Optional, required, or number of a group.
   INTEGER                                  :: n_groups = 0 !! Groups of which exactly one field is needed.
CONTAINS
   PROCEDURE, PUBLIC :: add_required => rules_add_required !! Fields that must be there.
   PROCEDURE, PUBLIC :: add_optional => rules_add_optional !! Fields that may be there.
   PROCEDURE, PUBLIC :: add_one_of   => rules_add_one_of   !! Exactly one of these fields must be there.
   PROCEDURE, PUBLIC :: add_rules    => rules_add_rules    !! All rules of another set.
   PROCEDURE, PUBLIC :: compare      => rules_compare      !! Returns a field_report.
   PROCEDURE, PUBLIC :: matches      => rules_matches      !! True if there is no difference.
END TYPE field_rules

TYPE, PUBLIC :: field_report
   CHARACTER(LEN=LENGTH_FIELD), ALLOCATABLE :: missing(:)   !! Required, but not found.
   CHARACTER(LEN=LENGTH_FIELD), ALLOCATABLE :: unknown(:)   !! Found, but not permitted.
   CHARACTER(LEN=LENGTH_GROUP), ALLOCATABLE :: one_of(:)    !! Groups with none or several fields.
CONTAINS
   PROCEDURE, PUBLIC :: n_differences => report_n_differences
END TYPE field_report
```

* **It only reports.** The caller writes the messages, because only the caller knows the place.
* **Only names, no values.** Ranges and orders stay in `mod_zq_input`.
* **`mod_zq_input` has six sets**, those of the table in [`zq_file_formats.md`](zq_file_formats.md#required-and-optional-fields). It reads `mode` and `type` first, and then puts the rules together with `add_rules`:

```fortran
rules = rules_common
IF (mode == MODE_ASYMMETRIC) THEN
   CALL rules%add_rules(rules_both_ways)   ! forward, reverse; each is compared with rules_gate
ELSE
   CALL rules%add_rules(rules_gate)        ! that of controlled or of uncontrolled
END IF
report = rules%compare(field_names(entry))
```

* If a block is not complete, its values are not read. All other blocks are still checked, so one run shows all errors.

### Later: implicit version check

One set of rules per version of the format. The version of a file is the newest one that `matches`. If none does, the one with the smallest `n_differences` gives the messages, e.g. "looks like version 2, but `target` is missing".
A test with three invented versions works. No change to the module is needed, only an array of sets and a loop. Conditions:

* **Choose one version for the complete file**, with the sum of the differences over all blocks. Otherwise, two connections in one file could get different versions.
* **Only names are visible.** If a field gets another unit or meaning, it needs a new name. Units in the names (`full_travel_s`) help with this.
* **A new optional field cannot be seen in files that do not use it.** They match both versions. This is harmless as long as leaving it out means the old behaviour.
* If these conditions cannot be kept, an explicit field `format_version` is the only safe way.

## Paths

**`stdlib` does not convert separators.** `join_path` inserts the separator of the system between two parts and leaves the parts as they are. `dir_name` and `base_name` split only at that separator
(`stdlib_system_path.f90`, 0.8.1). `getdirqq.f90:310` already converts `/` to `\` on Windows for this reason.

* **`/` works everywhere:** Windows accepts it when opening a file. A `\` does not work on Linux (tested: file not found).
* So convert `\` to `/` in the file names from the YAML file and join them with `/`. No distinction between systems is needed.
* The names in the present rundata file are not converted. This is the same problem, but not part of this change.
* Line ends from Windows (CR) must be removed when reading both kinds of files.

## Checks of the connection file

Collected like those of the tables, with one fatal error at the end:

1. **Syntax and repeated fields** (`parse`). After an error, the following checks are not possible.
2. **Fields** of each block (`field_rules`), depending on `mode` and `type`. Names of the connections: unique, not too long.
3. Element numbers exist, source ≠ target.
4. **Position:** see [Position in the solver](#position-in-the-solver).
5. **Two connections with `replace_existing: true` on the same face** are an error.
6. Numbers (strict), `states`: at least two, order of `opening` (as `opening_order`) and `value`, `full_travel_s` at least 60.
7. [Start of the tables](#start-of-a-table) against the beds of the elements, depending on `mode`. First column 0.
8. Time of the check.
9. Not in the first version: `one_way`, `replace_existing: false`, grid cells → "not supported yet".

New error codes: from 1083 (up to 1100 are counted in the summary).

## Time of the check

`mod_time_control` divides the run into blocks that end at multiples of `TMAX` from the start, with steps of `TMAX`/2ⁿ. So **every multiple of `TMAX` is the end of a step**, also after repeated steps. This makes both kinds of check exact:

* **Daily:** the first check time **and 24 h** must be multiples of `TMAX`. The first condition alone is not sufficient: with `TMAX` = 0.9 h and a start at midnight, a check at 09:00 is hit on the first day, but not on the second.
* **Interval of at least `TMAX`:** a multiple of it. No extra cost.
* **Interval below `TMAX`:** require that `TMAX`/interval is a whole number, then set `TMAX` to the interval. All old block ends remain, and with them the output times.
* **Several short intervals:** `TMAX` becomes their largest common divisor (900 s and 600 s → 300 s). Check the other times afterwards.
* **Where:** in `FRINIT`, after `INFR` has set `TMAX`, before the hotstart file is read. `TMAX` is `PROTECTED`, so `mod_time_control` needs a new routine, e.g. `time_limit_longest_step`.
* **Warning:** `RAISE_ERROR` writes warnings only to the PRI file. The command line needs its own `WRITE (OUTPUT_UNIT, …)`.
* **Hotstart:** `clock_state` already starts a new block if `TMAX` has changed.

**Cost of a short interval** in `reservoir-ZQmodule-example` (`TMAX` = 1 h, 172667 steps, estimated from the lengths of the steps):

| Interval [s] | 3600 | 1800 | 900 | 600 | 300 | 60 |
|:--|--:|--:|--:|--:|--:|--:|
| Steps, compared with now | 1.0 | 1.3 | 1.9 | 2.7 | 5.0 | 24 |

## Gate control

**State per gate** (two per `asymmetric` connection): present opening and goal. Both belong in `oc_state`, for the hotstart file *and* for repeated steps. This replaces `zcol`.

1. **Before the length of the step is chosen** (`TMSTEP`, before `time_start_step`): if the step starts at a check time, choose the state and set the goal.
2. **Limit of the step:** `time_start_step` gets the shortest `full_travel_s` of all moving gates as a further limit, like the one for melting snow.
3. **Once per attempt of the step, before the lookup:** move the opening by at most Δt/`full_travel_s`. This is a change of the opening by 1 in `full_travel_s`, whatever the openings of the states are.
4. **Lookup with the mean opening of the step** as the third dimension, so that the discharge does not jump from one table to the next, and a movement that ends within the step counts correctly.

The lookup itself then changes nothing, which also solves [question 8](../questions_01/08_overland_channel_solution.md) of the first series.

* **The steps are `TMAX`/2ⁿ**, so with `TMAX` = 1 h, a movement from 0 to 1 in 60 s has steps of 56 s and one in 1800 s has steps of 900 s: two steps per movement. A smaller movement can end within one step.
* **Cost:** the step does not return to its old length at once. In the prototype:

| Travel, check (`value_return` = `value`) | Movements in 7.75 years | Steps |
|:--|--:|--:|
| 1800 s, daily | 229 | 173564 |
| 60 s, daily | 239 | +0.3 % |
| 60 s, every hour | 5967 | +19 % |
| 600 s, every hour, a gate that reacts to its own effect | 55080 | **×2.6** |

* **The last case is the danger:** the gate opens, the level falls below the threshold, the gate closes. The shorter step makes this expensive, but does not prevent it. A `value_return` does not prevent it either, see [Return value](#return-value).
* **At the start of the run:** choose the state from the initial values, without travel time. Now: always the first column.
* **Why the openings must be strictly ordered:** the opening alone then tells between which two tables to interpolate, also if the goal changes during a movement.
* **Interpolation between tables** is exact only if the discharge is proportional to the opening. For the low outlet of Crummock it is. Otherwise, more states are needed.
* **Check of a discharge:** "discharge of an element" is not unique, because it has four faces. So it is the sum of all outflows in the last completed step, including connections. This value is not in the hotstart file and
  must be added, otherwise a restart differs.

### Return value

A state is reached above its `value`, and left only at or below its `value_return`. "Was above" refers to the last **check**, because between two checks nothing is decided. The present state follows from the goal, which is stored anyway, so the hotstart file
needs nothing more. This replaces the earlier field `deadband`: the user sees both levels in the file, and each state can have its own distance. Tested: without the field and with `value` − 0.001 identical; 0.05 m lower identical to a `deadband` of 0.05.

Water level, movements in 7.75 years, measured **without** the [correction of the levels in lakes](#applied-discharge-and-ocfix):

| `value` − `value_return` [m] | Loweswater, daily check | Loweswater, check every hour | Steps, check every hour | Gate that reacts to its own effect, every hour |
|:--|--:|--:|--:|--:|
| 0.0 | 185 | 5695 | 188495 | 53647 |
| **0.001 (default)** | 21 | 157 | 173236 | 53642 |
| 0.002 | 13 | 13 | 172540 | 53617 |
| 0.005 | 13 | 13 | 172724 | 53599 |
| 0.01 | 13 | 13 | 172651 | 53543 |
| 0.05 | 5 | 5 | 172544 | 53176 |
| 0.2 | 5 | 5 | 172578 | 51173 |

* **0.001 m is enough at the threshold.** It removes 89 % of the movements of Loweswater with the daily check and 97 % with the hourly one, and the additional steps with them. The discharge at the catchment outlet does not
  change (1−NSE up to 5·10⁻⁵).
* **Most of these movements came from the levels in the lakes**, which jumped by some millimetres in each step. With the secant, Loweswater moves 17 times with the hourly check and 15 times with the daily one, with `value_return` = `value`. The default stays
  as a protection against rounding.
* **It does not help a gate that reacts to its own effect.** There, one movement changes the level by much more than 0.2 m until the next check. This is a question of the thresholds and the interval in the input file. The program
  warns after 10 reversals in a row, each at most 2 checks after the last ([work plan, 3.5](../work_plan02_zq/3.05_warning_output.md)).
* **Discharge, default 10⁻⁶ m³/s:** this only removes rounding noise. In the sample, the discharges through the three tables go up and down between steps by about 0.001 to 0.006 m³/s (median), and
  practically never by less than 10⁻⁶. So a check of a discharge usually needs an explicit `value_return`. Not tested, because the prototype checks only water levels.

## Position in the solver

| Source and target | `replace_existing` | Work |
|:--|:--|:--|
| Two links with a common face | `true`, `false` | Small, as the present flow type 12, but with both slopes |
| Link and grid cell, or two grid cells, with a common face | `true`, `false` | Small, same principle in the other two branches of `OCQDQ` |
| Links at a junction of three or four | `false` | As without a common face. `true` is not possible: `OCQMLN` solves the junction as a whole → fatal error |
| No common face, same or neighbouring grid row | `false` | Medium, see [document 2](02_direct_connections.md#table-connection-between-two-elements). No sediment or contaminants → fatal error if they are active |
| Further apart | `false` | Not in the first version → fatal error |

**After the solution:** `OCFIX` already limits the outflow to the available water and keeps the volume, so no limiter is needed. But with `one_way`, the linearised discharge can become negative within a step, and `OCFIX` does not stop this. In the two basins, 3 % of
the volume flows backwards with steps of 1 h. A negative discharge must be set to 0 before `OCFIX`, with both levels corrected by the same **volume**. For
this, use the real width of a link at its level, as `OCABC` does, not `cellarea`: a link that gets narrower towards its bed otherwise loses up to 0.8 % of the volume at steps of 1 h. This is only needed for `one_way`, which comes [later](../work_plan02_zq/3.03_other_faces.md).

**Differences from now**, for the change notes: the discharge is interpolated, the slope is that of the table, and the levels in lakes no longer jump by some millimetres in each step. Together 1−NSE 0.007 in the sample model. The flow does not reverse there, so the mode has no effect.

## Steps and size

Lines are estimates, except where the prototype is mentioned.

| Step | Content | Lines | Risk |
|--:|:--|:--|:--|
| 1 | `mod_table2d` with unit tests | 350 (prototype without documentation: 165) | Low |
| 0 | Old `ZQmod`: interpolation, slope of the table; then secant for small level differences | 60 | Medium: changes results of reservoir models |
| 2a | `mod_field_rules` with unit tests | 250 (prototype: 99) | Low |
| 2b | `mod_yaml` with unit tests | 350 (prototype: 204) | Low |
| 3 | `mod_zq_*`: fields, modes, checks, gate control, state | 600 (prototype: 361) | Medium |
| 4 | Lookup at a common face, transition over 0.005 m, limit after the solution | 120 | Medium |
| 5 | Check times and limit of the step in `mod_time_control` | 70 | Low |
| 6 | Output: discharge and opening of each connection | 80 | Low |
| 7 | Removal of `ZQmod`, examples, manuals, conversion of the five old files | – | Medium: new `output_should/`, permitted after a check of the behaviour |
| 8 | Connections without a common face | 150 (prototype: 100) | High: balance, output, sediment |

* **Steps 1 to 7 give a complete feature.** Step 8 separately, and only if outflow below the bank level is needed.
* **Entry 51 of the rundata file** stays and names the YAML file. The old format is no longer read, see [Structure of the code](#structure-of-the-code).

## Prototype

`~/.cache/shetran_questions_zq/proto5`, **without** the correction of the levels in lakes. `proto6` in the same folder has the patches for this correction, `mod_yaml`, and the scripts of the comparisons. `proto5` reads the YAML file with `fortran-yaml` (packaged like `stdlib`), has `mod_field_rules`, `mod_yaml_tools` and `mod_table2d` as planned here, all three modes, the gate control and the limit of the step.
`reservoir-ZQmodule-example`, 7.75 years. Highest discharge and 1−NSE without the first two years, compared with the old tables (interpolated, slope of the table):

| Variant | Total discharge [mm] | Highest discharge at the outlet [m³/s] | 1−NSE |
|:--|--:|--:|--:|
| Old tables | 14405.2 | 76.8 | – |
| **Sample** | 14405.3 | 77.0 | 2·10⁻⁵ |
| Sample, `one_way` | identical to the sample | | |
| Sample, ifx instead of gfortran | 14405.3 | 76.9 | 1·10⁻⁵ against gfortran |

| Test | Result |
|:--|:--|
| Old input file, prototype code | Identical to `output_should` |
| Buttermere defined the other way round (source 9, target 10), `symmetric` | Identical to the sample |
| The same, `asymmetric`: `forward` closed, controlled `reverse` as the sample | Same results (1−NSE 2·10⁻⁵) |
| The same, `one_way` | No outflow. The lake rises until the old table ends |
| `asymmetric` with twice the same table | Identical to `symmetric` |
| Movement of Crummock from 1 to 0.333 with 1800 s | 1200 s, in two steps, mean openings 0.75 and 0.361 |
| Openings 0, 1, 3 | Runs |
| `mod_table2d` alone, three tables, inside and outside | Slopes agree with the values. Falls only outside, and only with the condition named [above](#reading-the-tables-mod_table2d) |
| 19 faulty files: repeated fields at three depths, missing and unknown fields, fields of another `mode` or `type`, both or no check time, wrong and empty numbers, wrong order, quotes, tab, no list | All found, same messages with both compilers |
| Several errors in one file | All in one run |
| Line ends of Windows (YAML file), lists without extra indentation | Identical to the sample |
| Sample with `fortran-yaml` instead of Fyaml (`proto4`) | Identical |
| `value_return`: field left out, and `value` − 0.001 | Identical. Above `value` it is an error |
| `field_rules` alone, with three invented versions | Finds the right version, same with both compilers |

**With `proto6`** (secant): converted old file against the old tables, 1−NSE of the three connections 0.6, 2.1 and 0.8·10⁻⁵; gfortran against ifx 0.6 to 1.4·10⁻⁵.

**Not tested:** intervals below `TMAX`, check of a discharge, `replace_existing: false`, a flow that reverses *during* a run, the fatal errors for the start of a table (the prototype has no such check), restart, Windows.
