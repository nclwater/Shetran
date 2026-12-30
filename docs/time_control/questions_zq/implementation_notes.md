# Implementation notes for ZQ connections

Collects what is needed to implement the formats in [`zq_file_formats.md`](zq_file_formats.md). **Nothing is implemented in `src/` yet.** A prototype outside of the repository
runs the complete chain from the YAML file to the discharge, see [Prototype](#prototype).

## Assessment

**Feasible.** The largest part of the work is reading and checking the input, not the solver.

| # | Point | Consequence |
|--:|:--|:--|
| 1 | **The library for YAML reads only a part of YAML** and keeps silent about repeated fields | List layout without quotes and `[ ]`. Two small modules of our own for [repeated fields](#repeated-fields-mod_yaml_tools) and [completeness](#completeness-mod_field_rules) |
| 2 | **The discharge jumps at equal levels**, from +Q to −Q with `symmetric`, from Q to 0 with the other modes | False flood peaks if a large outlet drowns. [Transition over 0.005 m](#transition-at-equal-levels) |
| 3 | **"Increasing down the column" has no use for weirs.** A higher level on the other side can only reduce the flow | All rows of the sample are equal. Drowning is described only by closing, so in one movement instead of gradually |
| 4 | **Short travel times and short intervals cost steps** for the whole model | See [Gate control](#gate-control) and [Time of the check](#time-of-the-check) |

## Decisions

| # | Decision |
|:--|:--|
| D1 | The rows are the level on the other side, cells increasing in both directions. Where an outlet has to stop, the table ends and the control closes it |
| D2 | The opening may decrease from state to state. Direction explicit: `opening_order` |
| D3 | An interval may be a multiple of `TMAX` |
| D4 | YAML is read with `fortran-yaml`, packaged like `stdlib`, `zlib-ng` and HDF5, see [Library for YAML](#library-for-yaml) |
| D5 | Three modes: `symmetric`, `asymmetric`, `one_way`, also for controlled connections |
| D6 | At least 2 × 2 values, linear continuation above the table, fatal error below it (except for a first column of zeros), spaces only |
| D7 | Travel time at least 60 s, for a change of the opening from 0 to 1. The step is shorter than it during a movement |
| D8 | The discharge is interpolated in three dimensions: both levels and the present opening |
| D9 | `ZQmod` is replaced completely, see [Structure of the code](#structure-of-the-code) |
| D10 | Other links at the source link are there on purpose. Documented, not checked |
| D11 | At equal levels, the discharge goes linearly to 0 over the last 0.005 m of level difference, see [Transition at equal levels](#transition-at-equal-levels) |
| D12 | Repeated fields are found by a function of its own, required and optional fields by a module of its own with a derived type |
| D13 | Optional field `deadband`, 0.0 = none. Default 0.001 m for `water_level`, 10⁻⁶ m³/s (1 ml/s) for `discharge`, see [Gate control](#gate-control) |
| D14 | The discharge of an element is the sum of all its outflows in the last completed step, including connections |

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
* **Not below 0.002 m:** with 0.001 m, the step jumps across the transition, and the false peak is back.
* **The sample is identical with every width**, because its levels never come closer than 0.66 m while water flows.
* Tested with one model and `TMAX` = 1 h. The flow never reversed during these runs.
* `PARAMETER` in `mod_zq_connection`, not a field of the input file.

**No exception for tables with fine steps.** The idea was to leave out the transition where the steps of the table are already as small as δ. This does not work, because the two are different things:

* A step of the table is a difference between two levels on the *same* side. The jump is where the levels of the *two* sides are equal. This line runs diagonally through the table.
* The cells may only increase down a column. So no table can go to 0 there, however fine its steps are.
* The exception would bring the jump back exactly where a table is detailed: Crummock has a step of 0.002 m at its lowest outlet (96.920 → 96.922).
* It is also not needed. Where the table already gives 0, the transition changes nothing.

## Library for YAML

**Decision: [`fortran-yaml`](https://github.com/BoldingBruggeman/fortran-yaml).** All candidates were built and tested with the same files: the sample, the connections as a list, and files with one error each. gfortran 16.2,
ifx 2025.2, Linux. **Nothing was tested on Windows.**

| | [Fyaml](https://github.com/noaa-oar-arl/Fyaml) | **[fortran-yaml](https://github.com/BoldingBruggeman/fortran-yaml)** | [yaFyaml](https://github.com/Goddard-Fortran-Ecosystem/yaFyaml) | [yaml-fortran](https://github.com/mmasciol/yaml-fortran) |
|:--|:--|:--|:--|:--|
| List of connections | **Mixed up, no error** | Yes | Yes | Not tested |
| `[1, 2]` and quotes | Yes | **No**, error with line | Yes | Yes (`yaml-cpp`) |
| Wrong syntax | **Accepted** | Error with file, line and reason | Error, but **with the line of the library**, not of the file. **Endless loop** if a quote is not closed | Not tested |
| Repeated field | Last counts, no error | Last counts, no error | First counts, no error | Not tested |
| Real numbers | Single precision, `1800` refused | Double precision, `1800` accepted, **`96,5` read as 96** | Double precision | Double precision |
| Size | 3600 lines | **950 lines** (the two files that are needed) | 12000 lines, plus `gFTL` and `gFTL-shared` | 1300 lines, plus `yaml-cpp` (C++) |
| Build | Both compilers, needs a patch | Both compilers, 1 s, no patch | Both compilers, 21 s | gfortran only with a workaround, **ifx fails when linking** |
| Licence | GPL-3.0 | LGPL-2.1 | Apache-2.0 | MIT |
| State | No releases | No releases, last change January 2026 | Releases, last change December 2026, **ifx 2026.1 known to be bad for `gFTL`** | 11 commits, no releases |

**Integration**

* **Archive:** `external/tarballs/fortran-yaml-3657311.tar.gz` (29 kB, commit `3657311`, there are no releases). In `CMakeLists.txt`: `FetchContent_Declare` with the archive and the target `yaml` in
  `target_link_libraries`. No patch.
* **Licence:** `COPYING` contains LGPL-2.1, but the headers of the files name the GPL. Both can be combined with the GPL-3.0 of SHETRAN. Keep `COPYING` in the archive.
* **Opening the file:** open it in SHETRAN with `NEWUNIT` and pass the unit. `parse` then uses it as it is. Otherwise it needs a fixed unit number.
* **Reading numbers:** `get_real` and `get_integer` read with format `*`, which stops at a comma without an error. So get the text with `get_string` and convert it with the strict routines of `mod_yaml_tools`.
* **Messages:** the library names a place as `[2]/source`. `mod_zq_input` therefore writes its own messages with the name of the connection.

## Tables of the sample

| File | Old rows | New rows × columns | Largest error of the free flow |
|:--|--:|--:|--:|
| `crummock_from_96.00.txt`, `…98.10.txt`, `…98.50.txt` | 4001 | 2 × 38 | 0.5 % |
| `crummock_from_98.56.txt` | 4001 | 2 × 36 | 0.5 % |
| `loweswater_open.txt` | 7501 | 2 × 3 | 0 |
| `buttermere_open.txt` | 1801 | 2 × 3 | 0.005 m³/s |
| `loweswater_closed.txt`, `buttermere_closed.txt` | – (new) | 2 × 2 | – |

* **All rows are equal**, because the old file has no influence of the other side. First row title: bed of the target link. Second: crest or lowest outlet, from which the other side would begin to matter.
* **The first three columns of Crummock are identical.** Each has its file, but the sample uses only the first. Three states with the same table have no different opening.
* **What the opening of Crummock means:** the old columns are the sum of a low outlet, 0.0973·√(Z − 96.92), and a fish pass and weir that do not change. In the fourth column, the low outlet has exactly
  one third of its discharge. So the opening is 1/3 there.
* **Crummock never closes completely**, as in the old file. Its target link stays 3.3 m below the low outlet, so it cannot drown in this model.
* **`mode: symmetric`** corresponds to the present code. The flow never reverses here: `one_way` gives identical results.
* **Values that are not from the old file:** the travel time (1800 s) and the closed state with its closing point, see below.
* **Old and new levels:** the old tables began at 96, 50 and 92 m. The new ones begin where the outflow begins, with a column of zeros.

### Closing point

Loweswater and Buttermere close when the source link is **at or below the crest** (120.90 and 104.50 m) at the daily check. Other points were tested in the prototype, with one row per table, without a shorter step during the movement and without `deadband`. Values without the first two years,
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
* **Above the crest, the lake holds water back**, but the outlet opens and closes all the time, because its own discharge moves the level across the threshold. The default `deadband` is too small for this, see [Deadband](#deadband).
* **A high target level is a real flood control**, not a conversion of the old file: Buttermere stops during floods and rises 1.8 m higher (108.17 instead of 106.37 m, daily check). It needs
  `opening_order: decreasing`.

## Structure of the code

`ZQmod` is replaced completely. One module per file, names as in `CODING.md`. CMake finds new folders by itself.

```
src/util/mod_table2d.f90                      TYPE table2d: table with two axes
src/util/mod_field_rules.f90                  TYPE field_rules: required and optional fields
src/util/mod_yaml_tools.f90                   repeated fields, names of the fields, strict numbers
src/overland_channel/zq/mod_zq_gate.f90       TYPE zq_gate: states, check, opening; layers of table2d
src/overland_channel/zq/mod_zq_connection.f90 TYPE zq_connection: elements, mode, one or two zq_gate
src/overland_channel/zq/mod_zq_input.f90      reads the YAML file, all checks of the input
src/overland_channel/zq/mod_zq_network.f90    all connections of the model; the only module that others use
test/table2d/, test/field_rules/, test/yaml_tools/, test/zq_connections/   unit tests
```

Each module uses only those above it. The three modules in `src/util/` know nothing about ZQ, and only `mod_yaml_tools` and `mod_zq_input` use the library. The types are derived types with type-bound procedures and `PRIVATE`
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
* **Hotstart:** `sluice/table_column` is replaced by opening and goal. Old hotstart files of models with tables cannot be continued → clear fatal error.
* **Old table files** are not read any more. If entry 51 names one, stop with a fatal error that names the conversion script. `scripts/make_zq_tables.py` converts only the sample and has to be generalised.
* **Examples:** five models have old tables. `reservoir-ZQmodule-example` and `timestep-hotstart-sluice` have to be converted, and their `output_should/` changes (1−NSE 0.007). `change-zq-derivative` and
  `change-zq-interpolation` test properties of the old lookup, and `change-zq-above-table` expects a stop that no longer happens: replace them.
* **Manuals:** `manual_user` (14-further-files), `manual_setup` (08-reservoirs), `manual_theory` (11-reservoir). They must also say that links at the source link are there on purpose.

## Reading the tables: `mod_table2d`

Knows nothing about water levels, so it can be tested alone.

* **Order of the cells**, separately for each direction: free, increasing, strictly increasing. For ZQ tables: increasing in both. Row titles and column headers are always strictly increasing.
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

## Repeated fields: `mod_yaml_tools`

| Procedure | Result |
|:--|:--|
| `repeated_fields(unit)` | List of `repeated_field`: name, line, line of the first occurrence. Empty if there is none |
| `field_names(block)` | Names of all fields of a block, for `field_rules` |
| `text_to_real`, `text_to_integer` | Value and `is_valid`. Refuse `96,5` and `3x8` |

**`repeated_fields` has to read the text of the file.** The library overwrites the first value while it reads, so nothing is left to compare afterwards. The function reads the open file once and rewinds it for `parse`:

1. Remove the comment and a CR at the end of the line, skip empty lines.
2. `- ` begins a new entry of a list: forget all fields that are further to the right.
3. Take the name before `: ` or a colon at the end of the line, and forget all fields that are further to the right.
4. The same name at the same indentation is still there → repeated.

* About 40 lines. It needs no knowledge of the fields, and works for lists in lists.
* It runs **before** `parse`, so repeated fields are reported together with an error of the syntax.
* Two connections with the same `name` are not a repeated field. `mod_zq_input` checks this.
* A patch of the library would be shorter, but would have to be repeated for each new version of it.

## Paths

**`stdlib` does not convert separators.** `join_path` inserts the separator of the system between two parts and leaves the parts as they are. `dir_name` and `base_name` split only at that separator
(`stdlib_system_path.f90`, 0.8.1). `getdirqq.f90:310` already converts `/` to `\` on Windows for this reason.

* **`/` works everywhere:** Windows accepts it when opening a file. A `\` does not work on Linux (tested: file not found).
* So convert `\` to `/` in the file names from the YAML file and join them with `/`. No distinction between systems is needed.
* The names in the present rundata file are not converted. This is the same problem, but not part of this change.
* Line ends from Windows (CR) must be removed when reading both kinds of files.

## Checks of the connection file

Collected like those of the tables, with one fatal error at the end:

1. **Repeated fields** (`repeated_fields`), then the **syntax** (`parse`). After an error of the syntax, the following checks are not possible.
2. **Fields** of each block (`field_rules`), depending on `mode` and `type`. Names of the connections: unique, not too long.
3. Element numbers exist, source ≠ target.
4. **Position:** see [Position in the solver](#position-in-the-solver).
5. **Two connections with `replace_existing: true` on the same face** are an error.
6. Numbers (strict), `states`: at least two, order of `opening` (as `opening_order`) and `value`, `full_travel_s` at least 60.
7. First row title and first header against the bed of the elements, for `symmetric` in both directions.
8. Time of the check.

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

| Travel, check (without `deadband`) | Movements in 7.75 years | Steps |
|:--|--:|--:|
| 1800 s, daily | 229 | 173564 |
| 60 s, daily | 239 | +0.3 % |
| 60 s, every hour | 5967 | +19 % |
| 600 s, every hour, a gate that reacts to its own effect | 55080 | **×2.6** |

* **The last case is the danger:** the gate opens, the level falls below the threshold, the gate closes. The shorter step makes this expensive, but does not prevent it. The `deadband` does not prevent it either, see [Deadband](#deadband).
* **At the start of the run:** choose the state from the initial values, without travel time. Now: always the first column.
* **Why the openings must be strictly ordered:** the opening alone then tells between which two tables to interpolate, also if the goal changes during a movement.
* **Interpolation between tables** is exact only if the discharge is proportional to the opening. For the low outlet of Crummock it is. Otherwise, more states are needed.
* **Check of a discharge:** "discharge of an element" is not unique, because it has four faces. So it is the sum of all outflows in the last completed step, including connections. This value is not in the hotstart file and
  must be added, otherwise a restart differs.

### Deadband

A state is left downwards only when the quantity is at or below its `value` − `deadband`. Upwards, `value` counts alone. The present state follows from the goal, which is stored anyway, so the hotstart file needs nothing more.

Water level, movements in 7.75 years:

| `deadband` [m] | Loweswater, daily check | Loweswater, check every hour | Steps, check every hour | Gate that reacts to its own effect, every hour |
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
* **It does not help a gate that reacts to its own effect.** There, one movement changes the level by much more than 0.2 m until the next check. This is a question of the thresholds and the interval in the input file. A warning
  after many movements in a row would be useful.
* **Discharge, default 10⁻⁶ m³/s:** this only removes rounding noise. In the sample, the discharges through the three tables go up and down between steps by about 0.001 to 0.006 m³/s (median), and
  practically never by less than 10⁻⁶. So a check of a discharge usually needs an explicit `deadband`. Not tested, because the prototype checks only water levels.

## Position in the solver

| Source and target | `replace_existing` | Work |
|:--|:--|:--|
| Two links with a common face | `true`, `false` | Small, as the present flow type 12, but with both slopes |
| Link and grid cell, or two grid cells, with a common face | `true`, `false` | Small, same principle in the other two branches of `OCQDQ` |
| Links at a junction of three or four | `false` | As without a common face. `true` is not possible: `OCQMLN` solves the junction as a whole → fatal error |
| No common face, same or neighbouring grid row | `false` | Medium, see [document 2](02_direct_connections.md#table-connection-between-two-elements). No sediment or contaminants → fatal error if they are active |
| Further apart | `false` | Not in the first version → fatal error |

**After the solution**, the discharge must be limited to the water available above the bed of the element it comes from, and with `one_way` to at least 0. The slopes can otherwise lead to a negative flow or an empty source.

**Differences from now**, for the change notes: the discharge is interpolated, the slope is that of the table, and the flow reverses only if the mode permits it. The last point has the largest effect (1−NSE 0.007 in the sample model).

## Steps and size

Lines are estimates, except where the prototype is mentioned.

| Step | Content | Lines | Risk |
|--:|:--|:--|:--|
| 1 | `mod_table2d` with unit tests | 350 (prototype without documentation: 165) | Low |
| 2a | `fortran-yaml`: archive, CMake; build with ifx on Windows **first** | 10 | Low to medium: Windows |
| 2b | `mod_field_rules` with unit tests | 250 (prototype: 99) | Low |
| 2c | `mod_yaml_tools` with unit tests | 200 (prototype: 85) | Low |
| 3 | `mod_zq_*`: fields, modes, checks, gate control, state | 600 (prototype: 361) | Medium |
| 4 | Lookup at a common face, transition over 0.005 m, limit after the solution | 120 | Medium: changes results of reservoir models |
| 5 | Check times and limit of the step in `mod_time_control` | 70 | Low |
| 6 | Output: discharge and opening of each connection | 80 | Low |
| 7 | Removal of `ZQmod`, examples, manuals, conversion of old files | – | Medium: new `output_should/` needs approval |
| 8 | Connections without a common face | 150 (prototype: 100) | High: balance, output, sediment |

* **Steps 1 to 7 give a complete feature.** Step 8 separately, and only if outflow below the bank level is needed.
* **Entry 51 of the rundata file** stays and names the YAML file. The old format is no longer read, see [Structure of the code](#structure-of-the-code).

## Prototype

`~/.cache/shetran_questions_zq/proto5`. Reads the YAML file with `fortran-yaml` (packaged like `stdlib`), has `mod_field_rules`, `mod_yaml_tools` and `mod_table2d` as planned here, all three modes, the gate control and the limit of the step.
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
| `deadband`: field left out, and 0.001 | Identical. A negative value is an error |
| `field_rules` alone, with three invented versions | Finds the right version, same with both compilers |

**Not tested:** intervals below `TMAX`, check of a discharge, `replace_existing: false`, a flow that reverses *during* a run, the fatal errors below the table (the prototype uses the first row), restart, Windows.
