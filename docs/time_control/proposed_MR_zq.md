# ZQ connections: reservoirs, weirs and gates

Merge request text for `dev_zqrework`. The [plan](work_plan02_zq/README.md) has the steps, [`implementation_record_zq/`](implementation_record_zq/) the details and all measurements,
[`questions_zq/`](questions_zq/README.md) the reasons.

## Purpose

* The ZQ module takes part in the implicit solution with the right slopes, so its discharge is that of the table.
* New input format with tables for two water levels, flow in both directions, and gates with a travel time.

**Old ZQ files are no longer read (error 1083).** They have to be written new; the setup manual describes how. **All models with ZQ tables give other results. Models with lakes or ponded water change slightly.**

## Changes

* **Input.** Entry 51 of the rundata file names a connection file (YAML). It names one table file for each state of a gate. All errors of all files are listed before the run stops.
* **Tables.** Water level on the side the water comes from, against that on the other side. Bilinear interpolation. Above its end, a table is continued as a straight line (warning 1087); before, the run stopped (1074).
* **Gates.** The state depends on the water level or discharge of any element, checked once a day or in an interval. Separate thresholds for opening and closing. The opening moves with a given travel time.
* **Direction.** One table for both directions, or one for each. If the flow turns within a step, it is limited to the table for the new direction, and the step is solved a second time (`OCSIM`, `zq_limit_turned_flows`). So a closed flap lets no water back.
* **Lakes.** The slope for almost equal levels in `OCQGRD` and `OCQBNK` is now a secant. Before, levels in lakes jumped by some millimetres in each step. This affects all models.
* **Output.** `output_<name>_zq_connections.csv`: levels, opening and mean discharge. Movements of the gates in the PRI file. Warning 1086 for a gate that goes back and forth.
* **Hotstart.** The state of the gates is in the file, so restarts are exact. A file of a model with other connections is refused (1080).
* **Code.** `ZQmod` is replaced by five modules in `src/overland_channel/zq/`. Only `mod_zq_network` is used by others. General modules in `src/util`: `mod_table2d`, `mod_yaml`, `mod_field_rules`, `mod_strict_number`.
* **Tests.** 21 new tests (70 in total; one of them runs an example), 8 new examples `zq-*`, new cases in `check_hotstart.py`, `check_zq_connections.py`.
* **Manuals** (all four) and `CHANGELOG.md`.

## Changed results

| Models | Reason | Size |
|:--|:--|:--|
| `reservoir-ZQmodule-example` | Slope and interpolation; levels in lakes; control of the gates | Total discharge 14406.25 → 14405.77 mm. Highest discharge 80.8 → 76.9 m³/s |
| `change-zq-derivative`, `change-zq-interpolation`, `timestep-hotstart-sluice` | The same. The tables had errors that the old code did not find; the last two are written new | See [0.3](implementation_record_zq/0.03_zq_slope.md) and [4.2](implementation_record_zq/4.02_examples.md) |
| `change-zq-above-table` | Runs to the end instead of stopping with 1074 | – |
| `reservoir-step1-standard`, `reservoir-step2-lakes` | Levels in lakes | Single hours up to 1.4 and 3.8 m³/s on steep recessions, 1−NSE 5e-5 and 1e-4, mean unchanged |
| 18 other models without tables | Levels in lakes and ponds | At most 0.003 m³/s |
| 42 other models | – | Identical |

The applied discharge now agrees with the table within 0.03 to 0.32 % in the sample. Before the correction of the levels, it was 3 to 39 % above it.

## Accuracy and limits

| `reservoir-ZQmodule-example`, ifx against gfortran | Largest of the three outlets | Limit |
|:--|--:|--:|
| Discharge, hourly, 1−NSE | 4.1e-5 | 5e-5 |
| Mean discharge, relative | 6.4e-6 | 1e-4 |
| Level of the source, rms | 0.29 mm | 0.5 mm |
| Applied against table | 0.32 % | 1 % |

* The outlet of Loweswater is close to its limit. A harmless change can exceed it by scatter.
* `timestep-hotstart-sluice` is above the limit for applied against table (1.2 %), because of three steps at very small discharges.
* A table in the place of a normal channel gives the results of the channel: 1−NSE 8e-9, levels within 0.5 mm.
* A small link behind a flap needs short steps: with `TMAX` 0.1 h, the hourly discharge has 1−NSE 2e-4 against very short steps, with 0.5 h 2e-2. The limit of the turned flow does not change this.
* Sediment and contaminants pass through a connection without loss.
* Run time: unchanged. Sample 120.5 s before, 120.3 s now (median of 4 runs, gfortran). The number of steps rises by 0.6 % (172099 → 173080). Repeats of steps 1463 → 1601; this number scatters by ±35 with changes of nanometres in the tables.

## Not possible yet

`mode: one_way`, `replace_existing: false`, and grid cells as source or target (step 3.3 of the plan). These settings are refused with a message.

## Not tested

* **Windows**, neither build nor runs.
* Models with ZQ connections and nitrate.
* The final check was repeated with a second implementation of the format, but nobody else has reviewed the code. This is recommended.

## Other defects found, not corrected

* **Contaminants do not move from link to link if sediment is simulated, too** (`CMSIM`, flows `QLINK`). Present since the first commit, independent of this work, and large: in `Aire_at_Kildwick_Bridge-AllOptions-withdates`, the mean concentration at the outlet falls from 209 to 1.6 with a test correction.
* Smaller ones: see [final check](implementation_record_zq/4.99_final_check.md#defects-found-not-corrected).
