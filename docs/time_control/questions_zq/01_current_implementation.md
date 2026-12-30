# ZQ tables: current implementation

> *"How are the source and destination defined", "what are the rows and columns and cells in the tables, water level or discharge", "where does it hook-in
> in the solver"*

## Answer

* A table sets the flow through **one face between two channel links**. It replaces the channel equation there and nothing else.
* The input is the **water level** of the source link, the output is a **discharge**. The level of the destination has no influence on the amount.
* The table is read **once per step, with the level at the start of the step**. The solver then adds a correction for the change of the level during the step.
* **This correction uses a fixed slope, not that of the table**, so the applied discharge differs from the table. This is the main weakness.

## Source and destination

The file (entry 51 of the rundata file) has two numbers per table for the position:

| Input | Variable | Meaning |
|:------|:---------|:--------|
| `ZQ TABLE LINK NUMBER` | `ZQTableLink` | Element number of a channel link |
| `ZQ TABLE FACE NUMBER` | `ZQTableFace` | Face of this link: 1 = east, 2 = north, 3 = west, 4 = south |

* **The destination is not in the file.** It is the neighbour at this face, from the grid topology (`ICMREF(link, face+4)`).
* **The source is not in the file either.** `OCQLNK` compares the two water levels in each step, and the higher one is the source (`OCmod2.f90:1179-1182`).
* At exactly equal levels, the link with the higher element number is the source.
* So link and face only name the *place*. The same face can be given from either side (`OCQDQMOD.F90:266-267`). Tested: link 37 face 2 and link 39 face 4
  give identical discharge.
* **The flow can reverse.** If the downstream level is higher, the table is read with *that* level and the water flows back. This did not occur in any step of
  the four models examined.
* `ZQ TABLE REFERENCE NUMBER` is only printed. The tables are counted by their order in the file.

**The lake is not the source; the link at its outlet is.** In `reservoir-ZQmodule-example`:

| Table | Lake cell (ground) | → over the bank at | Source link (bed) | → table → | Destination link (bed) |
|:------|:-------------------|:------------------:|:------------------|:---------:|:-----------------------|
| 1 Crummock | 264 (95.00 m) | 97.00 m | 37 (96.00 m) | face 2 | 39 (92.20 m) |
| 2 Loweswater | 270 (110.00 m) | 120.90 m | 38 (119.40 m) | face 4 | 36 (119.04 m) |
| 3 Buttermere | 123 (91.73 m) | 104.50 m | 10 (103.00 m) | face 3 | 9 (102.50 m) |

The surface flow from the lake to the source link is still the normal weir over the bank (`OCQBNK`). The table acts one element further downstream. So below
the bank level, the table does not see the level of the lake. [Document 2](02_direct_connections.md) examines the alternatives.

## Rows, columns and cells

```
Z       ZQ>96.00  ZQ>98.10  ZQ>98.50  ZQ>98.56     <- header: thresholds, water levels [m]
98.535  0.265     0.265     0.265     0.182        <- one row: water level [m], then discharges [m³/s]
```

| Part | Quantity | Use |
|:-----|:---------|:----|
| First column `Z` | Water level of the source link [m above datum], not a depth | Selects the row |
| Header `ZQ>98.10` | Water level [m], the threshold of the column | Selects the column, once a day |
| Cell | Discharge [m³/s] | The result |

So the **water level is used twice**: in each step for the row, and once a day for the column. A column stands for an operating state, e.g. the position of
a gate.

**Choice of the row** (`ZQmod.f90:455-460`): the first row whose level is not below the water level. There is no interpolation, so the discharge is a
step function, and with a rising curve it is slightly too high (by at most one row).

| Water level | Result |
|:------------|:-------|
| Below the first row | Discharge of the first row |
| Between two rows | Discharge of the upper row |
| Above the last row | Fatal error 1074 |

## Choice of the column

* **Start:** the first discharge column, whatever the level is (`ZQmod.f90:248`).
* **Change:** in the step that reaches a multiple of 24 h, counted as simulation time + H (`ZQmod.f90:434-435`). H is the `ZQ TABLE OPERATION HOUR`.
* **New column:** the last one whose threshold is below the water level at that moment. It then holds for 24 h, even if the level leaves its range.
* **Level not above the lowest threshold:** the column stays, with warning 1074.

**H is not the hour of the day.** Tested with `timestep-hotstart-sluice`, which starts at midnight:

| H | Column changes at |
|--:|:------------------|
| 0 | 00:00 |
| 6 | **18:00** |
| 12 | 12:00 |

The active column (`zcol`) is the only memory of the module. It is in the hotstart file and is restored when a step is repeated (`oc_state`).

## Hook in the solver

```
FRINIT ─ ReadZQTable                     once: read and check the tables          FRmod.f90:1308
compute_step                             each step                                run_sim.f90:351
 ├─ ETSIM, VSSIM                         rain, evaporation, subsurface
 └─ OCSIM                                overland and channel flow                OCmod.f90:2224
     ├─ OCQDQ                            flow Q and slopes dQ/dZ of all faces     OCmod.f90:2257
     │   └─ face between two links:
     │       table at this face?  ──►    flow type NTYPE = 12                     OCQDQMOD.F90:264-271
     │       └─ OCQLNK
     │           └─ get_ZQTable_value    Q = table(level of the source)           OCmod2.f90:1198-1207
     ├─ OCABC, block solution            changes of the levels, ΔZ                OCmod.f90:2262-2343
     ├─ Z = Z + ΔZ,  Q = Q + dQ/dZ·ΔZ                                             OCmod.f90:2349-2378
     └─ OCFIX                            corrects flows that are not plausible    OCmod.f90:2389
```

* The table has the **same place as the channel equation**. It gives Q and its two slopes for the face, and the solver does not know where they come from.
* It is part of the **implicit solution** of all water levels, not a boundary condition or a separate step. There is no iteration, so there is one lookup per
  attempt of a step.
* **Both sides get the same flow** with opposite sign, so the table creates or loses no water.
* The table has **priority over an internal weir** (type 7) at the same face, without a message.

## Applied discharge

The slopes given to the solver are (`OCmod2.f90:1206-1207`):

$$\frac{\partial Q}{\partial Z_{source}} = S = 75\sqrt{Z_{source} - Z_{sill}}, \qquad \frac{\partial Q}{\partial Z_{destination}} = 0$$

*Z<sub>sill</sub>* is the threshold of the first discharge column, **not** the level at which the outflow begins. The second slope is correct. The first one
has no relation to the table. The flow that leaves the source is then

$$Q_{applied} = Q_{table}(Z_{start}) + S \cdot \Delta Z$$

which an instrumented build confirms for all steps of the example.

**The slope is far too large**, most of all where the threshold is only a formal value (`ZQ>50.00` for lakes at 104 and 120 m):

| Table | Slope of the solver [m²/s] | Slope of the table [m²/s] |
|:------|---:|:---|
| 1 Crummock, at 98.0 m | 106 | < 0.1 |
| 1 Crummock, at 99.0 m | 130 | 72 |
| 2 Loweswater | 625 to 633 | 0 to 40 |
| 3 Buttermere | 546 to 563 | 0 to 34 |

**Effect** in `reservoir-ZQmodule-example` (7.75 years):

| Table | Mean discharge by the table [m³/s] | Mean applied [m³/s] | Difference | Largest difference in a step [m³/s] |
|:------|---:|---:|---:|---:|
| 1 Crummock | 3.17 | 3.74 | +18 % | 3.1 |
| 2 Loweswater | 0.24 | 0.29 | +18 % | 3.4 (the table ends at 4.0) |
| 3 Buttermere | 1.91 | 2.37 | +24 % | 15.1 |

* **Why it does not cancel:** ΔZ is the change *before* `OCFIX`. It is positive on average, because the lake fills the link too much. `OCFIX` then lowers the
  level of the link again, but the outflow keeps the extra amount. (That it is the lake face is concluded from the topology, not logged.)
* **The total hardly changes**, because in the long run the lake releases what flows in: 14406 mm, and 14405 mm with the slope of the table. The median
  level of the source links is 0.004 to 0.02 m lower than with the slope of the table. So the error is in the **relation of level and discharge**, not in the water balance.
* **Short runs with coarse tables are worse:** in `change-zq-derivative` (20 days, 0.1 m between rows), the level never reaches a row with outflow, but
  0.45 m³/s leaves Buttermere on average.

**Control run** with the slope between the two neighbouring rows: the mean absolute difference between applied and table discharge falls from 0.58, 0.14 and
0.70 m³/s to 0.17, 0.08 and 0.08 m³/s. **The rest does not come from the steps between the rows**, as this document said before: it stays with interpolation. The solver lifts the link above the lake in each step, and `OCFIX`
lowers it again, see [Applied discharge and `OCFIX`](implementation_notes.md#applied-discharge-and-ocfix).

## Available water

The lookup does not check whether the source link has enough water. This is handled afterwards, in two stages:

1. **Solver:** the falling level reduces the outflow through the term S·ΔZ.
2. **`OCFIX`:** if the level is below the bed, the outflows are reduced and the level is set to the bed. Flow to a link with an equal or higher level is reduced too. If a
   correction creates more than 0.01 mm of water, the step is repeated with half the length.

There is **no lower operating limit** other than zeros in the table. Even then some water can flow, because S·ΔZ is added to the zero.

## Limits and missing checks

| # | Point | Basis |
|--:|:------|:------|
| 1 | **A table on an unsuitable face is ignored without a message**: a face to a land cell, at the edge of the network, or a link number that is a grid cell. The normal flow is used (`change-zq-derivative`: 0.72 instead of 0.61 mm) | Tested |
| 2 | The same holds for a **junction of three or four links**, because `OCQMLN` does not know the tables | Code reading |
| 3 | Two tables for the same face: the last one is used, without a message | Code reading |
| 4 | The flow can reverse (see above). At equal levels, the formula still gives the full discharge of the table, and only `OCFIX` limits it | Code reading |
| 5 | The amount is not limited by the water in the source link; `OCFIX` reduces the flow afterwards. In `change-zq-interpolation`, the table gives 50 m³/s for the almost empty link 10, and on average 0.46 m³/s flows | Tested |
| 6 | The lookup changes its own state (`zcol`), so a second call in a step is not safe. See [question 8](../questions_01/08_overland_channel_solution.md) of the first series | Code reading |

**Checked at the start** (error 1074): levels and thresholds must increase, there must be at least one row and one discharge column, and the header must not be too long.

## Differences from the manuals

1. **Theory manual, "Lakes and reservoirs with a table":** it says that the table *replaces* the spilling over the bank. In the code, the lake still spills into the
   source link, and the table controls the flow from there to the next link.
2. **Theory manual, "Procedure":** it says that the discharge of the table is used as the flow between the links. The term S·ΔZ is missing there. The developer
   manual gives the slope, but not its effect.

## Recommendation

1. **Use the slope of the table**, together with interpolation between the rows. Both are known findings (`change-zq-derivative`,
   `change-zq-interpolation`). This changes the results of reservoir models. It is not sufficient: the
   [flow from the lake into the link](implementation_notes.md#applied-discharge-and-ocfix) must be corrected as well.
2. **Check the position at the start:** fatal error if link and face are not a face between exactly two links, or are used twice. No change for valid models.
3. **Fix the direction:** decide whether the named link should always be the source. This gives link and face a clear meaning, but needs a rule for a higher
   level downstream (no flow, or reversed as now).

## How it was tested

* Instrumented copy of the source outside the repository (`~/.cache/shetran_questions_zq`), gfortran, Release. It writes levels, slopes and flows at each table in each step. The
  discharge files of `reservoir-ZQmodule-example` and `change-zq-derivative` are identical to `output_should/`.
* Models: these two, `change-zq-interpolation` and `timestep-hotstart-sluice`.
* "Mean discharge by the table" uses the level at the start of each step, as the code does. With the level at the end, it is about 1 % lower.
* Not tested: ifx, junctions, reversed flow, two tables for one face.
