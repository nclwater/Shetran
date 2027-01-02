# Question 5: Water balance at the end of the run

> *Water balance output at the end of the run. This should include everything including within model transfer like springs (questions_02/16).*

## Answer

* **Feasible as planned in [question 16 of the second series](../questions_02/16_water_balance.md)**, about 300 lines in a new module, no influence on the results. The prototype has the
  terms and was used for all runs of this series.
* **New: the transfers between the stores.** They show how the water moves through the model, and the error can be given for each store.
* **All internal transfers can be taken from existing variables**, springs, wells, irrigation and ZQ connections included.
* **With the mixed form ([document 10](10_mixed_form.md)) the balance closes** to less than 0.01 mm in all models except `foston100m` (0.17 mm) and `dano100m` (0.1 mm), if the water in the channels at the start is counted.
  Until then, the output shows errors of up to 177 mm.
* **The same is needed for sediment and contaminants.** It would have shown the defect of [document 8](08_link_contaminants.md) at once.

## Proposed output

At the end of the PRI file and on the console. Numbers of the prototype for `change-vs-spring-applied` (with mixed form):

```
Water balance, 1977-10-01 00:00 to 1977-10-21 00:00, 982 steps (mm over the catchment, 704.01 km2)

  Into the model               Out of the model             Storage        start       end    change
  Precipitation    209.124     Canopy evaporation  12.214   Canopy         0.000     0.218     0.218
  Base flow          0.000     Soil, surface, snow  3.345   Snow           0.000     0.000     0.000
  Side flow          0.000     Transpiration       20.318   Ground      1062.171  1180.890   118.719
  Channel boundary   0.000     Outlet              51.914   Land surface   0.000     1.538     1.538
                               Wells                0.000   Channels       0.307     0.989     0.682
                               Springs, lost        0.176
  Total            209.124     Total               87.966   Total       1062.478  1183.635   121.157

  Transfers within the model
  Land surface -> ground           141.568     Ground -> land surface     0.003
  Land surface -> channels          59.499     Channels -> land surface   8.402
  Ground -> channels                 0.064     Channels -> ground         0.000
  Springs -> target elements         0.723     Wells -> irrigation        0.000
  ZQ connections                     0.000     Snow melt                  0.000

  Error (change of storage - in + out): -0.001 mm, 0.0 % of the precipitation
     ground 0.000,  land surface, canopy and snow 0.000,  channels -0.001
```

* **Gross transfers:** both directions are summed separately, so an exchange that goes back and forth is visible. In `reservoir-ZQmodule-example`, 31,292 mm flow from the land to the channels and
  20,208 mm back, because the channels cross the lakes. Only 14,436 mm leave the catchment.
* **ZQ connections:** one line for each, with its name, source, target and volume. The data are in `zq_print_totals` already.
* **Missing water** ([question 15 of the second series](../questions_02/15_over_extraction.md)): demand and reduced amount of roots, soil evaporation, wells and prescribed outflow, only if not 0.
* **For scripts:** the same values as `output_<name>_water_balance.csv` with the columns term, group, mm, m³.

## What has to be corrected for it

| | Now | Needed |
|:--|:----|:-------|
| **Channels at the start** | `ARXL` = 0, although the level is not. Looks like created water: 0.31 mm in `Cobres`, 0.28 mm in `Slapton` | Calculate `ARXL` from the level in the initialisation |
| **Ground at the start** | θ = 0 until the first step. In models with banks, `VSMB` then corrects the flows of the first step with this 0, so they are far off. Contaminants change slightly (found in this series) | Store the θ that is already calculated, see below |
| **Outlet** | `FRMB` takes the absolute value, so water that flows in through the outlet counts as outflow | With its sign |
| **Ground below the channels** | Missing in the output (models with banks, 28 mm in `Slapton`) | Count it |

## Water content before the first step

> *What would a sensible estimation of it at the first step be? Any existing values which could be used to derive a sensible default?*

**No estimate and no default are needed: the program already calculates the right value and throws it away.**

* **ψ is always known at the start**, and θ follows from the soil curve of each cell:

| Start | ψ comes from | Examples |
|:--|:--|---:|
| `INITYP` 1 | One depth of the water table for the whole model (`VSIPSD`), in equilibrium above it | 73 |
| `INITYP` 2 | One water table for each element, in equilibrium above it | 0 |
| `INITYP` 3 | A value for each cell | 2 |
| Hotstart | Stored; θ too | – |

* **`set_initial_conductivity` (`VSmod.f90:2729`) reads K and θ from the soil table for each cell.** K is kept, θ is marked "Not used". Correction: store it in `VSTHE`. One or two lines.
* **Effect:** water and sediment do not change. Contaminants change very little (1−NSE of 3·10⁻¹⁰ in `Slapton` and `Aire…AllOptions`, 6·10⁻¹⁰ in `change-cm-history`).

**A different question is whether the initial ψ itself is good.** Equilibrium above a guessed water table is usually too wet in summer. Better, in this order:

1. The state at the end of an earlier run: `output_<name>_vsi.txt` with `INITYP` 3, or a hotstart file.
2. A warm-up of about a year that is not evaluated.
3. Observed depth of the water table in `VSIPSD`, or as a map with `INITYP` 2.

Field capacity is only sensible for soils with a deep water table. It would be a new option without a clear advantage over 1 and 2.

## Sediment and contaminants

`BALSED` (`SYmod.f90:4762`) is empty, and there is no balance for contaminants. Proposed as the second step, with the same module:

| | In | Out | Storage |
|:--|:--|:--|:--|
| **Sediment**, by size group | Erosion by rain and flow, banks | Outlet | Land, channel water, both bed layers |
| **Contaminants**, each | Rain, dry deposition, base, side, generation and uptake (nitrate) | Outlet, decay, plants, wells | Ground (dissolved, adsorbed), land surface, channel water, both bed layers |

## Plan

| Step | Content |
|:-----|:--------|
| 1 | The two corrections at the start (channels, θ). Results change in the first step only |
| 2 | Module `mod_water_balance` in `driver/`: `start`, `add_step` after each **accepted** step, `report`, `state` for the hotstart file. Compensated sums |
| 3 | Report and CSV file. The present list of totals in `extra_output` is removed, `mb.csv` stays as it is |
| 4 | Warning 1088: error above 1 % of the precipitation and above 1 mm. Without the mixed form only `foston100m` and `Slapton` get it |
| 5 | `check_results_consistency.py` prints the error of each model in its summary |
| 6 | The same for sediment and contaminants |

**Tests:** unit test of the sums. Every example: error below the warning limit. `SHETRAN_TEST_UNDO`: same report. Hotstart: totals of the restarted run equal those of the continuous run.

## To decide

1. Remove the old list of totals in the PRI file (recommended), or keep it for one version?
2. Sediment and contaminants in this package (recommended, because of document 8), or later?
