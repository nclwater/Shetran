# Question 16: Full water balance at the end of the run

> *plan for full water balance output at the end of the run as a standard.*

## Answer

* **Feasible, about 200 lines in a new module**, without any influence on the results. The prototype has it and was used for all numbers in these documents.
* **The current summary cannot be checked:** the log file lists totals, but no storage at the start and no difference, and five of the flows are missing.
* **It pays off.** The prototype found the cause for `foston100m` ([question 13](13_foston_balance.md)) and that the water in the channels at the start is
  never counted.

## What is missing now

| Term | In the log file and `mb.csv` |
|:-----|:--|
| Rain, interception, soil evaporation, transpiration, discharge, base flow | Yes |
| Storage: canopy, snow, ground, surface, channels | Log file: only the end |
| **Wells, irrigation, springs, flow over the sides, channel boundaries other than the outlet** | **No** |
| **Storage at the start** | **No.** The first row of `mb.csv` is after the first step |
| **Water in the ground below the channels** (models with banks, 28 mm in `Slapton`) | **No** |
| **Difference** | **No** |

* `BALWAT` calculates an error for each element in every step (`WBERR`), but without springs, and nobody sees it: it is only stored in the hotstart file.
* The missing springs and wells look like an error if a user calculates the balance by hand.

## Proposed output

At the end of the log file and on the console, always. Example `foston100m`, with the numbers of the prototype:

```
Water balance (mm over the catchment, 58.41 km2, 1440.00 h, 1962 steps)

  In                        Out                        Storage     start       end
  Precipitation    172.32   Canopy evap.      23.70    Canopy       0.00      0.21
  Base inflow        0.00   Soil/surface/snow  0.39    Snow         0.00      0.00
  Side inflow        0.00   Transpiration      3.35    Ground    6665.43   5315.37
  Channel boundary   0.00   Outlet          1668.79    Surface      0.00      0.00
  Irrigation         0.00   Wells              0.00    Channels     0.00      3.21
  Springs applied    0.00   Springs            0.00
  Total            172.32   Total           1696.22    Total     6665.43   5318.80

  Error (storage change - in + out):  177.27 mm = 102.9 % of the precipitation
     ground 177.28,  surface, canopy and snow 0.00,  channels -0.01
  WARNING 1083: the water balance has an error of more than 1 %
```

* The same numbers as `output_…_water_balance.csv` (term, value in mm, value in m³), for scripts.
* The error **per store** shows where to look.

## Plan

| Step | Content |
|:-----|:--------|
| 1 | Module `mod_water_balance`: `start`, `add_step`, `report`. Called after each **accepted** step, so repeats do not count |
| 2 | **Start storage.** θ is 0 before the first step (the solver fills it). It must be calculated from ψ with the soil table |
| 3 | **Channels at the start.** `ARXL` is 0 at the start, although the level is not. In `Cobres` this looks like 0.31 mm of created water, in `Slapton` 0.28 mm. Calculate `ARXL` from the level in the initialisation |
| 4 | Volumes with sums that do not lose digits in long runs (compensated summation) |
| 5 | Hotstart: the totals become part of the file. Otherwise the balance starts at the restart, and the report must say so |
| 6 | Hourly rows: add the new terms at the **end** of `mb.csv`, so that scripts keep working |
| 7 | Warning 1083: error above 1 % of the precipitation **and** above 1 mm |
| 8 | `check_results_consistency.py`: compare the error as well |
| 9 | Remove the old summary (`extra_output`), or keep it for one version |

**Expected errors now**, from the prototype: below 0.4 mm in `Cobres` and `Aire…simple`, 0.8 to 2 mm in `Slapton`, `dunsop`, `change-cm-history`, `38014…`,
8 mm in `Aire…AllOptions`, −18 mm in `reservoir-step1-standard` (17095 mm of rain), +177 mm in `foston100m`. With the threshold above, only `foston100m`
and `Slapton` (−2.2 of 134 mm) give a warning.

**Order:** do this **first**. It changes no results and makes all other changes measurable.

## To decide

1. A line in the console for every run, or only in the log file? Recommended: both.
2. Also for sediment and contaminants? Recommended as the next step, with the same module structure.
