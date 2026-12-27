# Time step control, input series and exact hotstart

Merge request text for `time_step_refactor` (from `49beddd`, `dev_snow`). Details are in
[`implementation_record/`](implementation_record/), one file per commit.

## Purpose

* One module controls the time step and the simulation clock.
* Input that led to wrong results or a crash without a message now stops the run.
* Defects in the input series, snow, nitrate and contaminants are fixed.
* A run restarted from a hotstart file continues exactly.

Continuous runs without one of these defects give identical results.

## Changes

**Structure** (no change of results)

* `mod_time_control`: the step, its limits, cuts after errors, and the clock. No other module can write them.
* `mod_time_series`: reads all met and boundary series. `METIN`, `FINPUT` and `HINPUT` are removed.
* `mod_state_store`, `mod_hotstart`: new hot file, as text with named items.
* The simulation time is an argument of the error routines. `EARRAY`, `UZVAL` and other dead variables are removed.
* 40 unit tests, 12 new examples, script `examples/check_hotstart.py`, exact comparison of results (`--exact`).

**Fixes** (results change where the defect was hit)

* Met files with dates: the time stamps determine when a record applies. In a gap, rain is 0, PE is interpolated and temperature holds.
* Vegetation tables are updated in every step, also in full-met mode.
* No old ET values where snow or frost stops ET.
* Thin snow packs: the melt no longer depends on the length of the step.
* The mass balance contains the meltwater in the pack and the evaporation from it.
* The nitrate component no longer sets the air temperature to 10 °C for the snow.
* Nitrate additions are applied in the step of their date, each with its own composition.
* Each vegetation type uses its own nitrate canopy table. After its end, the last value holds.
* All contaminants see the change of the sediment composition, not only the first one.
* Boundary series: a record before the start of the run no longer changes the first step.
* The step is cut by 100 instead of 10 after error 1060.
* Met files without dates could be read as files with dates (gfortran, line ET1 with three values).
* Writing to the HDF5 file read up to five values behind the end of an array (`write_mn`). The output does not change.

**Hotstart**

* Includes sediment, contaminants, nitrate, the balance and the output times. Before, only water and snow were stored.
* New modes: a dump as the initial state of a new run, at its start (1) or at a date (2). See [`Hotstart.md`](../Hotstart.md).
* Files in the old format can still be read, with a warning.

## Input that now stops a run

These may affect models that ran before:

| Input | Error | Commit |
|:------|:------|:-------|
| **Dated met file that starts after the start of the run**, for example with stamps at the end of the interval. Move the stamps by one interval | 1079 | 3.3 |
| **Met or boundary series that ends before the run**, by more than 0.01 h. This includes files without dates whose interval in ET3 is rounded, because the error adds up | 1075 | 1.1 |
| **Missing value (`,,`) in a met record** that the run needs | 1075 | 3.2 |
| Vegetation table or tabulated soil curve that is too short | 1075 | 1.2, 1.4 |
| Water level above the sluice (ZQ) table (before: −999 m³/s) | 1074 | 1.3 |
| More rows, cells or categories than the array holds | 1076 | 1.4 |
| Interval in ET3 that is not above 0 h, if its file is used | 1077 | A |
| Snow without temperature data; energy budget with separate met files; sediment boundary with a flux; other options that cannot work together | 1077 | 1.5 |
| Snow pack that becomes NaN (energy budget with calm wind); full store of meltwater slugs | 1078 | 1.6 |
| `TMAX` above 2 h (before: capped), `TMAX` or `PMAX` ≤ 0, `PALFA` < 0, end before start | 1070 | 2.4 |
| Hotstart without a usable dump, or one of another model | 1080 | 1.7, 4.3 |
| Dump whose time was edited by hand. Use mode 1 or 2 | 1080 | 4.3 |

Accepted now: blank lines at the end of a dated met file (3.4).

Skipped now, with warning 1079: **nitrate additions before the start of the nitrate simulation** (3.10). Before, all of them were applied in the
first steps.

## Changed results

All 50 examples of the unmodified code (`49beddd`), compared exactly with the end of this branch. 11 are identical in every line. Most models
with an entry below were built to show a defect.

**Regular models**

| Model | Quantity | Before | After | Commit |
|:------|:---------|------:|-----:|:-------|
| `Slapton-3D-1year-nitrate` | Mean nitrate concentration at the outlet (relative) | 0.982 | 0.554 | 3.11 |
| | Highest one | 1.480 | 1.057 | 3.11 |
| | CO₂ carbon lost [kg/m²] | 0.070786 | 0.068881 | 3.10, 3.11 |
| `Slapton-1D-1year-nitrate` | CO₂ carbon lost [kg/m²] | 0.103991 | 0.103958 | 3.10 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | Discharge [mm] | 1223.580 | 1224.289 | 3.7 |
| | Soil evaporation [mm] | 51.900 | 51.929 | 3.7 |
| `Slapton` | Final balance | – | Same | 3.6 |
| | Single rows and HDF5 values | – | Up to 1·10⁻³ | 3.6 |
| `38014-100m-SurfaceErrors`, `foston100m` | PRI file | Extra line after warning 1024 | Removed | 2.5 |
| `dunsop-hot2` | Rows of the balance after the restart | One per step at first | One per day | 4.4 |

**Models that show a defect**

| Model | Quantity | Before | After | Commit |
|:------|:---------|------:|-----:|:-------|
| `change-met-date-gap` | Transpiration [mm] | 41.568 | 42.818 | 1.1, 3.3 |
| `change-met-vegetation` | Canopy evaporation [mm] | 66.520 | 68.423 | 3.6 |
| `change-cm-history` | Highest concentration of contaminant 2 in the river (relative) | 37.646 | 18.207 | 3.14 |
| | Discharge [mm] | 87.008 | 87.010 | 3.7 |
| `change-cm-freundlich`, `change-sy-boundary-zero` | Discharge [mm] | 87.008 | 87.010 | 3.7 |
| `change-cm-freundlich-nan` | Sediment in the HDF5 file; balance residual | – | Small change | 3.7, 3.9 |
| `timestep-snow-stale-eruz` | Aquifer flow [mm] | 48.662 | 11.811 | 3.7 |
| `timestep-snow-stale-pnet` | Aquifer flow [mm] | −44.839 | −8.706 | 3.7 |
| `timestep-snow-eb-thin-002h` | Aquifer flow [mm] | −7.499 | −6.896 | 3.8 |
| `timestep-snow-eb-thin-1h` | Aquifer flow [mm] | −6.935 | −6.926 | 3.8 |
| `timestep-snow-nitrate-fullmet` | Snow at the end [mm] | 0.083 | 192.026 | 3.1 |
| `timestep-snow-ta-cold-nitrate` | Number of steps | 1536 | 814 | 3.1 |
| `timestep-snow-hotstart-write` | Snow in the balance [mm] | 515.15 | 517.95 | 3.9 |
| `timestep-snow-eb-condensation`, `-vapour` | Soil evaporation in the balance [mm] | 0 | 0.013, 0.097 | 3.9 |
| `timestep-snow-ta-warm`, `-ta-cold`, `-et-snowfree` | Single rows of the balance; line on slugs in the PRI file | – | Small change | 3.9 |
| `timestep-hotstart-rain-restart` | Rain [mm] | 257.675 | 251.009 | 3.2 |
| `timestep-hotstart-ocflag-continuous`, `-restart` | PRI file; balance rows after the restart | – | As `foston100m`, `dunsop-hot2` | 2.5, 4.3, 4.4 |

**Changed exit codes**

| Model | Before | After | Commit |
|:------|------:|-----:|:-------|
| `change-met-bad-record`, `change-zq-above-table`, `change-sy-boundary`, `timestep-snow-ta-missing`, `timestep-snow-eb-bmetal`, `timestep-snow-eb-calm` | 0 | 1 | 1.1, 1.3, 1.5, 1.6 |
| `timestep-snow-rain-slugs`, `timestep-snow-slug-limit` | 255 | 1 | 1.6 |
| `change-met-blank-line` | 1 | 0 | 3.4 |
| `timestep-hotstart-rain-restart-fatal` | 1 | 0 | 3.2 |
| `timestep-snow-hotstart-transit` | −11 | 0 | 4.3 |

## Tests

| Test | Result |
|:-----|:-------|
| Clean build from the commits, Release and Debug; unit tests with gfortran and ifx | No new warnings; 40 of 40 with both |
| All 62 examples against the local baselines | Identical, except the text of one error message in `change-met-bad-record` (3.2) |
| `check_hotstart.py`, gfortran and ifx 2025.2 | 24 of 24 exact with both |
| Long restarts: `Aire_at_Kildwick_Bridge-AllOptions-withdates`, `Slapton-3D-1year-nitrate`, two snow models with nitrate (gfortran) | 8 of 8 exact |
| Debug build with bounds checks, 51 examples | Last row of the balance as in Release |
| Address and undefined-behaviour sanitizer, 19 examples | No errors |
| ifx, 53 examples | Exit codes as expected; last row of the balance as with gfortran |

## Run times

Both programs at the same time on neighbouring cores, two rounds with the cores swapped. The largest change is 1.5 %.

| Model | 0.3 [s] | This version [s] | Change |
|:------|---:|---:|---:|
| `Cobres` | 4.2 / 4.0 | 4.2 / 4.0 | +1.5 % |
| `Slapton` | 6.3 / 6.1 | 6.3 / 6.0 | −0.3 % |
| `Aire_at_Kildwick_Bridge-simple` | 5.4 / 5.3 | 5.5 / 5.3 | +1.1 % |
| `dunsop` | 33.3 / 31.7 | 32.5 / 32.0 | −0.9 % |
| `Slapton-3D-1year-nitrate` | 131.7 / 131.7 | 133.2 / 133.5 | +1.2 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 94.3 / 95.2 | 95.1 / 94.6 | +0.2 % |
| `reservoir-ZQmodule-example` | 125.2 / 125.5 | 124.9 / 125.1 | −0.3 % |
| `foston100m` | 241.9 / 242.7 | 244.3 / 244.4 | +0.8 % |
| `38014-100m-SurfaceErrors` | 362.8 / 365.8 | 364.6 / 366.2 | +0.3 % |

## Known limits

* **A step cannot be repeated**, and the step does not depend on the convergence of the subsurface. This is step 5 of the work plan.
* **Many short steps on a deep snow pack** fill the store of 400 meltwater slugs, and the run stops with 1078. The highest number in the examples
  that run to their end is 29 (`timestep-snow-hotstart-write`).
* The energy budget with calm wind still produces NaN, which now stops the run. The wind floor belongs to a later work package.
* The nitrate canopy table does not repeat every year.
* A hotstart does not detect changed parameter values, for example of soils.
* Boundary files with decreasing times are accepted without a message, as before.

## Open checks

* No example has a lateral boundary (`LFB`, `LHB`, `LGB`) or an overland/channel boundary (`OHB`, `OFB`). These calls were checked by
  reading, and the reader by a comparison with the old routines.
* Windows build.
* `docs/user_manual`: the changes are collected in
  [`user_manual_corrections.md`](implementation_record/user_manual_corrections.md).
