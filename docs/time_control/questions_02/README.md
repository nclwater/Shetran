# Questions on the manuals and on the first series

Second series, after the conversion of the manuals and [`questions_01`](../questions_01/README.md). State of the code: `time_step_fac2`, `e5cfb5d` plus the
changes listed below. **Analysis and proposals, except for the four items marked "implemented".**

| # | Question | Short answer |
|:--|:---------|:-------------|
| [1](01_springs.md) | Water of springs | **Implemented** as an option (`:VS13c`). It goes to the target element that the input already names. Default: lost, as now |
| [2](02_relative_conductivity.md) | One relative conductivity for all soils | A patch for one project, older than 2019. The other curves exist. Large effect (discharge −22 to +20 %), so a switch per soil with the current default |
| [3](03_head_gradient.md) | Lateral head gradient | **Warning implemented.** About 25 lines to activate, a prototype runs. Prescribed head is usually the better choice |
| [4](04_free_drainage.md) | Free drainage | **Warning implemented.** Unit gradient at the base, two lines. Only for a deep water table |
| [5](05_snow_depth_unit.md) | Unit of `snow_dep` | **Fixed** |
| [6](06_canopy_resistance.md) | Canopy resistance from a table on wet soil | The last value is right and intended. What is missing is the stress by lack of oxygen |
| [7](07_melt_threshold.md) | Melt threshold of 2 °C | Degree-day method, so all real snow models. Easy to make an input. 0 °C changes the highest peak of `Aire…AllOptions` by +13 % |
| [8](08_snow_thickness.md) | Thickness of the snowpack | No effect in real examples, 3 % in the synthetic ones, 20 % at 2.5 m of snow. Needs a limit |
| [9](09_shields_limit.md) | R* limited to 400 | Correct: the curve is constant there. Larger values occur in 5 to 11 % of the calls. Leave it |
| [10](10_plant_uptake.md) | Uptake of contaminants by plants | Not in the input. Depends on plant and contaminant. Four defects to correct before it can be used |
| [11](11_dispersion.md) | `CM57`, `CM59`, `CM61` ignored | The mobile fraction can be activated. The dispersion would have **no effect**: the numerical method hides it |
| [12](12_soil_temperature.md) | Soil always at 12 °C | The 2 °C are a constant. Seasons change nitrate by −2 to +4 % per month, turnover by −10 % |
| [13](13_foston_balance.md) | `foston100m` much worse | It drains 1350 mm from a saturated start. The error is elastic storage in unsaturated cells that nobody counts |
| [14](14_channel_evaporation.md) | Channel evaporation without measured values | Penman for open water. 0.1 % of the discharge in `Slapton` |
| [15](15_over_extraction.md) | More water removed than exists | Seven cases. Roots up to 2.4 % of the transpiration; prescribed outflow without any limit. Caps are feasible |
| [16](16_water_balance.md) | Full water balance at the end | About 200 lines, no change of results. Do it first |
| [17](17_low_start.md) | Short first step instead of soft start | Works, slightly worse in `Slapton`, same elsewhere. No change now |
| 18 | "Normal errors of the step" | Explained in [`13_step_dependence.md`](../questions_01/13_step_dependence.md#normal-errors-of-the-step): errors that halve with the step, not defects |
| [19](19_small_level_differences.md) | Levels in lakes: why does `OCFIX` lower the outlet link? | The tangent of the root overshoots in every step if the levels are almost equal. Secant for small differences, two routines. **Decided for all models**, step 0.4 of the [ZQ plan](../work_plan02_zq/README.md) |

## Recommended order

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Water balance (16), report of missing water (15, step 1) | No |
| 2 | Input switches with the current behaviour as default: melt threshold (7), soil temperature (12), snow thickness (8), mobile fraction (11), free drainage and gradient (3, 4) | Only if used |
| 3 | Channel evaporation (14) | Slightly |
| 4 | Mixed form of the first series, **with** the decision on the elastic storage (13), the slope of K<sub>r</sub> (2) and the caps (15) | Yes, all models |
| 5 | Relative conductivity per soil (2) | Only if used |
| 6 | Plant uptake (10): only if somebody needs it | Only if used |

**Common pattern for the switches:** an optional record with its own heading, read only if the next line starts with that label (`is_next_heading`, new in
`mod_load_filedata`). So every existing input file stays valid and gives the same results.

## Decisions needed

1. **Elastic storage** in unsaturated cells: remove it (recommended) or count it (13)? Needed before the mixed form.
2. **Relative conductivity:** which curve should be recommended for new models (2)?
3. **Head gradient:** activate it, or remove it from the manual (3)?
4. **Plant uptake** of contaminants: complete it, or remove the code (10)?
5. **Prescribed outflow** may become smaller than prescribed when the soil is dry (15)?
6. **`output_should/`** needs an update because of the unit of `snow_dep` (5). I did not touch the baselines.

## Findings beyond the questions

* **The depth of a spring is not checked.** Below the soil column, it silently has no effect (1).
* **`LGB` must not have a title line**, unlike all other boundary files. With one, the run stops with error 24 (3).
* **Water in the channels at the start is not counted**: `ARXL` starts at 0 (16).
* **ζ = 0 also acts without plant uptake** in the transport of contaminants (10).
* **Whole numbers in `SM07`:** the depth is read with format F7.1, so `300` without a decimal point becomes 30.0 mm.
* **`check_results_consistency.py` crashes** without `--exact` when an output table is empty (`change-veg-end-early`, pandas `EmptyDataError`).
* **The baseline of `change-met-end-exact` is outdated:** `mb.csv` differs from the results of the unmodified code too.

## How it was tested

* **Prototype:** a copy of the source outside the repository, with a switch for each variant. With all switches off, it gives the same output files as the
  repository version (12 models).
* **Implemented changes**, gfortran: all 64 short examples end with the expected exit code. Differences only in the unit line of `snow_dep`, the two new warnings,
  the new examples, and the outdated baseline above. Unit tests pass. Hotstart with springs, wells and soft start: identical.
* **ifx 2025.2:** the same 64 examples with the same exit codes. The totals at the end are identical to gfortran, except the two reservoir models (at most 0.13 mm, the known
  difference of the maths library).
* **1−NSE** compares discharge at the regular output times. In documents 2, 7 and 14 against the current code, in document 17 against 1/16 of the step.
* Not tested: Windows; the full weather input with real snow (no real example has both); models with wells.
