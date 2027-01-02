# Question 1: Time step controlled by an error target

> *The time step should be controlled by a targetted error for the different iterations. Please analyse your proposed method vs having separate error targets for each component. So or so, having one overall adjustment factor + individual ones for
> each component in the settings file sounds sensible. Optimise the defaults with the current "real" models.*

## Answer

* **Ready to be implemented.** The two weak points of the [first proposal](../questions_01/04_error_control.md) are gone in the reservoir models. One setting works in all real models; only in `Aire…AllOptions` the error is larger than today.
* **Same accuracy with 21 % fewer steps** on average, and 39 to 44 % fewer in the two large reservoir models. `PMAX` and the soft start are no longer needed.
* **Run time falls less than the number of steps: 5 % on average, 30 to 35 % in the three reservoir models.** The mixed form, which is needed first, costs 15 % in the prototype. Small models get slower.
* **Separate targets for channel, land and soil are better than one target.** One target for the sum of all water errors needs 6 to 36 % more steps for the same error. This is what the first proposal did already, so the
  two options are the same method. The factors for each component only make it adjustable.
* **The defaults are on a flat optimum.** 125 combinations of the three targets were tested. The best is 2 % better than the proposed one. Only one direction is bad: a strict target for land with a loose one for channels costs up to 50 %.
* **Sediment and contaminants should not control the step.** A target for sediment gave ten times the steps in `Cobres` and no better accuracy per step elsewhere.
* **The iterations themselves need no target.** The tolerance of the subsurface iteration has no effect on the results between 10⁻³ and 10⁻⁶ m.
* **Needs the [mixed form](10_mixed_form.md) first.** It also runs without, but then creates up to 47 mm of water instead of 18 in `reservoir-step1-standard`.

## The method

As in the first series, for each value y (level, depth, water content):

```text
rate  = (y(n) − y(n−1)) / Δt(n)
error = Δt(n)² / (Δt(n) + Δt(n−1)) · |rate(n) − rate(n−1)|
r     = root mean square of error/target over the component, weighted by area (soil: volume)
```

| Component | Target per step (new default = factor 1) | In the prototype |
|:----------|:------------------------------------------|:-----------------|
| **Channels**: water level | 2.5 mm | 5 mm, F = 0.5 |
| **Land**: depth of water | 0.25 mm + 0.5 % of the depth | 0.5 mm + 1 %, F = 0.5 |
| **Soil**: water content | 0.001 | 0.002, F = 0.5 |

The largest of the three r decides:

| r | Action |
|:--|:-------|
| > 1 | Reject, repeat with half the length. At `TMAX`/64 accept and count |
| 0.25 to 1 | Keep the length |
| ≤ 0.25 | Double, if the last 5 steps had no repeat and the position allows it |

The present rules for steps **without a valid solution** stay (1024, 1030, 1060, 1039, `QMAX`).

## Accuracy and cost

Error (1−NSE of discharge against 1/8 or 1/16 of the step) and computed steps including repeats. "Now": present control, with the mixed form and the corrections of this series. Factors in the **new** scale.

| Model | Now | **Factor 1** | Factor 0.5 | Factor 2 |
|:------|:--|:--|:--|:--|
| `Cobres` | 2152<br>4.4·10⁻⁴ | **2005<br>2.4·10⁻⁴** | 2279<br>1.5·10⁻⁴ | 1771<br>7.0·10⁻⁴ |
| `Slapton` | 805<br>5.1·10⁻³ | **808<br>3.9·10⁻³** | 914<br>2.7·10⁻³ | 763<br>7.7·10⁻³ |
| `dunsop` | 1702<br>2.3·10⁻³ | **1680<br>1.9·10⁻³** | 1987<br>1.1·10⁻³ | 1517<br>3.7·10⁻³ |
| `change-cm-history` | 537<br>1.7·10⁻³ | **419<br>1.7·10⁻³** | 943<br>5.1·10⁻⁴ | 313<br>2.3·10⁻³ |
| `reservoir-step1-standard` | 143213<br>4.2·10⁻⁴ | **87461<br>4.4·10⁻⁴** | 109561<br>2.1·10⁻⁴ | 73582<br>8.7·10⁻⁴ |
| `reservoir-ZQmodule-example` | 159678<br>2.2·10⁻⁴ | **90047<br>2.5·10⁻⁴** | 118333<br>1.7·10⁻⁴ | 76294<br>3.7·10⁻⁴ |
| `foston100m` | 1893<br>3.0·10⁻⁵ | **2430<br>2.6·10⁻⁶** | 4982<br>5.3·10⁻⁷ | 1926<br>1.4·10⁻⁵ |
| `38014-100m-SurfaceErrors` | 15951<br>3.3·10⁻⁵ | **12628<br>9.4·10⁻⁵** | 12729<br>9.7·10⁻⁵ | 12615<br>9.4·10⁻⁵ |
| `Aire_at_Kildwick_Bridge-simple` | 9370<br>4.7·10⁻⁵ | **8789<br>8.3·10⁻⁵** | 8814<br>8.2·10⁻⁵ | 8789<br>8.3·10⁻⁵ |
| `Slapton-3D-1year-nitrate` | 8840<br>8.7·10⁻⁵ | **8769<br>9.4·10⁻⁵** | 8775<br>9.4·10⁻⁵ | 8769<br>9.4·10⁻⁵ |
| **`Aire…AllOptions-withdates`** | 19282<br>9.8·10⁻⁴ | **6447<br>3.8·10⁻³** | 9851<br>2.1·10⁻³ | 5546<br>4.2·10⁻³ |
| **Mean ratio to now:** steps | 1 | **0.79** | 1.03 | 0.71 |
| root mean square error of discharge | 1 | **0.99** | 0.76 | 1.27 |
| error of the water stored in the ground | 1 | **1.04** | 0.78 | 1.32 |

* **`38014…`, "now":** the repository needs 10465 steps. The rest of the 15951 comes from the full correction of the channel evaporation, which empties the channels ([document 11](11_other_defects.md)). All columns contain it.
* `38014…`, `Aire…simple` and `Slapton-3D…` are limited by `TMAX`, not by the error. Their errors are small anyway.
* **`Aire…AllOptions` gains nothing:** a third of the steps for twice the error in m³/s. The present control would be about as good with the same number of steps. Its error comes from run-on at the banks, see below.
* **Largest hourly value:** within 1 % of now in the large models; in `Slapton` +2.9 % instead of −0.3 %, at the start of the run ([document 3](03_low_start.md)).

## Run time

CPU time [s], 1 run (small models: 2), prototype without any optimisation:

| Model | Now | Mixed form | + error control | + `TMAX` = 2 h |
|:------|---:|---:|---:|---:|
| `foston100m` | 215 | 232 | **304** | 247 |
| `38014-100m-SurfaceErrors` | 297 | 384 | 349 | 290 |
| `reservoir-step1-standard` | 117 | 125 | **81** | 68 |
| `reservoir-step2-lakes` | 116 | 122 | **80** | 68 |
| `reservoir-ZQmodule-example` | 129 | 136 | **84** | 68 |
| `Aire…AllOptions-withdates` | 99 | 119 | **43** (larger error) | 39 |
| `Slapton-3D-1year-nitrate` | 76 | 88 | 87 | 45 |
| `dunsop` | 33 | 35 | 35 | 24 |
| `Aire…simple` | 5.4 | 7.0 | 6.7 | 3.6 |
| `Slapton` | 4.9 | 5.8 | 6.7 | 4.2 |
| `Cobres` | 3.0 | 4.3 | 4.2 | 3.2 |
| `change-cm-history` | 4.2 | 4.3 | 3.5 | 3.3 |
| **Mean ratio to now** | 1 | **1.15** | **0.95** | **0.71** |

* **`foston100m` needs more time**, because it computes 2433 instead of 2002 steps. It is also eleven times more accurate than the mixed form alone. Factor 2 gives the steps of today.
* **`TMAX` = 2 h** is where the time is saved: long steps when nothing happens. The error is 1 to 3 times that with 1 h, and 4 times in `Aire…simple` and `38014…`. `Aire…AllOptions` and `change-cm-history` have 2 h already, so nothing changes there.
* **Part of the additional cost is the prototype:** the estimate loops over all cells, and the balance is summed in every step.

## One target or several?

| Option | Idea | Steps for the same error of discharge, relative to separate targets |
|:-------|:-----|:--|
| **A. Separate targets, the largest ratio decides** | Each component has to be good enough | **1** |
| B. One target for the sum of all errors, in mm over the catchment | Everything is water, so one number is enough | `Cobres` 1.36, `dunsop` 1.12, `change-cm-history` 1.07, `Slapton` 1.06 |
| C. As A, but the worst single cell instead of the mean | No cell may be bad | 0.93 to 1.12 in small models. **Fails with banks:** 100,000 instead of 6,400 steps in `Aire…AllOptions` |

* **Why B is worse:** channels cover 1 to 3 % of the area. Their errors disappear in the sum, but they make the hydrograph.
* **Why C fails:** the depth on single bank cells depends on the step itself ([run-on](../questions_01/10_run_on_infiltration.md)).

**Which component decides?** Rejected steps with factor 1, by component above its target:

| | `Cobres` | `dunsop` | `foston100m` | `reservoir-step1…` | `reservoir-ZQ…` | `Aire…AllOptions` |
|:--|---:|---:|---:|---:|---:|---:|
| Channels | 26 | 8 | 57 | 3521 | 3201 | 189 |
| Land | 22 | 37 | 65 | 290 | 1368 | 4 |
| Soil | 6 | 1 | 0 | 0 | 0 | 0 |

The soil rarely decides, but without its target nobody would notice strong infiltration (`Cobres`). It costs nothing.

## Finding the defaults

* **Grid:** 5 × 5 × 5 factors from 0.25 to 4 for the three targets, in `Cobres`, `Slapton` and `change-cm-history` (`Aire…simple` does not react). Measure: steps needed for the same error.

| Factor on one target, mean over the other two | 0.25 | 0.5 | **1** | 2 | 4 |
|:--|---:|---:|---:|---:|---:|
| Channels | 1.07 | 1.05 | **1.10** | 1.12 | 1.13 |
| Land | 1.27 | 1.12 | **1.03** | 1.03 | 1.03 |
| Soil | 1.11 | 1.09 | **1.09** | 1.09 | 1.09 |

  (1 = all three at the same factor.) So the **ratio** of the targets hardly matters, as long as land is not stricter than the channels.
* **The overall level** was chosen at the accuracy of now, see the table above.
* **A relative target for channels** (+1 % of the depth) saves steps, but loses the same amount of accuracy. Not used.
* **Waiting time** after a repeat (1 to 10 steps) and the **limit for doubling** (0.15 to 0.5): differences of ±5 %. 5 steps and 0.25 are fine, and `PALFA` is no longer needed.
* **The safeguard** "accept if half the step does not help" never acted. Not needed.

## Sediment and contaminants

Error against 1/32 of the step in `change-cm-history`, with the corrections of [document 8](08_link_contaminants.md):

| | Steps | Mean fine sediment | Peak of all sediment | Mean contaminant |
|:--|---:|---:|---:|---:|
| Now | 537 | **+21 %** | −14 % | +3.8 % |
| Factor 1 | 419 | **+19 %** | −9 % | +4.8 % |
| Factor 0.5 | 943 | +3 % | −6 % | +2.4 % |
| Factor 1 and a target of 5 % for sediment in channels | 941 | +5 % | −8 % | +1.1 % |
| Factor 0.25 | 2489 | 0 % | −2 % | +1.1 % |

* **The peak of all sediment** in this table is the wave at the start of the run (hour 5), not an event ([document 12](12_fine_sediment.md)).
* **A target for sediment is not better than a smaller factor** at the same cost. In `Cobres` it needs 20,000 to 29,000 instead of 2,005 steps, for the same error (−0.5 %).
* **Fine sediment is the least accurate result of the program:** +29 % in `Aire…AllOptions` now, +67 % with factor 1, +34 % with factor 0.5. In `Cobres`, which has no banks, it is −0.7 %.
* **Cause: run-on at the banks**, now proven ([document 12](12_fine_sediment.md)). With a better coupling and the error control, the error is −2 % in `change-cm-history` and −8 % in `Aire…AllOptions`.
* **Consequence:** use factor 0.5 in models with sediment until the infiltration of run-on is corrected (document 12).

## The iterations

| Iteration | Tolerance now | Needed |
|:----------|:--------------|:-------|
| Soil column and global iteration (`VSCOLM`, `VSSIM`) | 10⁻⁴ m | Keep. 10⁻³, 10⁻⁵ and 10⁻⁶ m give the same discharge in four models. With the mixed form, every column converges |
| Flow correction (`OCFIX`) | 10⁻⁵ m, repeats the step | Keep |
| Confluences (`OCNODE`), contaminants (`SNL3`, `SLVCLM`), nitrate | Reported or not, step accepted | Report a failure, see [question 2 of the first series](../questions_01/02_iteration_limits.md) |

## Settings

Optional record in the frame file after `FR21`, read only if its heading is there. Without it, the defaults apply.

```
:FR21a  ERROR CONTROL: overall, channels, land, soil (1 = default, smaller = more accurate)
    1.0    1.0    1.0    1.0
```

| Value | Meaning |
|:------|:--------|
| Overall | Multiplies all three. Allowed 0.05 to 20. **0 switches the error control off:** control as now, with `PMAX`, `PALFA` and the soft start |
| Channels, land, soil | Multiply one target. Allowed 0.05 to 20 |

* **Product, not sum:** the target for channels is 2.5 mm · overall · channels.
* **`PMAX`** stays as an additional limit if the user sets it in a model with this record. Without the record it is ignored, with a message, because the values in existing models (0.2 to 5 mm) were chosen for the old control.
* **`TMAX`** can be larger than today. With 2 h instead of 1 h, `Cobres` needs 1392 instead of 2005 steps at the same error, and `dunsop` with factor 0.5 gets better results with fewer steps.
  `Aire…simple` gets worse (8·10⁻⁵ → 3·10⁻⁴), because evapotranspiration is not part of the estimate.
* **Alternative:** a file of its own (YAML, like the ZQ connections). Clearer with many settings, too much for four numbers.

**Output:** at the end of the PRI file: steps, repeats by reason, steps accepted above the target, and the largest ratio of each component. Step log as proposed in [question 1 of the first series](../questions_01/01_step_log_levels.md).

## What the control does not see

| Error | Size | Remedy |
|:------|:-----|:-------|
| Run-on that infiltrates one step late | The main error of models with banks | Correct the coupling |
| Canopy and evapotranspiration held constant in a step | Transpiration up to 12 mm of 500 (`reservoir-step1…`), depends on `TMAX` | Later |
| Rain is averaged over the step | None if `TMAX` is not longer than the rain interval | Message at the start if it is |

## Plan

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Module `mod_step_error` in `driver/`: rates, the three ratios, state for the hotstart file. Unit test with an equation with known solution | No |
| 2 | `mod_time_control`: takes the ratio, rejects, doubles. Start of the run ([document 3](03_low_start.md)). Unit tests | No |
| 3 | Record `FR21a`, checks, output, manuals | No |
| 4 | Switch on as default, new baselines, both compilers | **Yes, all models** |
| 5 | `check_step_convergence.py`: factors 1, 0.5, 0.25 for the real models, prints errors and steps. Permanent test that the control works | – |

## To decide

1. Default on for all models (recommended), or only with the record?
2. Factor 1 at the accuracy of now with fewer steps (recommended), or factor 0.5 with the steps of now and 24 % less error?
3. `PMAX`: ignore it in old files as described (recommended), or keep it as an additional limit everywhere?

## How it was tested

* Prototype outside the repository, state `69761c8`, gfortran Release. Mixed form with all safeguards; corrections of channel evaporation and contaminants.
* References: 1/16 of `TMAX` and `PMAX` (`Cobres`, `Slapton`, `change-cm-history`, `Aire…simple`), 1/8 for the others; tolerance 10⁻⁶ m. The references with 1/32 differ from those with 1/16 by a 1−NSE of 2·10⁻⁵ at most.
* A reference has the error of the run-on as well, only smaller. So all errors against it are slightly too low.
* Not tested: ifx, Windows, hotstart, snow with the energy budget.
