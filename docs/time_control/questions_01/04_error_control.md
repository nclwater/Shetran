# Question 4: Proposal for a time step controlled by an error estimate

> *Proposal for error estimate controlled time step control?*

> **Note:** the runs here use the interpolated storage coefficient of question 2. [Question 11](11_column_flip_flop.md) shows that its solution differs
> from the correct one by a 1−NSE of up to 9·10⁻⁴ even with fine steps. Comparisons between the variants stay valid, because all have the same error.
> The numbers should be repeated with the mixed form before anything is decided on small differences.

## Answer

**It works with moderate tolerances and is recommended as the next larger step, first as an option.** A prototype estimates the error of each step
from two rates of change that are already known, rejects steps with too large an error, and doubles the step if the error is small. It replaces three
separate rules: `PMAX`, the soft start and the limit on the level change.

* **Less work for the same accuracy:** in five of seven models it needs 14 to 46 % fewer computed steps than the current control would need for the
  same error. This depends on the tolerance, see the results.
* **One moderate setting (F = 0.5) works in all seven models.** `PMAX` has to be chosen for each model, and a wrong value costs either accuracy or run
  time.
* **A tighter setting is not safe yet.** With F = 0.2, `reservoir-ZQmodule-example` needs six times as many steps as now. Two weak points are known
  (below). They must be solved before the method can become the default.
* **The details decide.** With the largest error of all cells as the measure, single land cells took over the control, and
  `reservoir-ZQmodule-example` needed four times as many steps. An area-weighted mean solves this.
* **Condition:** the storage coefficient must be interpolated first ([question 2](02_iteration_limits.md)). Without it, the solution does not converge
  with the step, and an error estimate has no sound basis.

## The estimate

SHETRAN uses the implicit Euler method. Its error in one step is ½·Δt²·y″. The second derivative follows from the rates of change of this step and of
the one before:

```text
rate(n) = (y(n) − y(n−1)) / Δt(n)
error   = Δt(n)² / (Δt(n) + Δt(n−1)) · |rate(n) − rate(n−1)|        (= ½·Δt·|difference of the rates| for equal steps)
```

The prototype used the simple form ½·Δt·|difference| for all steps. The form above is correct for unequal steps as well and should be used in the
code. The estimate needs no additional solution, only one stored rate per value. The method is standard for the Richards equation (e.g. Kavetski et
al. 2001).

| Value y | Where | Tolerance in the prototype (times a common factor F) |
|:--------|:------|:----------|
| Water level | Channels | 5 mm |
| Water depth | Land | 0.5 mm (better: plus 1 % of the depth, see below) |
| Water content θ | All soil cells | 0.002 |

For each of the three, the ratio error/tolerance is averaged over its elements as root mean square, weighted by area (soil: by volume). The largest of
the three ratios r decides:

| r | Action |
|:--|:-------|
| > 1 | Reject, repeat with half the step, then wait `n_wait` steps before doubling, as after every repeat |
| 0.25 to 1 | Keep the length |
| ≤ 0.25 | Double, if the longer step starts at a multiple of its length. 0.25, because the error grows with Δt² |

The limits on the iterations, the created depth and `QMAX` stay as they are. At `TMAX`/64 the step is accepted in any case and counted. **An
inaccurate step must never stop the run**, unlike a step without a solution.

## Results

All runs with interpolated storage coefficient. "Now" is the current control with `PMAX` and soft start. The error control runs have neither. Steps +
repeats, below it 1−NSE of discharge against fine steps:

| Model | Now | Now, `TMAX` and `PMAX` halved | Error control, F = 0.5 | Error control, F = 0.2 |
|:------|:--|:--|:--|:--|
| `Cobres` | 2152 + 0<br>0.00054 | 4092 + 0<br>0.00026 | 2017 + 46<br>0.00064 | 2423 + 63<br>**0.00022** |
| `Slapton` | 805 + 0<br>0.0051 | 1530 + 0<br>0.0012 | 807 + 30<br>0.0040 | 942 + 71<br>**0.0017** |
| `dunsop` | 1702 + 0<br>0.0022 | 3343 + 0<br>0.00046 | 1791 + 53<br>0.0016 | 2284 + 106<br>**0.00071** |
| `reservoir-ZQmodule-example` | 161696 + 242<br>0.0034 | 322340 + 820 ¹<br>0.00053 | 175470 + 7696<br>**0.0011** | **1054594 + 7668**<br>0.00064 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` ² | 19282 + 0<br>0.00047 | 37840 + 8 ¹<br>0.00016 | 6320 + 227<br>0.0011 | 13962 + 2086<br>**0.00039** |
| `Aire_at_Kildwick_Bridge-simple` | 9370 + 0<br>0.00006 | 18658 + 0<br>0.00002 | 8822 + 8<br>0.00011 | 8937 + 23<br>0.00010 |
| `change-cm-history` | 537 + 0<br>0.00095 | 969 + 0<br>0.00057 | 361 + 16<br>0.0012 | 1333 + 261<br>0.0010 |

¹ Without interpolated storage coefficient. ² Reference without it.

* With F = 0.5 the error is 0.3 to 2.3 times that of the current control, without `PMAX` and soft start. The number of computed steps is between 66 %
  lower and 13 % higher.
* With F = 0.2 the error is 2 to 3 times smaller than now in `Cobres`, `Slapton` and `dunsop`, for 16 to 40 % more computed steps.
* **At equal error**, compared with the current control and a smaller `TMAX` and `PMAX` (interpolated between the two runs of the table), the computed
  steps are 46 % (`Cobres`), 24 % (`Slapton`), 14 % (`dunsop`) and 26 % (`Aire…AllOptions`) fewer with F = 0.2, and 25 % fewer in
  `reservoir-ZQmodule-example` with F = 0.5.
* `Aire_at_Kildwick_Bridge-simple` is limited by `TMAX` in both cases.
* **`reservoir-ZQmodule-example` with F = 0.2 fails in practice:** six times the steps of now, and half `TMAX` with the current control is more
  accurate with a third of them.
* **`change-cm-history` does not gain** with F = 0.2: three times the computed steps for the same error.

### Two weak points with tight tolerances

**1. Run-on that infiltrates (`change-cm-history`).** The subsurface is calculated first and can take only the water that stood on the cell at the
*start* of the step. The overland flow then brings new water, which has to wait for the next step. In cells where all run-on infiltrates, the depth is
therefore run-on times step length. It is an effect of the method, not of the catchment:

| Cell 118, 27 h | Step 1/32 h | Step 1/16 h |
|:---------------|---:|---:|
| Infiltration rate [mm/h] | 39.4 | 19.7 |
| Depth at the end of the step [mm] | 1.23 | 2.46 |

Doubling the step doubles the depth at once. The estimate sees this jump as an error, rejects the longer step, and the control stays at short steps
although the solution is steady. In `change-cm-history` this state applies to 28 % of all wet land cells on average, in the other four models tested
to at most 1 %. See [question 8](08_overland_channel_solution.md) for the cause, and [document 10](10_run_on_infiltration.md) for its size and a
remedy that should come first.

**2. Lakes (`reservoir-ZQmodule-example`).** Mainly three land cells decide (211, 229, 165). Cell 211 has 4 to 14 m of water at the times examined;
the other two were not checked. A tolerance of 0.1 mm (F = 0.2) makes no sense there. With 1 % of the depth added to the tolerance on land:

| Model, F = 0.2 | Fixed tolerance | With 1 % of the depth |
|:---------------|:--|:--|
| `reservoir-ZQmodule-example` | 1054594 + 7668, 0.00064 | 392640 + 19298, 0.00056 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 13962 + 2086, 0.00039 | 9954 + 1078, 0.00044 |
| `change-cm-history` | 1333 + 261, 0.0010 | 860 + 136, 0.0010 |
| `dunsop` | 2284 + 106, 0.00071 | 2224 + 97, 0.00074 |
| `Cobres` | 2423 + 63, 0.00022 | 2382 + 58, 0.00023 |
| `Slapton` | 942 + 71, 0.0017 | 921 + 64, 0.0025 |

This is better in most models, but the reservoir model still needs more steps than with half `TMAX` for the same error. The sluice table, which jumps
between rows, is a likely reason; this was not examined.

**A safeguard is needed in any case:** if half the step does not reduce the ratio clearly (theory: to a quarter), a shorter step does not help, and
the longer one is accepted. This has not been tested.

### What did not work

| Variant | Problem |
|:--------|:--------|
| **Largest ratio of all cells** instead of the mean | A few land cells decide. `reservoir-ZQmodule-example`: 706809 + 8027 steps, driven mainly by three land cells. `change-cm-history`: 8961 + 4436 |
| No waiting after a rejection | The step doubles and is rejected in turns: one rejected step for every two accepted ones in `change-cm-history` |
| Limit on the level change without the soil (see [question 5](05_rain_limit.md)) | Errors of the infiltration are not seen |

### Limits of the estimate

* It measures the change of the solution, not a missing process. If rain starts within a step, the rain is averaged over the step before anything is
  calculated. Steps end at every multiple of `TMAX`, so with hourly rain and `TMAX` ≤ 1 h this has no effect.
* The first step has no earlier rate. The run should start with `TMAX`/32.
* A sluice with a coarse table jumps with every step length. The floor of `TMAX`/64 limits the cost.
* Sediment, contaminants and nitrate are not covered. They run after the acceptance with the same step.

## Alternatives

| Method | Cost | Assessment |
|:-------|:-----|:-----------|
| **Difference of the rates** (above) | Nearly none | Recommended |
| One full step against two half steps | 50 % more computing time (three solutions for two) | Also covers the splitting of subsurface and surface, and gives a better solution by extrapolation. Good as a **check** of the first method, too expensive for normal use |
| Limits on the change of single values (now) | None | Cannot tell a fast but steady rise (small error) from a sudden change |

## Proposed implementation

| Stage | Content | Results change? |
|:------|:--------|:--|
| 0 | Interpolated storage coefficient (question 2) and step log (question 1) | Yes, slightly / no |
| 1 | New module `mod_step_error`: stores the rates, calculates the three ratios, reports them as a value to `mod_time_control`. **Log only** | No |
| 2 | Rejection and doubling by the ratio, switched on by an input value. Rates in the hot file (version 6). Unit tests with an ordinary differential equation with a known solution | Only if switched on |
| 3 | The two weak points, safeguard, validation with all examples and both compilers | – |
| 4 | Default, only if stage 3 is successful. `PMAX`, soft start and level limit without effect, with a warning, or removed | Yes, all models |

`run_sim.f90` needs one more call after `compute_step`, before the test for a failure. Saving and restoring the state exists already.

**Input:** one number, the factor F. 0 switches the error control off. The three tolerances stay named constants. FR20 has `PMAX` and `BSOFT` as
fields that become free, but a new meaning for an old field would be dangerous for existing models. A new optional field at the end of FR20 is safer.

## To decide

1. Go ahead with stages 0 and 1? Stage 1 changes no results and shows for all models where the errors arise.
2. F = 0.5 as the first value? Its accuracy is about that of now. F = 0.2 would be 2 to 3 times better in most models, but needs a solution for the
   two weak points first.
3. Should `PMAX` stay available as an additional limit?

Reference: Kavetski, D., Binning, P., Sloan, S.W. (2001), Adaptive time stepping and error control in a mass conservative numerical solution of the
mixed form of Richards equation, *Adv. Water Resour.* 24, 595–605 (cited from memory, not checked).
