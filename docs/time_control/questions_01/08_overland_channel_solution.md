# Question 8: Overland and channel flow is solved once per step, without iteration

> *"The overland and channel flow is still solved once per step, without iteration": please analyse, explain and make recommendations.*

## Answer

* **It is a valid method**, not a shortcut that is wrong: a linearly implicit Euler step, which is the first iteration of Newton's method. It is
  stable, and it conserves water up to a small term.
* **Iterating does not improve the results.** With up to 10 iterations per step, 1−NSE changes by at most 15 %, in both directions. Halving the step
  reduces it by a factor of 1.7 to 4 in five of six models.
* **The larger errors come from elsewhere:** the length of the step itself, and the fact that subsurface and surface are solved one after the other.
* **The splitting has a visible effect** in cells where run-on infiltrates: the water depth there is proportional to the step. With bank elements this
  also matters for infiltration and contaminants ([document 10](10_run_on_infiltration.md)).
* **Recommendation:** do not iterate the overland and channel flow. Control the error through the step ([question 4](04_error_control.md)), and use
  the residual of the linear solution as a cheap check.

## What the code does

`OCSIM` (`OCmod.f90`) solves the diffusive wave equation for the water levels z of all elements at the same time:

```text
A(z) dz/dt = sum of the flows Q(z, z of the neighbours) + sources
```

| Step | Content |
|:-----|:--------|
| 1 | Flows Q and their derivatives ∂Q/∂z at the **old** levels (`OCQDQ`) |
| 2 | One linear system for the changes of all levels: (A/Δt − ∂Q/∂z)·Δz = Q(old) + sources (`OCABC`, block elimination by rows) |
| 3 | New levels = old + Δz, new flows = Q(old) + ∂Q/∂z·Δz |
| 4 | Correction of negative depths and flows (`OCFIX`). Too large a correction rejects the step (1024, 1030, 1060) |

A full implicit solution would go back to 1 with the new levels until nothing changes. The code stops after the first round. What is lost:

| Simplification | Consequence |
|:---------------|:------------|
| Q is linear in z within the step | The flow used in the balance is not exactly Q of the new level. **No water is lost**, because the same flow leaves one element and enters the other |
| Width of the channel is that of the old level | The volume at the new level is not exactly the inflow. For a channel that gets wider upwards, the error always **creates** water |
| Exchange with the subsurface, infiltration, rain and evaporation are fixed before | Sources do not react to the new level. First-order error, the same for every solver of step 2 |

Only the water level at a confluence of links is iterated (`OCNODE`), see [question 2](02_iteration_limits.md).

## How large is the error?

**Residual.** After each step, the flows were calculated again from the new levels and compared with the flows used (sum over all links, relative):

| Model | Median | 90 % of steps below | 99 % of steps below | Water created by the channel width |
|:------|---:|---:|---:|:---|
| `Cobres` | 0.05 % | 0.3 % | 1.4 % | 27 600 m³, 0.06 % of the discharge |
| `Slapton` | 0.001 % | 0.09 % | 1.9 % | 37 m³, 0.02 % |
| `Aire_at_Kildwick_Bridge-simple` | 0.002 % | 0.007 % | 0.06 % | 0 (rectangular channels) |
| `dunsop` | 0.01 % | 0.2 % | 1.2 % | 0 |
| `foston100m` | 0.03 % | 0.1 % | 1.3 % | 0 |

Single steps have much larger values, mostly where a link or its neighbour is almost dry and `OCFIX` corrects the level afterwards. These are not used
here. In `dunsop`, 653 steps in which the check could not be evaluated are left out.

**Iterating.** Up to 10 iterations until the change is below 10⁻⁵ m, with the true volume of the channel:

| Model | 1−NSE, one solution | 1−NSE, iterated | 1−NSE, one solution with half the step | Peak error, one solution → iterated |
|:------|---:|---:|---:|:--|
| `Cobres` | 0.00037 | 0.00036 | 0.00019 | −1.4 % → −1.4 % |
| `Slapton` | 0.0048 | 0.0054 | 0.0014 | −1.6 % → −1.6 % |
| `Aire_at_Kildwick_Bridge-simple` | 0.000086 | 0.000086 | 0.000050 | −0.4 % → −0.4 % |
| `change-cm-history` | 0.0015 | 0.0016 | 0.0014 | +1.1 % → +1.1 % |
| `dunsop` | 0.0025 | 0.0024 | 0.0006 | −1.5 % → −1.6 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 0.00029 | 0.00031 | 0.00016 | +0.6 % → +0.6 % |

* Two iterations give the same as ten in the four models tested (`Cobres`, `Slapton`, `Aire…simple`, `dunsop`): Newton's method converges at once,
  because the first solution is already good.
* The number of steps and repeats hardly changes. **So iterating does not avoid repeats either.**
* The same with steps of 1/4: no gain (`Cobres` 1.1·10⁻⁴ in both cases).
* The run time increases: `Cobres` by about 15 %, `Aire…simple` 30 %, `dunsop` by a factor of 2.3.

Models with a ZQ table were left out, because the table lookup changes its state with each call and cannot be repeated without a change.

**Why doesn't it help?** An implicit Euler step has an error of ½·Δt²·z″ even if its equations are solved exactly. The error of the linearisation has
the same order, Δt², and is smaller here. Iterating removes only the smaller of the two. The error of the splitting between subsurface and surface
remains as well.

## The splitting: run-on that infiltrates

Order of a step: evapotranspiration, subsurface, then overland and channel flow. The subsurface can only take the water that stood on a cell at the
start of the step. In a cell where the soil could take more, all of this water infiltrates, and the overland flow brings the next portion, which waits
for one step:

```text
infiltration rate = depth at the start / step          depth at the end = run-on · step
```

Measured in `change-cm-history` (cell 118): 39.4 mm/h and 1.23 mm with a step of 1/32 h, 19.7 mm/h and 2.46 mm at the first step of 1/16 h.

| Model | Wet land cells (≥ 0.1 mm), mean | of these losing all their water in the step |
|:------|---:|---:|
| `change-cm-history` | 297 | 28 % |
| `Slapton` | 128 | 1 % |
| `Aire_at_Kildwick_Bridge-simple` | 116 | 1 % |
| `dunsop` | 1030 | < 1 % (at most 258 cells at a time) |
| `Cobres` | 24 | 0 |

A part of the waiting water flows on to the next cell before it can infiltrate, so the infiltration is too low, and the error grows with the step.
[Document 10](10_run_on_infiltration.md) quantifies this: the discharge hardly changes, but in models with bank elements and large cells 11 to 30 % of
the infiltration is missing, and contaminants can be far off. The remedy is a better coupling, not a shorter step.

## Options

| Option | Benefit | Cost | Assessment |
|:-------|:--------|:-----|:-----------|
| A. Keep one solution, control the error through the step | Reduces **all** errors, including splitting and rain | See question 4 | **Recommended** |
| B. Residual as an additional check: repeat the step if the flows of the new levels differ by more than about 5 % | Finds the rare bad steps | One more `OCQDQ` per step; the ZQ lookup must not change its state | Optional, after A |
| C. True channel volume instead of the width at the old level | Removes the created water in `Cobres` and `Slapton` | Needs iteration or a correction | Not needed: ≤ 0.06 % |
| D. Newton iteration | None measurable with the current control. With the error control in `change-cm-history`, 40 % fewer steps in one of three tests, no difference in the other two | Run time, ZQ lookup must be changed | Not recommended |
| E. Second-order method (e.g. TR-BDF2 or two-stage Rosenbrock) | Fewer steps for the same accuracy in theory | New solver; the splitting stays first order and limits the gain | Not now |
| F. Iterate **between** subsurface and surface | Removes the splitting error | At least doubles the cost of the most expensive part (subsurface) | Too expensive in general. A cheaper correction is in [document 10](10_run_on_infiltration.md) |

**One fix is worth it in any case:** `get_ZQTable_value` (`ZQmod.f90:414`) changes the active column of the table (`zcol`) during the lookup. A second
call in the same step can give another result. The choice of the column should be made once, at the start of the step. This is needed for B, D and F,
and it makes the function safe.

## To decide

1. Agree to leave the solution of the overland and channel flow as it is, and to work on the error control instead?
2. Separate the choice of the `zcol` column from the lookup?
3. The infiltration of run-on has been examined, see the decisions in [document 10](10_run_on_infiltration.md).
