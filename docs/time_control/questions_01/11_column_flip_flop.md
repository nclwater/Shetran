# Question 11: Flip-flop in the iteration of the soil column

> *"How to best deal with column boundary / saturated & unsaturated iteration flip-flop? Please argue critically, referencing how it is solved in other
> models."*

## Answer

* **The boundaries are not the cause.** Of about 690,000 column solutions that did not converge (13 models), the top boundary changed in none and a
  side boundary in four. The iteration jumps between two rows of the soil table. A change between saturated and unsaturated is only part of it, and
  only in some models.
* **It is hidden, not harmless.** The limit of 100 is even, and the cycle has a length of two. So each global iteration ends on the same one of the
  two values, the change is 0, and the step is accepted without a message. With a limit of 99, `Slapton`, `Cobres`, `change-cm-history` and both new
  reservoir models stop.
* **The larger error is next to it.** The storage term η·Δψ does not conserve water. In `foston100m`, the solver **creates 179 mm** of water in 60
  days, 11 % of the discharge. The cycles themselves cause at most 4 % of this residual.
* **The recommendation of [question 2](02_iteration_limits.md) is withdrawn.** Interpolating η removes the cycles, but the water balance gets worse in
  seven of eight models, and the results converge to a wrong solution with fine steps.
* **Recommended: a package, not one line.** Mixed form of the equation (water content θ), a derivative of K that fits the table, backtracking, a
  tolerance in θ for unsaturated cells, and sinks limited to the available water. In the prototype, all 14 models run. The balance closes, and the
  water flow is not slower.
* **The mixed form alone is not enough.** It stops four models that run today: the three reservoir models and `38014-100m-SurfaceErrors`.

> **Added later:** why `foston100m` is so much worse is explained in [question 13 of the second series](../questions_02/13_foston_balance.md). The model
> drains 1350 mm from a saturated start, and most of the 179 mm is elastic storage (S<sub>s</sub>) in unsaturated cells, which θ does not contain. The mixed form
> removes this term; whether it should be kept must be decided first.

## What can flip?

| Candidate | In SHETRAN | Observed |
|:----------|:-----------|:---------|
| **Top boundary**: limited by water or by soil | `VSUPPR` takes the smaller of the two flows in **every** iteration. The flow is continuous, only its slope has a kink | Never |
| **Side boundary**: bank to channel, seepage | `VSSAI`: flow is 0 at equal levels, so it is continuous too | 4 columns in `38014-100m-SurfaceErrors` |
| **Saturated / unsaturated** | η changes from the soil value to `VSPSS` at ψ = 0.25 and 0.5 m | A cell of the column changes the sign of ψ in 0 to 2 % of the failures in eight models, and in 8 to 33 % in both `Aire` models, `change-cm-history` and `38014…`. The row of the table changes there as well |
| **Row of the soil table** | η is a step function (`CETA = VSPETA(JHI)`, `VSmod.f90:2347`) | In more than 99 % |

So SHETRAN already has the better kind of boundary. A flag that is switched between "flow" and "head" would be a step back, see below.

## Why it stays hidden

| | Limit 100 (now) | Limit 99 |
|:--|:--|:--|
| Column at the end of global iteration 1, 2, 3 … | value A, A, A … | A, B, A … |
| Change between global iterations | 0: "converged" | The size of the jump: 1039, step repeated |
| `Slapton` | Runs | Stops at 0 h (1073) |
| `change-cm-history` | Runs | Stops at 0.04 h |
| `Cobres` | Runs | Stops at 128 h |
| `reservoir-step1-standard`, `reservoir-step2-lakes` | Run | Stop |
| `dunsop` | Runs, 1702 steps | Runs, **35070** steps |

Accepted steps with at least one such column: `foston100m` 87 %, `38014-100m-SurfaceErrors` 71 %, `dunsop` 67 %, `Slapton` 58 %, `change-cm-history`
50 %, `reservoir-step1-standard` 39 %, `Aire…AllOptions` 19 %, `Cobres` 16 %, `Aire…simple` 10 %. The convergence test of the global iteration
therefore says nothing about these columns.

## The error behind it: the storage term

The code balances `η(ψ)·(ψ − ψⁿ)` against the flows (`VSINTC`, `VSmod.f90:2874`), but afterwards takes θ from the table. The two do not agree. The
difference is water that appears or disappears.

| Model | Net error of the balance now [mm] | Sum of absolute values now [mm] | Interpolated η | Mixed form | Discharge [mm] |
|:------|---:|---:|---:|---:|---:|
| **`foston100m`** | **+179.8** | 192.7 | – | 0.06 | 1669 |
| `reservoir-step1-standard` | −17.8 | **760.7** | 877 | 2.8 ¹ | 14477 |
| `reservoir-step2-lakes` | −18.3 | 753.9 | 842 | 1.5 ¹ | 13090 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | +8.1 | 89.3 | – | 0.12 | 1224 |
| `Slapton-3D-1year-nitrate` | −5.2 | 17.0 | – | 0.02 | 1187 |
| `Slapton` | −2.2 | 4.3 | 14.7 | 0.014 | 193 |
| `dunsop` | +1.7 | 5.4 | 10.8 | 0.010 | 199 |
| `change-cm-history` | +0.8 | 2.1 | 7.3 | 0.004 | 87 |
| `38014-100m-SurfaceErrors` | +1.0 | 23.9 | – | 0.8 ² | 477 |
| `Cobres` | +0.1 | 4.6 | 6.5 | 0.0001 | 71 |
| `Aire_at_Kildwick_Bridge-simple` | +0.03 | 11.8 | 11.4 | 0.003 | 389 |

Positive: the solver creates water. "Sum of absolute values": over all elements and steps, so errors do not cancel. ¹ With the safeguards below,
without the limit of the sinks. ² With all safeguards; the rest is the reduced uptake (recommendation 4).

* **Independent check:** the error of the balance table in the output (rain − outputs − change of storage) is the same number with the opposite sign,
  in every model. So users can see it today: in `foston100m` the table does not close by 177 mm.
* **The results change.** `foston100m`: discharge 1669 → 1538 mm (−7.8 %). The other models: at most 0.5 %.
* **Short steps do not help:** in `dunsop`, the absolute error is 5.4 mm with the current step and 5.2 mm with 1/8 of it.
* **Convergence.** 1−NSE with 1/8 of the step against the mixed form with 1/8 and a tolerance of 10⁻⁶ m:

| Model | As now | Interpolated η | Error of the step itself (mixed form, full step) |
|:------|---:|---:|---:|
| `dunsop` | 7·10⁻⁵ | **9·10⁻⁴**, volume +1.1 % | 2.3·10⁻³ |
| `change-cm-history` | 2·10⁻⁵ | **5·10⁻⁴**, volume −0.7 % | 1.5·10⁻³ |
| `Slapton` | 8·10⁻⁶ | **2·10⁻⁴** | 4.4·10⁻³ |
| `Cobres` | 6·10⁻⁵ | 6·10⁻⁵ | 3.2·10⁻⁴ |

At the normal step, the three forms give nearly the same accuracy of the discharge. The mixed form is needed for the water balance and as a sound
reference, not for a better hydrograph.

## How other models do it

| Model | Boundary | Storage and saturation | Convergence |
|:------|:---------|:-----------------------|:------------|
| **HYDRUS-1D** [1] | Switches a flag between flow and head (`KodTop`) | Mixed form of Celia et al. [2] | Tolerance in **θ for unsaturated and in head for saturated** nodes. Above the maximum (typically 20 iterations): Δt/3 and restart |
| **SWAP** [3] | Decision procedure in **every iteration**, from the available water and the free pore volume. Extra condition for outflow above K<sub>sat</sub> | Mixed form | Tolerance in θ for unsaturated nodes since 1994 (after Huang et al. 1996): fewer iterations and more robust. More than 6 iterations: Δt/3 and restart |
| **Forsyth et al.** [4] | – | Changes the primary variable (saturation ↔ pressure) for each cell. They report **the same flip-flop** and cure it with two different switching points (0.99 and 0.89): a hysteresis | Full Newton with a consistent derivative |
| **MODFLOW-NWT** [5] | Smoothed functions, so there is no kink | Smoothed at dry and full cells. Prescribed pumping is **reduced smoothly before a cell runs dry** | Newton with under-relaxation and **backtracking** |
| **ParFlow** [6] | Surface water is part of the top cell: one equation, nothing to switch | One continuous function of ψ | Newton–Krylov with line search |
| **Casulli & Zanolli** [7] (abstract only) | – | θ(ψ) split into two monotone parts, two nested Newton loops | Convergence is proven for any step |

Four ideas come up again and again:

| Idea | Critical view | For SHETRAN |
|:-----|:--------------|:------------|
| **Switch flags** with rules (HYDRUS, SWAP) | Needs an extra rule for each special case. The switch is itself a source of cycles | No. `VSUPPR` and `VSSAI` already use continuous functions |
| **Hysteresis or change of variable** (Forsyth) | Good for very dry soil. Changes every equation of the solver and all couplings | No, too large for the benefit |
| **Smoothing** (MODFLOW-NWT) | Makes Newton work, but changes the soil. Every smoothing length is another parameter | Not needed: with θ from the table, the residual is continuous |
| **Mixed form and safeguarded Newton** (Celia, ParFlow, MODFLOW-NWT) | Conserves water by construction. Needs safeguards, otherwise less robust than now (next section) | **Yes** |

**Relaxation alone** (damping, as often done against flip-flop) is not a solution here. With η as now it still leaves 599 of 3364 unfinished columns
in `Cobres` and needs 20 to 39 % more steps, with the same balance error. Where the residual has a jump, there is no solution to converge to.

## The mixed form alone is not enough

It stops `reservoir-step1-standard`, `reservoir-step2-lakes` and `38014-100m-SurfaceErrors`. The reservoir models have a very steep soil (type 2: van
Genuchten n = 5). Each safeguard removes one cause:

| Cause | Safeguard | Effect in `reservoir-step1-standard` |
|:------|:----------|:------------------------------------|
| Newton steps that are too long: ψ leaves the table, fatal error 1035 **inside** the iteration | Limit ψ to the table while iterating. **Backtracking**: halve the change as long as the residual grows | Without it: stops at 1936 h |
| dK/dψ is 0 for van Genuchten soils and does not fit the final K curve for the others (`VSmod.f90:4872`, loop `dsatg_loop`) | Slope between the two rows of the table | Unfinished columns 1225 → 0 |
| Tolerance of 10⁻⁴ m also at ψ = −1500 m, where this is no measurable amount of water | Unsaturated: Δθ ≤ 10⁻⁶ **or** Δψ ≤ 10⁻⁴ m. Saturated: Δψ as now | Absolute tolerance: stops at about 1600 h. Relative to ψ: stops at 4057 h |
| **Root uptake above the available water.** It is fixed before the iteration. In 10 % of the cell solutions with uptake it is more than the soil holds above θ<sub>r</sub>. Then no solution exists | Limit the sink to the available water | Unfinished columns 6177 → 0 |

The last one shows why the current form is so robust: it takes water that is not there. In `reservoir-step1-standard`, about 10 mm in 6.8 years are
affected.

**Result with all safeguards:**

| Model | Unfinished columns, now → package | Steps | Iterations per column | Run time of the whole model [s] |
|:------|:--|:--|:--|:--|
| `reservoir-step1-standard` | 267600 → 0 | 154349 → 143212 | 1.78 → 1.41 | 163 → 107 |
| `reservoir-step2-lakes` | 272686 → 3 | 154803 → 142916 | 1.79 → 1.41 | 189 → 106 |
| `dunsop` | 12936 → 346 | 1702 → 1702 | 1.62 → 1.49 | 79 → 47 |
| `Cobres` | 3364 → 0 | 2152 → 2152 | 2.04 → 1.56 | 14 → 6 |
| `Slapton` | 3100 → 0 | 807 → 805 | 1.98 → 1.54 | 16 → 11 |
| `Aire_at_Kildwick_Bridge-simple` | 2391 → 2 | 9370 → 9370 | 1.44 → 1.45 | 13 → 8 |
| `change-cm-history` | 1947 → 0 | 537 → 537 | 1.73 → 1.54 | 13 → 8 |
| `foston100m` | 51723 → 0 | 1962 + 40 repeats → 1868 + 27 | 1.85 → 1.64 | 425 → 217 |
| `38014-100m-SurfaceErrors` | 56874 → 10 | 10368 + 97 → 10443 + 106 | 1.62 → 1.51 | 470 → 294 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 13750 → 0 | 19304 + 8 → 19282 + 0 | 1.48 → 1.42 | 247 → 118 |
| `Slapton-3D-1year-nitrate` | 2903 → 0 | 8840 → 8840 | 1.44 → 1.40 | 191 → 101 |
| `reservoir-ZQmodule-example` | 294243 → 3 | 172099 + 1463 → 159724 + 2 | 1.79 → 1.42 | 130 → 110 |

Run times are from a busy machine with different load, so only the direction is meaningful. The iterations per column are the better measure.

In no model does an accepted step contain an unfinished column. The few that remain (346 in `dunsop`) are in early global iterations.
The discharge is the same as with the mixed form alone, where that runs.

`reservoir-ZQmodule-example` was run last and is not in the numbers further up:

* The mixed form **without** safeguards stops at 632 h with error 1074 (level above the sluice table).
* With the package, the discharge changes by +0.2 % (14406 → 14439 mm), its highest hourly value from 80.8 to 83.1 m³/s, and the largest difference
  in one hour is 3.5 m³/s.
* Net error of the balance: −10 mm now, +20 mm with the package, out of 19670 mm of rain (the well takes 788 mm). Up to 17 mm of it can be the
  limited sinks (recommendation 4). The rest was not examined.

## Recommendation

1. **Do not interpolate η.** Implement the mixed form **together with** all safeguards of the table above, as one change with its own validation.
2. **An unfinished column is not converged**, whatever the change between the global iterations is. Reject the step (`time_report_failure`). Only
   after item 1: before, several models would stop.
3. Use an **odd** iteration limit, so that a cycle can never again look like convergence. With 25 instead of 100, a failure is also cheaper.
4. **Give the reduced uptake back to the ET module**, so that `ERUZ`/`ESOILA` and the balance table use the real value. Without this, the balance has
   a small error with the opposite sign (9.8 mm in `reservoir-step1-standard`).
5. **Scale the tolerance with the step** if steps become much shorter than now (error control, question 4). In `Aire…simple` with 1/8 of the step, the
   tolerance of 10⁻⁴ m adds up to 1.4 mm; with 10⁻⁶ m it is 0.0002 mm.
6. Correct three derivatives in the same change, because Newton depends on them:
   * `VSBC` (`VSmod.f90:605`, prescribed head at the side): the sign of `KDUM*AOL` is wrong, compare `VSSAI` (`:4231`). No example uses it.
   * `VSSPR` (springs, `:5090`): the main term `CCS·CKR` is missing.
   * `VSWELL` (`:5289`): no derivative at all.
7. Until then, **report the net balance error** at the end of the run. It costs nothing and makes cases like `foston100m` visible.

**Not recommended now:** surface and soil in one equation as in ParFlow. It would also solve the late infiltration of run-on
([question 10](10_run_on_infiltration.md)), but it is a new solver.

## Work plan

| Step | Content | Check |
|:-----|:--------|:------|
| 1 | Count unfinished columns in accepted steps and the net balance error, show both in the summary | Results unchanged |
| 2 | Mixed form, table slope of K, limit of ψ, backtracking, tolerance in θ | All examples run; balance error below 0.1 mm; unit test of one column with the soil of `reservoir-step1-standard` |
| 3 | Limit of the sinks, returned to ET | Balance table closes |
| 4 | Unfinished column rejects the step; odd limit | No model needs more than a few repeats |
| 5 | Derivatives of `VSBC`, `VSSPR`, `VSWELL` | Small models with a side head, a spring and a well (do not exist yet) |
| 6 | New baselines, together with the other changes of results | – |

## To decide

1. May the results of all models change for this (`foston100m`: −7.8 % discharge)?
2. Before or after the infiltration of run-on (question 10)? Recommended: before, because then the balance can be used as a check.

## Not clear

* In `change-cm-history` with 1/8 of the step, the mixed form **without** safeguards has one real saturated/unsaturated cycle: the lowest cell of a
  bank column jumps between ψ = +0.016 and −1.44 m. The step was accepted with an error of 80,000 m³. With backtracking it disappears.
* Why `foston100m` is so much worse than the others was not examined. It drains strongly from a wet start (storage −1347 mm, rain 172 mm).

## How it was tested

* Prototype outside the repository, with switches for each variant (state of the code: `dc424e8`, gfortran Release). With all switches off it gives
  the results of the current code.
* Balance per element and step: flows, sinks and change of θ, **before** `VSMB` corrects the flows at banks and links.
* Reference: mixed form, 1/8 of `TMAX` and `PMAX`, tolerance 10⁻⁶ m.
* Not tested: ifx, models with springs or a prescribed side head, sediment and contaminants with the package.

## References

HYDRUS, SWAP, Forsyth, MODFLOW-NWT and ParFlow were read in the original for this document, [7] only as an abstract. [2] is cited through [1].

1. Šimůnek et al.: The HYDRUS-1D Software Package, Version 4.17, chapter 7.
2. Celia, Bouloutas, Zarba (1990): A general mass-conservative numerical solution for the unsaturated flow equation. *Water Resources Research* 26(7).
3. Van Dam (2000): Field-scale water flow and solute transport: SWAP model concepts, parameter estimation and case studies. PhD thesis, Wageningen,
   section 5.2.
4. Forsyth, Wu, Pruess (1995): Robust numerical methods for saturated-unsaturated flow with dry initial conditions in heterogeneous media. *Advances
   in Water Resources* 18.
5. Niswonger, Panday, Ibaraki (2011): MODFLOW-NWT, A Newton formulation for MODFLOW-2005. USGS Techniques and Methods 6-A37.
6. Kollet, Maxwell (2006): Integrated surface–groundwater flow modeling: A free-surface overland flow boundary condition in a parallel groundwater
   flow model. *Advances in Water Resources* 29.
7. Casulli, Zanolli (2010): A nested Newton-type algorithm for finite volume methods solving Richards' equation in mixed form. *SIAM Journal on
   Scientific Computing* 32.
