# Basis: Mixed form of the soil water equation

Not one of your questions, but the basis for document 1 and 5. Proposed in [question 11 of the first series](../questions_01/11_column_flip_flop.md), not implemented yet. It was built again for
this series and tested with all real models.

## Answer

* **Do it before the error control.** The balance then closes to 0.01 mm, except 0.17 mm in `foston100m` (now 177 mm) and −0.1 mm in `dano100m` (now 123 mm, [document 2](02_long_examples.md)), and no column stays without a solution.
* **No model stops, and none needs notably more steps.** The large reservoir models need 7 % fewer.
* **It costs run time:** 15 % on average in the prototype (1 to 41 %), probably because every column is evaluated once more at the end. The first series expected no cost; that was wrong. Worth a look with a profiler.
* **Open point of the last series, the elastic storage: option A results by itself.** θ comes from the soil table, so unsaturated cells have no elastic storage. Recommended.
* **The old form can stay as an option** with little effort, see below.
* **Without the mixed form, the error control makes the balance worse:** −47 instead of −18 mm in `reservoir-step1-standard`.

## What is the mixed form?

**In one sentence:** the soil water equation has water content θ and pressure head ψ in it; the mixed form computes the **stored** water from θ and the **flow** from ψ, while SHETRAN now computes both from ψ.

**The equation** (Richards) says that the water in a cell changes by what flows in and out:

```text
∂θ/∂t = ∂/∂z [ K(ψ) · (∂ψ/∂z + 1) ] + sources
```

It has two unknowns, connected by the soil curve θ(ψ). There are two ways to solve it for ψ:

| | Head form (**now**) | **Mixed form** |
|:--|:--|:--|
| Change of storage in a step | η(ψ) · (ψ − ψⁿ), with η = slope of the soil curve (+ elastic storage) | θ(ψ) − θ(ψⁿ), both read from the soil curve (+ elastic storage, only where saturated) |
| Meaning | Estimates the change with **one slope** | Takes the **difference** of the two water contents |
| Flow between cells | From ψ | From ψ, the same |
| Is water conserved? | Only if the soil curve were a straight line | Always, if the iteration converges |

**Example:** silt loam of `dano100m`, a cell of 0.1 m, drying in one step:

| ψ at start → end | Water that leaves the cell according to θ | According to the head form | Error |
|:--|---:|---:|---:|
| −0.5 → −2 m | 7.75 mm | 7.15 mm | 0.6 mm |
| −2 → −8 m | 13.6 mm | 6.4 mm | 7.2 mm |

The water content is always updated from the soil curve. But the flows were calculated with the other number. The difference appears or disappears without any flow. This is the "created water" in these documents.

**There are two sources of this error:**

* **The slope changes within the step.** Shorter steps make it smaller.
* **Elastic storage.** η contains S<sub>s</sub>·θ/θ<sub>s</sub>, the water from compressing soil and water. θ does not contain it. For saturated ground, this is right. In dry soil, where ψ falls to −150 m, it releases water that never was there,
  and shorter steps do not help. In `dano100m`, this is about **57 of the 123 mm**.

**How it is solved:** the same Newton iteration as now. In each iteration, the unknown θ is replaced by its value from the last iteration plus slope times change:

```text
θ(new) ≈ θ(last) + η(last) · [ψ(new) − ψ(last)]
```

η only points the way to the solution. When the iteration has converged, the last term is zero and the exact θ remains. This is the method of Celia, Bouloutas and Zarba (1990), and HYDRUS uses it too.

**What it is not:**

* Not a new equation, no new parameters and no change of the input files.
* Not more accurate in time by itself. It conserves water, but a long step is still a rough one.
* Not the iteration between surface and subsurface. This is a separate subject ([document 12](12_fine_sediment.md)).

**Why it needs safeguards:** the head form always finds some solution, because its errors go into the balance. The mixed form has to find the right one. At kinks of the soil curve, the iteration can jump back and forth. Parts 3 to 7 below prevent this.

## Result

Balance error without the water that is in the channels at the start ([document 5](05_water_balance.md)):

| Model | Balance error [mm], now → mixed | Columns without solution, now → mixed | Steps + repeats, now → mixed | Discharge |
|:------|:--|:--|:--|---:|
| **`foston100m`** | **+177.3 → +0.17** | 51716 → 0 | 1962 + 40 → 1868 + 27 | **−7.8 %** |
| `reservoir-step1-standard` | −17.8 → 0.00 | 268653 → 0 | 154547 + 1365 → 143213 + 0 | +0.2 % |
| `reservoir-step2-lakes` | −18.2 → 0.00 | 270986 → 1 | 154661 + 1404 → 142919 + 0 | +0.2 % |
| `reservoir-ZQmodule-example` | −20.4 → 0.00 | 296250 → 1 | 172551 + 1531 → 159674 + 4 | +0.2 % |
| `Aire…AllOptions-withdates` | +8.1 → −0.01 | 13753 → 0 | 19304 + 8 → 19282 + 0 | −0.7 % |
| `Slapton-3D-1year-nitrate` | −5.2 → +0.01 | 2901 → 0 | 8840 → 8840 | +0.2 % |
| `Slapton` | −2.2 → 0.00 | 3097 → 0 | 807 + 1 → 805 + 0 | +0.1 % |
| `dunsop` | +1.7 → 0.00 | 12946 → 0 | 1702 → 1702 | −0.5 % |
| `change-cm-history` | +0.9 → −0.01 | 1947 → 0 | 537 + 2 → 537 + 0 | −0.1 % |
| `38014-100m-SurfaceErrors` | +0.9 → 0.00 | 56899 → 0 | 10368 + 97 → 10459 + 108 | 0.0 % |
| `Cobres` | +0.06 → 0.00 | 3362 → 0 | 2152 → 2152 | −0.2 % |
| `Aire…simple` | +0.03 → 0.00 | 2391 → 0 | 9370 → 9370 | −0.1 % |

* **The hydrograph hardly changes** (1−NSE against now: below 4·10⁻⁴), except in `foston100m` (9·10⁻³).
* **The sums hide more than they show.** The absolute errors over all columns and steps are 1025 mm now in `reservoir-step1-standard`, and 0.003 mm with the mixed form.
* **Transpiration** falls by 5 mm of 500 in the reservoir models and by 108 of 824 mm in the dry `dano100m`, because the plants can no longer use water that does not exist.

## The package

All parts are needed. The mixed form alone stopped four models in the first series.

| # | Part | Where |
|:--|:-----|:------|
| 1 | Storage (θ − θⁿ)·Δz/Δt instead of η·(ψ − ψⁿ)·Δz/Δt. η only in the matrix, as the slope of the table | `VSCOLM`, `VSFUNC` |
| 2 | dK/dψ as the slope of the same table | `VSFUNC` |
| 3 | Limit ψ to the table while iterating | `VSCOLM` |
| 4 | Backtracking: halve the change while the error grows, 8 times at most | `VSCOLM` |
| 5 | Converged if Δψ ≤ 10⁻⁴ m, or if unsaturated and Δθ ≤ 10⁻⁶. In the global iteration too | `VSCOLM`, `VSSIM` |
| 6 | One more evaluation with the final ψ, so that θ and the flows belong together | `VSCOLM` |
| 7 | A column without solution is a failure: repeat the step with half the length | `VSSIM` |
| 8 | Roots and soil evaporation: at most 90 % of θ − θ<sub>r</sub> per step, and the reduced value goes to the balance | `ET` |
| 9 | θ from ψ before the first step | `VSIN` |

About 120 lines. Parts 6 and 9 are new since the first series.

## Keep the old form as an option?

> *How complex is it to still retain the old one as an option (default: old one off)?*

**Simple: one logical value, asked at about 8 places, and no extra run time.** The prototype works like this already. With the old form selected, its output is bit-identical to the present code (4 models).

| Where | New | Old |
|:--|:--|:--|
| `VSFUNC`: slopes of θ and K | From the table segment | From the separate tables |
| `VSCOLM`: storage term | θ − θⁿ | η·(ψ − ψⁿ) |
| `VSCOLM`: backtracking, limit of ψ, tolerance, last evaluation | On | Off |
| `VSSIM`: tolerance; column without solution | Repeat the step | Accept with a message, as now |
| `ET`: limit for roots and evaporation | On | Off |

* **One logical value for all of them,** not one per line. The parts only work together.
* **Setting:** an optional record in the VSD file, read only if its heading is there, as `FR21a` in [document 1](01_error_control.md):

```
:VS04a  OLD STORAGE TERM (T = head form, only for comparison, creates water; default F)
      F
```

* **θ at the start** is corrected in both forms, because the old value is simply wrong.

**What it costs in the long run:**

* The old form can only work with "accept a column without solution". So this path in `VSSIM` and its messages have to stay.
* The tables for η (`VSPETA`, `VSPDET`) have to stay.
* One example has to run with the old form in every test, otherwise it breaks without notice.
* Error control with the old form creates up to 47 mm of water. Not blocked, but a warning in the PRI file.

**Recommended: yes, with an end date.** Keep it for one release, write in the manual that it is for comparison only, then remove it.

## Plan

| Step | Content | Check |
|:-----|:--------|:------|
| 1 | Water balance at the end ([document 5](05_water_balance.md)) | Shows the errors of today |
| 2 | Parts 1 to 9, unit test with one column and the steep soil of `reservoir-step1-standard` | Balance error < 0.01 mm in all real models, except `foston100m` |
| 3 | Derivatives of `VSBC`, `VSSPR`, `VSWELL`: wrong sign, missing terms (first series). Factor for prescribed outflow from dry soil ([question 15](../questions_02/15_over_extraction.md)) | New small models |
| 4 | Switch for the old form, with one example that uses it | Output identical to the version before |
| 5 | New baselines, both compilers | – |

## To decide

1. May the results of all models change? Discharge: `foston100m` −8 %, `dano100m` −2 %, all others less than 1 %. Transpiration: `dano100m` −13 %.
2. Elastic storage only under pressure (option A)? Recommended: **yes**.
3. Old form as an option for one release? Recommended: **yes**.

## How it was tested

Prototype as in document 1, all 12 real models, current time step control, gfortran. Not tested: ifx, prescribed head at the side, prescribed outflow from dry soil, hotstart. The remaining 0.17 mm in
`foston100m` were not examined.
