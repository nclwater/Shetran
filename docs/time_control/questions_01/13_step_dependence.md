# Question 13: Other behaviour that depends on the time step

> *"Check for time step dependent behaviour which is incorrect, like the infiltration is."*

## Answer

Every calculation with finite steps has an error that shrinks with the step. That is normal. **Incorrect** is behaviour that depends on the step for
another reason, or an error that is far larger than necessary. Five cases were found besides the infiltration of run-on:

| # | Where | Error | Size | Correction |
|:--|:------|:------|:-----|:-----------|
| **1** | **Evaporation from channels** (new) | A length is missing in the limit. The evaporation is then proportional to 1/step | 25 % (`Cobres`) and 48 % (`Aire…simple`) of the correct amount | **One factor** |
| **2** | Outflow through a (ZQ) table | The slope of the table is a constant instead of the real one | Discharge 0.61 mm with 1 h, 0.46 mm with 1/8 h | Slope from the table (known: `change-zq-derivative`) |
| **3** | Storage of the soil | Creates or destroys water, also with fine steps | Up to 179 mm | [Question 11](11_column_flip_flop.md) |
| **4** | Evapotranspiration with water on the ground | Any film of water, however thin, switches off the transpiration for the whole step | Not separable from question 10, small in the balance | With question 10 |
| **5** | Root uptake in dry soil | Fixed at the start of the step, can exceed the water in the soil | About 10 mm in 6.8 years in one model | [Question 11](11_column_flip_flop.md) |

Everything else that was tested converges with the step, at a normal rate. The largest of these normal errors are in the sediment: +8 % in the peak
and −17 % in the mean of the fine fraction between the current step and 1/8 of it.

## 1. Evaporation from channels

`run_sim.f90:372`:

```fortran
ESWA(IEL) = MIN(EPOT(IEL), ARXL(IEL)/(cellarea(IEL)*DTUZ))
```

The second value is meant as "all the water in the channel in this step". `ARXL` is the cross-section [m²] and `cellarea` the plan area [m²], so the
result has the unit 1/s and not m/s. **The length of the link is missing.** For a link of 1 km, the limit is 1000 times too low, and it applies nearly
always.

Channel evaporation over the whole run, mixed form of question 11 in all runs:

| Model | Potential [10⁵ m³] | Now: step 1 | 1/2 | 1/4 | 1/8 | With the length: step 1 | 1/8 |
|:------|---:|---:|---:|---:|---:|---:|---:|
| `Cobres` | 6.13 | 1.15 | 1.58 | 2.14 | 2.80 | **4.64** | **4.61** |
| `Aire_at_Kildwick_Bridge-simple` | 9.72 | 4.62 | 6.27 | 7.84 | 8.84 | **9.72** | **9.72** |
| `dunsop` | 0.056 | 0.054 | – | – | 0.056 | – | – |

| Model | Change of the discharge with the correction |
|:------|:---|
| `Cobres` | −0.5 mm (−0.7 %) |
| `Aire_at_Kildwick_Bridge-simple` | −1.8 mm (−0.5 %); 1−NSE against fine steps 6.4·10⁻⁵ → 2.9·10⁻⁵ |

* **The effect is small in these wet catchments.** It is larger in dry climates, with wide channels and with reservoirs that are modelled as links.
* **Do not simply remove the limit.** Then channels lose water that they do not have: `Cobres` needs 18869 steps instead of 2152.
* **What remains:** the limit does not see the inflow during the step. With the length included, this is no longer visible in the results.
* **Related, known as N6** in [`_changes_results.md`](../../code_analysis/_changes_results.md): links always use the measured potential evaporation.
  In models that calculate it from the weather data, channels do not evaporate at all.

**Correction:** `ARXL(IEL)*CLENTH(IEL)/(cellarea(IEL)*DTUZ)`. The [overview](../overview_current.md) lists this line as not dependent on the step;
this is wrong.

## 2. Outflow through a (ZQ) table

The implicit solution needs dQ/dz. The code uses a constant. The real slope is much larger, so the calculated outflow is too high, and more so with
long steps.

| Step | 1 | 1/2 | 1/4 | 1/8 |
|:-----|---:|---:|---:|---:|
| `change-zq-derivative`, discharge [mm] | 0.61 | 0.57 | 0.51 | 0.46 |
| `change-zq-interpolation`, discharge [mm] | 0.56 | 0.56 | 0.56 | 0.56 |

According to the readme of the example, the result with the right slope is 0.43 mm at any step. This is a known finding (A6) and still open. It should
come **before** the error control of question 4: that would only shorten the steps to hide the error.

`timestep-hotstart-sluice` also changes strongly with the step (peak 0.039 to 0.112 m³/s). This is no defect: its thresholds are only 3 to 11 cm apart
and the level is always close to one of them, so a small difference opens the sluice on another day.

## 3. Evapotranspiration with a film of water

`ETSIM` and `ET` (`ETmod.f90`) decide once per step:

| Condition at the start of the step | Consequence for the whole step |
|:-----------------------------------|:-------------------------------|
| Any water on the ground (`HRUZ > 0`) | No transpiration. The potential evaporation is taken from the water. What is left is taken from the soil surface |
| Canopy more than full | No transpiration |
| Canopy partly full | Wet fraction after the rain and before the evaporation |

The first line is a problem together with the infiltration of run-on. On cells with run-on, there is nearly always a thin film, only because the water
waits for the next step ([question 10](10_run_on_infiltration.md)). So plants on such a cell hardly transpire, and this does not end with short steps:
the film becomes thinner, but it stays above zero.

Effect on the sum over the catchment, mixed form:

| Model | Transpiration, step 1 → 1/8 [mm] | Evaporation of canopy water [mm] | Soil and channel [mm] |
|:------|:--|:--|:--|
| `Aire_at_Kildwick_Bridge-simple` | 161.6 → 162.9 | 297.3 → 295.4 | 78.9 → 80.3 ¹ |
| `Cobres` | 55.2 → 55.6 | 19.1 → 18.9 | – |
| `Slapton-3D-1year-nitrate` | **5.4 → 4.5** | 306.0 → 308.3 | 18.7 → 18.4 |
| `Slapton` | – | 2.9 → 3.0 | 26.1 → 25.8 |

¹ Mostly case 1. The total changes by less than 1 %. The film has not been tested on its own.

**Correction:** none on its own. If the soil takes the run-on in the same step (question 10), the false film disappears. A condition with a minimum
depth would only move the problem. It would be better to let the plants use the part of the potential evaporation that the film does not need.

## Normal errors of the step

**What is meant:** the unavoidable error of any calculation with finite steps. During a step, the program holds some quantities constant: the wet
part of the canopy, the water depth used for the transport capacity, the content of a nitrogen pool. In reality they change within the step.
The shorter the step, the smaller this error.

| | Normal error | Defect |
|:--|:--|:--|
| Cause | A quantity is held constant for one step | A wrong or missing term, e.g. the length in case 1 |
| Half the step | Half the error (method of first order) | Same error, or it jumps or grows |
| With very short steps | Goes to 0: the result converges to the solution of the equations | Converges to a wrong value, or not at all |
| Remedy | Shorter step, error control, or a method of higher order | Correct the code |

**Example**, mean fine sediment in `change-cm-history`: the water, the supply and the capacity are fixed for the step, and settling grows linearly with the
step. With 1/8 of the current step, the mean is 17 % lower (0.49 → 0.41 kg/s). That is large, but it is not a wrong equation. It says how
accurate the result is with the current step.

"Normal" does not mean "small enough". It only means that no code has to be corrected.

Listed so that nobody has to look for them again. Step 1 against 1/8:

| Process | Why it depends on the step | Size |
|:--------|:---------------------------|:-----|
| Canopy | Wet fraction fixed for the step | ≤ 1 % of the evaporation |
| Meltwater | A slug reaches the ground at the end of a step, so up to one step (0.5 h) late | Snow pack at the end ±0.1 to 0.8 % |
| Energy budget of the snow | Explicit | Included above |
| **Sediment**, `change-cm-history` | Water, supply and capacity are fixed for the step; settling of fines grows linearly with the step | Peak 17.3 → 18.6 kg/s (+8 %), mean of all −2 %, mean of fines **−17 %** |
| Sediment, `Cobres` | As above | Mean +0.6 %, peak +1 % |
| Contaminants, `change-cm-history` | Run-on (question 10) | Mean −7 % |
| Contaminants, `Slapton`; nitrate, `Slapton-3D-1year-nitrate` | – | Mean −0.1 %, 0.0 %; peak of the nitrate +0.4 % |
| Nitrate | Pools are updated once per step | See [question 7](07_nitrate_time_step.md) |
| Tolerance of the soil iteration | 10⁻⁴ m in each step, so it adds up when steps get **shorter** | `Aire…simple`: 1.4 mm with 1/8 of the step |

**Sediment substeps** (`NEPS`, input SY11) do not help: with `NEPS` = 8, the sediment of `change-cm-history` changes only from 4.25 to 4.27 kg/s
(mean) and from 17.3 to 19.7 kg/s (peak), while the mean of the fines stays at 0.49 instead of 0.41. The water flow stays the same in all substeps,
and this is the larger part of the error.

## Recommendation

| Order | Item | Results change? |
|:------|:-----|:--|
| 1 | Channel evaporation: add the length. One line and one example (`change-et-channel`, from `Cobres1D` or a small model with a channel) | Yes, slightly, all models with channels |
| 2 | Slope of the (ZQ) table | Yes, reservoir models only |
| 3 | Storage term and uptake: question 11 | Yes |
| 4 | Run-on and film: question 10 | Yes |
| 5 | After that, repeat this test. Then look at the sediment, if 17 % for the fines is too much | – |

**As a permanent test**, a script that runs a model with 1/1, 1/2 and 1/4 of `TMAX` and `PMAX` and compares the balance terms. A normal error halves
each time. Everything else is suspicious. This is how case 1 was found, and it needs no reference solution.

## To decide

1. Correct the channel evaporation at once, or together with question 11 so that the baselines change only once? Recommended: together.
2. Should channels evaporate also in models without measured potential evaporation (N6)?

## How it was tested

* All places in the code that use the length of the step were read. 22 models were run with 1, 1/2, 1/4 and 1/8 of `TMAX` and `PMAX`, and the balance
  terms, discharge, sediment and contaminants were compared.
* Mixed form of question 11, without the safeguards. Otherwise the error of the storage term hides the smaller effects. For this reason, both new
  reservoir models are missing.
* Prototype outside the repository, gfortran Release.
* Not tested: banks with a crop on them alone, irrigation, wells with changing abstraction, `foston100m` and `38014-100m-SurfaceErrors`.
