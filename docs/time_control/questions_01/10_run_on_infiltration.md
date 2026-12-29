# Follow-up to question 8: Infiltration of run-on depends on the time step

> *"please quantify the error impact of "Run-on water depth depends on time step" - make a recommendation with regards possible time step halfing if
> appropriate."*

> **Note:** the runs here use the interpolated storage coefficient of question 2. [Question 11](11_column_flip_flop.md) shows that its solution differs
> from the correct one by a 1−NSE of up to 9·10⁻⁴ even with fine steps. Comparisons between the variants stay valid, because all have the same error.
> The numbers should be repeated with the mixed form before anything is decided on small differences.

## Answer

* **Water balance and discharge: small.** The discharge volume changes by less than 0.1 % in the two models with the strongest effect.
* **The path of the water: can be large in models with bank elements.** With the current steps, the soil takes 30 % (`change-cm-history`) and 11 %
  (`Aire…AllOptions`) too little water. The rest runs over the banks into the channel instead of through them.
* **Contaminants: large.** The concentration at the outlet is 8 % too high in `change-cm-history`. In `Aire…AllOptions` single values are wrong by up
  to 58 % of the largest value (1−NSE 0.59), the total load by 3 %.
* **Without banks the effect is small:** about 1 % of the infiltration.
* **Halving the step works, but is not recommended.** It needs 5 to 6 times the steps in the models with banks and never removes the cause.
* **Recommendation: correct the coupling.** If the soil also gets the run-on of the last step, the error almost disappears with 1.4 to 1.8 times the
  steps in the models with banks, in a first prototype.

**Correction:** [question 8](08_overland_channel_solution.md) first said that the amount of infiltration is right in the steady state. This is wrong.
The following section shows why.

## The error

In a step, the soil can only take the water that stood on the cell at its start. New run-on waits on the surface until the next step. While it waits,
a part of it **flows on**:

```text
depth at the end ≈ run-on · step          the deeper the water, the more of it leaves the cell
```

Example: cell 161 of `Slapton`, steady state without rain at 300 h. The soil could take everything.

| | Step 1 h | Step 1/16 h |
|:--|---:|---:|
| Run-on [mm/h] | 1.57 | 1.56 |
| Depth [mm] | 0.91 | 0.10 |
| **Flows on to the next cell [mm/h]** | **0.66** | **0.00** |
| Infiltration [mm/h] | 0.71 | 1.36 |

The rest of 0.2 mm/h evaporates. Over the whole run, 601 mm flow on with the current steps and 11 mm with 1/16 of the step.

**Why banks?** A bank element is only about 10 m wide, but takes the run-on of a cell of 1 km. So the run-on per area is very high, and the way to the
channel is short. In `change-cm-history` the banks cover 0.75 % of the area and cause 99 % of the error. The water that does not infiltrate there
reaches the same channel over the surface. This is why the discharge hardly changes. In `Slapton`, the cells are only 50 m wide, so its banks get much
less run-on per area and the error is only 2 %. Note that the two models with the large error are the same catchment (`change-cm-history` is a short
version of `Aire…AllOptions`). Other models with banks and large cells should be checked before the numbers are generalised.

## How large is it?

"Now" is the current time step control, against the reference in the second column. The lagged run-on is the correction described below, with the same
control. The difference between the two is the effect of the coupling.

| Model | Reference | Infiltration, reference [mm] | Error now | Error, lagged run-on | 1−NSE discharge, now → lagged |
|:------|:--|---:|---:|---:|:--|
| **`change-cm-history`**, banks | 1/64 of the step | 45.0 | **−13.5 (−30 %)** | 0.0 | 0.0011 → 0.0004 |
| **`Aire_at_Kildwick_Bridge-AllOptions-withdates`**, banks | Halving, 10 mm | 1214.6 | **−132 (−11 %)** | +15 | 0.00031 → 0.00001 |
| `Slapton`, banks | 1/64 | 120.2 | −2.8 (−2.3 %) | +1.1 | 0.0057 → 0.0026 |
| `dunsop` | 1/8 | 137.9 | −1.3 (−1.0 %) | −0.6 | 0.0022 → 0.0005 |
| `Cobres` | 1/16 | 196.4 | −1.3 (−0.7 %) | −0.9 | 0.0005 → 0.0005 |
| `Aire_at_Kildwick_Bridge-simple` | 1/8, iterated | 289.4 | −2.6 (−0.9 %) | −0.6 | 0.00016 → 0.00013 |

* All runs use the interpolated storage coefficient of [question 2](02_iteration_limits.md), so that fine steps converge. With the coefficient as now,
  the error is the same: −13.5 mm and −130 mm in the first two models.
* The halving reference of `Aire…AllOptions` still has a small error of the same sign. The correct infiltration is a little higher, so part of the +15
  mm is probably right.
* The error includes the normal error of the step. In `Cobres` and `dunsop` a part of the change comes from that.

**Contaminants** at the outlet:

| Model | Now: 1−NSE | Now: mean / largest deviation | Lagged run-on: 1−NSE | Lagged: mean / largest deviation |
|:------|---:|:--|---:|:--|
| `change-cm-history` | 0.015 | +8.0 % / 8.5 % | 0.0012 | −0.6 % / 17 %, single hours only |
| `Aire…AllOptions` | **0.59** | −4.5 % / **58 %** | 0.0001 | −0.1 % / 1.1 % |
| `Slapton` | 0.0038 | +0.1 % / 5.3 % | 0.0017 | −0.1 % / 6.4 % |
| `Slapton-3D-1year-nitrate`, nitrate (coefficient as now, reference 1/4) | 0.0001 | 0.0 % / 4.6 % | 0.0001 | 0.0 % / 4.6 % |

The largest deviation is relative to the largest concentration. In `Aire…AllOptions` it appears at low flow in the second half of the run: water that
has passed the bank soil has another concentration than water that has run over it. Three independent methods agree on the correct curve (halving,
lagged run-on, and roughly 1/4 of the step), so the deviation is an error of the current coupling.

**Not affected:** surface storage (the waiting water is on average 0.03 mm in `change-cm-history`), evapotranspiration and storage in the soil (both <
0.1 mm there). **Not clear:** sediment. Its peak in `change-cm-history` still changes by 5 to 15 % between the finest steps, for other reasons.

## Is halving the step a remedy?

Tested rule: repeat the step with half the length if, in a cell whose soil took all the water, more than a limit remains at the end. The shortest step
is `TMAX`/64.

| `change-cm-history` | Accepted + repeated steps | Cost | Error of infiltration | Error of mean contaminant |
|:-----|---:|---:|---:|---:|
| Now | 537 + 0 | 1 | −13.5 mm | +8.0 % |
| All steps halved | 969 + 0 | 1.8 | −8.9 mm | +4.6 % |
| All steps 1/8 | 3538 + 0 | 6.6 | −1.9 mm | +0.9 % |
| Halving, limit 10 mm | 2316 + 1045 | 6.3 | −0.8 mm | +0.4 % |
| Halving, limit 5 mm | 4615 + 2290 | 13 | −0.2 mm | 0.0 % |
| Halving, limit 1 mm | 9150 + 4565 | 26 | 0.0 mm | 0.0 % |
| **Lagged run-on, no additional halving** | **865 + 81** | **1.8** | **0.0 mm** | **−0.6 %** |

"Cost" is the number of computed steps relative to now.

* **It works**, and is about twice as efficient as shorter steps everywhere.
* **It is expensive.** `Aire…AllOptions` needs 68543 + 30443 instead of 19282 steps (5 times) with the limit of 10 mm.
* **It does not converge like an error control.** The depth only halves with the step. As long as the run-on continues, the step stays short, also in
  a steady state where nothing changes. With 1 mm, the control is at its shortest step most of the time.
* **No limit fits all models.** 10 mm never acts in `Slapton`, `Cobres` and `dunsop`. 1 mm halves the error in `Slapton`, for 2.3 times the steps.
* One bank element is enough to slow down the whole catchment.

The error control of [question 4](04_error_control.md) has the same problem with these cells. A better coupling helps there too.

## Alternatives

| Option | Error | Cost | Assessment |
|:-------|:------|:-----|:-----------|
| A. As now | See above | – | Acceptable only for discharge |
| B. Halving rule | Small | 5 to 6 times the steps with banks | Not as the standard. Useful to check a model |
| C. **Lagged run-on**: the soil gets the run-on of the last step as additional supply | Almost none | 1.4 to 1.8 times the steps with banks, 1.0 to 1.5 without. Mostly avoidable, see below | **Recommended direction** |
| D. Iterate subsurface and surface in every step | None | At least twice the run time, plus the repeats of C | Too expensive. Used here to check C |
| E. Smaller `TMAX` in models with banks | Decreases slowly: 1/4 of the step still leaves −11 % in `change-cm-history` | 3 to 4 times | Interim measure only |

**What is missing for C.** The prototype takes 90 % of the last run-on. If the run-on decreases, the soil may take more than there is. The overland
flow then corrects a negative depth and repeats the step (error 1024). This causes nearly all additional steps, and single contaminant values that are
off by up to 17 %. With 100 % it needs 3309 + 502 steps in `change-cm-history`. A proper version should limit the infiltration to the water that is
really there, and settle the difference in the next step.

## Recommendation

1. **No halving of the step for this effect.**
2. **Develop option C** as a separate task, before the error control of question 4. It needs a clean limit as described above, and a check of the
   water balance. It changes the results of all models, strongly those with banks and contaminants.
3. **Until then:** contaminant results of models with bank elements should be checked with a smaller `TMAX`. Discharge results can be used as they
   are.
4. The nitrate models tested are not affected noticeably.

## To decide

1. Go ahead with option C as a separate task?
2. Should the user manual warn about contaminants in models with bank elements until then?

## How it was tested

* Prototypes in a copy of the source outside the repository, gfortran, Linux. No change in `src/` or `examples/`.
* The infiltration error is the sum over all land elements. The iterated version (D) gives 45.2 mm in `change-cm-history`, with 1/8 of the step as
  well as with full steps; the current coupling reaches 45.0 mm with 1/64. So both approach the same value.
* In `Slapton` the iterated version gives 1.9 mm more infiltration than the current coupling with 1/64. Reason: a thin film on the soil evaporates
  like open water, however thin it is. In the iterated version there is no film, and the same water evaporates from the soil. Therefore the reference
  there is the current coupling with fine steps.
* A first version of the prototype derived the run-on from the change of the depth. It created water and was discarded. The final one uses the flows
  across the cell faces. With the lagged run-on, the water balance agrees with the current coupling within 0.02 mm in `change-cm-history` and
  `Aire…simple`, and 0.4 mm (of 1223 mm discharge) in `Aire…AllOptions`.
