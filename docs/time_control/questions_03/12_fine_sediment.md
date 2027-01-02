# Question 12: Fine sediment in models with banks

> *"Fine sediment is up to 29 % too high in models with banks". Analyse and write up as another question.*

## Answer

* **The cause is not in the sediment routines, but in the water.** Run-on that reaches a bank can only infiltrate one step later ([question 10 of the first series](../questions_01/10_run_on_infiltration.md)). Until then, a part of it
  flows over the bank into the channel, and takes sediment along.
* **Proven:** with a better coupling, the error falls from about +10 % to −2 % at the same number of steps.
* **The error of +29 % was too low.** The reference in `Aire…AllOptions` has an error itself. Extrapolated to very short steps, the fine sediment is about **34 % too high**.
* **Affected:** models with banks **and** large cells. Without banks (`Cobres`), the error is −0.7 %.
* **The error control makes it worse** (+67 % in `Aire…AllOptions`), because it takes longer steps. So the coupling should be corrected before, or together with it.
* **The peak of sediment that is 14 % too low is a start-up effect** in hour 5 of the run, not a second error of the model. Later peaks of all sediment are right within a few per cent. See the [additional answer](#additional-answer-why-is-the-peak-too-low-and-why-does-neps-help).

## Where does the sediment come from?

`change-cm-history`, steps of today against 1/32 of them:

| | Now | 1/32 of the step | Difference |
|:--|---:|---:|---:|
| Water from land to banks: fine sediment in it [t] | 9670 | 9605 | +65 |
| Infiltration [mm] | **31.4** | **44.8** | **−13.4** |
| Water over the banks into the channels [mm] | **23.7** | **10.1** | **+13.6** |
| Fine sediment from banks into channels [t] | **290** | **198** | **+92** |
| Fine sediment at the outlet [t] | **514** | **424** | **+90** |

* **The chain:** too little infiltration on the banks → the same amount of water flows over them → this water carries 92 t too much → 90 t of it reach the outlet.
* **The land is not the problem:** nearly the same load arrives at the banks. Most of it settles there in both cases.
* **Not bank erosion:** its coefficient is 0 in these models.
* **Why so sensitive?** There is enough loose sediment everywhere (30 mm), so only the transport capacity limits it. The capacity grows with the **square** of the flow. Hence 13 mm of additional water have a large effect.

**It disappears with the step length, but slowly:**

| Step | 1 | 1/2 | 1/4 | 1/8 | 1/16 | 1/32 |
|:--|---:|---:|---:|---:|---:|---:|
| Fine sediment at the outlet, mean error | +21.2 % | +9.6 % | +2.2 % | +0.2 % | −0.1 % | 0 |
| Water over the banks [mm] | 23.7 | 19.0 | 15.0 | 11.9 | 10.5 | 10.1 |

## Proof and correction

**Coupling:** the soil gets the run-on of the last step as additional supply (option C of question 10). The share says how much of it. A share below 1 keeps a reserve, because run-on can decrease.

| `change-cm-history` | Steps + repeats | Fine sediment, mean error |
|:--|---:|---:|
| Now | 539 | +21.2 % |
| Half the step | 969 | +9.6 % |
| **Coupling, share 0.5** | **828** | **−1.6 %** |
| Coupling, share 0.8 | 1083 | −3.0 % |
| Coupling, share 0.9 | 1781 | −1.9 % |
| Coupling, share 1 | 4664 | −0.7 % |
| Error control | 419 | +19.3 % |
| Error control + coupling 0.9 | 1567 | −2.4 % |

* **The second and third row are the proof:** the coupling has fewer steps than "half the step", but a much smaller error. So the coupling decides, not the step length.
* **Contaminants improve too:** 1−NSE from 2.2·10⁻² to 4·10⁻⁴ (share 0.8). All sediment: from +6.4 % to −1 %.
* **The water balance stays closed** (−0.006 mm).

**Long run,** `Aire…AllOptions` (one year), against 1/8 of the step. The reference is itself still about 4 % too high (extrapolated), so −4 % in this table means about right:

| | Steps + repeats | Fine sediment, mean | Infiltration [mm] |
|:--|---:|---:|---:|
| Now | 19282 | **+29.4 %** | 1079 |
| Half the step | 37809 | +14.2 % | 1136 |
| **Coupling, share 0.5** | **24301** | **−1.7 %** | 1185 |
| Coupling, share 0.8 | 29771 | −3.8 % | 1217 |
| Error control | 6447 | +67 % | 961 |
| **Error control + coupling 0.8** | **19878** | **−8.0 %** | 1204 |
| Reference, 1/8 of the step | – | 0 | 1206 |

* **Coupling with 0.5** is far better than half the step, with a third fewer steps.
* **With the error control,** the coupling takes away its saving of steps in this model, but the results are much better than now at the same cost.

* **The additional steps come from negative depths:** the soil has taken more run-on than arrives, and the step is repeated. The higher the share, the more often. This is the part that still needs development.

## Additional answer: why is the peak too low, and why does `NEPS` help?

> *Why is the "second, separate error: the peak of sediment is up to 14 % too low"?*

**Correction: this is not a general error of the peaks.** The −14 % belong to one single peak, in hour 5 of the run. It is a start-up effect. For real events, the peaks of all sediment are right within a few per cent, and `NEPS` = 10 is
not needed in this model. The first version of this document said otherwise, because it compared only the highest value of the run.

**What happens in hour 5?** There is no rain on the first day. The run starts with dry channels, and the water from the wet ground fills them in a few hours: the discharge rises from 0 to more than 20 m³/s. This first wave
takes loose sediment along. The sediment rises from 3 to 17 kg/s within two hours, faster than in any event later.

**Why does a long step lower a steep peak?** Each channel link and each cell is calculated as a fully mixed tank, and the concentration at the **end** of the step is used for the outflow of the **whole** step (implicit, first
order). This conserves the sediment, but spreads a short pulse in time. For each link passed, with residence time τ of the water:

```text
spread (variance of the travel time) = τ² + τ·Δt
```

* The first part comes from the size of the links, the second from the step. The second dominates if the step is longer than the residence time.
* **The sediment is only moved in time, not lost.** So the peak falls, the hours after it rise, and the mean stays.
* **`NEPS` divides Δt in this formula,** but only for the sediment. The water keeps its step, so this part of the error remains.

**Measured,** `change-cm-history`, highest hourly value of all sediment [kg/s]:

| Water step | Hour 5, `NEPS` = 1 | Hour 5, `NEPS` = 16 | After the first day, `NEPS` = 1 | After the first day, `NEPS` = 16 |
|:--|---:|---:|---:|---:|
| Now | 17.3 | 19.9 | 9.39 | 9.35 |
| 1/16 | 18.9 | 21.0 | 9.13 | 9.13 |
| 1/32 (reference of this document) | 20.2 | 21.6 | 9.14 | 9.14 |
| 1/64 | 21.1 | 22.0 | 9.15 | 9.15 |

* **Hour 5 has not converged even with 1/64.** So the real error there is larger than 14 %: at least 22 % with the steps of now, and at least 9 % with `NEPS` = 16.
* **After the first day,** the highest value is 3 % too **high** now, and `NEPS` changes it by less than 1 %.
* **Single events after the start,** all sediment: 7 events in `change-cm-history` are +3 % on average, 10 events in `Aire…AllOptions` +0.5 %. `NEPS` does not improve either.
* **Fine sediment alone** is too high in these events: +49 % on average in `change-cm-history`, +5 % in the ten largest of `Aire…AllOptions`. This is the run-on error from above, and `NEPS` does not help.
* **`Cobres`,** which has a real, steep flood: −1.1 % for all sediment and −1.4 % for fines. `NEPS` = 10 reduces this to −0.2 and −0.5 %. Here it works as intended, but the gain is small.

**Consequence:** leave `NEPS` as it is. Do not evaluate the first day of a run; a warm-up or a hotstart avoids the wave. `NEPS` = 10 is only useful for very steep floods, and costs about 5 % of run time.

## Plan

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Manual: do not evaluate the first day. Until step 2: smaller `TMAX`, or factor 0.5 of the error control, in models with banks | No |
| 2 | Coupling with a clean limit: the soil takes only run-on that really arrives; the difference is settled in the next step. After the mixed form, because then the balance shows every mistake | Yes, models with banks; others slightly |
| 3 | Test: `change-cm-history` with 1 and 1/4 of the step; the fine sediment may differ by 5 % at most | – |

**If step 2 is too much for this package:** share 0.5 as in the prototype, with switching off in repeated steps, is about 20 lines. It removes most of the error, for about 50 % more steps in models with banks.

## To decide

1. Coupling in the next package: simple version (share 0.5), or only with the clean limit? Recommended: **the simple version together with the error control**, the clean limit later.

## How it was tested

Prototype with mixed form and the corrections of documents 8, 9 and 11, gfortran. References: 1/32 and 1/8 of the step. "Fine": the first size group. Only one catchment in the examples has sediment, banks and large cells
(`change-cm-history` is a short version of `Aire…AllOptions`). Not tested: models with bank erosion, ifx.
