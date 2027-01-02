# Question 8: Contaminants do not move from link to link with sediment

> *Contaminants do not move from link to link when sediment is simulated too.*

## Answer

* **Confirmed, and the effect is not small.** In `Aire_at_Kildwick_Bridge-AllOptions-withdates`, the mean relative concentration at the outlet is **209**. With
  the corrections below it is **1.6**. The source in the soil is at most 10, so 209 is impossible.
* **There are two defects.** The missing flow is one. Behind it is a second one in the bed layers, a wrong scaling by a factor of 2.5 million. Both are in the original version 4 as well.
* **Both must be corrected together.** With the flow alone, the outlet still has peaks of 121.
* **All results of models with sediment *and* contaminants are invalid until then.** In the repository these are `Aire…AllOptions` and the six
  models made from it (`change-cm-*`, `change-sy-*`, `change-boundary-early-record`). Models with contaminants but without sediment (`Slapton`, nitrate) are right and do not change.
* **Size of the correction: about 5 lines.** It is the most urgent item of this series.

## Defect 1: the flow is never set

`CMSIM` (`CMmod.f90:756`) sets the flow at the ends of the links, `QLINK`, only if the sediment component is **off**. The comment says that sediment "has already supplied" it.
No routine of the sediment component does. So `QLINK` stays 0, and each link keeps what its banks deliver.

**Correction:** remove the condition. `QLINK` always comes from `QOC`. Sediment that carries contaminants then moves with the water, as the equation for the links already assumes.

## Defect 2: exchange with the stream bed

`LINKW` (`CMmod.f90:2369`) calculates the velocity of the bed surface, from the change of the bed area A<sub>bd</sub> by erosion and deposition:

```fortran
ACPBDT = (ACPBD1 - ACPBDO(NLINK))/TSE     ! change per scaled time; TSE = D0*DTUZ/Z2**2
WCPBD1 = Z2SQOD*ACPBDT/ACPBD1             ! Z2SQOD = Z2**2/D0 = 2.5E6: scaled a second time
```

| | |
|:--|:--|
| **Should be** | `WCPBD1 = ACPBDT/ACPBD1`. Then the flux out of the deep layer, W·A<sub>bd</sub>·F·C, equals the loss of storage, dA/dt·F·C, in the same equation (`SLT` in `LINK`) |
| **Consequence now** | Every deposition of a grain of sediment pulls the contaminant of the whole stream into the bed. Erosion releases it again. Bed concentrations of more than 6000 were found |

## Test

Two models, each with the K<sub>d</sub> of the repository and with K<sub>d</sub> = 0. With K<sub>d</sub> = 0, sediment should have almost no influence, so a run **without** sediment is an
independent reference. This run uses the code that is right today.

Relative concentration at the outlet, mean / highest hourly value:

| | `Aire…AllOptions`, 1 year | `change-cm-history`, 12 days |
|:--|:--|:--|
| **K<sub>d</sub> = 0** | | |
| Reference: without sediment | **2.24 / 3.6** | **1.71 / 2.7** |
| Now | 341 / 750 | 15.4 / 34 |
| Only defect 1 corrected | 2.27 / 99 | 0.24 / 6.3 |
| **Both corrected** | **2.26 / 3.6** | 1.99 / 3.4 |
| **K<sub>d</sub> of the repository** (1 and 10) | | |
| Now | 209 / 504 | 7.8 / 18 |
| Only defect 1 corrected | 1.61 / 121 | 0.16 / 3.0 |
| Only defect 2 corrected | 218 / 443 | 7.0 / 15 |
| **Both corrected** | **1.57 / 3.3** | 2.04 / 2.9 |

* 1−NSE against the reference over the year: 2.6·10⁵ now, 0.007 with both corrections.
* **What remains:** in the first days, the corrected run is up to 0.66 higher than the reference (16 % in the mean of the 12 days). Eroded soil carries its pore water and its
  concentration with it, which the run without sediment cannot do. This explanation was not tested.

## Why nobody noticed

* No output says how much contaminant there is, or how much leaves. A balance would have shown that the outlet exports many times the initial amount. See
  [document 5](05_water_balance.md#sediment-and-contaminants).
* The test models compare new results with old ones, and the old ones had the same defect.

## Plan

| Step | Content |
|:-----|:--------|
| 1 | `CMSIM`: set `QLINK` in every step. `LINKW`: `WCPBD1 = ACPBDT/ACPBD1`. Correct the comments and the header of `LINKW` |
| 2 | [Bed layers](09_bed_layers.md) in the same change, because the same equations are affected |
| 3 | Direction of a flow that starts (`COLM`, three places, [question 9 of the first series](../questions_01/09_slapton_contaminants.md)) |
| 4 | New example `change-cm-sediment-off`: K<sub>d</sub> = 0, once with and once without sediment. The check compares the two outlets |
| 5 | Fatal error if a concentration is not finite, warning if it is above 1000 times the largest input concentration |
| 6 | New baselines for the models named above. Release note: **results of older versions with sediment and contaminants should not be used** |

## To decide

Release this as a correction of its own, before all other items? Recommended: **yes**. It does not depend on the time step, and users of such models should know.

## How it was tested

Prototype with a switch for each correction, current time step control, gfortran. The water flow is the same in all runs. Not tested: contaminants with decay,
several contaminants with different K<sub>d</sub>, non-linear adsorption, a stream that falls dry for a long time.
