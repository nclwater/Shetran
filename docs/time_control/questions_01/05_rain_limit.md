# Question 5: Remove the shortening of the step by rain

> *Remove time step halving depending on the incoming rain? Replace by routing component check?*

> **Note:** the runs here use the interpolated storage coefficient of question 2. [Question 11](11_column_flip_flop.md) shows that its solution differs
> from the correct one by a 1−NSE of up to 9·10⁻⁴ even with fine steps. Comparisons between the variants stay valid, because all have the same error.
> The numbers should be repeated with the mixed form before anything is decided on small differences.

## Answer

* **Do not just remove it.** Without `PMAX`, the peak of `Cobres` is 15 % too low and its volume 4 % too small, and nothing warns the user.
* **A check of the routing alone is not enough.** A test version that repeats steps with a large change of the channel level brings the error in
  `Cobres` from 0.022 to 0.004, but this is still seven to eight times the error of the current control for nearly the same number of steps. Much of
  the error arises in the soil during infiltration, before the water reaches a channel.
* **A check of channel, land and soil together can replace it.** This is the error control of [question 4](04_error_control.md). It still has two weak
  points, so `PMAX` should stay until they are solved.
* The question is justified: `PMAX` is the most expensive rule of all. It causes 94 % of the additional steps in
  `Aire_at_Kildwick_Bridge-AllOptions-withdates` and 86 % in `reservoir-ZQmodule-example`.

## What the rule does

`TMSTEP` (`rest.f90`) halves the step until no station has more than `PMAX` mm of rain in it. The rule looks at the forcing, not at the solution:

| Advantage | Disadvantage |
|:----------|:-------------|
| Acts **before** the step. No computed step is lost | Shortens the step also if the rain just infiltrates into dry soil, and nothing happens |
| Cheap and simple | Does not act after the rain, when the flood wave moves |
| | `PMAX` has to be chosen for each model. The examples use 0.2 to 5 mm |
| | Steps are rounded down to the next half, so on average they are shorter than needed |

## Test 1: without `PMAX`, everything else as now

| Model | `PMAX` [mm] | Steps + repeats, with → without | 1−NSE, with → without | Peak error, with → without |
|:------|---:|:--|:--|:--|
| **`Cobres`** | 1.0 | 2152 + 0 → 1565 + 3 | 0.0004 → **0.023** | −1.4 % → **−15 %** |
| **`dunsop`** | 1.0 | 1702 + 0 → 1504 + 1 | 0.0025 → 0.0093 | −1.5 % → −4.7 % |
| `reservoir-ZQmodule-example` | 0.5 | 172099 + 1463 → 97358 + 3484 | 0.0027 → 0.0069 | +1.1 % → +2.4 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 0.2 | 19304 + 8 → 5656 + 50 | 0.0003 → 0.0015 | +0.6 % → −0.9 % |
| `Slapton` | 5.0 | 807 + 1 → 802 + 1 | 0.0048 → 0.0070 | −1.6 % → −1.6 % |
| `change-cm-history` | 0.2 | 537 + 2 → 348 + 2 | 0.0015 → 0.0020 | +1.1 % → −1.1 % |
| `Aire_at_Kildwick_Bridge-simple` | 0.5 | 9370 + 0 → 8864 + 0 | 0.00009 → 0.00010 | −0.4 % → −0.5 % |

In all models but `Cobres`, 1−NSE stays below 0.01. `Aire…AllOptions` would need only 29 % of the steps. `Cobres` shows the risk: 20 mm/h for seven
hours, and the channel level rises by up to 1.4 m in **one** step. The present limit of 0.05 m notices this, but it only prevents doubling. A smaller
limit (0.01 m) therefore changes nothing (0.023 as well).

## Test 2: replace it by a check

All runs without `PMAX` and with interpolated storage coefficient (question 2). The checks reject the step and repeat it with half the length.

| Check | `Cobres` | `dunsop` | `Slapton` | `change-cm-history` | Other |
|:------|:--|:--|:--|:--|:--|
| `PMAX` as now | 2152 + 0<br>0.0005 | 1702 + 0<br>0.0022 | 805 + 0<br>0.0051 | 537 + 0<br>0.0010 | `reservoir…`: 161696 + 242, 0.0034<br>`Aire…AllOptions`: 19282 + 0, 0.0005 |
| None | 1552 + 1<br>0.022 | 1496 + 0<br>0.0095 | 800 + 0<br>0.0087 | 348 + 0<br>0.0012 | |
| **Channel** level changes by more than 0.2 m | 1792 + 21<br>0.0046 | 1512 + 2<br>0.0066 | 800 + 1<br>0.0086 | 348 + 0<br>0.0012 | |
| **Channel**, 0.1 m | 2052 + 43<br>0.0041 | 1543 + 7<br>0.0045 | 800 + 1<br>0.0086 | 349 + 2<br>0.0012 | `reservoir…`: 78873 + 1336, 0.0068<br>`Aire…AllOptions`: 5514 + 2, 0.0017 |
| Channel 0.1 m **and land** 2 mm | 2466 + 76<br>0.0034 | 2007 + 63<br>0.0008 | 900 + 44<br>0.0012 | 2311 + 381<br>0.00002 | |
| **Channel, land and soil**: error control, F = 0.5 | 2017 + 46<br>**0.0006** | 1791 + 53<br>**0.0016** | 807 + 30<br>**0.0040** | 361 + 16<br>**0.0012** | `reservoir…`: 175470 + 7696, 0.0011<br>`Aire…AllOptions`: 6320 + 227, 0.0011 |

(Steps + repeats, below it 1−NSE.)

* **Channel only:** catches the worst in `Cobres`, but the volume stays 2.8 % too small. It acts only once in `Slapton`.
* **With land:** good in models with fast overland flow (`dunsop`, `Slapton`), but no help in `Cobres`. Expensive in `change-cm-history`, where the
  depth on land depends on the step itself ([question 4](04_error_control.md)).
* **With soil:** the only one that comes close to the current control in all models, at a similar or lower number of steps. In `Aire…AllOptions` the
  error is twice as large with a third of the steps.

## Options

| Option | Assessment |
|:-------|:-----------|
| A. Remove `PMAX` now | No. Errors without a warning |
| B. Replace by a check of the routing | No. Not sufficient |
| C. Keep `PMAX` until the error control exists, then ignore it | **Recommended** |
| D. Keep both permanently | Possible. `PMAX` as a user limit costs nothing if it is set high. In `Cobres` both together were slightly better than the error control alone |

**Until then,** the choice of `PMAX` deserves a note in the manual. A value of 1 mm is adequate in the examples. The 0.2 mm in the `Aire…AllOptions`
model cost 3.4 times the steps for an error of 0.0003 instead of 0.0015.

## To decide

C or D?
