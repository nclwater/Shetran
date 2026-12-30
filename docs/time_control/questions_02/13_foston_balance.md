# Question 13: Why is `foston100m` so much worse?

> *11_column_flip_flop: Why is foston100m so much worse than the others?*

## Answer

* **It drains.** The run starts with water up to the surface (`VS04`: water table at 0 m) in 21 m of very conductive aquifer (62.5 m/d). In 60 days
  the ground loses 1350 mm, and always in the same direction. In the other models, the errors of wetting and drying mostly cancel.
* **The water is not invented by the iteration. It is elastic storage that nobody counts.** The equation releases water according to the specific storage S<sub>s</sub>
  also in **unsaturated** cells. The water content θ, and so the stored water in the output, does not contain this part.
* **Proof:** without this term, the error falls from +177 to −18 mm.
* **The input is part of it:** S<sub>s</sub> = 0.001 1/m is a high value for an aquifer, and all examples use 0.0001 to 0.001.
* So `foston100m` has the same error as the others, only with a much larger lever. The absolute error is even larger in `reservoir-step1-standard`.

## Measured

| `foston100m` | Error of the balance [mm] | Discharge [mm] |
|:-------------|---:|---:|
| Now | **+177.3** | 1669 |
| Without S<sub>s</sub> in unsaturated cells | −17.9 | 1529 |
| S<sub>s</sub> = 10⁻⁷ 1/m in the input | −18.2 | 1362 |
| Mixed form (first series) | +0.06 | 1538 |
| *Test of other causes:* retention curve n = 2 instead of 6 | +252.8 | – |
| Soil table with 100 instead of 500 rows | +161.7 | – |

Uncounted elastic storage, calculated directly as Σ θ/θ<sub>s</sub> · S<sub>s</sub> · Δψ · Δz over all steps:

| Model | Ground, start → end [mm] | Elastic, not counted [mm] | Error of the balance [mm] |
|:------|:--|---:|---:|
| **`foston100m`** | 6665 → 5315 | **193.6** | **+177.3** |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 1962 → 1724 | 13.1 | +8.1 |
| `change-cm-history` | 1962 → 1897 | 1.0 | +0.9 |
| `dunsop` | 767 → 790 | 1.0 | +1.7 |
| `38014-100m-SurfaceErrors` | 6621 → 6581 | 0.6 | +0.9 |
| `Cobres` | 1062 → 1197 | −1.7 | +0.1 |
| `Slapton` | 4213 → 4115 | 1.1 | −2.2 |
| `reservoir-step1-standard` | 653 → 596 | 7.6 | −17.8 |

* 141 of the 177 mm are in soil 7 and 33 in soil 5, the two thick aquifers; 176 mm in cells with ψ < −0.01 m.
* The rest (−16 mm) is the known error of the storage term η·Δψ, which has the other sign here.
* **The steep retention curve (n = 6) is not the cause.** With n = 2 the error is larger.

## What this means for the mixed form

The mixed form of [question 11](../questions_01/11_column_flip_flop.md) takes storage from θ only.
So it also **drops** the elastic storage in unsaturated cells, and that is the main reason for its −7.8 % discharge. There are two consistent ways:

| Option | Balance | Comment |
|:-------|:--------|:--------|
| **A. No S<sub>s</sub> where ψ < 0** | Closes | Simple. The elastic term is meant for water under pressure. The table keeps it for ψ > 0 |
| B. Keep it and count it in the stored water | Closes | The usual textbook form (S<sub>w</sub>·S<sub>s</sub>). Stored water is then more than θ·Δz, and the output must explain it |

Recommended: **A**, with the mixed form. Alone, A is not robust: three of eight models stop (`change-cm-history`, `reservoir-step1-standard`,
`38014-100m-SurfaceErrors`), for the reasons given in question 11.

## Also worth doing

* A warning if the balance error is larger than 1 % of the precipitation ([question 16](16_water_balance.md)).
* In the setup manual: typical values of S<sub>s</sub>, and the advice to start from a warm-up run. Here, 1350 of the 1669 mm of discharge are water of the
  start condition and 177 mm are the error; it only rained 172 mm. So the 60 days say little about the catchment.

## To decide

A or B? This changes the results of the mixed form, so it is needed before that work starts.
