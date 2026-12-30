# Question 15: Water removed that is not there

> *there are some cases where water is removed more than actually exists. Please identify them and assess how feasible it is to cap it at what is available.*

## Answer

* **Seven places** can take more than exists. In the examples, only the **roots** matter: up to 2.4 % of the transpiration.
* **Prescribed outflow is the dangerous one.** It never stops. In a small test column it takes 247 mm that do not exist, without any message.
* **A cap is feasible everywhere** and needs about 10 to 30 lines for each. The work is in reporting the reduced amount, not in the cap.
* **Caps on roots do not change results now** (< 0.01 % in five models), but the mixed form needs them ([question 11](../questions_01/11_column_flip_flop.md)).

## The cases

"Available" is θ − θ<sub>r</sub> in the cell, times its thickness.

| # | Case | Why | Seen | Cap |
|:--|:-----|:----|:-----|:----|
| **1** | **Roots** (`ET`) | Fixed at the start of the step, reduced only by ψ | See below | Easy: min(demand, f · available / Δt), f ≈ 0.9 |
| 2 | Soil evaporation (`ET`) | As 1, top cell only | ≤ 0.0001 mm | Same line |
| **3** | **Prescribed outflow at the side** (type 3) | Constant, whatever the state of the soil | **110 mm** created in the test | Medium: multiply by a factor that falls to 0 close to θ<sub>r</sub>, inside the iteration |
| **4** | **Prescribed outflow at the base** (type 6) | As 3 | **247 mm** created in the test | As 3, one cell only |
| 5 | Wells | Stop at a limit of ψ, not at the stored water. No derivative | Not in the examples | As 3; MODFLOW-NWT reduces the pumping in the same way |
| 6 | Springs | Driven by the head, so they stop by themselves. In one step too much is possible | Not in the examples | Limit to the water above the spring |
| 7 | Prescribed outflow from channels (OFB) | Level below the bed is corrected afterwards (`OCFIX`): the missing depth is **created**, reported with 1024/1030 | No messages in the examples checked | Limit to the volume in the link + inflow |

Cases 5 to 7 are from reading the code. I did not run them. Correctly limited already: evaporation from channels, water on land, interception.

## Measured

**Roots.** Demand above the available water, summed over all cells and steps:

| Model | Transpiration [mm] | Too much [mm] | Share |
|:------|---:|---:|---:|
| **`reservoir-step1-standard`** (6.8 years) | 502 | **11.9** | 2.4 % |
| `38014-100m-SurfaceErrors` | 197 | 0.76 | 0.4 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 115 | 0.03 | 0.02 % |
| `Cobres` | 55 | 0.002 | 0.003 % |
| `Slapton`, `dunsop`, `foston100m`, `Aire…simple` | 3 to 161 | < 0.001 | < 0.02 % |

**Prescribed outflow.** `Cobres1D`, 20 mm per day for 61 days, 1061 mm in the ground and 297 mm of rain:

| Boundary | Taken [mm] | Ground at the end [mm] | Created [mm] |
|:---------|---:|---:|---:|
| Side (type 3) | 1212 | 209 (θ<sub>r</sub> alone: 203) | **110** |
| Base (type 6) | 1212 | 344 | **247** |

Both runs end normally. With a higher rate at the base (above K), the run stops with 1035.

## Proposal

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | **Report first:** demand, taken and missing water for each case in the balance ([question 16](16_water_balance.md)). One warning if more than 0.1 % is missing | No |
| 2 | Cap for 1 and 2, with the reduced value given back to `ERUZ` and `ESOILA` | < 0.01 %, `reservoir…` more |
| 3 | Factor for 3, 4 and 5: 1 while S<sub>e</sub> > 0.05, then smoothly to 0. Smooth, because a hard limit causes new cycles in the iteration | Only dry models |
| 4 | Volume limit for 6 and 7 | Only in extreme cases |
| 5 | Examples: the two test columns above as `change-vs-outflow-side` and `-base` | – |

Step 3 belongs in the mixed form. Before it, the storage term hides the effect.

## To decide

Is it acceptable that a prescribed outflow is no longer reached? For an abstraction licence, the missing amount is itself a result, so it must be printed.
Recommended: **yes, with a warning**.
