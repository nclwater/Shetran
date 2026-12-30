# Question 14: Evaporation from channels without measured values

> *"[…] links always use the measured potential evaporation. In models that calculate it from the weather data, channels do not evaporate at all.": plan
> for replacing it with the calculated one, if there is a sensible way to do so.*

## Answer

* **There is a sensible way: Penman for open water**, with the wind function of a water surface. All data are there (radiation, vapour pressure
  deficit, wind).
* **Not the value of the neighbouring land:** it is calculated with the aerodynamic resistance of the vegetation, which is wrong for water.
* **Effect in the only affected example (`Slapton`): 0.18 mm in 30 winter days**, 0.1 % of the discharge. It would be more in summer and in catchments with
  lakes.
* It must come **together with the missing channel length** in the limit ([question 13 of the first series](../questions_01/13_step_dependence.md)), because
  both change the same line.

## Equation

> E = [ Δ·R<sub>n</sub>/λ + γ·0.26·(0.5 + 0.54·u)·VPD ] / (Δ + γ), not below 0

E in mm/d for the second term, VPD in hPa, u in m/s at 2 m; Penman's wind function for water.

| Weakness | How serious |
|:---------|:------------|
| Net radiation is usually given for grass. Water reflects less (albedo about 0.08 instead of 0.23) | The radiation part is too low, by roughly 20 % of the short-wave part. An optional factor would be enough |
| No heat storage in the water | Irrelevant for streams, wrong by weeks for deep lakes |
| Wind is measured outside the valley, often above 2 m | Overestimates the second term |
| Shading by trees | Overestimates, unknown |

For a term of this size, this is good enough.

## Measured

| [mm] | Soil + surface evaporation | Discharge |
|:-----|---:|---:|
| `Slapton`, now (0 from channels) | 26.067 | 192.503 |
| + calculated evaporation | 26.241 | 192.328 |
| + channel length in the limit | 26.245 | 192.324 |

Only the channel length, in models **with** measured evaporation:

| Model | Evaporation, change [mm] | Discharge, change [mm] |
|:------|---:|---:|
| `Aire_at_Kildwick_Bridge-simple` (1 year) | +1.80 | −1.80 |
| `Cobres` | +0.50 | −0.50 |
| `Slapton-3D-1year-nitrate` | +0.04 | −0.04 |
| `dunsop` | +0.005 | −0.006 |

## Plan

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | `run_sim.f90:373`: multiply `ARXL` by `CLENTH` | Yes, as above |
| 2 | Function `open_water_evaporation(site)` in `ETmod`, unit test against a hand calculation | No |
| 3 | `MEASPE` = 0: use it for links | `Slapton` and the synthetic models with weather data |
| 4 | Below 0 °C: no evaporation (ice) | Slightly |
| 5 | Example `change-et-channel`: small model with a channel, one summer, once with measured and once with calculated values | – |
| 6 | Print it as its own column of the balance: evaporation from channels ([question 16](16_water_balance.md)) | Output only |

## To decide

A switch to keep the old behaviour? Recommended: **no**. No evaporation from water is a defect, not an option, and the effect is small. The changelog names it.
