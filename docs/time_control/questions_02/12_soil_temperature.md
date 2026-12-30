# Question 12: Soil temperature of the nitrate component

> *"The air temperature is set to 10 °C at all times, and 2 °C are added for the surface. The soil therefore always has 12 °C […]": Are the "2 °C" added
> constant or derived from the air temperature & radiation or similar? How big would the impact be of using the air temperature information instead?
> Proposal needs a switch to be able to enable the "right" way.*

## Answer

* **Constant.** `DIFFGA` = 2.0 (`MNmod.f90:5211`), not derived from anything. A simple allowance for the soil surface being warmer than the air on average.
* **The rest exists and works:** a heat equation down to 10 m with a realistic diffusivity (8·10⁻⁷ m²/s) is solved in every step. It only gets a
  constant at the top.
* **Impact:** nitrate at the outlet changes by −2 % in winter to +4 % in autumn. The turnover of carbon falls by 10 %.
* **The 2 °C matter as much as the seasons.**

## Impact

`Slapton-3D-1year-nitrate`. The model has no temperature data, so I used a wave: mean 10 °C, coldest in late January (4 °C), warmest in late July (16 °C).

| | Mean concentration | Lowest / highest month | Released CO₂ | Lost nitrogen |
|:--|---:|:--|---:|---:|
| Seasons, +2 °C | +1.3 % | −1.9 % (April) / +4.4 % (December) | −10 % | +0.8 % |
| Seasons, +0 °C | +0.9 % | | −24 % | −3.5 % |
| Constant 10 °C, +0 °C | −0.6 % | | −14 % | −5.1 % |

* The effect is delayed: the warm summer makes more nitrate, which arrives in autumn and winter.
* The change in the mean is small, because warm and cold months cancel. It grows with the years, because the organic pools change.
* **Real data have more scatter** and may include frost. Below 0 °C the reaction of the rate functions must be checked.

## Proposal

```
:MN29a  soil surface temperature: 0 = 12 deg C (default), 1 = air temperature + offset
      1
:MN29b  offset (deg C)
    2.0
```

| Step | Content |
|:-----|:--------|
| 1 | One temperature profile **per station** instead of one for the catchment. Each element uses the profile of its station |
| 2 | Air temperature from `TA`: from the `MED` file, or from the files of highest and lowest temperature |
| 3 | Error if the switch is 1 and there is no temperature data |
| 4 | Start profile: annual mean of the air + offset. Now 12 °C; otherwise the first months are only adjustment. Needs one more value or a warm-up year |
| 5 | Hotstart: the profile per station |
| 6 | Under snow: the surface stays at 0 °C or below, whatever the air does. Simple rule: with more than 0.1 m of snow, use min(T<sub>a</sub>, 0) |
| 7 | Examples: `timestep-snow-ta-cold-nitrate` with the switch, and `Slapton-1D-1year-nitrate` with a generated temperature file |

**Difference test:** switch 0 or no line: identical. Switch 1 with 10 °C in the file and offset 2: identical to now. This proves that only the source of
the value changed.

## To decide

1. The offset as input (recommended, default 2), or 0? With 0, all calibrated rates have to be adjusted.
2. Is an elevation correction needed (−0.65 °C per 100 m)? Not in the first version.
