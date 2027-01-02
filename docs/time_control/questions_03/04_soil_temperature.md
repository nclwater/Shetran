# Question 4: Soil temperature from the weather data

> *Use the meteo temperature to compute soil temperature (questions_02/12).*

## Answer

* **Straightforward, about 80 lines.** The heat equation exists. It only needs the air temperature of each station instead of the constant 10 °C.
* **The effect is confirmed with measured data:** nitrate at the outlet +1.4 % in the mean, −3.5 % (April) to +4.8 % (December) per month. The synthetic wave used in
  [question 12 of the second series](../questions_02/12_soil_temperature.md) gave +1.3 %, −1.9 % and +4.4 %.
* **The start profile and the vertical grid do not matter** for this model (< 0.1 %). The grid should still be refined, because it costs nothing and is wrong for hourly data.
* **The offset of 2 °C matters a little:** without it, the mean is 0.5 % lower.

## Impact

`Slapton-3D-1year-nitrate` with daily temperatures of the Aire for the same year (1990, mean of the stations, 9.7 °C). Change of nitrate at the outlet against now:

| Variant | Mean | Lowest / highest month |
|:--------|---:|:--|
| **Air + 2 °C, 12 nodes, start = mean + 2 °C** | +1.35 % | −3.5 % / +4.8 % |
| The same with the present 11 nodes of 1 m | +1.35 % | −3.5 % / +4.9 % |
| The same, started at 12 °C | +1.36 % | −3.5 % / +4.8 % |
| Without the 2 °C | +0.86 % | −6.2 % / +4.9 % |
| Cold year (1986: mean 7.9 °C, 30 days below 0 °C) | +0.89 % | −6.6 % / +4.8 % |

The turnover inside the soil changes much more: −40 to −90 % in winter months, +40 to +75 % in summer, see [`mn/README.md`](../mn/README.md).

## The vertical grid

The nodes are 1 m apart. Daily waves only reach about 15 cm, so they cannot be represented. Error of the temperature with hourly data (annual, weather and daily waves, against 2 cm nodes):

| Depth [m] | 0.05 | 0.15 | 0.3 | 0.5 | 0.8 |
|:----------|---:|---:|---:|---:|---:|
| Now, 1 m nodes: RMS error [°C] | 0.9 | 1.9 | 2.0 | 1.5 | 0.7 |
| 12 nodes, distance growing from 5 cm | 0.03 | 0.06 | 0.07 | 0.04 | 0.03 |
| Now: daily range (correct: 5.0, 2.4, 1.0, 0.4, 0.2 °C) | 7.0 | 6.3 | 5.2 | 3.7 | 1.5 |

The mean of the rate factors is wrong by less than 1 %, so this is about correctness, not about results. Nodes: 0, 0.05, 0.1, 0.2, 0.35, 0.55, 0.85, 1.3, 2, 3.2, 5.5, 10 m.

## Proposal

| Situation | Behaviour |
|:----------|:----------|
| Temperature data exist (`MED` file, or files of the highest and lowest temperature) | **Used by default.** Message in the PRI file |
| No temperature data | 10 °C as now, with a warning |
| Optional record `:MN36`, after the other temperature records (`MN35`, `MN35a`) | `1` air + offset, `0` constant; offset [°C], default 2.0; start temperature [°C], default: mean of the first 365 days of the series + offset |

This differs from the second series, which proposed the old behaviour as default. Reason: the request now is to use the data, and no example with nitrate **and** real temperature exists whose
results would change. The two synthetic ones (`timestep-snow-ta-cold-nitrate`, `timestep-snow-nitrate-fullmet`) change.

| Step | Content |
|:-----|:--------|
| 1 | `MNTEMP`: one profile per weather station, used for all elements of this station. Diffusivity 8·10⁻⁷ m²/s as a named constant; `Z2` is no longer part of it |
| 2 | Grid of 12 nodes |
| 3 | `TA(station)` as input, passed by `MNCONT` |
| 4 | Under more than 0.1 m of snow: surface = min(T<sub>a</sub>, 0), without offset |
| 5 | Hotstart: profiles per station. Older hot files: the one profile is used for all stations |
| 6 | Input record, messages, manual |
| 7 | Examples: `Slapton-1D-1year-nitrate` with the temperature files used here as `change-mn-temperature` |

**Tests:** constant 10 °C in the files and offset 2 give the results of now (only the last digits differ because of the grid). Unit test of the heat equation against the analytical solution for a
sine wave at 0.1, 0.5 and 2 m.

**Below 0 °C** the rate functions are safe: the segmented form is 0, the Q10 form goes on smoothly. Frozen soil (latent heat) is not modelled, so temperatures just below 0 °C are reached too early.

## To decide

1. Use the data by default if they exist (recommended), or only if the record is set?
2. The offset stays at 2 °C? Recommended: yes, the rates were calibrated with it.
