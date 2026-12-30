# Question 8: Thickness of the snowpack in the energy budget

> *"The thickness Z of the snowpack is not subtracted in Equation 6.9 and Equation 6.12: the program uses z′ − d." what is the impact of that on the
> examples, but the "real" ones and synthetic? Make a proposal how to have it in there correctly (but be able to switch back to the current behaviour).*

## Answer

* **Real examples: none.** They use the degree-day method. The equations are only used with the energy budget (`MSM` = 2).
* **Synthetic examples: small.** At most 5.5 mm less snow of 98 mm after 10 days.
* **It grows with the depth.** At 1.5 m of snow the melt is 5 % higher, at 2.5 m 20 % higher.
* **Why it is missing:** `EFFDEP` = 0 since 1992 ("SPA, 05/11/92"), because the logarithm fails when the snow reaches the wind sensor. So the correction
  needs a limit.

## What happens

The turbulent exchange depends on the height of the sensor *above the surface*: D = (0.4 / ln((z′ − d − Z)/z<sub>0</sub>))² · u. Without Z the sensor seems
too high, D is too small, and there is too little heat from the air and too little evaporation.

## Impact

`timestep-snow-eb-vapour` (240 h, sensor at 2 m, density 0.3) with other depths. "Limit": z′ − d − Z at least 0.1 m.

| Snow at the start [mm] | Melted + evaporated now [mm water] | With Z and limit | Change | Without limit |
|---:|---:|---:|---:|:--|
| 1000 (the example) | 201.4 | 206.9 | +2.7 % | Same |
| 1500 | 181.8 | 191.5 | +5.4 % | Same |
| 1900 | 172.4 | 188.8 | +9.5 % | Same |
| 2500 | 163.1 | 195.4 | **+20 %** | **Stops** |

* `timestep-snow-eb-condensation`: the same picture (+2.7 % to +20 %). `timestep-snow-eb-thin-*`: about 0.01 mm.
* The effect is mainly in the heat; the evaporation is at most 0.3 mm in all runs.

## Proposal

```
:SM05a  snow thickness subtracted from the sensor height: 0 = no (default), 1 = yes
      1
```

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | `EFFDEP` = Z in both equations (`SMmod.f90:455` and `:458`), z′ − d − Z at least the larger of 0.1 m and 10 z<sub>0</sub> | Only if used |
| 2 | One warning when the limit is reached: the sensor is buried, wind and humidity do not apply | – |
| 3 | With 1: d = 0 above snow that covers the plants. d is the displacement height of the vegetation | Only if used |
| 4 | Example `change-sm-thickness` with 2500 mm (covers the limit) | – |

**First the larger errors.** In the same equations, the vapour flux is about 100 times too small because of mixed units (finding F12 in
[`snow/proposal.md`](../snow/proposal.md)). Together they are one change of the energy budget.

## To decide

One switch for all corrections of the energy budget, or one for each? Recommended: **one**. No real example uses this method, so nobody needs the
combinations.
