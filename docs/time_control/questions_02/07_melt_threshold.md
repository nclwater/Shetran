# Question 7: Melt threshold of 2 °C

> *"The program uses Equation 6.1 with T0 = 2 °C, not Equation 6.2 […]. The value of 2 °C is fixed and cannot be changed in the input files.": which case
> is that? And how hard is it to put in a switch to use override that?*

## Answer

* **The case:** the degree-day method (`SM03`, `MSM` = 1). All real models with snow use it. The energy budget (`MSM` = 2) has no such threshold.
* **Easy:** two uses of the constant in `SMmod.f90:444`, one optional input record, one check. About 20 lines.
* **2 °C is unusual.** Common values are −1 to 1 °C, mostly 0 °C [1, 2]. 0 to 2 °C is the usual range for the change from **rain to snow**, which is a
  different threshold. Here snow falls at T<sub>a</sub> ≤ 0 °C.
* **The melt factor was calibrated together with it.** Whoever changes T<sub>0</sub> must also adjust `DDF`.

## Impact

Only T<sub>0</sub> changed, `DDF` as before:

| Model | | 2 °C (now) | 1 °C | 0 °C |
|:------|:--|---:|---:|---:|
| **`Aire_at_Kildwick_Bridge-AllOptions-withdates`** (1 year) | Discharge [mm] | 1224.4 | 1222.5 | 1220.6 |
| | 1−NSE against now | – | 0.017 | 0.027 |
| | Highest peak | – | +1.2 % | **+13.2 %** |
| | Mean of the fine sediment | – | +2.5 % | +1.9 % |
| `timestep-hotstart-initial-write` (synthetic) | Snow at the end [mm water] | 186.8 | 96.9 | 0 |
| `timestep-snow-ta-cold` (synthetic, below 0 °C) | Snow at the end [mm water] | 172.0 | 172.0 | 172.0 |

The annual balance hardly changes; the time of the melt does.

## Proposal

```
:SM03a  melt threshold (deg C), default 2.0
    0.0
```

* Directly after `SM03`, read only if the heading is there. Ignored with a warning if `MSM` = 2.
* Allowed: −5 to 5 °C, otherwise fatal error. Print the value used in the PRI file, also the default.
* **Tests:** all snow examples without the record: identical. With 2.0: identical. New example `change-sm-threshold` (`timestep-snow-ta-warm` with 0 °C):
  melt per step = `DDF` · T<sub>a</sub>, by hand.
* Later, if needed: the same for the rain/snow threshold.

## To decide

Constant for the catchment (recommended, like `DDF`), or one value per element?

## Sources

1. [Matthews et al. (2014)](https://mural.maynoothuniversity.ie/id/eprint/18758/1/Matthews_et_al_2014.pdf), citing Hock (2003) ·
2. [HESS 30, 2613 (2026)](https://hess.copernicus.org/articles/30/2613/2026/hess-30-2613-2026.html)
