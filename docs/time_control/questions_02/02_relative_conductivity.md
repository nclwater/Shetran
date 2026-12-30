# Question 2: Relative conductivity

> *"The program uses an Averjanov function with n = 2 for all soils and rocks": analyse since when that is and propose how to fix that.*
>
> *"The relative conductivity is the same function for all soils, whatever the input file contains": what is the intent? If the other methods are
> already there in the code, is it possible to implement a switch in the input data (if not present, default to now) to activate them? Make a plan
> including for difference test.*

## Answer

* **Since when:** in the repository since the first commit (2019-11-28, version 4.4). The change is not in `Readme-code-changes.txt` (2012 to 2015), so
  the exact date is unknown.
* **Intent:** the comment calls it "DSATG-specific", so it was made for one project. It avoids a known problem: for van Genuchten n < 2, Mualem's K<sub>r</sub>
  falls almost vertically just below saturation. The patch then applies to **all** soil types, also to tables and to n > 2.
* **The methods are there.** The curve of each type is computed first and then overwritten (`dsatg_loop`, `VSmod.f90:5124`). A switch is about 40
  lines. One exception: type 4 (Averjanov) stops as "unfinished".
* **The effect is large.** Discharge changes by −22 to +20 %, the highest peak by up to +50 %. Existing models were calibrated with n = 2, so **the
  default must stay**.
* **The pure van Genuchten–Mualem curve is not robust**: one of eight models stops at the start. A version with an air-entry value runs in all eight.
* **The slope of the curve is wrong for van Genuchten soils** (0). Correcting it changes no result noticeably and saves iterations.

## The variants

S<sub>e</sub> = (θ − θ<sub>r</sub>)/(θ<sub>s</sub> − θ<sub>r</sub>).

| Name | K<sub>r</sub> | Comment |
|:-----|:-----|:--------|
| **Now** | S<sub>e</sub>² | Slope set to 0 for van Genuchten, not fitting for the others |
| **Now + slope** | S<sub>e</sub>² | Slope between the rows of the table |
| **By type** | van Genuchten–Mualem, table, … | What the manual promised |
| **Air entry** | Mualem, scaled at a head h<sub>s</sub> | K<sub>r</sub> = 1 above −h<sub>s</sub>. Proposed by Vogel et al. and Ippisch et al. for n < 2 [1, 2] |
| **Averjanov 3.5** | S<sub>e</sub>^3.5 | The classic exponent; still one curve for all soils |

For comparison: the Mualem curve of a clay with n = 1.1 falls like S<sub>e</sub> to the power of more than 20. So n = 2 makes fine soils far too conductive
when they are not saturated.

## Measured

Change against the current code; "steps" include the effect of repeats.

| Model | By type: discharge / highest peak / 1−NSE | Air entry 0.1 m | Averjanov 3.5 |
|:------|:--|:--|:--|
| `Slapton` | −22 % / +1 % / 0.44 | −18 % / −3 % / 0.30 | −10 % / −2 % / 0.09 |
| `Cobres` | +20 % / **+34 %** / 0.16 | +8 % / +22 % / 0.06 | +2 % / +9 % / 0.01 |
| `38014-100m-SurfaceErrors` | −11 % / **+50 %** / 0.49 | −10 % / +42 % / 0.27 | −3 % / +10 % / 0.01 |
| `change-cm-history` | −9 % / −7 % / 0.07 | −5 % / −2 % / 0.03 | −3 % / −1 % / 0.01 |
| `dunsop` | −8 % / +8 % / 0.04 | −7 % / +6 % / 0.02 | −2 % / +1 % / 0.001 |
| `Aire_at_Kildwick_Bridge-simple` | −5 % / +2 % / 0.009 | −4 % / +1 % / 0.005 | −2 % / 0 % / 0.001 |
| `foston100m` | **Stops at 0.6 h** (1073) | −4 % / −2 % / 0.002 | −4 % / −1 % / 0.002 |
| `reservoir-step1-standard` | −0.7 % / +4 % / 0.02 | −0.5 % / +3 % / 0.009 | −0.2 % / +2 % / 0.003 |

* The pattern is what theory says: drier soil conducts less. In most models, less water drains to the channels and the soil stays wetter. In
  `Cobres`, less water infiltrates, so more runs off.
* **Robustness.** By type: `Slapton` needs 1619 steps and 324 repeats instead of 807 and 1. By type **with** the slope it stops at 620 h, and
  `foston100m` at 3.4 h. Air entry with 0.02 m stops `Slapton` at 653 h; with 0.1 m it runs (840 steps, 18 repeats).
* **Now + slope:** discharge changes by less than 0.04 %. `reservoir-step1-standard`: 154349 → 147374 steps, 1332 → 517 repeats. `foston100m`: 1962
  → 1939 steps.

## Proposal

Optional record after the soil table, one value per soil type. If it is missing, nothing changes:

```
:VS05b  relative conductivity by soil: 0 = Averjanov n=2 (default), 1 = curve of the type, 2 = Mualem with air entry, 3 = Averjanov
      0      2      3
:VS05c  parameter by soil: 2: air-entry head (m), 3: exponent
    0.0    0.1    3.5
```

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Loop of the curve moved to a function `relative_conductivity(type, Se, …)`; unit tests against closed formulas | No |
| 2 | Slope from the table for all types. Together with the mixed form ([question 11](../questions_01/11_column_flip_flop.md)) | Slightly |
| 3 | `VS05b`, `VS05c`, checks: value 0 to 3, air entry > 0, warning for value 1 with n < 2 | Only if used |
| 4 | Type 4: S<sub>e</sub> to the power of `VSVGN` instead of the stop | Only new models |
| 5 | Examples, table above in the manual, `code_check.md` | – |

**Difference test:**

| Test | Expected |
|:-----|:---------|
| All short examples without the record | Identical files |
| `VS05b` = 0 for all soils | Identical files |
| Value 3 with exponent 2 | Identical files |
| Unit test: value 1 against the van Genuchten formula at 20 heads | Error of the interpolation only (< 0.1 %) |
| `Cobres`, `Slapton`, `dunsop` with 2 and 3 | The table above ± 10 % of the change |
| New example `change-vs-kr-options` (`Cobres1D`, three soils, one option each) | Own baseline |

## To decide

1. Which value should new models use? Recommended: **2 with 0.1 m**, but only after the mixed form. Until then 3 is the safe choice.
2. Should the record also be written by the tools that create models? Otherwise nobody will use it.

## Sources

1. Air-entry correction and the problem with n < 2: [HESS 25, 983 (2021)](https://hess.copernicus.org/articles/25/983/2021/hess-25-983-2021.html), with
   references to Vogel et al. (2001) and Ippisch et al. (2006)
2. Madi et al. (2018), limits for K(θ) functions: [HESS 22, 1193](https://hess.copernicus.org/articles/22/1193/2018/hess-22-1193-2018.pdf)
