# Question 11: Mobile fraction, diffusion and dispersion

> *"Two parameters are fixed, whatever the input file contains (lines CM57, CM59 and CM61)": make a proposal on how to fix it. Examples need to be
> generated.*

## Answer

* **Passing the values on is easy** (about 30 lines). They are read and then thrown away; φ = 0.5 and D = 3·10⁻⁸ m²/s are used.
* **It must be a switch.** All existing files contain meaningless values, for example 0.5 m²/s for the diffusion (real: about 10⁻⁹).
* **φ (`CM57`) has an effect:** ±1 % in the mean and up to 3 % in the highest concentration at the outlet.
* **Dispersion (`CM61`) has almost no effect, whatever the value.** The numerical method hides it. This is the more important finding: the input would
  look active, but would not do anything.

## Why the dispersion does nothing

The coefficient between two cells is the largest of three values (`CMmod.f90:1016`): 0, D/Δz ∓ q/2, and the pure upwind value. As soon as
|q|·Δz/D > 2, D drops out. The scheme then has its own, numerical dispersion of about |q|·Δz/2, i.e. a dispersivity of **half a cell**: 0.05 m in cells of 0.1 m,
1 m in cells of 2 m.

A physical dispersivity only matters if it is larger than that. The current constant drops out for the same reason in all cells with fast flow.

| Variant | `Slapton`: mean / highest / 1−NSE at the outlet | `change-cm-history` |
|:--------|:--|:--|
| Dispersivity 0.01, 0.1 or 0.5 m, diffusion 10⁻⁹ m²/s | 0.00 % / 0.00 % / 0.00000 | 0.00 % |
| φ = 0.25 | −0.98 % / −1.21 % / 0.027 | −0.5 % / −0.6 % |
| φ = 0.80 | +0.97 % / +1.89 % / 0.030 | +0.6 % / +0.6 % |
| φ = 0.95 | +1.23 % / +2.53 % / 0.053 | +0.9 % / +0.9 % |

In the soil, the dispersion changes the concentration by at most 0.009 (mean 0.74) in single cells, the same for all three values.

## Proposal

**Input.** A switch before `CM57`; without it everything stays:

```
:CM56  parameters of CM57, CM59, CM61: 0 = fixed values (default), 1 = as given
      1
```

**Equation** for the dispersion, with the tortuosity of Millington and Quirk:

> D = D₀ · θ^(10/3)/θ<sub>s</sub>² + a<sub>L</sub> · |q|

| Step | Content |
|:-----|:--------|
| 1 | Keep the three arrays in `CONT_CC`; `PHI` and `DISP` return them if the switch is 1. θ<sub>s</sub> from the soil (the prototype uses 0.45) |
| 2 | Checks with the switch: 0 < φ ≤ 1; D₀ ≤ 10⁻⁸ m²/s; 0 ≤ a<sub>L</sub> ≤ 10 m. So the old files (0.5) stop with a clear message instead of giving nonsense |
| 3 | Warning at the start if a<sub>L</sub> is smaller than half the cell in most cells: "numerical dispersion is larger" |
| 4 | Without the switch: one warning if the file differs from the fixed values, like 1082. **All** current files would get it |
| 5 | Later, separately: a scheme with less numerical dispersion (e.g. TVD limiter). Only then does `CM61` really work |

**Examples:**

| Example | Content | Check |
|:--------|:--------|:------|
| `change-cm-parameters` | `Slapton`, 5 days, switch on, φ = 0.8, D₀ = 10⁻⁹, a<sub>L</sub> = 0.1 | Baseline |
| `change-cm-parameters-fixed` | The same file, switch 0 | Identical to a run without the line |
| `change-cm-column` | One column, saturated, constant flow, cells of 0.05 m, a<sub>L</sub> = 0.2 m | Analytical solution of Ogata and Banks |
| `change-cm-parameters-invalid` | Switch on with the old 0.5 | Stops, exit code 1 |

I did not add them, because they need the new input line first.

## To decide

Activate only φ now, and D together with step 5? **Recommended.** An input value that is accepted but has no effect is the problem we started with.
