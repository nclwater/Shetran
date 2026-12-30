# Question 3: Is the slow ramp-up still necessary?

> *With the variable up-time step limits given, is the slow ramp up still necessary?*

## Answer

**With the current control: yes, for some models.** The limits on the computed values only prevent *doubling*. They cannot shorten a step that starts
at `TMAX`, so without the soft start the first steps are long, and nothing corrects them.

**With an error control that can reject a step ([question 4](04_error_control.md)): no.** The error control finds the short steps at the start by
itself.

## What the soft start does

The limit is 0.05 · `TMAX` · 1.03^`NSTEP` during the first 102 steps, rounded down to `TMAX`/2^k. It has a fixed cost of 53 to 80 extra steps, in all
models except `foston100m`, where repeats dominate. This is 10 % of the steps in `Slapton` (720 h) but below 1 % in runs of a year or more.

## Test without soft start

Soft start switched off (`BSOFT` = F), everything else unchanged. 1−NSE of discharge is against runs with fine steps (see [README](README.md));
smaller is better.

| Model | Steps with → without | 1−NSE with → without | Peak error with → without | Largest error in the first 48 h, with → without [m³/s] | Largest flow |
|:------|:--|:--|:--|:--|---:|
| **`Slapton`** | 807 → 737 | 0.0048 → **0.13** | −1.6 % → **+26 %** | 0.006 → **0.21** | 0.24 |
| **`change-cm-history`** | 537 → 477 | 0.0015 → 0.0031 | +1.1 % → +1.1 % | 0.8 → **2.7** | 38 |
| **`Aire_at_Kildwick_Bridge-AllOptions-withdates`** | 19304 → 19236 | 0.00029 → 0.00034 | +0.6 % → +0.6 % | 0.7 → **2.6** | 49 |
| `dunsop` | 1702 → 1639 | 0.0025 → 0.0025 | −1.5 % → −1.5 % | 0.04 → 0.14 | 9.6 |
| `Cobres` | 2152 → 2072 | 0.00037 → 0.00037 | −1.4 % → −1.4 % | 0.10 → 0.12 | 1256 |
| `Aire_at_Kildwick_Bridge-simple` | 9370 → 9290 | 0.00009 → 0.00009 | −0.4 % → −0.4 % | 0.11 → 0.13 | 24 |
| `reservoir-ZQmodule-example` | 172099 → 172894 | 0.0027 → 0.0026 | +1.1 % → +1.3 % | 0.02 → 0.03 | 80 |

* **`Slapton` is spoiled.** The initial state is not in balance, water leaves the slopes quickly, and one step of 1 h turns this into a false peak
  that is higher than every real one.
* In the other models the error is limited to the first days. It matters if the start of the run is evaluated, or if there is no warm-up period.
* None of the seven runs fails. So nothing warns the user.

## Without soft start, but with error control

| Model | Steps + repeats | 1−NSE | Peak error | Largest error in the first 48 h [m³/s] |
|:------|:--|---:|---:|---:|
| `Slapton`, now | 805 + 0 | 0.0051 | −0.7 % | 0.006 |
| `Slapton`, error control, F = 0.5 | 807 + 30 | 0.0040 | +2.7 % | 0.010 |
| `Slapton`, error control, F = 0.2 | 942 + 71 | 0.0017 | +0.2 % | 0.005 |
| `Cobres`, now | 2152 + 0 | 0.00054 | −2.3 % | 0.10 |
| `Cobres`, error control, F = 0.2 | 2423 + 63 | 0.00022 | −1.9 % | 0.11 |

All with interpolated storage coefficient ([question 2](02_iteration_limits.md)). The error control of these runs also replaces `PMAX`. F is the
factor on its tolerances. With F = 0.5, the start of `Slapton` is somewhat less accurate than with the soft start, but far from the false peak above.

## Options

| Option | Effect | Assessment |
|:-------|:-------|:-----------|
| A. Keep it | Up to 80 extra steps per run | Recommended until the error control exists |
| B. Start at `TMAX`/32 and let the computed values decide on the growth | An earlier test in `Cobres` gave the same accuracy with 3 % fewer steps | Not recommended alone. The level change only covers channels, but the false peak in `Slapton` comes from the slopes |
| C. Remove it when the error control becomes the default | The first steps are chosen by the error | Recommended as the final state |

For C, the first step has no earlier rate of change, so its error estimate is far too large and it is always rejected down to the shortest allowed
length. This is harmless (6 repeats once per run), but it is cleaner to start directly at `TMAX`/32.

`BSOFT` stays in FR20 for the format. It would then have no effect, with a warning.

A short first step **without** error control (like B) was tested later, see [question 17 of the second series](../questions_02/17_low_start.md).

## To decide

Keep the soft start for now (A), and remove it with the error control (C)?
