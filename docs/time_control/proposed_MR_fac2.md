# Repeated time steps and steps in factors of two

Merge request text for `time_step_fac2` (from the end of `time_step_refactor`, `25c8c37`). It needs the
[first merge request](proposed_MR.md). Details are in [`implementation_record/`](implementation_record/), files 5.01 to 5.99.

## Purpose

* A time step without a valid solution is no longer accepted. It is computed again with half the length.
* Steps end exactly at the multiples of `TMAX`, so output and hotstart times are reached exactly.

**All models take other steps, so all results change slightly.**

## Changes

* **Lengths.** A step has the length `TMAX`, `TMAX`/2, `TMAX`/4 and so on. Rain (`PMAX`), snowmelt and the soft start limit it as before.
* **Repeats.** These events reject a step:

| Event | Before |
|:------|:-------|
| A correction of the overland or channel flow creates more than 10⁻⁵ m of water (1024, 1030) or does not converge (1060) | Accepted; the next step was cut |
| The subsurface does not converge (1039) | Accepted |
| Flow in a channel above `QMAX` (1029) | The run stopped at once |

* **Growth.** The step can double if the computed values are low, or after a number of steps that follows from `PALFA`. A failed step delays it.
* **Messages** of a rejected step are not printed. The PRI file gives the number of repeats at its end.
* **Hot file** version 5 holds the state of the step control. Older files can still be read, with warning 1081.
* **Output:** a row of the balance is written by the step that reaches its time, not by the next one. The nitrate budgets still come every 24 h after the
  first step with nitrate. This step is now shorter, so their times move, and there may be one budget less at the end of the run.
* **Dates** are rounded like the ends of the steps (`time_since_start`). Otherwise the daily balance could have the storages of the day before, or the last
  row could be missing, in runs over certain dates (for example 1979-11-27).
* 9 new unit tests (49 in total). With `SHETRAN_TEST_UNDO=1`, each step is computed, undone and computed again. This finds state that is not restored.

## What can stop a run now

| Case | Error |
|:-----|:------|
| A step has no valid solution, even with the shortest length (0.0003 h). The message names time, element and reason | 1073 |
| Flow that stays above `QMAX`. A shorter step does not lower a high flow | 1073 (before: 1029) |

No example stops with 1073.

## Accuracy

NSE of discharge against runs of the new version with a fraction of `TMAX` and `PMAX`:

| Model | Fraction | Before | After | Steps |
|:------|:--|---:|---:|---:|
| `Cobres` | 1/10 | 0.99932 | 0.99956 | +1 % |
| `Slapton` | 1/10 | 0.99483 | 0.99555 | +2 % |
| `Aire_at_Kildwick_Bridge-simple` | 1/10 | 0.99929 | 0.99931 | +3 % |
| `timestep-hotstart-ocflag-continuous` | 1/10 | 0.99993 | 0.99998 | +9 % |
| `38014-100m-SurfaceErrors` | 1/4 | 0.99994 | 0.99996 | −20 % |
| `change-cm-history` | 1/4 | 0.99920 | 0.99928 | +17 % |
| `foston100m` | 1/4 | 0.99999 | 0.99999 | −18 % |
| `change-zq-interpolation` | 1/4 | 0.773 | 0.775 | +1 % |
| `Slapton-3D-1year-nitrate` | 1/4 | 0.99994 | 0.99993 | 0 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 1/10 | 0.99975 | 0.99969 | +31 % |
| **`reservoir-ZQmodule-example`** | 1/4 | 0.99793 | 0.99731 | +7 % |
| **`dunsop`** | 1/10 | 0.99898 | 0.99770 | −10 % |

**`dunsop` and `reservoir-ZQmodule-example` become less accurate.** The reason is the doubling by computed values (5.7). The peak of `dunsop` is 9.42 m³/s (before 9.46,
with fine steps 9.56). A lower limit for the change of the level in a channel (now 0.05 m per step) wins back most of it, see
[record B](implementation_record/5.99_final_check_B.md). This would change all results again and is not part of this merge request.

`change-zq-derivative`, `change-zq-interpolation` and `timestep-hotstart-sluice` have a sluice with a coarse table, and their discharge depends on the step in every
version (record 5.7). An agreement with fine steps cannot be expected there, before or after.

## Results of all models

Before: end of `time_step_refactor`. NSE: discharge after against before. Residual of the water balance in mm, without the first step. Time in s, six
models at a time. Models that stop by design are left out; their exit codes do not change.

| Model | Steps before | Steps + repeats after | NSE | Residual | Most slugs per element | Time |
|:------|---:|---:|---:|---:|---:|---:|
| `38014-100m-SurfaceErrors` | 12959 | 10368 + 97 | 0.99999 | −0.905 → −0.911 | – | 348 → 270 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 14696 | 19304 + 8 | 0.99991 | −7.998 → −8.123 | 2 → 2 | 90 → 107 |
| `Aire_at_Kildwick_Bridge-simple` | 9056 | 9370 + 0 | 1.00000 | −0.156 → −0.030 | – | 5 → 5 |
| `Cobres` | 2128 | 2152 + 0 | 0.99993 | 0.488 → −0.096 | – | 3 → 3 |
| `Cobres1D` | 1943 | 1932 + 0 | – | 1.586 → 1.499 | – | < 1 |
| `Slapton` | 792 | 807 + 1 | 0.99875 | 2.028 → 2.125 | – | 5 → 6 |
| `Slapton-1D-1year-nitrate` | 8830 | 8840 + 0 | – | −0.098 → −0.099 | – | 1 → 1 |
| `Slapton-3D-1year-nitrate` | 8830 | 8840 + 0 | 1.00000 | 4.983 → 4.989 | – | 81 → 87 |
| `change-boundary-early-record` | 339 | 419 + 2 | 0.99979 | −0.020 → −0.016 | 2 → 2 | 2 → 3 |
| `change-cm-freundlich` | 459 | 537 + 2 | 0.99956 | −0.784 → −0.780 | 2 → 2 | 3 → 4 |
| `change-cm-freundlich-nan` | 339 | 419 + 2 | 0.99979 | −0.020 → −0.016 | 2 → 2 | 2 → 3 |
| `change-cm-history` | 459 | 537 + 2 | 0.99956 | −0.784 → −0.780 | 2 → 2 | 3 → 4 |
| `change-et-no-roots` | 1943 | 1932 + 0 | – | 1.170 → 1.035 | – | < 1 |
| `change-met-bad-record-ref` | 814 | 824 + 0 | – | 0.109 → 0.111 | – | < 1 |
| `change-met-blank-line` | 1943 | 1932 + 0 | – | 1.586 → 1.499 | – | < 1 |
| `change-met-date-gap` | 1943 | 1932 + 0 | – | 1.620 → 1.472 | – | < 1 |
| `change-met-date-gap-ref` | 1943 | 1932 + 0 | – | 1.620 → 1.472 | – | < 1 |
| `change-met-end-exact` | 1943 | 1932 + 0 | – | 1.586 → 1.499 | – | < 1 |
| `change-met-vegetation` | 814 | 824 + 0 | – | −0.266 → −0.267 | – | < 1 |
| `change-mn-canopy-end` | 3910 | 3920 + 0 | – | −0.098 → −0.099 | – | < 1 |
| `change-mn-two-additions` | 310 | 320 + 0 | – | −0.062 → −0.063 | – | < 1 |
| `change-sy-boundary-zero` | 459 | 537 + 2 | 0.99956 | −0.784 → −0.780 | 2 → 2 | 3 → 3 |
| `change-zq-derivative` | 913 | 942 + 1 | 0.98471 | 5.684 → 5.674 | – | 1 → 1 |
| `change-zq-interpolation` | 4931 | 4979 + 1 | 0.99911 | 5.667 → 5.661 | – | 3 → 4 |
| `dunsop` | 1894 | 1702 + 0 | 0.99927 | −1.619 → −1.700 | – | 40 → 36 |
| `dunsop-hot1` | 1894 | 1702 + 0 | 0.99927 | −1.619 → −1.700 | – | 39 → 37 |
| `dunsop-hot2` | 1171 | 1053 + 0 | 0.99923 | −1.260 → −1.310 | – | 24 → 23 |
| `foston100m` | 2382 | 1962 + 40 | 0.99999 | −176.870 → −177.263 | – | 252 → 215 |
| `reservoir-ZQmodule-example` | 160987 | 172099 + 1463 | 0.99934 | 801.409 → 798.377 | – | 123 → 129 |
| `timestep-hotstart-initial-date` | 881 | 866 + 0 | – | 0.026 → 0.024 | 5 → 6 | < 1 |
| `timestep-hotstart-initial-start` | 881 | 866 + 0 | – | 0.026 → 0.024 | 5 → 6 | < 1 |
| `timestep-hotstart-initial-write` | 1081 | 1149 + 0 | – | 1.074 → 1.089 | 8 → 12 | < 1 |
| `timestep-hotstart-ocflag-continuous` | 399 | 433 + 11 | 0.99996 | −75.684 → −75.884 | – | 58 → 60 |
| `timestep-hotstart-ocflag-restart` | 18 | 6 + 1 | – | – | – | 2 → 2 |
| `timestep-hotstart-rain-continuous` | 1943 | 1932 + 0 | – | 1.586 → 1.499 | – | < 1 |
| `timestep-hotstart-rain-restart` | 1386 | 1349 + 0 | – | 5.104 → 5.079 | – | < 1 |
| `timestep-hotstart-rain-restart-fatal` | 1710 | 1654 + 0 | – | 1.938 → 1.824 | – | < 1 |
| `timestep-hotstart-sluice` | 610 | 638 + 0 | 0.99371 | 4.090 → 4.086 | – | < 1 |
| `timestep-hotstart-well` | 820 | 867 + 0 | – | 0.448 → 0.438 | – | < 1 |
| `timestep-snow-eb-condensation` | 412 | 419 + 0 | – | 0.059 → −0.053 | 7 → 7 | < 1 |
| `timestep-snow-eb-thin-002h` | 4870 | 4880 + 0 | – | −0.259 → −0.259 | 13 → 13 | < 1 |
| `timestep-snow-eb-thin-1h` | 173 | 181 + 0 | – | 0.031 → 0.066 | 2 → 2 | < 1 |
| `timestep-snow-eb-vapour` | 412 | 419 + 0 | – | −0.041 → −0.050 | 7 → 7 | < 1 |
| `timestep-snow-et-snowfree` | 790 | 800 + 0 | – | 0.000 → 0.000 | – | < 1 |
| `timestep-snow-hotstart-transit` | 96 | 96 + 0 | – | −0.175 → −0.193 | 5 → 5 | < 1 |
| `timestep-snow-hotstart-write` | 240 | 250 + 0 | – | −0.773 → −0.771 | 29 → 36 | < 1 |
| `timestep-snow-nitrate-fullmet` | 814 | 824 + 0 | – | −0.000 → −0.000 | – | < 1 |
| `timestep-snow-stale-eruz` | 790 | 800 + 0 | – | 0.043 → 0.042 | – | < 1 |
| `timestep-snow-stale-pnet` | 240 | 240 + 0 | – | −0.069 → −0.028 | – | < 1 |
| `timestep-snow-ta-cold` | 814 | 824 + 0 | – | −0.000 → −0.000 | – | < 1 |
| `timestep-snow-ta-cold-nitrate` | 814 | 824 + 0 | – | −0.000 → −0.000 | – | < 1 |
| `timestep-snow-ta-warm` | 886 | 895 + 0 | – | −0.139 → −0.150 | 7 → 10 | < 1 |

The large residuals of `foston100m` and `reservoir-ZQmodule-example` are not new.

## Run times

Both programs at the same time on neighbouring cores, two rounds with the cores swapped. A second measurement gave the same changes within 2 %:

| Model | Before [s] | After [s] | Change |
|:------|---:|---:|---:|
| `Cobres` | 4.0 / 4.0 | 4.1 / 4.1 | +0.5 % |
| `Slapton` | 6.1 / 6.1 | 6.2 / 6.2 | +2.0 % |
| `Aire_at_Kildwick_Bridge-simple` | 5.3 / 5.4 | 5.5 / 5.5 | +3.2 % |
| `dunsop` | 32.0 / 32.1 | 29.3 / 29.4 | −8.5 % |
| `38014-100m-SurfaceErrors` | 326.9 / 330.7 | 277.4 / 281.3 | −15.0 % |
| `foston100m` | 238.6 / 240.3 | 214.1 / 216.5 | −10.1 % |
| `reservoir-ZQmodule-example` | 122.5 / 124.4 | 129.9 / 131.3 | +5.8 % |
| `Slapton-3D-1year-nitrate` | 85.2 / 86.2 | 85.4 / 86.7 | +0.4 % |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 65.6 / 66.2 | 81.6 / 80.3 | +22.8 % |

The run time follows the number of steps. Above 5 %: `Aire_at_Kildwick_Bridge-AllOptions-withdates` (+23 %) has 31 % more steps. Its `PMAX` is only 0.2 mm, so rain limits
many steps, and each is rounded down to the next length. `reservoir-ZQmodule-example` (+6 %) has 8 % more steps and repeats. The save of the state before each step
costs at most 3 % (`Slapton`, `Aire_at_Kildwick_Bridge-simple`, with 2 and 3 % more steps).

## Tests

| Test | Result |
|:-----|:-------|
| Clean build, gfortran and ifx; unit tests | No new warnings; 49 of 49 with both |
| All 62 examples | Expected exit codes. No accepted step with 1024, 1030, 1060 or 1039 |
| Each step undone once, all 62 examples | 59 identical. The other three stop by design, already in the undone step; one line of the message differs |
| `check_hotstart.py`, gfortran and ifx | 24 of 24 exact with both. Also `foston100m` (40 repeats), restarts at 240 h and 960 h |
| ifx, all 62 examples | Exit codes as with gfortran. Steps, discharge and balance too, except `reservoir-ZQmodule-example`, see below |
| ifx 2026.1 on Windows: clean build, unit tests, `check_hotstart.py`, all 62 examples | 49 of 49; 24 of 24 exact. Exit codes as expected. Steps, repeats, balance residual and slugs as in the table above, except `reservoir-ZQmodule-example` (172874 + 1550 steps, as ifx on Linux) |
| Debug build with bounds checks, 60 examples | No errors, results as in Release |
| Address and undefined-behaviour sanitizer, 59 examples | No errors, results as in Release |

## Known limits

* **The store of 400 meltwater slugs per element is still fixed.** Short steps on a deep snow pack fill it, and the run stops with 1078. Repeats can add
  short steps. The highest number in the examples that run to their end is 36 (`timestep-snow-hotstart-write`; 29 before). A real solution is item F7 of the snow
  proposal, which is not planned yet.
* The step is not controlled by an error estimate. A step with a valid solution can still be inaccurate.
* The start of rain records and boundary records is not the end of a step, except at multiples of `TMAX`.
* The overland and channel flow is still solved once per step, without iteration.
* Eight errors 1036 are left in `reservoir-ZQmodule-example`: one column reached its limit of iterations, but the whole subsurface converged. The step is therefore
  accepted.
* **Results depend more on the compiler.** The length of a step now depends on computed values, so a rounding difference can change it. In
  `reservoir-ZQmodule-example`, ifx takes 172874 steps and gfortran 172099, and the NSE between them is 0.9997 (end of A: same steps, 0.99999). gfortran with
  fused multiply-add differs from the normal build in the same way, from the same step on.

## Open checks

* No example has flow above `QMAX`. This was tested on copies of `Cobres` (record 5.5).
* `docs/user_manual`: the changes are collected in [`user_manual_corrections.md`](implementation_record/user_manual_corrections.md).
