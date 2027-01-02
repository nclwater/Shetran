# Question 6: Time step while a gate moves

> *Optimise the default value to which the time step is set when a controlled ZQ starts to move. E.g. time step at most a quarter of the time it takes to open->close or similar.*

## Answer

* **A quarter of `full_travel_s` is the right value.** It halves the error of the lake level during movements. Shorter steps bring nothing more.
* **It is one constant:** `BELOW_TRAVEL = 0.999` in `mod_zq_gate.f90:47` becomes `STEP_PER_TRAVEL = 0.25`.
* **The cost is negligible** for gates that move now and then: +55 steps of 90,000 in `reservoir-ZQmodule-example`. It doubles the steps only if a gate moves nearly all the time.
* **The error control of [document 1](01_error_control.md) does not replace this limit.** It reacts after the movement has started.

## Test

Step at most x · `full_travel_s`. Reference: 1/32 of the step and x = 0.03. Error of the level above the gate [mm], RMS over the hours with movement and the 3 hours after them:

| x | `zq-back-and-forth`<br>600 s, moves in 449 of 480 h | `zq-short-interval`<br>1800 s | `zq-discharge-check`<br>7200 s | Steps in `zq-back-and-forth` |
|:--|---:|---:|---:|---:|
| No limit | 29.1 | 7.2 | 38.5 | 934 |
| 1 (now) | 2.8 | 7.2 | 38.5 | 2153 |
| 1/2 | 2.6 | 7.2 | 38.5 | 2595 |
| **1/4** | **1.2** | **5.7** | **36.4** | 4786 |
| 1/8 | 1.2 | 5.0 | 35.3 | 7025 |
| 1/16 | 1.2 | 4.5 | 34.8 | 11065 |

* The mean discharge behaves in the same way: RMS error 0.011 → 0.006 m³/s in `zq-back-and-forth`, out of 2.7.
* **Why no more gain?** The discharge uses the mean opening of the step, so the movement itself is exact. What remains is the general error of the step.
* `zq-discharge-check`: the opening differs from the reference in two hours, because the checks see a slightly different flood. This causes the 38 mm, not the movement.
* `zq-reversing-flow` and `zq-flap` (4 h travel, `TMAX` 0.1 h) and `timestep-hotstart-sluice` (gate closed most of the time) do not react.
* With the error control (F = 0.5) the picture is the same: 1.9 → 1.3 mm in `zq-back-and-forth`, and no gain below 1/4. **Without the limit, the error control alone gives 13.6 mm.**

## Details

* **Full travel, not the actual way:** a movement from 0.3 to 1 takes 70 % of `full_travel_s` and so gets about 3 steps. Using the actual way would make short corrections very expensive.
* **The result is rounded down to `TMAX`/2^k.** With 1800 s and `TMAX` = 1 h, the step is exactly 450 s (now 900 s).
* **Shortest case:** the smallest permitted travel of 60 s gives steps of 14 s, well above the limit of 1 s.

## Plan

One commit: constant, comment, unit test `zq_gate` (limit for a moving and a standing gate), line in the user manual. New baselines for the ZQ models with moving gates.

## To decide

Nothing. An input value is not needed.
