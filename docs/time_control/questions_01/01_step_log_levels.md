# Question 1: Show what shortens the step and what keeps it from doubling

> *Setup debug levels so that one can see which part causes the time step to reduce or is keeping it from being doubled. Maybe add two more modes, one
> like the current one + what halves the time step and then that one + what keeps it from doubling?*

## Answer

Yes, and it is cheap. All decisions are made in one module (`mod_time_control`), so three levels are enough:

| Level | Output |
|:--|:-------|
| 0 | As now: the PRI file gives the number of repeats at the end of the run |
| 1 | Level 0, a row for every event that **shortens** the step, and a summary at the end |
| 2 | Level 1, and a row for every step below `TMAX` with the reason that **keeps it from doubling** |

A prototype outside the repository did this for 15 example models. In the six models where it was checked, the results with the log are identical to
those without.

**What it already shows:** `PMAX` causes most of the short steps in most models. See the table below and [question 5](05_rain_limit.md).

## What the log can name

| Event | Reason | Extra information | Known today |
|:------|:-------|:------|:--|
| Step gets shorter (level 1) | Rain above `PMAX` | Station | No |
| | Snowmelt limit (0.5 h) | – | No |
| | Soft start | – | No |
| | Repeat after a failure | Reason and element, from `time_report_failure` | Only if the run stops (1073) |
| Step does not double (level 2) | Value above its limit: depth created, iterations, `QMAX`, level change | Value and element | No |
| | Waiting after a repeat (`n_wait` steps) | Steps left | No |
| | Waiting for a multiple of the longer step | – | No |

**The last reason needs care.** After any cut the step must first reach a multiple of the longer length. In the raw log this "waiting for the grid" is
the most frequent entry in eight of the ten models below, but it is only a consequence. The summary should therefore carry the first cause forward
until the step is back at `TMAX`.

## What the prototype shows

Steps that are needed in addition to the smallest possible number (all steps of length `TMAX`), by first cause:

| Model | Steps | Extra steps | Rain (`PMAX`) | Repeat, channel or overland correction | Repeat, subsurface | Melt | Soft start | Level change |
|:------|---:|---:|---:|---:|---:|---:|---:|---:|
| `Cobres` | 2152 | 688 | 496 | – | – | – | 80 | 112 |
| `Slapton` | 807 | 87 | 5 | – | 2 | – | 77 | 3 |
| `Slapton-3D-1year-nitrate` | 8840 | 80 | – | – | – | – | 80 | – |
| `Aire_at_Kildwick_Bridge-simple` | 9370 | 586 | 506 | – | – | – | 80 | – |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 19304 | 14902 | 14073 | – | 42 | 725 | 53 | 9 |
| `change-cm-history` | 537 | 392 | 234 | – | 8 | 88 | 53 | 9 |
| `dunsop` | 1702 | 285 | 202 | – | – | – | 72 | 11 |
| `foston100m` | 1962 | 522 | 144 | 228 | 78 | – | 7 | 65 |
| `38014-100m-SurfaceErrors` | 10368 | 1608 | 754 | 774 | – | – | 78 | 2 |
| `reservoir-ZQmodule-example` | 172099 | 104179 | 89770 | – | 13865 | – | 74 | 408 |

The repeats themselves (failed computations) are not counted here: 40 in `foston100m`, 97 in `38014-100m-SurfaceErrors`, 1463 in
`reservoir-ZQmodule-example`.

## Proposal

**Setting.** An environment variable `SHETRAN_STEP_LOG=0|1|2`, read once like `SHETRAN_TEST_UNDO` (`run_sim.f90:246`). It does not change results, so
it does not belong in the model input, and no input format changes. The alternative is an optional sixth value in FR20 (now `4F7.0,L7`), which is
stored with the model but needs a change of the manual.

**Output.** A separate file `output_<name>_time_step.csv`, because the PRI file is not suited for many rows. One row per event. The rows only show the
format:

```text
time_h, length_h, level, event, reason, element, value, limit
118.00000, 0.03125, 5, shortened, rain above PMAX, , ,
2.00000, 0.12500, 3, repeated, the subsurface did not converge (1039), 0, 11, 10
121.93750, 0.03125, 5, not doubled, level change, 59, 0.0592, 0.05
```

**Summary** in the PRI file at level 1 and 2: the table above for this run, and the five elements that are named most often. For many users this will
be enough.

**Size.** The prototype wrote about 90 bytes per step. That is 0.2 MB for `Cobres` and 16 MB for the 7.7 years of `reservoir-ZQmodule-example` (172099
steps). Level 1 is much smaller. No limit on the number of rows is needed.

**Changes to the code**

| Where | What |
|:------|:-----|
| `mod_time_control:time_start_step` | Keep the reason when the level does not fall, and when a limit raises it |
| `mod_time_control:time_shorten_step` | Optional argument for the reason; `TMSTEP` passes the station |
| `mod_time_control:time_report_value` | Optional argument for the element |
| `mod_time_control:time_reject_step` | Writes the row for a repeat. Reason and element are already there |
| `OCmod:OCSIM`, `VSmod:VSSIM` | Pass the element with the largest value |
| `rest:extra_output` | Summary |
| Unit tests | One test per reason |

The state of the log does not go into the hot file. After a restart the first cause is unknown until the next event, and the summary covers only the
current run.

**If the error control of [question 4](04_error_control.md) follows**, it adds one reason ("error estimate") with the kind (channel, land, soil), the
element and the ratio to the tolerance. The log should come first, because it is the tool to tune the error control.

## To decide

1. Environment variable (recommended) or value in FR20?
2. Should the summary appear at level 0 as well? It is useful, but it changes the PRI file of every model once.
