# Time steps in factors of two, with repeated steps

Proposal for step 5 of [`work_plan_basis.md`](work_plan_basis.md), after the
hotstart (step 4). It has two parts, to be committed and tested separately:

1. **Factors of two.** The step is always the full step divided by a power of
   two, and it only grows where the full-step times are still reached.
2. **Repeated steps.** A step that goes wrong is undone and computed again with
   half the length, as in hydraulic models.

It builds on `mod_time_control` from
[`refactor_analysis.md`](refactor_analysis.md) (work steps 1–6 there come
first). Today's behaviour is described in
[`overview_current.md`](overview_current.md); "obs. *n*" refers to its
section 9.

Source state: `49beddd` (branch `dev_snow`). Nothing in `src/` or `examples/`
was changed. The numbers below come from a prototype in a separate copy of the
source (gfortran 16.2.1, release build); section 7 lists what it covers.

## Conclusion up front

Both parts are feasible. Part 2 is smaller than expected, because only ET,
snow, VSS and OC have to be undone. Sediment, contaminants, nitrate, the water
balance and all output run after the point where a step is accepted or rejected.

| | Today | Part 1 | Part 2 |
|:--|:--|:--|:--|
| Full-step times reached (Cobres, 1 h) | 0 of 1464 | 1464 of 1464 | as part 1 |
| Steps, `foston100m`, first 312 h | 694 | 886 | 547 + 18 repeated |
| Steps after a flow correction | 1 cut of ÷100, ≈ 95 steps to recover (`PALFA` = 0.05) | same | usually 1–2 halvings |

* **Computed values decide when the step doubles**, as in hydraulic software
  (section 3.5). Rain, snow and channel flow have a usable value. OC corrections
  and VSS failures give no reliable early sign, so after a repeat the step waits
  for a number of steps set by `PALFA`.
* **One more value is needed:** the largest change of the channel water level
  per step, at most 0.05 m. Without it the step is back at 1 h before the flood
  wave has passed.
* **Rain needs a record buffer first.** Without it, rounding a step down to a
  factor of two loses rain. The buffer also fixes the wrong rain after a
  hotstart (obs. 10).
* **All results change slightly in part 1**, because every step time moves. All
  `output_should` need updating. Part 2 changes them again, because the new
  doubling rule also changes the step times.
* **Normal models gain little water balance from part 2.** The `OCFIX`
  corrections are small there already (at most 4 m³ in one year, in
  `Aire_at_Kildwick_Bridge-simple`). The gain is that no step with a failed
  solution is accepted any more.
* **A step that still fails at the smallest length ends the run** (section 3.4).
  None of the tested models gets there, once a level above the sluice table is a
  fatal error of its own (section 8).

## 1. Decisions and assumptions

| # | Topic | Decision |
|:--|:------|:-----------|
| 1 | "Target output step" | The full step `TMAX`. Every multiple of `TMAX` since the simulation start is the end of a step |
| 2 | Output intervals | If they are a multiple of `TMAX`, they are reached exactly. Otherwise they are interpolated as today |
| 3 | `PMAX`, soft start, snow cap | Rules stay; the resulting limit is rounded down to the next factor of two |
| 4 | Doubling | Allowed if the computed values are below their limits (your decision). `PALFA` sets the waiting time |
| 5 | VSS did not converge | The step is halved and repeated (your decision) |
| 6 | Smallest step fails | Fatal error (your decision). The smallest step is a named constant, so it is easy to lower later |
| 7 | Water level above the sluice (ZQ) table | Fatal error (your decision), to be reworked later. Done before this plan, see section 8 |

## 2. Part 1: factors of two

### 2.1 Blocks and levels

The run is divided into blocks. A block ends at the next multiple of `TMAX`, or
at the end of the run. Inside a block of length *L* the step is *L*/2^*k*, with
level *k* = 0 for the full step.

```text
time     0           1           2           3           4           5  (× TMAX)
level    |-----0-----|--1--|--1--|-----0-----|--1--|-2|-2|-----0-----|
             full     half  half     full     half              full
```

* The step may get **shorter** at any time.
* It may get **longer** only by one level, and only if the longer step also
  starts on its own grid. After one half-step the next one must also be a
  half-step (or shorter), and after two the full step is possible again.

The position in the block is an integer counter, not a sum of step lengths. So
`UZNOW` has no accumulated rounding error, and at the end of a block it is set
to the block end itself.

A block normally has the length `TMAX`. Only the last block of the run can be
shorter, and the first block after a hotstart in mode 2
([`changes_hotstart.md`](changes_hotstart.md), section 4.7) at an odd time. In
mode 0 a restart continues within the block of the stored run (work plan commit
[5.2](work_plan01/5.02_factor_two_steps.md)). The run then also ends exactly at
`TTH` instead of up to one step later.

### 2.2 Choosing the level

```fortran
level = MAX(level_aligned, &          ! coarsest level that starts on its own grid
            level_growth, &           ! at most one level coarser than the last step
            level_for(limit))         ! smallest k with L/2**k <= limit
DO WHILE (rain_depth(UZNOW, UZNOW + block_length/2**level) > PMAX)
   level = level + 1
END DO
```

| Limit | Today | Part 1 |
|:------|:------|:-------|
| Growth | × (1 + `PALFA`) per step | One level, if aligned and allowed by `PALFA` (2.3); in part 2 by the computed values (3.5) |
| Soft start | `TMAX`·0.05·1.03^n, 102 steps | Same formula as limit: 8 steps at 1/32, then 24, 24, 23, 23 steps at 1/16 to 1/2 |
| Snow cap | 0.5 h | Same; level 1 for `TMAX` = 1 h |
| `PMAX` | Step ends when the depth is reached | Longest step with a depth ≤ `PMAX` |
| Cut after 1024/1030/1060 | ÷100 | ≤ 1/100 of the last step, i.e. 7 levels (÷128). Removed in part 2 |
| Lower limits | 0.0003 h; 5·10⁻⁵ h | Same: level 11 and 14 for `TMAX` = 1 h |

### 2.3 Growth in part 1

Part 1 has no repeats and does not yet know the computed values. There, `PALFA`
alone limits the growth: the step may double after *N* = ⌈ln 2/ln(1 + `PALFA`)⌉
steps at one level, i.e. 15 for 0.05, 5 for 0.15, 4 for 0.25. The average growth
is then never faster than today.

The rule based on computed values follows in part 2 (section 3.5). Without
repeats it would make things worse: after a cut the step grows back faster, and
in `foston100m` the number of steps with OC corrections rises from 4 to 15.

### 2.4 What else has to change

**Rain records need a buffer.** Today `TMSTEP` reads ahead, cuts the step inside
the last record it read, and continues from there. If the cut is then rounded
down, the step can end before that record starts, and the rain of the earlier
records is lost. The met data therefore go through a small buffer: records are
kept until the simulation time has passed them, and the depth is computed for
any interval. This applies to the `PRD` records and to the complete records in
full-met mode (`MED`). With the buffer the rain total equals the records
exactly. After a hotstart, today's run gets 6.667 mm too much
(`timestep-hotstart-rain-restart`); with the buffer the error is 0.

**Outputs that test the time.** Step ends now coincide with output times. Today
this is rare; it already happens in `timestep-snow-stale-pnet`, whose steps are
exactly 1 h, so its mass balance rows come one step late (work plan commit
[5.1](work_plan01/5.01_output_exact_times.md)).

| Place | Test | Action |
|:------|:-----|:-------|
| `FRmod.f90:2935`, periodic mass balance | `uznow <= icounter2` | Change to `<`. Otherwise the table is written one step late (721 h instead of 720 h) |
| `run_sim.f90:397`, progress line | `uznow > icounter3` | Console only; change to `>=` |
| `FRMB`, `FRRESP`, hotstart dump, `FROUTPUT`, start of SY and CM, end of run | `>=` or `<` | None |
| `FROUTPUT` (`FRmod.f90:2643`), `ZQmod.f90:341` | `INT(time)` | None, if block ends are exact (next paragraph) |

**Exact block ends.** `n*TMAX` is not always exact: 100 × 0.29 gives
28.999999999999996, and `INT` then gives 28. This affects 22 of the 200 values
from 0.01 to 2.00 h, but none used in the examples. Block ends are therefore
rounded to 10⁻⁹ h.

**`TMAX` longer than the output interval.** Six examples (the Aire
all-options model and those derived from it) use 2 h steps and 1 h output. The
odd hours are then not step ends, and the output is interpolated as today. A log
line should say so.

### 2.5 Changes to `mod_time_control`

| Item | Change |
|:-----|:-------|
| New private state | Block start and end, position (64-bit integer), level, number of steps at this level |
| `time_start_step` | Starts a new block if needed; chooses the level (2.2) |
| New: `time_report_value(kind, value)` | Called by OC, VSS and snow; keeps the largest value per reason for the doubling rule (part 2, 3.5). The limits are named constants in the module |
| `time_limit_rain_*` | Replaced by a loop over the levels; the rain depth is a function in `rest` |
| `time_advance`, `time_advance_et`, `time_finish_oc` | Set the clock from the position instead of adding `UZNEXT` |
| `time_restore` | Mode 0: restores block start, block end, position and level, so the restart continues within its block. Mode 2: starts a shorter first block if needed |
| `limit_step` | No longer needed; the level can only increase after the growth stage |

## 3. Part 2: repeated steps

### 3.1 The new loop

```text
DO
   choose the step                                    time_start_step
   save the state
   DO
      forcing for this step: rain, PE, temperature
      ETSIM (with snow) → VSSIM → link evaporation → OCSIM
      IF (step is good) EXIT
      IF (step cannot be halved further) fatal error 1073
      restore the state; halve the step               time_reject_step
   END DO
   accept the step                                    time_accept_step
   sediment, contaminants, nitrate, water balance, output, hotstart dump
END DO
```

A rejected step is always repeated from the same start time with the next
level, so the grid of part 1 stays intact. After a repeat the step waits *N*
steps before it may double again (3.5).

### 3.2 State to save

The list was tested, not only read from the code: before every step, a trial
step of half the length was computed and undone. All text and HDF5 outputs were
then identical to the original program (section 7). Leaving out one variable at
a time shows which ones matter.

| Component | Changes the results if not restored | Needed according to the code, not shown by an example |
|:----------|:------------------------------------|:------------------------------------------------------|
| ET | `CSTORE` | `ERUZ`, `PNET`, `DRAIN` (keep old values under snow, snow F9); `QVSWEL` (irrigation from wells) |
| Snow | `SD`, `TS`, `NSMC`, `SMELT`, `TMELT` | `ISPACK` |
| VSS | `VSPSI`, `VSTHE`, `VSKR`; time and position of the boundary series | Values of the boundary series |
| OC | Water level (`HRFZZ`), `ARXL` | Boundary series; `zcol` (active column of a sluice table) |
| Clock | `UZNOW`, `TIMEUZ` | `OCNOW` |

The other fluxes (`QVSH`, `QVSV`, `QOC`, `QSA`, `DQ0ST`, …) are computed anew in
every step. The prototype saved them too: 0.5 to 20 MB and 1 to 2 % of the run
time. Only the slugs in use should be saved (`1:MAXVAL(NSMC)`); the full arrays
would be 400 slugs per element.

Several of these variables are private to their module, and a central module
would need public access to everything. No separate save and restore routines
are written, though: the `*_state` lists of the hotstart
([`changes_hotstart.md`](changes_hotstart.md), section 4.1) are used again, with
the store in memory instead of in a file (work plan commit
[5.3](work_plan01/5.03_save_restore.md)).

### 3.3 Forcing

| Data | Today | Change |
|:-----|:------|:-------|
| Rain, full-met records | Buffer from part 1 | None |
| PE and temperature (`EPD`, `TAH`, `TAL`) | Read ahead in `METIN(2)`; the last record is kept in local arrays without `SAVE` | Same buffer. This also makes the arrays of obs. 12 defined |
| Boundary series (`WLD`, `LFB`, `LHB`, `LGB`, `BFB`, `BHB`, `OHB`, `OFB`) | Read directly in `FINPUT`/`HINPUT` | Buffer of records read; on a repeat, start again at the first one |
| Vegetation tables | Interpolated at the start of the step | None; the start does not move |

`BACKSPACE` is not an alternative, because a list-directed record can span
several lines.

### 3.4 When a step is rejected

| Trigger | Proposal | Reason |
|:--------|:---------|:-------|
| `OCFIX` created more than 10⁻⁵ m depth (1024, 1030) or did not converge (1060) | Yes | Same events that cut the next step today |
| VSS did not converge (1039) | Yes, as its own commit after the others | In the hope that the shorter step converges, and it does: in `foston100m` all 10 failures were solved by one halving; in `reservoir-ZQmodule-example` 1426 failures needed 1491 halvings. Today the result is accepted without convergence (obs. 8) |
| Channel flow above `QMAX` (1029) | Yes | Today the run stops at once |
| Singular matrix (1018), snow slug store full, invalid resistance (4998) | No, stays fatal | Not caused by the step length. The slug store would need snow F7, which is not planned; a full store stays fatal (1078) |

**Smallest step.** If halving would go below 0.0003 h, the run ends with a new
fatal error (1073) that names the time, the element and the reason. The results
up to the last accepted step remain valid.

* **No tested model stops here.** `change-zq-above-table` would, at 40.3 h,
  because of its flow of −999 m³/s. The new check of the sluice table (section 8)
  ends that run earlier, with the actual cause.
* **Models that report error 1039 today** would be at risk, because the run now
  has to solve these steps. The worst one, `reservoir-ZQmodule-example`, has 1268
  such steps in the first 5.5 years. With repeats it runs through its full
  7.75 years without any failure left.
* Level changes only block doubling. They never cause a repeat or an error.

### 3.5 When the step may double

HEC-RAS, for example, halves the step above a maximum Courant number and doubles
it after a number of steps below a minimum one. The minimum has to be less than
half the maximum, otherwise the step flips back and forth
([CivilGEO](https://knowledge.civilgeo.com/advanced-time-step-control)). The
same is possible here, with one value per reason:

| Reason for halving | Value | Halve if | Double if | Early sign? |
|:-------------------|:------|:---------|:----------|:------------|
| Rain | Depth in the step | > `PMAX` | Depth in the doubled step ≤ `PMAX` | Exact, the rain is known in advance |
| Snowmelt | Fixed cap today; melt per element with snow F8 | Step > 0.5 h; with F8: melt > limit | No melt; with F8: melt in the doubled step ≤ limit | Yes, with F8 |
| Channel flow | Flow / `QMAX` | > 1 | ≤ 0.5 | Not tested, no example reaches `QMAX` |
| OC correction | Depth created | > 10⁻⁵ m, or not converged (1060) | ≤ 10⁻⁶ m | **No.** It jumps: in `foston100m` at most 4·10⁻⁶ m in the step before, then up to 6·10⁻⁴ m |
| VSS | Iterations (maximum 10) | Not converged after 10 | ≤ 7 | **Weak.** 3 to 9 in normal steps, 4 to 9 in the step before a failure (`foston100m`) |
| None, only blocks doubling | Largest level change in a channel link per step | – | ≤ 0.05 m | Yes, for accuracy |

The soft start keeps its formula. It could also be replaced by these values: a
test in `Cobres` gave the same accuracy with 3 % fewer steps.

**Waiting time.** Because OC corrections and VSS failures come without warning,
values alone are not enough. In `change-zq-above-table`, the step then doubled
and failed again all the time: 7100 repeats in 72 h. `PALFA` therefore stays as
a waiting time of *N* steps, with *N* from section 2.3.

```fortran
may_double = is_aligned .AND. steps_since_repeat >= n_wait .AND. &
             (values_are_low .OR. steps_at_level >= n_wait)
```

The last condition prevents the step from getting stuck. Values that do not
shrink with the step would block it for ever: at the steps of a coarse ZQ table
the level jumps by 0.06 m at any step length. Without this condition,
`change-zq-interpolation` needed more than 67 000 steps instead of 4 931. With
it, the step never grows more slowly than with `PALFA` alone.

**Comparison** with runs that use 1/10 of the step and `PMAX`; NSE of discharge,
and steps including repeats:

| Rule | `Cobres` | `Slapton` | `Aire_…-simple` | `foston100m`, 312 h (part 2) |
|:-----|:---------|:----------|:----------------|:-----------------------------|
| Today | 0.99935, 2128 | 0.9950, 792 | 0.9988, 9056 | 0.99974, 694 |
| Double as soon as aligned | 0.99719, 2082 | 0.9956, 807 | – | – |
| `PALFA` only | 0.99961, 2411 | 0.9958, 811 | 0.9988, 9384 | 0.99991, 641 |
| **Values and waiting time** | 0.99958, 2153 | 0.9958, 809 | 0.9988, 9370 | 0.99990, 565 |

The proposed rule is as accurate as `PALFA` alone and needs up to 12 % fewer
steps. The limit of 0.05 m is not critical: 0.02 m gives 0.99961 with 2249 steps
in `Cobres`, 0.1 m gives 0.99940 with 2108. Two other accuracy measures were
tried and dropped. The curvature of the water level held `foston100m` at 1/8 h
without need, and the relative change of the channel volume missed the flood wave
in `Cobres`.

### 3.6 Messages

Warnings from a rejected attempt must not reach the PRI file or the error
counters. They come from several places (`OCFIX`, `OCNODE`, `VSCOLM`, `VSSIM`,
`ZQmod`). `mod_error` therefore gets a neutral "hold" function: nonfatal
messages are collected during an attempt and then either printed or dropped.
This is not time control, so the separation reached in the refactor remains.
The number of repeated steps is written at the end of the run.

### 3.7 What disappears

* `time_request_reduction` and the pending divisor. There is no cut of the
  *next* step any more, so none can get lost (obs. 1–4).
* The hotstart problem of obs. 11: no reduction is pending when the file is
  written. The hotstart (step 4 of the work plan) stores one until then.
* The hotstart file then also has to contain the waiting time and the last
  computed values. Otherwise the step would wait the full *N* steps after a
  restart before it may double, and the restart would not be exact.

## 4. Work steps

One commit each; the build must pass and the gate must be met before the next
one. *Identical* is defined as in `refactor_analysis.md`, section 4.

| # | Part | Commit | Gate |
|:--|:--|:-------|:-----|
| 1 | 1 | Buffer for the rain and full-met records. **Done in work plan commits 3.2 to 3.5** | Identical, except the `timestep-hotstart-*-restart` models (obs. 10) |
| 2 | 1 | Output tests for exact hits (2.4) | Identical |
| 3 | 1 | Factor-of-two steps in `mod_time_control`; unit tests | All full-step times reached; rain total equals the records; differences within section 5 |
| – | | **Test part 1 on all examples; update `output_should` with your go-ahead** | |
| 4 | 2 | Buffers for PE, temperature and boundary series. **Done in work plan commits 3.2 to 3.5** | Identical |
| 5 | 2 | Save and restore with the `*_state` lists of the hotstart, with the trial-step test from 3.2 as a test option | Identical, with and without trial steps |
| 6 | 2 | Status and values from `OCFIX`, `OCSIM` and `VSSIM` (3.5); hold function in `mod_error` | Identical |
| 7 | 2 | Repeat loop; fatal error 1073 at the smallest step; remove the pending cut | Models without repeated steps identical to step 3 |
| 8 | 2 | VSS non-convergence as a trigger | Only models with error 1039 change; none is left |
| 9 | 2 | Doubling by computed values | Accuracy against the fine-step runs not worse than step 8 |
| – | | **Test part 2 on all examples; update `output_should` with your go-ahead** | |
| 10 | – | FORD headers, `overview_current.md`, user manual (`PALFA`, `PMAX`), `CHANGELOG.md` | Identical |

If part 2 should be one single commit, steps 4–9 can be squashed after testing.
I would keep them separate: steps 4–6 must not change any result, so an error in
the state list shows up before the new behaviour is switched on.

**Order in the work plan.** Do the bug fixes (step 3 there) first, especially
snow F9 (`ERUZ`, `PNET`) and obs. 12 and 13. Otherwise the buffers have to
reproduce those errors.

## 5. Effect on results

**Part 1**, compared with today (hourly discharge unless noted):

| Model | Steps today | Steps part 1 | NSE of discharge |
|:------|------:|------:|------:|
| `Cobres` | 2128 | 2411 | 0.99993 |
| `Slapton` | 792 | 807 | 0.99887 |
| `dunsop` | 1894 | 2229 | 0.99985 |
| `Aire_at_Kildwick_Bridge-simple` | 9056 | 9384 | 1.00000 |
| `foston100m`, first 312 h | 694 | 886 | 1.00000 |
| `38014-100m-SurfaceErrors`, first 2880 h | 3206 | 3502 | 0.99999 (daily) |

The additional steps come from rounding down to the next factor of two, and from
waiting for the grid before the step can grow.

**Part 2** with all its commits, compared with today. "Failed steps" are steps
with an OC correction above 10⁻⁵ m or without VSS convergence:

| Model | Steps today | Steps + repeats | Failed steps today → part 2 | NSE of discharge |
|:------|------:|------:|------:|------:|
| `Cobres` | 2128 | 2153 + 0 | 0 → 0 | 0.99995 |
| `Slapton` | 792 | 808 + 1 | 0 → 0 | 0.99748 |
| `dunsop` | 1894 | 1702 + 0 | 1 → 0 | 0.99955 |
| `Aire_at_Kildwick_Bridge-simple` | 9056 | 9370 + 0 | 0 → 0 | 1.00000 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 14 697 | 19 308 + 10 | 14 → 0 | 0.99993 |
| `foston100m`, first 312 h | 694 | 547 + 18 | 4 + 12 → 0 | 0.99990 |
| `38014-100m-SurfaceErrors`, first 2880 h | 3206 | 3072 + 5 | 3 → 0 | 0.99999 |
| `reservoir-ZQmodule-example`, first 47 975 h | 111 440 | 118 785 + 996 | 1268 → 0 | 0.99952 |
| `change-zq-interpolation` | 4931 | 4993 + 1 | 2 → 0 | 0.99837 |

A lower NSE is not a lower accuracy, because today's result has its own error.
Against the fine-step runs, part 2 is better than today in all four models
compared (section 3.5). The step count changes by −19 to +31 %. The increase in
the all-options model comes from its small `PMAX` of 0.2 mm, where every rain
step is rounded down.

Water created by corrections above the threshold disappears. What remains is
below 10⁻⁵ m per event and at most 7 m³ per year (`Aire_at_Kildwick_Bridge-simple`,
4 m³ today).

## 6. Risks

| Risk | Mitigation |
|:-----|:-----------|
| A new state variable is added later but not saved | Keep the trial-step test (work step 5) as a regular test: any missing variable that matters shows up as a difference |
| Wells, sluice switching and most boundary types have no example that depends on them | Add one small model with a well and one with a sluice that switches columns before work step 5 |
| A model with a step that no length can solve now stops, where today it only prints an error | Intended (decision 6). The message names element and reason; the smallest step is one constant |
| A model that triggers often gets slow | Each repeat costs one step. The waiting time limits how often a longer step is tried |
| The limits for doubling (0.05 m, 7 iterations, 10⁻⁶ m) come from few models | They affect speed and accuracy, not stability: the worst case is the growth of part 1. Recheck them in work step 9 on all examples |
| Snow slugs: more short steps mean more slugs (limit 400, obs. 16) | F7 is not planned; a full slug store stays fatal (1078). The highest number of slugs is compared in work plan commits 5.2, 5.5, 5.6 and 5.7 ([`work_plan_basis.md`](work_plan_basis.md), section 5) |

Not included: control by error estimate (comparing one full with two half steps)
and different steps for different components. Part 2 is the basis for both.

## 7. What was tested

The prototype was linked into SHETRAN and run on the example models:

* **Old rules, prototype against the original:** 14 models identical.
* **Trial step before every step, undone afterwards:** 18 models identical,
  among them `Aire_at_Kildwick_Bridge-AllOptions-withdates` (all components),
  `dunsop-hot2` (hotstart) and `change-zq-above-table` (sluices).
* **Omitting saved variables one by one:** results as in 3.2, on small models.
* **Part 1:** 16 models; all full-step times reached in the 12 models checked.
* **Part 2 with `PALFA` alone:** 9 models. Six without repeated steps are
  identical to part 1.
* **Part 2 with doubling by values:** the models in section 5. All full-step
  times are reached in the 8 models checked. The first rules tried failed in
  one model each (3.5), so further models may still show surprises.

Not tested: shortening the last block, rounding of block ends, the hold function
for messages, repeats because of `QMAX`, the fatal stop itself (the prototype
counts such steps and continues), buffers with the old step rules (work step 1),
the full run length of `foston100m` and `38014-100m-SurfaceErrors`, and ifx.

## 8. Before this plan: level above the sluice table

`get_ZQTable_value` returns −999 m³/s if the water level is above the last table
row. This becomes a fatal error. It belongs to step 1 of the work plan ("if the
simulation values go beyond the ZQ table"), so it is in place long before the
steps above. How to treat such levels properly will be reworked later.

```fortran
! ZQmod.f90, get_ZQTable_value, before the row search
IF (Zu > ZQ(nZQrows(ZQref), 1, ZQref)) THEN
   WRITE (msg, '(A,I0,2(A,F0.3),A)') 'Water level above ZQ table ', ZQref, &
      ': level ', Zu, ' m, last table row ', ZQ(nZQrows(ZQref), 1, ZQref), ' m'
   CALL RAISE_ERROR(ERRLVL_fatal, 1074, FID_logfile, ZQTableLink(ZQref), 0, TRIM(msg))
END IF
```

The level is the one at the start of the step. A repeat with a shorter step
could not change it, so the error is raised at once, in part 2 as well.

Tested in a separate copy of the source (gfortran):

| Model | Result |
|:------|:-------|
| `change-zq-above-table` | Stops at 0.05 h: `Water level above ZQ table 3: level 103.000 m, last table row 97.000 m` |
| `change-zq-derivative`, `change-zq-interpolation`, `reservoir-ZQmodule-example` (all 7.75 years) | Text outputs identical, except the run directory in the PRI file |

`change-zq-above-table` then only tests this error. Its `Readme.md`, the table in
`examples/README.md` and the check `zq-above-table` in
`check_changes_findings.py` have to be changed in the same commit. It was also
the only example with error 1060; see step 3 in `refactor_analysis.md`.

There are no open points for the time control.
