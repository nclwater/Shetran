# Moving the time control into `mod_time_control`

Assessment, target design and work plan. Behaviour today is described in
[`overview_current.md`](overview_current.md); "obs. *n*" below refers to its
section 9. This document covers step 2 of
[`work_plan_basis.md`](work_plan_basis.md).

Source state: `49beddd` (branch `dev_snow`). `src/` is unchanged since
`cf9cd54`, so the line numbers in `overview_current.md` are still valid.
Nothing in `src/` or `examples/` was changed for this analysis.

## Conclusion up front

The refactor is feasible with a small, well-defined change set and without
changing results, except where a rule is changed on purpose.

* **State.** 13 variables spread over `sglobal`, `AL_C`, `AL_D` and `FRmod`
  move into `src/util/mod_time_control.f90` as `PROTECTED`. Including the two
  reduction flags and two unused variables, 35 writes in 6 files have to go. No
  component receives one of the 13 through an `INTENT(OUT)` or `INTENT(INOUT)`
  argument.
* **Reductions.** The two flags set by `RAISE_ERROR` are replaced by one
  private divisor in the new module. The routine that has the problem requests
  its own cut, and the module keeps the largest. Only the start of the next
  step can use up and clear the request.
* **`mod_error`.** It loses all time control and no longer reads the clock.
  The simulation time becomes an argument of `RAISE_ERROR`. This is the largest
  part by line count: 159 calls in 13 files, all mechanical.
* **`TMSTEP` cannot move as a whole.** It calls `METIN` and reads ET and snow
  state, while ET and snow need the step length. Moving it would create a
  circular dependency. The step rules move; reading the met data stays in
  `rest`.
* **Results.** One rule change affects one example model (section 5).

## 1. Decisions

| # | Topic | Decision |
|:--|:------|:---------|
| 1 | Cut after error 1060 | ÷100, as for 1024/1030. Each routine requests its own cut; the largest is kept |
| 2 | Scope | Step, simulation clock and run window (start, end, target step). "Clock" always means the simulation time in this document, never the system time |
| 3 | Time in messages | Passed to `RAISE_ERROR` as an argument; `mod_error` holds no time |
| 4 | `EARRAY` line after 1003/1024 | Removed, in its own commit |
| 5 | `origin/dev_timestep` | Not used |
| 6 | `TMAX` > 2 h | Fatal error instead of a silent cap (obs. 7, from the work plan) |
| 7 | Time in `errstat_*` | Optional argument, only in the routines that are called inside the main loop |
| 8 | `PALFA` | Fatal if < 0; warning if 0; warning if ≥ 1 |
| 9 | `dev_rename` | Pushed back, not considered here |

**Does the run window belong in the module?** Yes, for start (`TIH`), end
(`TTH`) and target step (`TMAX`). Together with the clock they define when the
run ends, `TIH` and `TTH` are each written once, and `mod_time_control` remains
a fitting name. These stay where they are, because they are schedules of other
components that only compare themselves with the clock:

| Variables | Belongs to |
|:----------|:-----------|
| `TSH`, `TCH` | Start of the sediment and contaminant components |
| `HOTIME`, `BHOTTI`, `BHOTST` | Hotstart input and output |
| `METIME`, `MELAST`, `EPTIME`, `DTMET`, `DTMET2`, `DTMET3` | Met records |
| `DTOC`, `DTSY`, `TSE` | Component-internal conversions of the step |
| `QMAX` | Channel blow-up check; it is on the same FR20 line but does not control the step |

**Can the time be read from outside?** Yes. `PROTECTED` only blocks writing.
Any routine can `USE mod_time_control, ONLY: UZNOW` and pass it to a message.
I read "system time" as the simulation time.

## 2. Current state

### 2.1 Where the state is and who writes it

The list of writes is complete: the variables were declared `PROTECTED` in a
copy of the source, and gfortran reported every violation. `BSOFT` was added by
hand.

| File | Writes | Lines |
|:-----|-------:|:------|
| `FRmod.f90` | 14 | FR20 input `:5453` (4 variables), `:5460`, `:5463`; window `:5504`, `:5505`; hotstart `:1359`, `:1398`–`:1401`; `:5005` |
| `rest.f90` | 8 | `TMSTEP` `:1104`, `:1127`, `:1131`, `:1133`, `:1136`, `:1137`, `:1342`, `:1360` |
| `run_sim.f90` | 5 | `:223`, `:267`, `:268`, `:277`, `:296` |
| `mod_error.f90` | 4 | flags `:542`, `:543`, `:584`, `:587` |
| `ETmod.f90` | 2 | `DTUZ` `:930`, `TIMEUZ` `:932` |
| `Shetran.f90` | 2 | `:132`, `:133` |

Six of the 35 only handle the flags. Two set variables that are never read
(`PREST` `FRmod.f90:5463`, `UZVAL` `:1400`; obs. 9).

### 2.2 How a reduction gets lost or weakened

1. Every `RAISE_ERROR` call clears both flags (`mod_error.f90:542-543`), so a
   later, unrelated message cancels a pending cut (obs. 1). Section 5 of the
   overview lists the messages that can do this.
2. A failed `OCFIX` always raises 1024 or 1030 on its last pass and then 1060.
   The 1060 call clears the ÷100 flag, which leaves the milder ÷10 (obs. 2).
3. `MAX(0.0003, UZNEXT/10)` lengthens a step that is already below 0.0003 h
   (obs. 4).
4. The flags have no initial value (obs. 5).
5. Any module that imports `UZNEXT` can overwrite it.

### 2.3 Dependencies that constrain the design

* `mod_error` reads `UZNOW` for the message header. With the clock in
  `mod_time_control`, which itself uses `mod_error`, that would be circular.
  Decision 3 resolves it.
* `ETmod`, `SMmod`, `VSmod`, `OCmod`, `ZQmod`, `CMmod` and `FRmod` read the
  step or the clock. The new module must therefore sit below all of them and
  cannot use any of them.
* `sglobal` is imported without `ONLY` in 13 files, and `AL_C` in `CMmod`.
  These files get `UZNOW`, `TIH` and `DTUZ` implicitly and need an explicit
  import. All files have `IMPLICIT NONE`, so the compiler reports any that are
  missed.

## 3. Target design

### 3.1 Dependencies

```text
mod_parameters ─► sglobal ─► mod_error ─► mod_time_control ─► mod_load_filedata, utilsmod,
                                                              all components, FRmod,
                                                              rest, run_sim, Shetran
```

`mod_time_control` uses only `mod_parameters` and `mod_error`. Everything else
it needs is passed in, so it can be unit-tested without the model.

### 3.2 State

All variables keep their names, get an initial value and become `R8P`/`I_P`.

| Group | Public, `PROTECTED` | From |
|:------|:--------------------|:-----|
| Run window | `TIH`, `TTH` | `AL_C`, `AL_D` |
| Settings | `TMAX`, `PALFA`, `PMAX`, `BSOFT` | `AL_D`, `FRmod` |
| Step | `UZNEXT`, `DTUZ`, `OCNEXT`, `NSTEP` | `AL_C`, `AL_D` |
| Simulation clock [h since `TIH`] | `UZNOW`, `OCNOW`, `TIMEUZ` | `sglobal`, `AL_D` |

Private: the pending divisor, a flag for "step selection in progress", and the
constants that are literals today (2 h, 0.5 h, 0.0003 h, 5·10⁻⁵ h, 102 steps).

`OCNEXT` always equals `UZNEXT`, and `TIMEUZ` always equals `UZNOW` at the end
of a step. They are kept to limit the change and can be merged later.

### 3.3 Interface

| Routine | Called from | Replaces |
|:--------|:------------|:---------|
| `time_set_window(hour_start, hour_end)` | `FRmod:INFR` | `:5504-5505`. New: fatal if end ≤ start |
| `time_configure(tmax, palfa, pmax, bsoft)` | `FRmod:INFR` | `:5453-5463`, `run_sim.f90:223`. Checks the values and sets the first step to `TMAX` |
| `time_restore(time, step)` | `FRmod:FRINIT`, after the hotstart read | `:1398-1401`, `rest.f90:1104`. Turns off the soft start once; only until work plan commit [4.3](work_plan01/4.03_hotstart_water_snow.md), which stores its state |
| `time_request_reduction(divisor)` | `OCmod2:OCFIX` | Both flags |
| `time_start_step(is_melt_possible, step_soft_start)` | `rest:TMSTEP` | `:1101-1106`, `:1127-1137` |
| `time_limit_rain_current(...)`, `time_limit_rain_record(...)` | `rest:TMSTEP` | `:1330-1348`, `:1356-1367` |
| `time_step_is_valid()` | `rest:TMSTEP` | The test in `:1371` |
| `time_commit_step()` | `rest:TMSTEP` | Error 1025; sets `DTUZ`, `OCNEXT`, `NSTEP` (`ETmod.f90:930`, `run_sim.f90:267-268`) |
| `time_advance_et()` | `ETmod:ETSIM` | `:932` |
| `time_advance()` | `run_sim`, after `VSSIM` | `:277` |
| `time_finish_oc()` | `run_sim`, after `OCSIM` | `:296` |
| `time_run_is_complete()` | `run_sim` | The test in `:403` |

New codes, all unused today: 1070 invalid settings (fatal), 1071 call outside
the allowed sequence (fatal), 1072 questionable settings (warning).

Checks on the input values:

| Condition | Reaction | Reason |
|:----------|:---------|:-------|
| `TMAX` ≤ 0 or > 2 h | 1070 | Breaks the selector; above 2 h it is silently capped today |
| `PMAX` ≤ 0 | 1070 | The first rain gives a step ≤ 0 |
| `PALFA` < 0 | 1070 | The step shrinks every time |
| `PALFA` = 0 | 1072 | The step never grows again after a cut or the soft start |
| `PALFA` ≥ 1 | 1072 | The step can at least double each time, so growth is practically unlimited |
| End ≤ start | 1070 | No simulation period |

### 3.4 Rules that prevent overwriting

```fortran
SUBROUTINE time_request_reduction(divisor)
   REAL(KIND=R8P), INTENT(IN) :: divisor !! Requested cut of the next step (> 1).

   pending_divisor = MAX(pending_divisor, divisor)
END SUBROUTINE time_request_reduction

! in time_start_step
UZNEXT = MIN(UZNEXT*(1.0_R8P + PALFA), step_soft_start, step_snow)
IF (pending_divisor > 1.0_R8P) THEN
   CALL limit_step(MAX(step_floor_reduction, UZNEXT/pending_divisor))
   pending_divisor = 1.0_R8P
END IF

SUBROUTINE limit_step(limit)   ! private
   REAL(KIND=R8P), INTENT(IN) :: limit !! Upper bound for the current step [h].

   UZNEXT = MIN(UZNEXT, limit)
END SUBROUTINE limit_step
```

* The step grows at one place only, in `time_start_step`. Every later change
  goes through `limit_step`, which cannot lengthen it. This also fixes the
  0.0003 h floor (obs. 4).
* A request can only grow until the next step uses it. The order of requests
  and any messages in between have no effect.
* `OCFIX` requests its cut next to each `RAISE_ERROR` call. The divisors are
  constants in `OCmod2`, so the routine that knows the problem chooses the cut.
* After `time_commit_step` the step is fixed. A late limit stops with error
  1071, because `DTUZ` would no longer match `UZNEXT`.

### 3.5 What remains in `TMSTEP`

`TMSTEP` stays in `rest.f90` and runs the sequence: test for possible melt
(`TA`, `SD`), `time_start_step`, positioning of the dated met files
(`:1143-1325`, unchanged), rain limit with `METIN(1)`, the 1025 diagnostics,
`time_commit_step`, precipitation rate and `METIN(2)`. `rest` then no longer
depends on `FRmod`, which it uses only for `BSOFT`.

### 3.6 `mod_error` afterwards

| Item | Change |
|:-----|:-------|
| Reduction flags | Removed, also from `sglobal` |
| `UZNOW` | Replaced by a new last argument, `sim_time`, of `RAISE_ERROR` |
| `EARRAY` | Removed with its two formats, also from `sglobal`. The 1024 text already contains the depth |
| Unused format 9600 and the commented-out `WRITE` | Removed |
| Header and `@todo` on the flags | Updated |

Only `rootdir` is then still imported from `sglobal`.

Passing the time:

* **`RAISE_ERROR`: mandatory argument.** The compiler finds every missed call.
  Most calls are in `MNmod` (31), `OCmod` (28), `mod_load_filedata` (27) and
  `VSmod` (22).
* **`ALCHK`, `ALCHKI`, `ALREAD`: no change for the caller** (377 calls).
  `mod_load_filedata` reads `UZNOW` from `mod_time_control` and passes it on.
* **`errstat_*`: optional argument, only where it is used** (578 calls, mostly
  allocation and input during setup). `errstat_read`, `_write`, `_rewind`,
  `_alloc`, `_dealloc` and `_fileclose` are called inside the main loop and get
  the argument. `errstat_fileopen` is not, and stays as it is. The calls in the
  loop pass the time: about 30 (`METIN`, `SIMULATION`, `MNOUT`,
  `FINPUT`/`HINPUT`, frame output), the output routines of the visualisation,
  and the nitrate setup, which runs on the first `CMSIM` call. Without the
  argument the header omits the time. All `errstat_*` errors are fatal, so this
  changes only the text of failed runs.

## 4. Work steps

One commit each. The build must pass and the gate must be met before the next
step starts. *Identical* means: text outputs byte-identical, HDF5 without
differences in `check_results_consistency.py`.

| # | Commit | Main files | Gate |
|:--|:-------|:-----------|:-----|
| 0 | No commit: create the missing baselines with the unmodified build | `examples/*/output_should` | 27 models have none |
| 1 | Time as an argument of `RAISE_ERROR` and `errstat_*` | `mod_error`, 13 calling files | Identical |
| 2 | Add `mod_time_control`; move the state; convert the writes; remove the flags; add unit tests | New module, `sglobal`, `AL_C`, `AL_D`, `FRmod`, `rest`, `run_sim`, `ETmod`, `OCmod2`, `Shetran`, imports elsewhere | Identical |
| 3 | ÷100 after 1060 | `OCmod2` | All examples identical; the new divisor is checked by a unit test |
| 4 | Checks for FR20 and the run window (obs. 7, 14; table in section 3.3) | `mod_time_control` | Identical |
| 5 | Remove `EARRAY` | `mod_error`, `sglobal` | Only the `DEPTH OF SURFACE WATER` lines disappear from the PRI files |
| 6 | Remove `PREST` and `UZVAL`; update FORD headers, `overview_current.md` and `CHANGELOG.md` | `AL_D`, `FRmod`, docs | Identical |

Notes:

* **Step 2 keeps ÷10 after 1060.** `OCFIX` is the only source of requests, so
  it can decide at its end: ÷10 if it did not converge, otherwise ÷100 if it
  created depth. This keeps the move separate from the rule change in step 3.
* **Step 2, hotstart.** `READ (HOT, …) UZNEXT` (`FRmod.f90:1359`) is no longer
  allowed. It reads into a local variable initialised to 0, which is then
  passed to `time_restore`.
* **The FR20 checks are done only in step 4** (work plan commit
  [2.4](work_plan01/2.04_fr20_checks.md)), not in step 1 of
  `work_plan_basis.md`. This avoids writing them in `FRmod` and moving them
  afterwards.
* **Updating `output_should`** after steps 3, 4 and 5 needs your go-ahead
  (`AGENTS.md`).

## 5. Effect on results

| Change | Effect | Basis |
|:-------|:-------|:------|
| Requests survive later messages (obs. 1) | None in the examples | Counter `flag_lost` = 0 in all models (`_changes_results.md`) |
| Cut never lengthens the step (obs. 4) | None in the examples | Counter `cut_floor_longer` = 0 |
| ÷100 after 1060 (obs. 2) | None in the examples. Only `change-zq-above-table` raised 1060 (first at 381 h; discharge 5.571 → 5.578 mm), but it now stops at 0.05 h | `_changes_results.md`; fatal error 1074 for levels above the sluice table, work plan step 1 |
| Fatal FR20 checks | None | All example models have `TMAX` ≤ 2 h, `PALFA` ≥ 0.05, `PMAX` ≥ 0.2 mm |
| Warnings for `PALFA` (0, or ≥ 1) | None | All example models have `PALFA` from 0.05 to 0.25 |
| `EARRAY` removed | PRI text of the 4 models that raise 1024: `38014-100m-SurfaceErrors`, `foston100m`, both `timestep-hotstart-ocflag-*` | PRI files |

Not changed: no repetition of a failed step (obs. 3), the snow cap (obs. 6), no
reaction to VSS non-convergence (obs. 8), and the hotstart errors (obs. 10, 11).

## 6. Verification

**Done.** A prototype of the module and of the reduced `mod_error` was compiled
outside the repository (gfortran 16.2.1, `-std=f2018 -Wall -Wextra`):

* No circular dependency and no warnings from the new module.
* 2 million random steps with rain, melt and ÷100 cuts: step, clock and rain
  depths are bitwise equal to the current formulas.
* A request survives an unrelated warning, the larger of two requests wins, and
  a cut of a step below 0.0003 h does not lengthen it.
* Writing `UZNEXT` from outside, or passing `UZNOW` to an `INTENT(INOUT)`
  argument, is a compile error.

The prototype was not linked into SHETRAN, and no example was run with it.

**Per step.** Run the `short` list. For steps 2, 3 and 5 also run `medium`
(`38014-100m-SurfaceErrors`, `foston100m`, `reservoir-ZQmodule-example`; about
27 min of run time), because it contains the models with most 1024 warnings. Also
run `check_timestep_findings.py` and `check_changes_findings.py`. Their status
must not change. No example covers step 3 any more, because
`change-zq-above-table` stops at its first step (error 1074, work plan step 1).
A unit test therefore has to check that 1060 requests ÷100, and that a later,
milder request does not replace it.

`check_results_consistency.py` applies tolerances (10⁻³ for tables), so use
`cmp` for the text outputs. Repeated runs of the same build are byte-identical
there. The HDF5 files differ in every run and need the script.

**Unit tests** (`test/time_control/`, built like `oc_row_width`): growth,
`TMAX` ceiling, soft start up to step 102, melt cap, both rain routines, order
of requests, survival of a request after `RAISE_ERROR`, floor, hotstart. They
are the only coverage for obs. 1 and 4, which no example reaches.

**ifx.** Not installed on this machine (only its runtime is). The check required
by `AGENTS.md` must be done elsewhere.

## 7. Risks

| Risk | Mitigation |
|:-----|:-----------|
| A message inside the main loop loses its time because the `errstat_*` argument is optional | List the calls in the loop in step 1; review them separately |
| `UZNOW` and `DTUZ` are also dummy arguments in `MNmod` and `SYmod` | Import as `sim_time => UZNOW` there, so that nothing is hidden |
| `DTUZ` and `NSTEP` are set slightly earlier than today (end of `TMSTEP`) | Checked: nothing reads them in between |

**Later work that builds on this:**

* Factor-of-two steps and repeated steps (work plan step 5) are planned in
  [`factor_of_two_refactor.md`](factor_of_two_refactor.md). They change
  `time_start_step` and the clock routines, and need a buffer for the met
  records. With repeated steps, `time_request_reduction` is no longer needed.
* The hotstart fix (obs. 11) needs the pending divisor in the hotstart file and
  as an additional argument of `time_restore`. It is unnecessary once steps are
  repeated.
* The per-element snow limit (F8 in `snow/proposal.md`) replaces
  `is_melt_possible` with a step limit in hours.
