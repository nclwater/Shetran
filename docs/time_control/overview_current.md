# Timestep control in SHETRAN: current behaviour

## Status and provenance

* **Source analysis.** Every statement is based on reading the code and
  gives a `file:line` reference. Observations 10–13 and 16 were afterwards
  confirmed by runs of the example models listed in
  [section 11](#11-example-models) (gfortran 16.2.1 release build). Nothing
  else was run.
* **Starting point.** `docs/code_analysis/timestep_control.md` from commit
  `e7fb064` (branch `dev_timestep`). That document was checked line by line
  against the source at `cf9cd54` (branch `dev_tstep`). `e7fb064` only adds
  documentation on top of `cf9cd54`, so the `src/` trees are identical and
  all line numbers here are valid for the current code.
* **Corrections.** Errors and imprecisions in the original are listed in
  [Appendix A](#appendix-a-corrections-to-the-e7fb064-document). Statements
  that were correct have been kept, often word for word.
* **Additions.** Section 3 is a complete inventory of every place the step
  is set or changed. Section 8 covers hotstart. Observations 10–17 in
  section 9 are new.
* **Later changes.** Sections 1 to 11 describe the state above, before the work in
  [`work_plan01/`](work_plan01/README.md). [Section 12](#12-step-control-since-step-5-of-the-work-plan)
  describes the step control since step 5 of that plan,
  [section 13](#13-input-series-since-step-3-of-the-work-plan) the input series since
  step 3. Section 9 marks the observations that are closed.
* **Not updated.** The SVG that came with the original
  (`docs/code_analysis/timestep_control.svg`, which exists only in `e7fb064`)
  repeats several of the corrected statements.

## Conclusion up front

SHETRAN has **one global timestep** for all coupled water components (ET,
snow, VSS, OC) and for the sediment, contaminant and nitrate components that
run after them. `TMSTEP` (`src/driver/rest.f90:1079`) computes it once per
main-loop iteration and stores it in hours in `UZNEXT`. Every component then
uses that value unchanged, either directly or converted to seconds as `DTUZ`
or `DTOC`. Sediment (SY) is the only component that subdivides it, into a
fixed number `NEPS` of equal sub-steps.

The step is adaptive but **not error-controlled**. A step is never rejected
and repeated. Every controller limits either the step that is about to be
taken (`PMAX`) or the one after it (OC feedback). `UZNEXT` itself is the only
memory that carries over from one step to the next:

```text
config   TMAX := MIN(TMAX, 2 h)                                     FRmod.f90:5458-5461
init     UZNEXT := TMAX (cold start) | value from hot file          run_sim.f90:223 | FRmod.f90:1359
each step, inside TMSTEP (rest.f90):
  1  TSOFT  := TMAX;  TMAX·0.05·1.03^NSTEP  if BSOFT and NSTEP ≤ 102           :1101-1106
  2  TSNOW  := TMAX;  0.5 h  if BEXSM and any TA > 0 °C and any land SD > 0      :1109-1124
  3  UZNEXT := MIN( UZNEXT·(1+PALFA), TSOFT, TSNOW )                          :1127
  4  UZNEXT := MAX(0.0003, UZNEXT/10)   if the last RAISE_ERROR was 1060       :1130-1131
               MAX(0.0003, UZNEXT/100)  if the last RAISE_ERROR was 1024/1030 :1132-1133
  5  UZNEXT := MIN( UZNEXT, time at which any rain station reaches PMAX mm ) :1330-1368
  6  fatal error 1025 if UZNEXT < 5·10⁻⁵ h                                   :1371-1377
```

Apart from the `TMAX` ceiling, four things can make the step **smaller**
than the growth limit allows:

1. **Soft start** (`BSOFT`): only during the first 102 steps of a cold start.
2. **Snowmelt cap** (`TSNOW = 0.5 h`): a coarse, catchment-wide switch.
3. **Overland/channel corrections** (`OCFIX` errors 1024/1030/1060): these
   reduce the **following** step.
4. **Rainfall depth** (`PMAX`): this reduces the **current** step.

Only stage 3 can make the step **larger**: by at most a factor `1+PALFA` per
step, and never above `TMAX`. The one exception is the 0.0003 h floor in stage
4 (observation 4).

The subsurface solver (VSS), sediment, contaminant and nitrate, the
boundary-condition time series, the met record boundaries, the output
schedule and the simulation end time have **no influence** on the step length.
They only use it.

## 1. Variables and parameters

| Name | Units | Declared / set | Meaning |
|:-----|:------|:---------------|:--------|
| `UZNEXT` | h | decl. `src/core/state/AL_C.F90:178` | The current step. It is written only at the seven places listed in section 3.1, and it is the only state carried between steps. |
| `DTUZ` | s | decl. `AL_C.F90:177`; set `src/evapotranspiration/ETmod.f90:930` | `3600·UZNEXT`. Used by ET, SM, VSS, SY, CM, MN, the water balance and link evaporation. |
| `OCNEXT` | h | decl. `src/core/state/AL_D.f90:143`; set `src/driver/run_sim.f90:268` | Copy of `UZNEXT` for OC. |
| `DTOC` | s | `src/overland_channel/OCmod.f90:2232` | `3600·OCNEXT`. Passed to `OCFIX`. |
| `DTSY` | s | `src/sediment/SYmod.f90:3484` | `DTUZ/NEPS`, the sediment sub-step. |
| `TSE` | – | `src/contaminant/CMmod.f90:681` | Dimensionless contaminant step `D0·DTUZ/Z2SQ`. |
| `UZNOW` | h | decl. `src/core/sglobal.f90:159`; `0` at `src/Shetran.f90:133`; `+= UZNEXT` at `run_sim.f90:277`; `= HOTIME` at `src/frame/FRmod.f90:1398` | Elapsed simulation time. It is the step **start** until `run_sim.f90:277` and the step **end** after it. |
| `TIMEUZ` | h | `0` at `FRmod.f90:5005`; `+= UZNEXT` at `ETmod.f90:932`; `= HOTIME` at `FRmod.f90:1401` | Advanced at the start of `ETSIM`, so it is the step **end** from `ETSIM` onwards. Used for vegetation interpolation in `METIN` (`rest.f90:990`) and for releasing snowmelt slugs (`src/snow/SMmod.f90:483`, `:494`). |
| `OCNOW` | h | decl. `AL_D.f90:142`; `= UZNOW` at `run_sim.f90:296` | Step start while `OCSIM` runs; equal to `UZNOW` afterwards. |
| `NSTEP` | – | `Shetran.f90:132` (`=0`); `run_sim.f90:267` (`+1` after `TMSTEP`) | Step counter. It is 0 on the first `TMSTEP` call. Used by the soft start. Restarts at 0 on a hotstart. |
| `TMAX` | h | read `FRmod.f90:5453` (`:FR20`) | Maximum ("basic") step. **Hard-capped at 2 h** (`:5458-5461`). |
| `PALFA` | – | read `FRmod.f90:5453` | Maximum fractional growth per step. |
| `PMAX` | mm | read `FRmod.f90:5453` | Maximum rainfall depth at any rain station in one step. |
| `BSOFT` | logical | read `FRmod.f90:5453` | Turns on the soft start. Forced to `.FALSE.` on hotstart (`rest.f90:1104`). |
| `QMAX` | m³/s | read `FRmod.f90:5453` | Channel blow-up threshold. **Fatal stop only, not a timestep control.** A value ≤ 0 disables the check. |
| `PINP` | mm/h | `rest.f90:55` (initialised to 0) | Rain rate per station for the current record. |
| `PTOT` | mm | local in `TMSTEP` (`rest.f90:1084`) | Rain depth per station accumulated over the candidate step. |
| `METIME`, `MELAST` | h | `rest.f90:56-57` (initialised to 0) | End and start of the current precipitation record (or full-met record). |
| `EPTIME` | h | `rest.f90:58` (initialised to 0) | End of the current PE record (`BMETAL` mode only). |
| `flag_runtime_reduction_errors` | logical | `sglobal.f90:170`; no initialiser | Set by errors 1024/1030. Requests ÷100. |
| `flag_runtime_reduction_e1060` | logical | `sglobal.f90:171`; no initialiser | Set by error 1060. Requests ÷10. |
| `PREST` | – | `FRmod.f90:5463` | `1+PALFA`. **Never read** (`AL_D.f90:154`). |
| `UZVAL` | h | `FRmod.f90:1400` | `UZNOW+UZNEXT` on hotstart. **Never read** (`AL_D.f90:141`). |

Typical `:FR20` values from `examples/*/model/*_frd.txt` are
`PMAX=0.5 mm, PALFA=0.05, QMAX=9999, TMAX=1 h, BSOFT=T`. The Slapton examples
use `5 mm, 0.25, 50, 1 h, T`.

`AL_D.f90:28-32` notes that the user manual (section 2.2) says `PMAX` and
`PALFA` are hard-coded and their FR20 values ignored. That is not true of the
current code: the hard-coding assignments are commented out
(`FRmod.f90:5456-5457`), and both values are read from FR20 and used.

## 2. Where the step sits in the main loop

`src/driver/run_sim.f90:264-404`:

```text
before loop  UZNEXT = TMAX            (unless hotstart: UZNEXT from hot file)   :223
┌ DO
│  TMSTEP                     ← choose UZNEXT, read met forcing for the step  :265
│  NSTEP += 1 ; OCNEXT = UZNEXT                                               :267-268
│  ETSIM   (sets DTUZ = 3600·UZNEXT, TIMEUZ += UZNEXT; calls snow SM*)        :272
│  VSSIM   (uses DTUZ; BC series averaged over [UZNOW, UZNOW+UZNEXT])         :276
│  UZNOW += UZNEXT                    ← time advances here                     :277
│  link ESWA = MIN(EPOT, ARXL/(A·DTUZ))                                       :286
│  OCSIM   (DTOC = 3600·OCNEXT; OCFIX may raise 1024/1030/1060)  ─┐            :295
│  OCNOW = UZNOW                                                  │            :296
│  SYMAIN  (DTSY = DTUZ/NEPS, NEPS sub-steps)  if UZNOW ≥ TSH-TIH │            :300,311
│  INCM / CMSIM (TSE ∝ DTUZ; MN inside CMSIM)   if UZNOW ≥ TCH-TIH│            :301,328,334
│  BALWAT, FRMB, FRRESP, hotstart dump, FROUTPUT, visualisation   │            :341-396
│  EXIT if UZNOW ≥ TTH-TIH                                        │            :403
└ END DO                    flags consumed by next TMSTEP  ◄──────┘
```

Two points matter for the rest of this document:

* `TMSTEP` runs **before** any component. It can only see the state at the
  end of the previous step, plus the forcing data for the step it is about to
  choose.
* The error feedback from `OCSIM` is raised *after* that step has already
  been integrated. It can only shorten the **next** step.

## 3. Complete inventory: every place the step is set or changed

### 3.1 Writes to `UZNEXT`

A search for every assignment and `READ` into `UZNEXT` in `src/` finds
**exactly seven** writes. `UZNEXT` is passed to `FINPUT`/`HINPUT` as
`INTENT(IN)` (`src/util/utilsmod.f90:162`, `:294`) and is not modified
anywhere else.

| # | Location | When | Operation | Effect |
|:--|:---------|:-----|:----------|:-------|
| W1 | `run_sim.f90:223` | Once, before the loop, cold start | `UZNEXT = TMAX` | Initial value. The first `TMSTEP` then grows it and caps it again, so without a soft start the first step is `TMAX` (or `TSNOW`). |
| W2 | `FRmod.f90:1359` | Once, in `FRINIT`, hotstart | `READ (HOT) … UZNEXT …` | Restores the step that ended at the dump time (written at `run_sim.f90:375`). |
| W3 | `rest.f90:1127` | Every step | `MIN(UZNEXT·(1+PALFA), TSOFT, TSNOW)` | The only place the step grows. It also applies the `TMAX`, soft-start and snow ceilings. |
| W4 | `rest.f90:1131` | Step after an `OCFIX` failure (1060) | `MAX(0.0003, UZNEXT/10)` | Cut by up to ÷10, floored at 0.0003 h. |
| W5 | `rest.f90:1133` | Step after `OCFIX` created depth (1024/1030) | `MAX(0.0003, UZNEXT/100)` | Cut by up to ÷100, floored at 0.0003 h. |
| W6 | `rest.f90:1342` | Every step with rain | `MIN(UZNEXT, PMAX/PINP(i))` | `PMAX` cut inside the current met record. |
| W7 | `rest.f90:1360` | Every step that crosses a precipitation record boundary | `MIN(UZNEXT, UZTEST)` | `PMAX` cut inside a later met record. |

### 3.2 Parameters and flags that steer those writes

| # | Location | When | Operation |
|:--|:---------|:-----|:----------|
| P1 | `FRmod.f90:5453` | Input read | Reads `PMAX, PALFA, QMAX, TMAX, BSOFT` with format `(4F7.0,L7)`. No range checks (observation 14). |
| P2 | `FRmod.f90:5458-5461` | Input read | `TMAX := 2` if `TMAX > 2`. The only notice is a log line. |
| P3 | `Shetran.f90:132`, `run_sim.f90:267` | Start-up, every step | `NSTEP = 0`, then `NSTEP += 1` **after** `TMSTEP`. |
| P4 | `rest.f90:1104` | Every step, hotstart only | `BSOFT = .FALSE.` (this changes the global flag). |
| P5 | `rest.f90:1101`, `:1106` | Every step | `TSOFT := TMAX`, or the soft-start ramp. |
| P6 | `rest.f90:1109`, `:1119` | Every step | `TSNOW := TMAX`, or `0.5` h. |
| P7 | `src/util/mod_error.f90:542-543` | **Every** `RAISE_ERROR` call, any severity | Clears both feedback flags. |
| P8 | `mod_error.f90:583-588` | `RAISE_ERROR` with error 1024/1030 or 1060 | Sets the corresponding flag. |
| P9 | `src/overland_channel/OCmod2.f90:1864`, `:1884`, `:1896` | `OCFIX`, at the end of every `OCSIM` (`OCmod.f90:2368`) | The only places that raise 1030, 1024 and 1060. |
| P10 | `rest.f90:1136-1137` | Every step | Clears both flags after use. |
| P11 | `rest.f90:1371-1377` | Every step | Fatal 1025 if `UZNEXT < 5·10⁻⁵` h. |

### 3.3 Derived copies (the value is not changed)

| # | Location | Operation |
|:--|:---------|:----------|
| D1 | `run_sim.f90:268` | `OCNEXT = UZNEXT` |
| D2 | `ETmod.f90:930` | `DTUZ = 3600·UZNEXT` |
| D3 | `ETmod.f90:932` | `TIMEUZ += UZNEXT` |
| D4 | `run_sim.f90:277` | `UZNOW += UZNEXT` |
| D5 | `OCmod.f90:2232` | `DTOC = 3600·OCNEXT` |
| D6 | `run_sim.f90:296` | `OCNOW = UZNOW` |
| D7 | `SYmod.f90:3484-3485` | `DTSY = DTUZ/NEPS`, and a loop of `NEPS` sub-steps |
| D8 | `CMmod.f90:681` | `TSE = D0·DTUZ/Z2SQ` |
| D9 | `run_sim.f90:375` | `UZNEXT` written to the hotstart file |

No other assignments to `OCNEXT`, `DTUZ`, `DTOC` or `DTSY` exist in `src/`.

## 4. `TMSTEP`: the selector, stage by stage

`src/driver/rest.f90:1079-1388`. All stages work on `UZNEXT` in hours. In
each stage the incoming value is the step that was actually used last time,
so every reduction stays in memory and the step has to grow back from it.

### 4.0 Initial value

* Cold start: `UZNEXT = TMAX` (`run_sim.f90:223`).
* Hotstart: `UZNEXT` is read from the hotstart record (`FRmod.f90:1359`). This
  is the step that ended at the dump time. `BSOFT` is then forced to
  `.FALSE.` on every call (`rest.f90:1104`). See section 8 for other hotstart
  effects.

### 4.1 Soft start (`BSOFT`)

`rest.f90:1101-1106`

```fortran
TSOFT = TMAX
IF (BHOTRD) BSOFT = .FALSE.
IF (BSOFT .AND. NSTEP <= 102) TSOFT = TMAX*0.05d0*1.03d0**NSTEP
```

`NSTEP` is 0 on the first call, so the first step is `0.05·TMAX` (3 min when
`TMAX = 1 h`). The cap then grows by 3 % per step. It reaches `TMAX` at
`NSTEP = ln(20)/ln(1.03) ≈ 101.3`, which is why the cut-off is 102. If the
soft start binds on every step, steps 0–101 add up to
`0.05·TMAX·(1.03¹⁰²−1)/0.03 ≈ 32.3·TMAX` of simulated time, so with
`TMAX = 1 h` the soft start covers roughly the first 32 hours. If
`PALFA ≥ 0.03`, the soft start is the tighter of the two growth limits and
sets the ramp. If `PALFA < 0.03`, the `PALFA` growth limit sets it, and the
ramp continues beyond step 102.

At `NSTEP = 102`, `TSOFT = 1.0195·TMAX`, slightly above `TMAX`. For that one
step the `TMAX` ceiling is held by `TSNOW`, which defaults to `TMAX` (4.2). In
every other case `TSOFT ≤ TMAX` keeps the ceiling.

### 4.2 Snowmelt cap (`BEXSM`)

`rest.f90:1109-1124` (paraphrased; the code uses explicit loops):

```fortran
TSNOW = TMAX
IF (BEXSM) THEN
   SMFLAG = ANY(TA(1:NM) > 0)                                  ! any met station above 0 °C
   IF (SMFLAG .AND. ANY(SD(total_no_links+1:total_no_elements) > 0)) TSNOW = 0.5d0   ! hours
```

This test applies to the **whole catchment**. One warm station plus one snowy
land element anywhere caps every element at 0.5 h. The value is hard-coded,
and the cap has no effect when `TMAX ≤ 0.5 h`. `SD` is the snow depth at the
end of the previous step.

The `TA` that this test sees depends on the met input mode. It is always the
value left by the **previous** step:

| Mode | `TA` seen by the test | Reference |
|:-----|:-----------------------|:----------|
| Full met (`BMETAL=.FALSE.`) | Value from the last `MED` record read, which is the record covering the end of the previous step | `rest.f90:877`, `:928` |
| Separate files (`BMETAL=.TRUE.`) with max/min temperature files (`ISTA`) | `(TAHIGH+TALOW)/2` from the PE-interval record covering the end of the previous step | `rest.f90:850` |
| Separate files without `ISTA` | **Never read from data.** Set from local arrays that are never assigned (observation 12) | `rest.f90:576`, `:850` |
| Any mode with the nitrate component active | 10 °C at least at station 1: MN sets `TA(1:NV)` at every contaminant step (`NV` = number of vegetation types), so the test always passes (observation 13) | `src/nitrate/MNmod.f90:663`, `:840` |

### 4.3 Growth limit and combination

`rest.f90:1127`

```fortran
UZNEXT = MIN(UZNEXT*(1.0d0 + PALFA), TSOFT, TSNOW)
```

This is the only place where the step can **grow**. It grows by at most a
factor `1+PALFA` per step, starting from the previous step. Growing back by a
factor `f` takes `ln(f)/ln(1+PALFA)` steps (rounded up below):

| Growth needed | `PALFA = 0.05` | `PALFA = 0.15` | `PALFA = 0.25` |
|:--------------|---------------:|---------------:|---------------:|
| ×10 (after error 1060) | 48 (47.2) | 17 (16.5) | 11 (10.3) |
| ×100 (after errors 1024/1030) | 95 (94.4) | 33 (33.0) | 21 (20.6) |
| ×20 (soft start `0.05·TMAX` → `TMAX`) | 62, but the soft start binds → ≈102 | 22, but the soft start binds → ≈102 | 14, but the soft start binds → ≈102 |

### 4.4 Overland/channel error feedback

`rest.f90:1130-1137`

```fortran
IF (flag_runtime_reduction_e1060) THEN
   UZNEXT = MAX(0.0003d0, UZNEXT/10.0d0)
ELSEIF (flag_runtime_reduction_errors) THEN
   UZNEXT = MAX(0.0003d0, UZNEXT/100.0d0)
END IF
flag_runtime_reduction_e1060  = .FALSE.
flag_runtime_reduction_errors = .FALSE.
```

The floor is 0.0003 h (1.08 s). The cut is applied **after** the growth step
of 4.3, so the reduced step is `UZNEXT_prev·(1+PALFA)/10` (or `/100`). Where
the flags come from is described in section 5.

### 4.5 Rainfall-depth limit (`PMAX`)

`rest.f90:1327-1368`. This stage both limits the step and builds the
precipitation input for it.

1. **Current record** (`timestep_reduction_loop`, `:1330-1348`). For every
   rain station `i`, the rain depth
   `PTOT_i = (min(UZNOW+UZNEXT, METIME) − UZNOW)·PINP_i` is computed. If any
   `PTOT_i > PMAX`, the step becomes `MIN` over those stations of
   `PMAX/PINP_i` (`:1342`). `PTOT` is then recomputed once and the loop ends.
2. **Later records** (`meteorological_loop`, `:1352-1368`). While no cut has
   been made and the step still extends past `METIME`, the next precipitation
   record is read (`METIN(1)`, which sets `MELAST := METIME` and advances
   `METIME`). The test uses the **full** new record,
   `PTOT_i + (METIME−MELAST)·PINP_i > PMAX`. If it passes,
   `UZTEST = MELAST − UZNOW + (PMAX − PTOT_i)/PINP_i` (`:1359`) is the time at
   which station `i` reaches `PMAX`, and `UZNEXT = MIN(UZNEXT, UZTEST)`
   (`:1360`). The loop then ends even if the step finishes before that time,
   which is correct because the step then ends inside this record. Rain is
   accumulated segment by segment: `PTOT += (min(UZNOW+UZNEXT, METIME) − MELAST)·PINP`
   (`:1367`).

The result: **no rain station receives more than `PMAX` mm in one step**.
This is the main way SHETRAN shortens steps during storms. The cut applies to
the current step immediately, and it then limits growth in later steps
through 4.3. On the first step after a hotstart this stage uses the wrong
start time (observation 10).

The step is **not** aligned to met record boundaries. When a step crosses
`METIME`, the precipitation is averaged across the records
(`precip_m_per_s = PTOT/UZNEXT/3.6·10⁶`, `:1380-1382`). After `TMSTEP`,
`METIME ≥ UZNOW+UZNEXT` always holds.

### 4.6 Sanity check

`rest.f90:1371-1377`. If `UZNEXT < 5·10⁻⁵ h` (0.18 s), the diagnostics are
written to the log and the run stops with **fatal error 1025 "INVALID
TIMESTEP"**. The step can drop below the 0.0003 h floor of 4.4 through:

* a `PMAX` cut (extreme rain rates or data errors);
* a very small `TMAX` (`TMAX < 0.006 h` with the soft start, or
  `TMAX < 0.0003 h` without it);
* `PMAX ≤ 0`, which turns the first rain into `UZNEXT ≤ 0` (observation 14);
* the hotstart offset in observation 10, which can make `UZTEST` negative.

### 4.7 Remaining forcing for the chosen step

`METIN(2)` (`rest.f90:1385-1386`) behaves differently in the two met modes.
None of it changes `UZNEXT`.

* **`BMETAL=.TRUE.`** (separate `PRD`/`EPD` files). PE is averaged over the
  chosen step (`PETOT` over `[UZNOW, UZNOW+UZNEXT]`,
  `OBSPE = PETOT/UZNEXT/3600`, `rest.f90:750-848`). Temperature is
  `(TAHIGH+TALOW)/2` from the record covering the **end** of the step
  (`:850`). Time-varying vegetation parameters are interpolated at `TIMEUZ`,
  which at this point is still the step **start** (`:990-997`).
* **`BMETAL=.FALSE.`** (full met file `MED`). `METIN(2)` **returns
  immediately** (`rest.f90:865`). All met variables, including measured PE
  (`OBSPE`), come from the last `MED` record read in stage 4.5. Only
  precipitation is averaged over the step. Vegetation parameters are updated
  only when `METIN(1)` reads a new record.

## 5. Feedback from the overland/channel component

`OCFIX` (`OCmod2.f90:1694-1902`) is called at the end of every `OCSIM`
(`OCmod.f90:2368`). It makes up to `NPASS = 100` passes (`:1703`) that remove
physically inconsistent results: negative or tiny depths (`HCRIT = 10⁻⁷ m`),
flow against the water-surface gradient, and tiny flows
(`UHCRIT = 10⁻⁷ m²/s`). These corrections can create or destroy water. The
warnings it raises are turned into timestep requests by `RAISE_ERROR`
(`mod_error.f90:583-588`):

| Error | Raised at | Condition | Flag | Next step |
|:------|:----------|:----------|:-----|:----------|
| 1030 | `OCmod2.f90:1864` | Discharge correction on an element **not** in the small-depth branch, where the net depth change `|DHQ| = |(DQE+DQA)·DTOC/A| > HERROR = 10⁻⁵ m`, **or** any such correction on pass 100 | `…_errors` | ÷100 |
| 1024 | `OCmod2.f90:1884` | Small or negative depth (`H < HCRIT`, `H ≠ 0`) reset to zero with `|DHQ|+|DHH| > HERROR`, **or** any such reset on pass 100 | `…_errors` | ÷100 |
| 1060 | `OCmod2.f90:1896` | Corrections still needed on pass 100 (`AOK = .FALSE.`) | `…_e1060` | ÷10 |

`OCSIM` itself is a single linearised implicit solve with no iteration
(`OCmod.f90:2232-2357`). It has no convergence test of its own, and `OCFIX`
is its only consistency safeguard.

How the flags work (`mod_error.f90:540-588`):

* **Every** `RAISE_ERROR` call first clears **both** flags (`:542-543`), then
  sets one of them if the error number is 1024, 1030 or 1060. The flags
  therefore record only the **most recent error raised**, not whether a
  reduction was ever requested. This is already documented as a known issue in
  `sglobal.f90:51-56` and `mod_error.f90:467-471`.
* Within one `OCFIX` call, the last `RAISE_ERROR` is always 1024, 1030 or
  1060 if any was raised. Every pass-100 correction raises 1024/1030, and
  1060 comes after them. So when `OCFIX` returns, the flags show: `_e1060` if
  it did not converge, otherwise `_errors` if any 1024/1030 was raised during
  any pass.
* `TMSTEP` reads the flags at the start of the next step and clears them
  (`rest.f90:1130-1137`).

**What can cancel a pending request.** Only a `RAISE_ERROR` call between the
end of `OCFIX` and line 1130 of the next `TMSTEP`. In the current code these
are:

| Source | Call | When |
|:-------|:-----|:-----|
| `OCSIM` after `OCFIX` | 1029 `QMAX` exceeded (`OCmod.f90:2426`) | Fatal, so irrelevant |
| `SYMAIN` → `SYERR3` | `ALCHK`/`ALCHKI` diagnostics and 2003 (`SYmod.f90:2664`) | Every `ISSYOK` steps, and only if a time-varying input check fails (`SYmod.f90:3451-3458`) |
| `SYMAIN` → `SYREAD` | Warning 2011, SY data file version mismatch (`SYmod.f90:4108`); warning 2, unexpected section header (`mod_load_filedata.f90:1180`) | Once, on the first active sediment step (`SYmod.f90:3414`) |
| `INCM` → `CMRD` | Warning 2 (`mod_load_filedata.f90:1480`, `:1571`, `:1684`, `:1776`) | Once, on the first active contaminant step (`FRmod.f90:4414`) |
| `CMSIM` → MN | Warning 2 (same places and `:1180`) | When nitrate input is read: in `MNINITIALISE` (`CMmod.f90:688`), on the first `MNRED2` call and at every fertiliser addition (`MNmod.f90:3403`) |
| `CMSIM` → MN | Warnings 3015–3018 (`MNmod.f90:330`, `:3164`, `:3310`, `:3598`) | Convergence or limit failures inside the nitrate component |
| Output (`BALWAT`, `FRMB`, `FRRESP`, `FROUTPUT`, hotstart dump) | Only `errstat_*` I/O failures | Fatal, so irrelevant |
| Next `TMSTEP`, lines 1101–1128 | – | **No calls**. `METIN` is called only after line 1130 |

Sediment, contaminant and nitrate input is read inside the main loop, after
`OCFIX`, which is why warnings 2 and 2011 belong in this list. The other input
checks of these components (`SYERR0`–`SYERR2`, `MNERR0`–`MNERR4`) end in a fatal
error.

So a reduction can only be lost in runs with sediment, contaminants or nitrate
enabled, and only when those components raise a nonfatal diagnostic in the same
step.

## 6. What each component does with the step

| Component | Controls the step? | How it uses the step | Reference |
|:----------|:-------------------|:---------------------|:----------|
| **Frame input** (`:FR20`) | Yes, by configuration | Supplies `TMAX` (≤ 2 h), `PALFA`, `PMAX`, `BSOFT` | `FRmod.f90:5453-5463` |
| **Hotstart** | Initial value only | Restores `UZNEXT`; turns off the soft start | `FRmod.f90:1359`, `rest.f90:1104` |
| **Meteorology / rainfall** (`METIN`, `TMSTEP`) | **Yes, same step** | `PMAX` depth limit; precipitation averaged over the step; PE averaged in `BMETAL` mode only | `rest.f90:1327-1386`, `:750-848`, `:865` |
| **Snow** (SM, via `BEXSM`) | **Yes, cap** | `TSNOW = 0.5 h` while melt is possible. `SMmod` uses `DTUZ` for its energy and melt terms. Meltwater slugs are released when `TIMEUZ ≥ TMELT`, which quantises the release to step ends. **At most 400 slugs per element** (`max_no_snowmelt_slugs`, `sglobal.f90:138`), otherwise `ERR_STOP` (observation 16) | `rest.f90:1109-1124`; `SMmod.f90:346-528`, `:465-468` |
| **ET** (`ETSIM`) | No | Converts the step: `DTUZ = 3600·UZNEXT`, `TIMEUZ += UZNEXT`. Interception and drainage use `DTUZ` | `ETmod.f90:930-932`, `:454-531` |
| **VSS** (`VSSIM`) | **No** | Implicit solve over `DTUZ`. Global iteration: `NITMAX = 10`, `NITMIN = 2`, tolerance `GEPSMX = 10⁻⁴` (`VSmod.f90:4266-4267`). Column solver: `NITMAX = 100`, `CEPSMX = 10⁻⁴` (`:1071-1072`). Non-convergence only produces error 1039 (global) or 1036 (column, reported only on the last global iteration). Each is capped at 1000 messages. The step is **not** shortened | `VSmod.f90:4444-4571`, `:1094-1181` |
| **VSS boundary series** (`FINPUT`/`HINPUT`) | No | Fluxes averaged over `[UZNOW, UZNOW+UZNEXT]`; heads interpolated to mid-step | `VSmod.f90:3197-3278`; `utilsmod.f90:147`, `:279` |
| **OC** (`OCSIM`) | **Yes, next step** | One linearised implicit step of `DTOC = 3600·OCNEXT`. `OCFIX` errors feed back (section 5). OC boundary series are handled like the VSS ones, over `[OCNOW, OCNOW+OCNEXT]` | `OCmod.f90:2232`, `:2368`; `:1273-1285` |
| **OC blow-up** (`QMAX`) | No | Fatal error 1029 if `QMAX > 0` and any **channel-link** face flow exceeds `QMAX` | `OCmod.f90:2412-2427` |
| **Link evaporation** | No | `ESWA = MIN(EPOT, ARXL/(A·DTUZ))` | `run_sim.f90:286` |
| **ZQ (sluice tables)** | No | Uses `UZNOW − UZNEXT` to detect crossing a day boundary | `ZQmod.f90:341-342` |
| **Sediment** (`SYMAIN`) | No (sub-steps internally) | `DTSY = DTUZ/NEPS`. `NEPS ≥ 1` is fixed by SY input; there is no adaptive sub-stepping | `SYmod.f90:3484-3485`, `:2202` |
| **Contaminant** (`CMSIM`) | No | One step; `TSE = D0·DTUZ/Z2SQ` | `CMmod.f90:681` |
| **Nitrate** (MN, inside `CMSIM`) | No | `DTUZ` passed in directly. Overwrites `TA` (observation 13) | `CMmod.f90:684-697`; `MNmod.f90:223`, `:803`, `:840` |
| **Water balance** (`BALWAT`, `FRMB`) | No | Rate × `DTUZ` → depth | `rest.f90:307`; `FRmod.f90:1683-1699` |
| **Output** (`FRRESP`, `FROUTPUT`, hotstart dump) | No | Written when `UZNOW ≥` the target time. `FROUTPUT` splits a step at regular output-interval boundaries (`TOUTPUT`, not necessarily hourly) to build interval averages | `run_sim.f90:356-396`; `FRmod.f90:2642-2652` |

## 7. What the step is *not* aligned to

The step is never shortened to land exactly on any of these times. Each of
them is checked with `≥` against `UZNOW` after the step:

* **Simulation end.** The last step can overshoot `TTH − TIH` by up to one
  full step (`run_sim.f90:403`).
* **Met record boundaries** (`METIME`, `EPTIME`). Forcing is averaged across
  them instead (4.5, 4.7). In full-met mode (`BMETAL=.FALSE.`), radiation,
  wind, temperature, humidity and measured PE take the values of the last
  record read.
* **Boundary-condition breakpoints.** Averaged or interpolated by
  `FINPUT`/`HINPUT`.
* **Sediment and contaminant start times** (`TSH`, `TCH`). Each starts on the
  first step whose end is at or after the start time
  (`run_sim.f90:300-301`).
* **Output and hotstart times.** `HOTIME += BHOTST` after each dump
  (`run_sim.f90:386`). The target sequence stays on multiples of `BHOTST`, but
  each dump is written at the first step end at or after the target, so dump
  times (and therefore restart times) are generally not on record boundaries.

## 8. Hotstart specifics

This section describes the old state. Since commit 4.3 see [section 14](#14-hotstart-since-step-4-of-the-work-plan).

| Aspect | Behaviour | Reference |
|:-------|:----------|:----------|
| Step | `UZNEXT` is the step that ended at the dump. The first restarted step is `MIN(UZNEXT·(1+PALFA), TMAX, TSNOW)`, the same as in the continuous run, **unless** a reduction was pending (next row) | `FRmod.f90:1359`; `rest.f90:1127` |
| Pending OC reduction | The feedback flags are **not** stored in the hot file. If the dump step raised 1024/1030/1060, the continuous run cuts its next step but the restarted run does not | `run_sim.f90:375-384` |
| Soft start | Disabled permanently (`BSOFT := .FALSE.` at every `TMSTEP` call) | `rest.f90:1104` |
| `NSTEP` | Restarts at 0. This affects only the step count written to the `TIM` file | `Shetran.f90:132` |
| Clocks | `UZNOW = OCNOW = TIMEUZ = HOTIME`; `BHOTTI := HOTIME` | `FRmod.f90:1398-1402` |
| Met records | `METIN` skips records until `METIME ≥ BHOTTI` (and `EPTIME ≥ BHOTTI`) | `rest.f90:647`, `:915`, `:981`, `:654-746` |
| First-step precipitation and `PMAX` cut | **Offset by `UZNOW − MELAST`** (observation 10) | `rest.f90:1352-1367` |
| First-step PE | Correct: `PETOT` starts at `UZNOW`, not at `EPLAST` | `rest.f90:750-751` |

## 9. Observations from reading the code

Nothing was changed for this analysis. *Closed* names the commit of the work plan
that fixed an observation later. **Bold** labels mark the observations that are new or
substantially corrected compared with `e7fb064`.

1. *(Closed by commit 2.2.)* **A request to reduce the step can be lost.** Every
   `RAISE_ERROR` clears both flags (section 5), so any diagnostic raised after
   `OCFIX` in the same step cancels the pending reduction. In the current code
   that can only come from the sediment input checks (`SYERR3`), the nitrate
   warnings 3015–3018, or warnings 2 and 2011 while sediment, contaminant or
   nitrate input is read. Nothing in `TMSTEP` before line 1130 can raise an
   error. This is documented in `sglobal.f90:51-56`.
2. *(Closed by commit 2.3.)* **The worse OC outcome gets the milder cut.** If `OCFIX` fails to converge
   (1060), the step is cut ÷10. If it converges but created depth (1024/1030),
   the cut is ÷100. And because 1060 is always raised *after* the 1024/1030
   warnings of pass 100 and clears their flag, a failed `OCFIX` always ends
   with ÷10. This may be deliberate (see the 2020-07-08 history in
   `OCmod2.f90:1689`), but it is not obvious.
3. *(Closed by commit 5.5.)* **No rollback.** The step that triggers 1024/1030/1060 is accepted,
   including the depth that `OCFIX` created. The `TMSTEP` header says the
   reduction "retries after selected flow errors" (`rest.f90:1039`). It does
   not: only the **next** step is shorter.
4. *(Closed by commit 2.2.)* **The floor can make a step longer.** `MAX(0.0003, UZNEXT/10)` returns
   0.0003 h if `UZNEXT/10` was already below it. If `UZNEXT` itself was below
   0.0003 h (section 4.6 lists the ways), the "reduction" lengthens the step.
   The `PMAX` stage runs afterwards and re-imposes the rainfall limit, so the
   effect is bounded when rain caused the small step.
5. *(Closed by commit 2.2.)* **The flags have no initial value.** `sglobal.f90:170-171` has no
   initialiser. They become defined at the first `RAISE_ERROR` call (possibly
   during input checking) or after the first `TMSTEP` clears them. In the
   second case they have already been read once. In practice both compilers
   zero-fill module variables, but the standard does not guarantee it.
6. **The snow cap is coarse.** It applies to the whole catchment, uses the
   previous step's `TA` and `SD`, and is a fixed 0.5 h with no user control
   (4.2).
7. *(Closed by commit 2.4.)* **`TMAX > 2 h` is silently capped.** The only notice is a line in the log
   (`FRmod.f90:5458-5461`).
8. *(Closed by commit 5.6.)* **VSS convergence does not affect the step.** When the global
   iteration hits `NITMAX = 10` (column solver: 100), only error 1039 (or
   1036) is printed, capped at 1000 messages each (`errcntallowed`,
   `VSmod.f90:163`). The step continues with the partly converged solution.
9. *(Closed by commit 2.6.)* **Dead state.** `PREST` (`FRmod.f90:5463`) and `UZVAL`
   (`FRmod.f90:1400`) are set but never read.
10. *(Closed by commit 3.2.)* **The first hotstart step gets extra rain, and its `PMAX` cut is
    offset.** On hotstart, `METIME`, `MELAST` and `PINP` start at 0
    (`rest.f90:55-57`). In the first `TMSTEP`, stage 1 of 4.5 therefore sees
    `PTOT = 0`. In stage 2, `METIN(1)` skips records until
    `METIME ≥ BHOTTI = HOTIME` (`rest.f90:647`, `:915`, `:981`), which leaves
    `MELAST ≤ UZNOW`. Both the cut (`UZTEST = MELAST − UZNOW + PMAX/PINP`,
    `:1359`) and the accumulation (`PTOT += (TEND − MELAST)·PINP`, `:1367`)
    then measure from `MELAST` instead of `UZNOW`:
    * the first step's precipitation is over-counted by `(UZNOW − MELAST)·PINP`.
      That rain was already applied before the dump in the original run;
    * the `PMAX` cut comes `(UZNOW − MELAST)` hours too early. If
      `PMAX/PINP < UZNOW − MELAST`, `UZTEST ≤ 0` and the run stops with fatal
      error 1025;
    * this applies even when `HOTIME` falls exactly on a record end. The skip
      loop stops on the record that **ends** at `HOTIME`, so
      `UZNOW − MELAST` is then a full record length.

    PE does not have this problem (`rest.f90:750-751` starts at `UZNOW`).
    Confirmed by a run (section 11). `Cobres1D` was restarted at 120.3333 h,
    inside a 20 mm/h record. Its first step (0.0525 h) gets 7.716 mm instead
    of 1.05 mm. With `PMAX` = 1 mm the restart stops with error 1025 and
    `UZNEXT = −0.2833 h`. The record-end case was not run.
11. *(Closed by commit 4.3, for hot files in the new format; since 5.5 no reduction is pending.)* **Hotstart drops a pending OC reduction** (section 8). A restarted
    run can diverge from the continuous run from its first step. Confirmed by
    a run (section 11). In `foston100m`, the step ending at the 255.78 h dump
    raises warning 1024. The continuous run's next step is 0.01 h; the
    restarted run's is 1.0 h.
12. *(Closed by commits 1.5 and 3.2.)* **In `BMETAL` mode, `TA` depends on local arrays that are not
    `SAVE`d.** `TA(1:NM) = (TAHIGH+TALOW)/2` (`rest.f90:850`) runs on every
    `METIN(2)` call. However, `TAHIGH`/`TALOW` are non-`SAVE` locals
    (`rest.f90:576`) that are refilled only when a new PE record is read. On
    the other steps, and always when `ISTA` is false, their values are
    undefined by the standard. Each array is 2 MB (`NVEE = 250000`), so
    gfortran and ifx most likely put them in static zero-filled storage, which
    gives "last value read" or 0 °C. If that holds, the snow cap **never
    triggers** in `BMETAL` mode without temperature files, because `TA > 0` is
    never true. A stack-allocating build (`-frecursive`, `-fopenmp`, `-auto`)
    would give random values. Confirmed for the gfortran release build
    (section 11). Without TAH/TAL files, the outputs are identical to a run
    with a constant −7.5 °C: no step is capped and no snow melts.
13. *(Closed by commit 3.1.)* **The nitrate component overwrites `TA` with 10 °C.** `MNCONT` sets
    `TA(1:NV) = 10` at every contaminant step (`MNmod.f90:838-841`; also in
    `MNINITIALISE`, `:663`, where no MN code reads it). The array is the
    global, station-indexed `TA` that `CMSIM` passes in (`CMmod.f90:655`).
    MN itself reads only `TA(1)` (`MNTEMP`, `:5065`). Consequences:
    * the next `TMSTEP` snow test (4.2) runs before `METIN` refreshes `TA`,
      so with MN active the snow cap triggers whenever there is any snow,
      whatever the real temperature;
    * in full-met mode the overwritten value persists until the next `MED`
      record, so the snow model itself runs at 10 °C (`METIN(2)` returns at
      `rest.f90:865`). In `BMETAL` mode only the cap test is affected;
    * the overwrite has no other reader. Without the snow component it has
      no effect outside MN.

    **The `NV` bound.** The loop runs over the vegetation types `NV`
    (`AL_C`), while `TA` is indexed by met station (`1:NM`). The bound is
    not a separate slip. It fills the dummy as declared, `TA(NV)`
    (`MNmod.f90:627`, `:824`), and the MN interface specification lists `TA(NV)`
    as an input (`docs/module_docs/Nitrate Component MNmod.md:63`). The
    likely origin is SHETRAN's shared capacity: `TA` is sized `NVEE`, which
    covers vegetation types *and* met/rain stations (`sglobal.f90:125`,
    `FRmod.f90:5374`). MN checks `NV ≤ NVEE` (error 3026, `MNmod.f90:1366`)
    and has no `NM` in its argument list. Nothing in SHETRAN gives a
    temperature per vegetation type. MN treats air temperature as one
    catchment-wide scalar (one `SAVE`d soil profile for all elements).
    Effect of the bound alone:
    * on the cap: none. `NV ≥ 1` is checked (error 3030, `:1394`), so
      `TA(1) = 10 > 0` always sets `SMFLAG`;
    * on MN: none (`TA(1)` only);
    * on the snow model in full-met mode: with `NV ≥ NM` every station is set
      to 10 °C. With `NV < NM` only stations `1..NV` are, so the elements
      that melt at 10 °C depend on station numbering. Entries `NM+1..NV` are
      written but never read; they lie within `NVEE`, so there is no overrun.

    The `NV < NM` case is untested: the nitrate examples have `NM = 1`.
    The examples with `NV < NM` (`NM`/`NV`:
    `Aire_at_Kildwick_Bridge-AllOptions-withdates` 24/7, `foston100m` 9/7)
    use `BMETAL` mode, where the bound has no effect.

    **Provenance.** The loop is marked `temp code (sb 1/3/01)` in the
    original source (`2ead33d`). Birkinshaw and Ewen (2000) drive the soil
    temperature from air temperature data, so the 10 °C was a stopgap. It is
    not the design. A plausible reason is that `BMETAL` mode had no air
    temperature before the TAH/TAL files (CHANGELOG `130215`). This cannot
    be confirmed from the source. `TA = 10` gives a surface boundary of
    10 + 2 = 12 °C, equal to the initial profile (`MNmod.f90:5057`). The soil
    therefore stays at 12 °C throughout, and the MN temperature factors
    (`:1082`, `:1246`) are constant. The side effect on the global `TA`
    became reachable when MN was coupled through `USE AL_D, ONLY: TA` in
    v4.5.3 (CHANGELOG `071025`). Neither Slapton nitrate example runs the
    snow component, so the tests could not show it.

    Confirmed by runs (section 11). With a constant −7.5 °C in `BMETAL` mode,
    1458 of 1536 steps are capped at 0.5 h with MN on; without MN, 0 of 814
    are. No snow melts in either run. In full-met mode with daily `MED`
    records (`timestep-snow-nitrate-fullmet`), the 130 mm pack melts at
    −7.5 °C (`snow/analysis.md`, issue 2).

    What the fixed 12 °C soil does to MN itself (temperature input has no
    effect; with a real temperature, monthly rates change by −90 to +75 %),
    what `Z2` does in `MNTEMP`, and the other MN assumptions are in
    [`mn/analysis.md`](mn/analysis.md) and [`mn/proposal.md`](mn/proposal.md).
14. *(Closed by commit 2.4.)* **FR20 values are not range-checked** (`FRmod.f90:5453-5463`).
    `PMAX ≤ 0` turns the first rain into `UZNEXT ≤ 0` and fatal error 1025.
    `PALFA = 0` stops the step from ever growing after a cut (or after the
    soft start). `PALFA < 0` shrinks it every step until the 0.0003 h floor
    and `PMAX` interact. `TMAX ≤ 0` breaks the selector.
15. *(Closed by commit 2.2.)* **The `TMSTEP` header is inaccurate** (`rest.f90:1024-1039`). It
    says the step is limited by "forcing-data record boundaries" (it is not;
    only by `PMAX`, see 4.5), and that the error reduction "retries"
    (observation 3).
16. *(Not solved: since commit 1.6 it is fatal error 1078 in the PRI file.)* **The snowmelt slug limit depends on the step.** Every step with
    melt (or rain on snow) adds one slug per element. Each slug stays until
    `TIMEUZ ≥ TMELT`, a travel time of about `(0.7448·d + 1.429)·d` hours for
    snow depth `d` in m (`SMmod.f90:483`). More than 400 slugs in transit stops
    the run (`SMmod.f90:465-468`, `sglobal.f90:138`). With 1 m of snow the
    travel time is ≈ 2.2 h, so a sustained step below ≈ 0.0055 h (for example
    after a ÷100 cut from the 0.5 h snow cap) during melt would hit the limit.
    Confirmed by a run (section 11). With 3 m of snow (travel time ≈ 11 h)
    and `TMAX` = 0.02 h, the run stops after 400 steps at 6.6 h with exit
    code 255. With `TMAX` = 1 h, the same model runs to the end. The message
    goes only to standard output, not to the PRI file.
17. **`OCSIM` is not iterated.** One linearised implicit solve per step
    with no convergence check. `OCFIX` and the next-step feedback are the only
    safeguards (section 5).

## 10. Open questions

These cannot be resolved from the source alone:

1. **Observation 10 (hotstart precipitation).** Resolved: confirmed by the
   examples in section 11.
2. **Observation 2 (÷10 for 1060, ÷100 for 1024/1030).** Was the milder cut
   for the worse outcome intended in the 2020-07 change?
3. **Observations 12 and 13** concern `TA` rather than the timestep logic
   itself. They matter here only through the snow cap. Should they be moved to
   `docs/problems/`?
4. **The `e7fb064` document and SVG.** Should they be corrected to match this
   file, or replaced by it?
5. **Observation 13 (MN temperature).** Was the 2001 10 °C a stand-in for a
   mean air temperature, or chosen so that the soil profile stays at 12 °C?
   Did the v4.2 coupling also pass the global `TA`? The v4.2 source is not in
   the repository. Further questions for the MN author are listed at the end
   of [`mn/proposal.md`](mn/proposal.md).

## 11. Example models

Each new observation that a run can show has example models in `examples/`.
Each model's `Readme.md` lists the exact changes from its base model and the
expected signature. `examples/check_timestep_findings.py` reads their
`compute/` outputs and reports per finding whether it still reproduces
(`--run` runs the models first). After a fix, the finding's status should
change to `NOT REPRODUCED`, and the model's expected results and expected exit
code (`examples/_methods/settings.py`) need updating.

| Observation | Models (`examples/`) | Signature |
|:------------|:---------------------|:----------|
| 10 | `timestep-hotstart-rain-continuous`, `timestep-hotstart-rain-restart` | First restarted step gets 7.716 mm instead of 1.05 mm |
| 10 | `timestep-hotstart-rain-restart-fatal` | Error 1025 on the first restarted step, exit code 1 |
| 11 | `timestep-hotstart-ocflag-continuous`, `timestep-hotstart-ocflag-restart` | Step after the dump: 0.01 h continuous, 1.0 h restarted |
| 12 | `timestep-snow-ta-missing` (references `-ta-warm`, `-ta-cold`) | Same as −7.5 °C: no capped step, no melt |
| 13 | `timestep-snow-ta-cold-nitrate` (reference `-ta-cold`) | 1458 steps capped at 0.5 h instead of 0 |
| 16 | `timestep-snow-slug-limit` | 401 slugs at 6.6 h, exit code 255 |

There are no examples for observations 1–9, which come from the original
document, or for the new observations 14 (missing FR20 range checks), 15
(header text) and 17 (no `OCSIM` iteration).

## 12. Step control since step 5 of the work plan

Step, simulation clock and run window are in `src/util/mod_time_control.f90`. All other
modules can read them, but only the routines of that module change them. The design is in
[`factor_of_two_refactor.md`](factor_of_two_refactor.md). The state between steps 2 and 5 of the
work plan is described in this section at commit `e440c9e`.

| Variables | Content |
|:----------|:--------|
| `TIH`, `TTH` | Start and end of the run, absolute hours |
| `TMAX`, `PALFA`, `PMAX`, `BSOFT` | Settings (FR20) |
| `UZNEXT`, `OCNEXT`, `DTUZ`, `step_end`, `NSTEP` | Current step in h, h and s, its end and its number |
| `UZNOW`, `OCNOW`, `TIMEUZ` | Clock, hours since `TIH` |

**Lengths.** The run is divided into blocks that end at the multiples of `TMAX` and at the end of
the run. A step has the length of its block divided by 2^k, and starts at a multiple of its own
length. Every multiple of `TMAX` is therefore the end of a step (5.2).

**Choice of a step** (`rest:TMSTEP`):

| Stage | Routine | Rule |
|:------|:--------|:-----|
| 1 | `time_start_step` | The length of the last step, or twice as long (see below) |
| 2 | `time_start_step` | Not longer than the soft start (first 102 steps) and 0.5 h while snow can melt |
| 3 | `time_shorten_step` | Halved until no station has more than `PMAX` of rain in the step |
| 4 | `time_commit_step` | Below 5·10⁻⁵ h: fatal error 1025. Otherwise the step is fixed and `NSTEP` counts it |

**Doubling** (5.7) needs all of these:

* the longer step starts at a multiple of its length;
* none of the last n steps was repeated, with n = ⌈ln 2 / ln(1 + `PALFA`)⌉;
* the values computed in the last step are low, or the last n steps had the same length. The
  second case is needed for values that do not shrink with the step.

**Repeating** (5.5, 5.6). A component reports with `time_report_failure` that a step has no valid
solution. `SIMULATION` then restores the state at the start of the step (`mod_hotstart`, 5.3) and
computes it again with half the length. Messages of the failed attempt are thrown away. If half the
length is below 0.0003 h, the run stops with error 1073.

| Computed value | Low | Failed |
|:---------------|:----|:-------|
| Depth created by a correction of the flow (`OCFIX`: 1024, 1030) | ≤ 10⁻⁶ m | > 10⁻⁵ m |
| Correction of the flow (`OCFIX`: 1060) | – | Not converged |
| Global iterations of the subsurface (`VSSIM`: 1039) | ≤ 7 | Not converged after 10 |
| Flow in a channel | ≤ 0.5 `QMAX` | > `QMAX` (1029) |
| Change of the level in a channel | ≤ 0.05 m | – |

What is different from sections 1 to 11:

* **A failed step is repeated** and not accepted (observation 3), and the convergence of the
  subsurface counts (observation 8).
* **No cut of the following step.** The ÷10 and ÷100 after errors 1024, 1030 and 1060 are gone.
* **The step is aligned** to the multiples of `TMAX`. Output times that are such multiples are
  reached exactly (5.1). The records of the input series are not aligned.
* **Dates** become simulation times only with `time_since_start`, rounded like the ends of the steps.
  The difference of two absolute hour counts can be 10⁻¹¹ h off, which delayed output by one step.
* **`PALFA`** no longer gives the growth of each step, but the number of steps to wait (n).
* **FR20 and the run window are checked at input** (1070, 1072), since 2.4.
* **Calls outside the sequence** stop the run with error 1071.

Unchanged: the soft start, the snow cap (observation 6), and one linearised solution per step in
`OCSIM` (observation 17). The rules are covered by the unit tests `time_control.*`.

## 13. Input series since step 3 of the work plan

All series are read through `src/util/mod_time_series.f90` (commits 3.2 to 3.5). It
replaces the reads in `METIN` and `TMSTEP`, and `FINPUT` and `HINPUT`.

| Series | Value for a step |
|:-------|:-----------------|
| Rain | Depth in the step, summed over all records it touches |
| Potential evapotranspiration, boundary fluxes | Mean over the step |
| Temperature | Value at the end of the step |
| Boundary heads | Interpolated to the middle of the step |

* **Position.** Every series moves to the simulation time, also in the first step after a
  hotstart (observation 10).
* **Dated met files.** The time stamps determine when a record applies (section 3 of
  [`work_plan_basis.md`](work_plan_basis.md), decisions 1 to 3).
* **End.** A series that ends before the run is fatal (1075).
* **Vegetation tables** are updated in every step in both met modes (3.6).

## 14. Hotstart since step 4 of the work plan

`src/driver/mod_hotstart.f90` reads the hot file after the initialisation, and writes it at
the end of a step. The design is in [`changes_hotstart.md`](changes_hotstart.md).

* **Exact.** The file contains the whole state of the components, including `NSTEP`, the soft
  start, the position of the step in its block and the values that decide on the next step (observation 11). A restarted run takes the same steps as the
  continuous run, with the same results. `examples/check_hotstart.py` checks this.
* **Dump times.** The end of the first step that reaches a multiple of `BHOTST`, and the end
  of the run. If `BHOTST` is a multiple of `TMAX`, these times are reached exactly. There is no dump after the first step any more.
* **Output.** The files of a restarted run are new. Totals, output times and the sums of an
  unfinished output interval continue (commit 4.4). The first record of the visualisation holds
  the state at the restart, at its real time; the flows in it are 0, as in every first record.
* **Old files** contain only water and snow. They can still be read, with warning 1081; the
  soft start is then lost, as before, and the totals start at zero. The output
  times are those of the continuous run.
* **Modes.** Mode 0 continues a run as described above. In modes 1 and 2 (end of the `:FR26` line) the
  water and the snow of a dump are the initial state of a new run, which starts at `:FR4` or at a given
  date. The step then starts as in every run, with the soft start if it is set. `first_time`
  (`mod_time_control`) is the start of the run (commit 4.8).
* **Checks.** No complete dump at or after `BHOTTI`, a dump that does not fit the model, or a time that
  was edited by hand is fatal (1080).

For users, `docs/Hotstart.md` describes the hot file and the modes.

## Appendix A: corrections to the `e7fb064` document

| Original section | Original statement | Correction | Evidence |
|:-----------------|:-------------------|:-----------|:---------|
| Header | Links `timestep_control.svg` | The SVG exists only in `e7fb064` and repeats several of the statements below | `git show e7fb064 --stat` |
| 3.1 | `TSOFT = 1.0199·TMAX` at `NSTEP = 102` | `1.0195·TMAX` (`0.05·1.03¹⁰²`) | – |
| 3.1 | "If `PALFA < 0.03`, the `PALFA` growth limit sets it" | Correct, and the ramp then continues past step 102 | `rest.f90:1106`, `:1127` |
| 3.2 | "`TA` is the value from the most recent met read" | Depends on the mode. In `BMETAL` mode without `ISTA` it is never read from data, and MN overwrites it with 10 °C (4.2, observations 12–13) | `rest.f90:850`, `:865`; `MNmod.f90:840` |
| 3.3 table | ÷10: 47/16/10; ÷100: 94/33/21; soft start: 61/21/13 | Rounding was inconsistent. Rounded up: 48/17/11, 95/33/21, 62/22/14 | `ln f / ln(1+PALFA)` |
| 3.6, 7.4 | "Only the `PMAX` cut can get below the 0.0003 h floor" | Also a small `TMAX`, `PMAX ≤ 0`, and the hotstart offset (4.6) | `rest.f90:1106`, `:1342`, `:1359` |
| 3.7 | `METIN(2)` averages PE, takes end-of-step temperature and interpolates vegetation | True only for `BMETAL=.TRUE.`. In full-met mode `METIN(2)` returns immediately: PE is not averaged, and vegetation is updated only on new records | `rest.f90:865` |
| 4 table, 1030 | "Discharge correction created depth `|DHQ| > HERROR`" | Only for elements not in the small-depth branch. `DHQ` is the **net** depth change of the paired correction | `OCmod2.f90:1852-1866` |
| 5, VSS row | "column 1036, global 1039, `NITMAX = 10`" | Global `NITMAX = 10`; column `NITMAX = 100`; 1036 is reported only on the last global iteration | `VSmod.f90:1071`, `:1174`, `:4266`, `:4446` |
| 5, OC row | "One implicit step" | A single **linearised** implicit solve with no iteration | `OCmod.f90:2232-2357` |
| 5, `QMAX` row | "any channel face flow" | Only if `QMAX > 0`; only channel links | `OCmod.f90:2413-2427` |
| 5, Output row | "`FROUTPUT` splits steps at hour boundaries" | At regular `TOUTPUT` intervals, which are not necessarily hourly | `FRmod.f90:2642-2652` |
| 7.1 | Flags can be cleared by "the next step's `TMSTEP`/`METIN` before line 1130" | `TMSTEP` makes no calls before line 1130, and `METIN` is called after it. Realistic sources are `SYERR3`, the MN warnings 3015–3018, and the input warnings 2 and 2011 (section 5) | `rest.f90:1101-1137`, `:1354`, `:1386` |
| 7.8 | "capped at 1000 messages" | Correct, and the cap applies to each of 1036 and 1039 separately | `VSmod.f90:1176`, `:4567` |
| 1, `UZNOW`/`OCNOW` | "Advanced by `UZNEXT`" | Only `UZNOW` is advanced. `OCNOW` is copied from it; `TIMEUZ` is advanced separately in `ETSIM` | `run_sim.f90:277`, `:296`; `ETmod.f90:932` |
| – | Not covered | Hotstart effects (section 8), dead `UZVAL`, missing FR20 range checks, slug limit, header inaccuracies (observations 9–16) | – |
