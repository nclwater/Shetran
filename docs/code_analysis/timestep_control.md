# Timestep control: how the compute timestep is determined

A visual, clickable version of this document is in
[`timestep_control.svg`](timestep_control.svg). Open it directly in a browser
to get hover details and source links. It also contains a plot of the step
length over a synthetic run, made by re-implementing the `TMSTEP` rules
exactly. Embedded as an image (for example in
GitHub's file preview), it shows the static diagram only.

## Scope and method

This is a **source-only** analysis. Nothing was run. Every claim comes from
reading the code below, and each one gives a `file:line` reference.

| File | What it contributes |
|:-----|:--------------------|
| `src/driver/run_sim.f90` | Main loop; where the step is chosen, distributed and advanced; holds the component feedback `ts_feedback` |
| `src/driver/rest.f90` | `TMSTEP` (drives the selection: reads the met windows, stops on 1025) and `METIN` (met forcing over the step) |
| `src/core/mod_timestep_control.f90` | The calculator: `TMAX`/`PALFA`/`PMAX`/`BSOFT`, `timestep_feedback_t`, `timestep_init`, `timestep_select_base` (soft start, snow cap, growth limit, feedback cuts), `rain_limit_first_window`/`rain_limit_next_window` (`PMAX` arithmetic) and `timestep_is_valid` |
| `src/overland_channel/OCmod2.f90` | `OCFIX`, the only component whose feedback cuts the step |
| `src/subsurface/VSmod.f90` | `VSCOLM`/`VSSIM`, which report non-convergence (no cut yet) |
| `src/overland_channel/OCmod.f90` | `OCSIM`, the overland/channel step; passes the `OCFIX` results on |
| `src/frame/FRmod.f90` | Reading `TMAX`/`PALFA`/`PMAX`/`BSOFT` and hotstart `UZNEXT` |
| `src/evapotranspiration/ETmod.f90` | Where `DTUZ` (seconds) is derived |
| `src/subsurface/VSmod.f90`, `src/sediment/SYmod.f90`, `src/contaminant/CMmod.f90`, `src/nitrate/MNmod.f90`, `src/snow/SMmod.f90`, `src/overland_channel/ZQmod.f90`, `src/util/utilsmod.f90` | Consumers of the step |

## Conclusion up front

SHETRAN uses **one global, explicit-adaptive timestep** for all of the coupled
water components (ET, snow, VSS, OC). It is computed once per loop iteration
by `TMSTEP` (`src/driver/rest.f90:1083`), which first calls
`timestep_select_base` (`src/core/mod_timestep_control.f90:103`), and stored in
hours in `UZNEXT`. The rules themselves are in `mod_timestep_control`, a
calculator with no state between steps apart from its `:FR20` parameters;
`TMSTEP` and `run_sim` move the data in and out. Every
component then uses that same value, either directly or converted to seconds
as `DTUZ` or `DTOC`. Sediment (SY) is the only component that subdivides it
internally.

The step is **never rejected and repeated**. Every controller limits the step
that comes *next*, and the state that carries over from one step to the next is
`UZNEXT` itself. In effect:

```text
UZNEXT(n) = MIN( UZNEXT(n-1) * (1+PALFA),     growth limit
                 TSOFT(NSTEP),                soft start   (BSOFT)
                 TSNOW )                      snow cap     (BEXSM)
          → ÷10 or ÷100, floored at 0.0003 h  OC feedback from step n-1
          → MIN( · , time until any rain station reaches PMAX mm )
          → fatal 1025 if < 5e-5 h
```

Apart from the `TMAX` ceiling, four things can make the step **smaller** than
the growth limit allows:

1. **Soft start** (`BSOFT`): only during the first 102 steps of a cold start.
2. **Rainfall depth** (`PMAX`): this happens inside the current step.
3. **Snowmelt** (`TSNOW = 0.5 h`): a coarse, catchment-wide switch.
4. **Overland/channel flow corrections** (`OCFIX` errors 1024/1030/1060): these
   reduce the following step.

The sediment and contaminant components, the boundary-condition time series
and the output schedule have **no influence** on the step length. They only
consume it. The subsurface solver (VSS) reports when it does not converge,
but no cut is applied for it yet.

## 1. Variables and parameters

| Name | Units | Where defined / set | Meaning |
|:-----|:------|:--------------------|:--------|
| `UZNEXT` | h | `src/core/state/AL_C.F90:178` | The current step. Set by `TMSTEP`; carries the memory between steps. |
| `DTUZ` | s | `src/core/state/AL_C.F90:177`; set in `ETSIM` `src/evapotranspiration/ETmod.f90:930` | `UZNEXT*3600`. Used by ET, SM, VSS, SY, CM, MN, the water balance and link evaporation. |
| `OCNEXT` | h | `src/driver/run_sim.f90:277` | Copy of `UZNEXT` for OC. |
| `DTOC` | s | `src/overland_channel/OCmod.f90:2241` | `OCNEXT*3600`. |
| `DTSY` | s | `src/sediment/SYmod.f90:3484` | `DTUZ/NEPS`, the sediment sub-step. |
| `TSE` | – | `src/contaminant/CMmod.f90:681` | Dimensionless contaminant step `D0*DTUZ/Z2SQ`. |
| `UZNOW`, `OCNOW` | h | `src/driver/run_sim.f90:286`, `:305` | Elapsed simulation time. Advanced by `UZNEXT`. |
| `NSTEP` | – | init `src/Shetran.f90:132`; `src/driver/run_sim.f90:276` | Step counter, used for the soft start. |
| `TMAX` | h | `src/core/mod_timestep_control.f90:59`; read `src/frame/FRmod.f90:5454` (`:FR20`) | Maximum ("basic") timestep. **Hard-capped at 2 h** (`:5459-5462`). |
| `PALFA` | – | `src/core/mod_timestep_control.f90:58`; read `src/frame/FRmod.f90:5454` | Maximum fractional growth per step. |
| `PMAX` | mm | `src/core/mod_timestep_control.f90:57`; read `src/frame/FRmod.f90:5454` | Maximum rainfall depth at any rain station in one step. |
| `BSOFT` | logical | `src/core/mod_timestep_control.f90:60`; read `src/frame/FRmod.f90:5454` | Turns on the soft start. Forced off on hotstart (`src/core/mod_timestep_control.f90:125`). |
| `QMAX` | m³/s | read `src/frame/FRmod.f90:5454` | Channel blow-up threshold. **Fatal stop only. It is not a timestep control.** |
| `ts_feedback` | `timestep_feedback_t` | type `src/core/mod_timestep_control.f90:65-69`; local of `SIMULATION`, `src/driver/run_sim.f90:215` | What the components reported about the previous step: `oc_criteria_met` (`.FALSE.` → 1060, ÷10), `oc_depth_adjusted` (1024/1030, ÷100), `vs_converged` (1036/1039, no cut yet). Passed to `TMSTEP`, then reset to the defaults ("nothing to report") before the components run. Starts at the defaults; not in the hotstart file. |
| `PREST` | – | `src/frame/FRmod.f90:5464` | `1+PALFA`. **Unused** (`src/core/state/AL_D.f90:152`). |

Typical `:FR20` values from `examples/*/model/*_frd.txt` are
`PMAX=0.5 mm, PALFA=0.05, QMAX=9999, TMAX=1 h, BSOFT=T`. The Slapton examples
use `5 mm, 0.25, 50, 1 h, T`.

## 2. Where the step sits in the main loop

`src/driver/run_sim.f90:272-413`:

```text
before loop  timestep_init: UZNEXT = TMAX  (unless hotstart: UZNEXT from hot file)  :231
┌ DO
│  TMSTEP(ts_feedback)        ← choose UZNEXT, read met forcing for the step  :273
│  ts_feedback = defaults     ← used; start collecting for this step          :274
│  NSTEP += 1 ; OCNEXT = UZNEXT                                               :276-277
│  ETSIM   (sets DTUZ = 3600·UZNEXT, TIMEUZ += UZNEXT; calls snow SM*)        :281
│  VSSIM   (uses DTUZ; BC series averaged) → ts_feedback%vs_converged         :285
│  UZNOW += UZNEXT                    ← time advances here                     :286
│  link ESWA = MIN(EPOT, ARXL/(A·DTUZ))                                       :295
│  OCSIM   (DTOC = 3600·OCNEXT; OCFIX may raise 1024/1030/1060)  ─┐            :304
│          → ts_feedback%oc_criteria_met, %oc_depth_adjusted      │
│  OCNOW = UZNOW                                                  │            :305
│  SYMAIN  (DTSY = DTUZ/NEPS, NEPS sub-steps)  if UZNOW ≥ TSH-TIH │            :309,320
│  INCM / CMSIM (TSE ∝ DTUZ)                    if UZNOW ≥ TCH-TIH│            :310,333
│  BALWAT, FRMB, FRRESP, hotstart dump, FROUTPUT, visualisation   │            :350-405
│  EXIT if UZNOW ≥ TTH-TIH                                        │            :412
└ END DO                  ts_feedback read by next TMSTEP  ◄──────┘
```

Two points matter for the rest of this document:

* `TMSTEP` runs **before** any component. It can only see the state at the
  end of the previous step, plus the forcing data for the step it is about to
  choose.
* The feedback from `OCSIM` is produced *after* that step has already been
  integrated. It can only shorten the **next** step.

## 3. `TMSTEP`: the selector, stage by stage

`src/driver/rest.f90:1083-1326`. Stages 3.1 to 3.4 run in
`timestep_select_base` (`src/core/mod_timestep_control.f90:103-168`), called
at `src/driver/rest.f90:1106` with the feedback from the previous step. In
stage 3.5 `TMSTEP` reads the met windows and the module does the arithmetic;
stage 3.6 tests in the module and stops in `TMSTEP`; stage 3.7 is `TMSTEP`
only. All stages work on `UZNEXT` in hours. In each
stage the incoming value is the step that was actually used last time, so
every reduction stays in memory and the step has to grow back from it.

### 3.0 Initial value

`timestep_init` (`src/core/mod_timestep_control.f90:75-80`), called at
`src/driver/run_sim.f90:231`:

* Cold start: `UZNEXT = TMAX` (`src/core/mod_timestep_control.f90:79`).
* Hotstart: `UZNEXT` is read from the hotstart record (`src/frame/FRmod.f90:1360`)
  and `timestep_init` leaves it alone.
  This is the step that was in use when the dump was written. `BSOFT` is then
  forced to `.FALSE.` on every call (`src/core/mod_timestep_control.f90:125`).

### 3.1 Soft start (`BSOFT`)

`src/core/mod_timestep_control.f90:122-127`

```fortran
TSOFT = TMAX
IF (BSOFT .AND. NSTEP <= 102) TSOFT = TMAX*0.05d0*1.03d0**NSTEP
```

`NSTEP` is 0 on the first call, so the first step is `0.05·TMAX` (3 min when
`TMAX = 1 h`). The cap then grows by 3 % per step. It reaches `TMAX` at
`NSTEP = ln(20)/ln(1.03) ≈ 101.3`, which is why the cut-off is 102. Summing
those steps (`0.05·TMAX·(1.03¹⁰²−1)/0.03`) gives about **32·TMAX of simulated
time**, so with `TMAX = 1 h` the soft start lasts roughly the first 32 hours. If
`PALFA > 0.03`, the soft start is the tighter of the two growth limits, so it
sets the ramp. If `PALFA < 0.03`, the `PALFA` growth limit sets it instead.

At `NSTEP = 102`, `TSOFT = 1.0199·TMAX`, which is slightly above `TMAX`. For
that one step the `TMAX` ceiling is held by `TSNOW`, whose default value is
`TMAX` (3.2). In every other case, `TSOFT ≤ TMAX` keeps the ceiling.

### 3.2 Snowmelt cap (`BEXSM`)

`src/core/mod_timestep_control.f90:130-145`

```fortran
TSNOW = TMAX
IF (BEXSM) THEN
   SMFLAG = ANY(TA(1:NM) > 0)                    ! any met station above 0 °C
   IF (SMFLAG .AND. ANY(SD(links+1:nel) > 0)) TSNOW = 0.5d0   ! hours
```

This test applies to the **whole catchment**. One warm station plus one snowy
element anywhere caps every element at 0.5 h. The value is hard-coded, and it
has no effect when `TMAX ≤ 0.5 h`. `TA` is the value from the most recent met
read, which is the forcing of the previous step.

### 3.3 Growth limit and combination

`src/core/mod_timestep_control.f90:148`

```fortran
UZNEXT = MIN(UZNEXT*(1.0d0 + PALFA), TSOFT, TSNOW)
```

This is the only place where the step can **grow**. It grows by at most
`PALFA` per step, starting from the previous step. After a reduction, the time
to grow back is `ln(factor)/ln(1+PALFA)` steps:

| Reduction | `PALFA = 0.05` | `PALFA = 0.15` | `PALFA = 0.25` |
|:----------|---------------:|---------------:|---------------:|
| ÷10 (error 1060) | 47 steps | 16 steps | 10 steps |
| ÷100 (errors 1024/1030) | 94 steps | 33 steps | 21 steps |
| `0.05·TMAX` soft start → `TMAX` | 61 (but soft start binds → 102) | 21 (soft start binds → 102) | 13 (soft start binds → 102) |

### 3.4 Component feedback

`src/core/mod_timestep_control.f90:150-166` (comments shortened)

```fortran
IF (.NOT. feedback%oc_criteria_met) THEN
   UZNEXT = MAX(0.0003d0, UZNEXT/10.0d0)
ELSE IF (feedback%oc_depth_adjusted) THEN
   UZNEXT = MAX(0.0003d0, UZNEXT/100.0d0)
END IF
! no cut yet for .NOT. feedback%vs_converged
```

The floor is 0.0003 h (≈ 1.08 s). `feedback` is the `ts_feedback` that
`run_sim` collected in the previous step; unmet OC criteria take precedence
over an OC depth adjustment. Where the feedback comes from is described in
section 4.

### 3.5 Rainfall-depth limit (`PMAX`)

`src/driver/rest.f90:1297-1306` drives this stage; the arithmetic is in
`rain_limit_first_window` (`src/core/mod_timestep_control.f90:192-226`) and
`rain_limit_next_window` (`:257-282`). This stage both limits the step and
builds the precipitation input for it.

1. **Current record** (`rain_limit_first_window`, called at
   `src/driver/rest.f90:1298`; `timestep_reduction_loop`,
   `src/core/mod_timestep_control.f90:207-225`). The rainfall
   depth `PTOT_i = (min(UZNOW+UZNEXT, METIME) − UZNOW)·PINP_i` is computed for
   every rain station `i`. If any `PTOT_i > PMAX`, the step is cut to
   `PMAX/PINP_i` (`:219`), `PTOT` is recomputed, and the loop ends.
2. **Later records** (`meteorological_loop`, `src/driver/rest.f90:1302-1306`).
   While the step is not cut and still extends past the end of the current
   met record (`METIME`), `TMSTEP` reads the next record (`METIN(1)`,
   `:1304`) and calls `rain_limit_next_window` (`:1305`). The step is cut
   where the running total would pass `PMAX`:
   `UZTEST = MELAST − UZNOW + (PMAX − PTOT_i)/PINP_i`
   (`src/core/mod_timestep_control.f90:273`), and
   `UZNEXT = MIN(UZNEXT, UZTEST)` (`:274`). Rainfall is accumulated over each
   segment of the step.

The result: **no rain station receives more than `PMAX` mm in one step**. This
is the main way SHETRAN shortens steps during storms. The cut applies to the
current step immediately, with no delay, and it then limits growth in later
steps through 3.3.

The step is **not** aligned to met record boundaries. When a step crosses
`METIME`, the precipitation is averaged across the records
(`precip_m_per_s = PTOT/UZNEXT/3.6e6`, `src/driver/rest.f90:1318-1320`).

### 3.6 Sanity check

`src/driver/rest.f90:1308-1315`. If `timestep_is_valid`
(`src/core/mod_timestep_control.f90:289-294`) finds `UZNEXT < 5·10⁻⁵ h`
(0.18 s), `TMSTEP` writes the diagnostics to the log and stops with **fatal
error 1025 "INVALID TIMESTEP"**. Only the `PMAX` cut can get below the 0.0003 h floor of
3.4, so in practice this check catches extreme rainfall rates or data errors.

### 3.7 Remaining forcing for the chosen step

`METIN(2)` (`src/driver/rest.f90:1324`) then averages PE over the chosen step
(`OBSPE = PETOT/UZNEXT/3600`, `:853`), takes temperature as the value at the
end of the step, and interpolates the time-varying vegetation parameters. None
of this changes `UZNEXT`.

## 4. Feedback from overland/channel and subsurface

No component calls `mod_timestep_control`. Each one returns its status as a
plain `LOGICAL`; `run_sim` stores it in `ts_feedback` and passes it to the
next `TMSTEP`, which passes it to `timestep_select_base` (3.4).

`OCFIX` (`src/overland_channel/OCmod2.f90:1703-1917`) is called at the end of
every `OCSIM` (`src/overland_channel/OCmod.f90:2377`). It makes up to
`NPASS = 100` passes (`OCmod2.f90:1714`) that remove physically inconsistent
results: negative depths, flow against the water-surface gradient, and tiny
flows out of nearly dry cells. Doing this can create or destroy water. It
raises warnings and returns two results, `criteria_met` and `depth_adjusted`
(`src/overland_channel/OCmod2.f90:1910-1911`), which `OCSIM` passes on
unchanged into `ts_feedback`:

| Error | Raised at | Condition | Feedback | Next step |
|:------|:----------|:----------|:---------|:----------|
| 1030 | `OCmod2.f90:1876` | Discharge correction created depth `|DHQ| > HERROR = 1e-5 m`, or any correction on the last pass | `oc_depth_adjusted = .TRUE.` | ÷100 |
| 1024 | `OCmod2.f90:1897` | A small/negative depth was set to zero and the created depth was `> HERROR`, or this happened on the last pass | `oc_depth_adjusted = .TRUE.` | ÷100 |
| 1060 | `OCmod2.f90:1910` | Flow criteria still not met after 100 passes | `oc_criteria_met = .FALSE.` | ÷10 |

How the feedback works (type at `src/core/mod_timestep_control.f90:65-69`,
cut at `:150-166`):

* `OCFIX` reports `AOK` and `depth_adjusted` after the pass loop.
  `timestep_select_base` tests `oc_criteria_met` first: on the last pass
  every remaining correction also raises 1024/1030, so a failed `OCFIX`
  always gets the ÷10 cut.
* `VSCOLM` returns `converged = .FALSE.` when the column solver hits its
  iteration limit (`src/subsurface/VSmod.f90:1176`, error 1036), and `VSSIM`
  sets its own `converged = .FALSE.` for that or when the global solver does
  (`:4576`, error 1039), also once the messages are no longer printed.
  `timestep_select_base` applies **no cut** for it yet, so it never
  displaces an OC cut.
* The feedback is reset to its defaults right after `TMSTEP` has used it, so
  each step's report is used exactly once, by the next step.
* `RAISE_ERROR` only reports and does not touch the feedback. Until
  2026-11-15 it set two flags in `sglobal` from the error number and cleared
  both on every call, so any later diagnostic in the same step cancelled the
  reduction.

## 5. What each component does with the step

| Component | Controls the step? | How it uses the step | Reference |
|:----------|:-------------------|:---------------------|:----------|
| **Frame input** (`:FR20`) | Yes, by configuration | Supplies `TMAX` (≤ 2 h), `PALFA`, `PMAX`, `BSOFT` | `FRmod.f90:5454-5464` |
| **Hotstart** | Initial value only | Restores `UZNEXT`; turns off the soft start | `FRmod.f90:1360`, `mod_timestep_control.f90:125` |
| **Meteorology / rainfall** (`METIN`, `TMSTEP`) | **Yes, same step** | `PMAX` depth limit; precip and PE averaged over the step | `rest.f90:1297-1324`, `:755-853`; `mod_timestep_control.f90:192-282` |
| **Snow** (SM, via `BEXSM`) | **Yes, cap** | `TSNOW = 0.5 h` while melt is possible; `SMmod` uses `DTUZ` for its energy and melt terms | `mod_timestep_control.f90:130-145`; `SMmod.f90:346-728` |
| **ET** (`ETSIM`) | No | Converts the step: `DTUZ = 3600·UZNEXT`, `TIMEUZ += UZNEXT`. Interception and drainage use `DTUZ` | `ETmod.f90:930-932` |
| **VSS** (`VSSIM`) | **No (feedback only)** | Implicit solve over `DTUZ`. Non-convergence (column 1036, global 1039, `NITMAX = 10`) produces warnings or errors and is returned as `vs_converged = .FALSE.`, but **no cut is applied yet** (section 4) | `VSmod.f90:4272`, `:4448-4581`, `:1176-1182` |
| **VSS boundary series** (`FINPUT`/`HINPUT`) | No | Fluxes averaged over `[UZNOW, UZNOW+UZNEXT]`; heads interpolated to the mid-step | `VSmod.f90:3200-3281`; `utilsmod.f90:147`, `:279` |
| **OC** (`OCSIM`) | **Yes, next step** | One implicit step of `DTOC = 3600·OCNEXT`; the `OCFIX` results are returned as feedback (section 4). OC boundary series are handled like the VSS ones | `OCmod.f90:2241`, `:2377`; `OCmod.f90:1274-1284` |
| **OC blow-up** (`QMAX`) | No | Fatal error 1029 if any channel face flow exceeds `QMAX` | `OCmod.f90:2421-2435` |
| **Link evaporation** | No | `ESWA = MIN(EPOT, ARXL/(A·DTUZ))` | `run_sim.f90:295` |
| **ZQ (sluice tables)** | No | Uses `UZNOW − UZNEXT` to detect crossing a day boundary | `ZQmod.f90:342` |
| **Sediment** (`SYMAIN`) | No (sub-steps internally) | `DTSY = DTUZ/NEPS`; `NEPS ≥ 1` comes from SY input | `SYmod.f90:3484-3485`, `:2202` |
| **Contaminant** (`CMSIM`) | No | One step; `TSE = D0·DTUZ/Z2SQ` | `CMmod.f90:681` |
| **Nitrate** (MN) | No | `DTUZ` passed in directly | `MNmod.f90:223`, `:803` |
| **Water balance** (`BALWAT`, `FRMB`) | No | Rate × `DTUZ` → depth | `rest.f90:312`; `FRmod.f90:1684-1700` |
| **Output** (`FRRESP`, `FROUTPUT`, hotstart dump) | No | Written when `UZNOW ≥` the target time; `FROUTPUT` splits steps at hour boundaries to build hourly averages | `run_sim.f90:365-405`; `FRmod.f90:2646-2653` |

## 6. What the step is *not* aligned to

The step is never shortened to land exactly on any of these times. Each of
them is checked with `≥` against `UZNOW` after the step:

* **Simulation end.** The last step can overshoot `TTH − TIH` by up to one
  full step (`src/driver/run_sim.f90:412`).
* **Met record boundaries** (`METIME`, `EPTIME`). Forcing is averaged across
  them instead (3.5, 3.7). In full-met mode (`BMETAL=.FALSE.`), radiation,
  wind, temperature and humidity take the values of the last record read.
* **Boundary-condition breakpoints.** Averaged or interpolated by
  `FINPUT`/`HINPUT`.
* **Sediment and contaminant start times** (`TSH`, `TCH`). Each starts on the
  first step whose end is at or after the start time
  (`src/driver/run_sim.f90:309-310`).
* **Output times and hotstart times.** `HOTIME += BHOTST` after each dump
  (`:395`), so dump times follow step ends, not exact multiples.

## 7. Observations from reading the code

Items 1, 3 and 5 were fixed on 2026-11-15, and items 2, 4 and 8 have `TODO`
comments in `src/core/mod_timestep_control.f90:150-166`. The rest are
unchanged. They are listed so they can be reviewed.

1. **Fixed: a request to reduce the step could be lost.** Every
   `RAISE_ERROR` call used to clear both flags, so any error or warning raised
   after `OCSIM` in the same step (for example from `SYMAIN` or `CMSIM`)
   cancelled the pending reduction. The components now return their status,
   `run_sim` carries it to the next `TMSTEP` in `ts_feedback`, and the error
   reporter is not involved (section 4).
2. **The worse OC outcome gets the milder cut.** If `OCFIX` fails to converge
   (1060), the step is cut ÷10. If it converges but created mass (1024/1030),
   the cut is ÷100. A failed `OCFIX` always gets ÷10, even if it also raised
   1024/1030 warnings (section 4). This may be deliberate (see the 2020-07-08
   history in `OCmod2.f90:1696`), but it is not obvious. `TODO` in the
   module.
3. **No rollback.** The step that triggers 1024/1030/1060 is accepted together
   with the mass created by `OCFIX`. Only the **next** step is shorter. (Fixed:
   the `TMSTEP` header used to say the reduction "retries after selected flow
   errors".)
4. **The floor can raise a step.** `MAX(0.0003, UZNEXT/10)` returns 0.0003 h
   if `UZNEXT` was already below it, which can only happen after a `PMAX` cut.
   The "reduction" then makes the step longer. The `PMAX` stage runs
   afterwards and re-imposes the rainfall limit, so the effect is bounded.
   `TODO` in the module.
5. **Fixed: the flags had no initial value.** The old flags in `sglobal` had
   no initialiser and were read by the first `TMSTEP` before anything had set
   them. `ts_feedback` starts at its defaults ("nothing to report").
6. **The snow cap is coarse.** It applies to the whole catchment, it uses
   last step's `TA`, and it is a fixed 0.5 h with no user control (3.2).
7. **`TMAX > 2 h` is silently capped.** The only notice is a line in the log
   (`src/frame/FRmod.f90:5459-5462`).
8. **VSS convergence does not affect the step.** When the subsurface solver
   hits `NITMAX`, a message is printed (capped at 1000 messages,
   `errcntallowed`, `VSmod.f90:163`) and `vs_converged = .FALSE.` is
   reported, but no cut is applied for it yet. The step continues with the
   partly converged solution. `TODO` in the module: choose a divisor and how
   it combines with an OC cut.
9. **`PREST` is dead state** (`src/frame/FRmod.f90:5464`).
