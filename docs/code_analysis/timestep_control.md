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
| `src/driver/run_sim.f90` | Main loop; where the step is chosen, distributed and advanced |
| `src/driver/rest.f90` | `TMSTEP` (the timestep selector, rainfall-depth limit) and `METIN` (met forcing over the step) |
| `src/core/mod_timestep_control.f90` | `TMAX`/`PALFA`/`PMAX`/`BSOFT`, the reduction requests, and `timestep_select_base` (soft start, snow cap, growth limit, reductions) |
| `src/overland_channel/OCmod2.f90` | `OCFIX`, the only producer of requests that cut the step |
| `src/subsurface/VSmod.f90` | `VSCOLM`/`VSSIM`, which register a request on non-convergence (no cut yet) |
| `src/overland_channel/OCmod.f90` | `OCSIM`, the overland/channel step |
| `src/frame/FRmod.f90` | Reading `TMAX`/`PALFA`/`PMAX`/`BSOFT` and hotstart `UZNEXT` |
| `src/evapotranspiration/ETmod.f90` | Where `DTUZ` (seconds) is derived |
| `src/subsurface/VSmod.f90`, `src/sediment/SYmod.f90`, `src/contaminant/CMmod.f90`, `src/nitrate/MNmod.f90`, `src/snow/SMmod.f90`, `src/overland_channel/ZQmod.f90`, `src/util/utilsmod.f90` | Consumers of the step |

## Conclusion up front

SHETRAN uses **one global, explicit-adaptive timestep** for all of the coupled
water components (ET, snow, VSS, OC). It is computed once per loop iteration
by `TMSTEP` (`src/driver/rest.f90:1076`), which first calls
`timestep_select_base` (`src/core/mod_timestep_control.f90:115`), and stored in
hours in `UZNEXT`. Every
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
          → ÷10 or ÷100, floored at 0.0003 h  OC request from step n-1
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
consume it. The subsurface solver (VSS) registers a request when it does not
converge, but no cut is applied for it yet.

## 1. Variables and parameters

| Name | Units | Where defined / set | Meaning |
|:-----|:------|:--------------------|:--------|
| `UZNEXT` | h | `src/core/state/AL_C.F90:178` | The current step. Set by `TMSTEP`; carries the memory between steps. |
| `DTUZ` | s | `src/core/state/AL_C.F90:177`; set in `ETSIM` `src/evapotranspiration/ETmod.f90:930` | `UZNEXT*3600`. Used by ET, SM, VSS, SY, CM, MN, the water balance and link evaporation. |
| `OCNEXT` | h | `src/driver/run_sim.f90:269` | Copy of `UZNEXT` for OC. |
| `DTOC` | s | `src/overland_channel/OCmod.f90:2232` | `OCNEXT*3600`. |
| `DTSY` | s | `src/sediment/SYmod.f90:3484` | `DTUZ/NEPS`, the sediment sub-step. |
| `TSE` | – | `src/contaminant/CMmod.f90:681` | Dimensionless contaminant step `D0*DTUZ/Z2SQ`. |
| `UZNOW`, `OCNOW` | h | `src/driver/run_sim.f90:278`, `:297` | Elapsed simulation time. Advanced by `UZNEXT`. |
| `NSTEP` | – | init `src/Shetran.f90:132`; `src/driver/run_sim.f90:268` | Step counter, used for the soft start. |
| `TMAX` | h | `src/core/mod_timestep_control.f90:55`; read `src/frame/FRmod.f90:5454` (`:FR20`) | Maximum ("basic") timestep. **Hard-capped at 2 h** (`:5459-5462`). |
| `PALFA` | – | `src/core/mod_timestep_control.f90:54`; read `src/frame/FRmod.f90:5454` | Maximum fractional growth per step. |
| `PMAX` | mm | `src/core/mod_timestep_control.f90:53`; read `src/frame/FRmod.f90:5454` | Maximum rainfall depth at any rain station in one step. |
| `BSOFT` | logical | `src/core/mod_timestep_control.f90:56`; read `src/frame/FRmod.f90:5454` | Turns on the soft start. Forced off on hotstart (`src/core/mod_timestep_control.f90:136`). |
| `QMAX` | m³/s | read `src/frame/FRmod.f90:5454` | Channel blow-up threshold. **Fatal stop only. It is not a timestep control.** |
| `pending` | logical(3) | `src/core/mod_timestep_control.f90:68` | Pending reduction requests, indexed by reason: `TSREQ_oc_unresolved = 1` (1060, ÷10), `TSREQ_oc_adjusted = 2` (1024/1030, ÷100), `TSREQ_vs_unresolved = 3` (1036/1039, no cut yet). The lowest pending number is acted on; all are cleared when taken. Starts all false. |
| `PREST` | – | `src/frame/FRmod.f90:5464` | `1+PALFA`. **Unused** (`src/core/state/AL_D.f90:152`). |

Typical `:FR20` values from `examples/*/model/*_frd.txt` are
`PMAX=0.5 mm, PALFA=0.05, QMAX=9999, TMAX=1 h, BSOFT=T`. The Slapton examples
use `5 mm, 0.25, 50, 1 h, T`.

## 2. Where the step sits in the main loop

`src/driver/run_sim.f90:265-405`:

```text
before loop  UZNEXT = TMAX            (unless hotstart: UZNEXT from hot file)   :224
┌ DO
│  TMSTEP                     ← choose UZNEXT, read met forcing for the step  :266
│  NSTEP += 1 ; OCNEXT = UZNEXT                                               :268-269
│  ETSIM   (sets DTUZ = 3600·UZNEXT, TIMEUZ += UZNEXT; calls snow SM*)        :273
│  VSSIM   (uses DTUZ; BC series averaged; may request, no cut yet)          :277
│  UZNOW += UZNEXT                    ← time advances here                     :278
│  link ESWA = MIN(EPOT, ARXL/(A·DTUZ))                                       :287
│  OCSIM   (DTOC = 3600·OCNEXT; OCFIX may raise 1024/1030/1060)  ─┐            :296
│  OCNOW = UZNOW                                                  │            :297
│  SYMAIN  (DTSY = DTUZ/NEPS, NEPS sub-steps)  if UZNOW ≥ TSH-TIH │            :301,312
│  INCM / CMSIM (TSE ∝ DTUZ)                    if UZNOW ≥ TCH-TIH│            :302,325
│  BALWAT, FRMB, FRRESP, hotstart dump, FROUTPUT, visualisation   │            :342-397
│  EXIT if UZNOW ≥ TTH-TIH                                        │            :404
└ END DO                  requests taken by next TMSTEP    ◄──────┘
```

Two points matter for the rest of this document:

* `TMSTEP` runs **before** any component. It can only see the state at the
  end of the previous step, plus the forcing data for the step it is about to
  choose.
* The reduction request from `OCSIM` is made *after* that step has already
  been integrated. It can only shorten the **next** step.

## 3. `TMSTEP`: the selector, stage by stage

`src/driver/rest.f90:1076-1349`. Stages 3.1 to 3.4 run in
`timestep_select_base` (`src/core/mod_timestep_control.f90:115-179`), called
at `src/driver/rest.f90:1097`; stages 3.5 to 3.7 stay in `TMSTEP`. All stages
work on `UZNEXT` in hours. In each
stage the incoming value is the step that was actually used last time, so
every reduction stays in memory and the step has to grow back from it.

### 3.0 Initial value

* Cold start: `UZNEXT = TMAX` (`src/driver/run_sim.f90:224`).
* Hotstart: `UZNEXT` is read from the hotstart record (`src/frame/FRmod.f90:1360`).
  This is the step that was in use when the dump was written. `BSOFT` is then
  forced to `.FALSE.` on every call (`src/core/mod_timestep_control.f90:136`).

### 3.1 Soft start (`BSOFT`)

`src/core/mod_timestep_control.f90:133-138`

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

`src/core/mod_timestep_control.f90:141-156`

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

`src/core/mod_timestep_control.f90:159`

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

### 3.4 Reduction requests

`src/core/mod_timestep_control.f90:161-177` (comments shortened)

```fortran
SELECT CASE (take_timestep_reduction())
CASE (TSREQ_oc_unresolved)
   UZNEXT = MAX(0.0003d0, UZNEXT/10.0d0)
CASE (TSREQ_oc_adjusted)
   UZNEXT = MAX(0.0003d0, UZNEXT/100.0d0)
CASE (TSREQ_vs_unresolved)
   CONTINUE                 ! no cut yet
END SELECT
```

The floor is 0.0003 h (≈ 1.08 s). `take_timestep_reduction` returns the
pending request with the lowest number and clears all of them. Where the
requests come from is described in section 4.

### 3.5 Rainfall-depth limit (`PMAX`)

`src/driver/rest.f90:1288-1327`. This stage both limits the step and builds
the precipitation input for it.

1. **Current record** (`timestep_reduction_loop`, `:1291-1310`). The rainfall
   depth `PTOT_i = (min(UZNOW+UZNEXT, METIME) − UZNOW)·PINP_i` is computed for
   every rain station `i`. If any `PTOT_i > PMAX`, the step is cut to
   `PMAX/PINP_i` (`:1303`), `PTOT` is recomputed, and the loop ends.
2. **Later records** (`meteorological_loop`, `:1313-1327`). While the step
   still extends past the end of the current met record (`METIME`), the next
   record is read (`METIN(1)`). The step is cut where the running total would
   pass `PMAX`:
   `UZTEST = MELAST − UZNOW + (PMAX − PTOT_i)/PINP_i` (`:1320`), and
   `UZNEXT = MIN(UZNEXT, UZTEST)` (`:1321`). Rainfall is accumulated over each
   segment of the step.

The result: **no rain station receives more than `PMAX` mm in one step**. This
is the main way SHETRAN shortens steps during storms. The cut applies to the
current step immediately, with no delay, and it then limits growth in later
steps through 3.3.

The step is **not** aligned to met record boundaries. When a step crosses
`METIME`, the precipitation is averaged across the records
(`precip_m_per_s = PTOT/UZNEXT/3.6e6`, `:1341-1343`).

### 3.6 Sanity check

`src/driver/rest.f90:1332-1338`. If `UZNEXT < 5·10⁻⁵ h` (0.18 s), the
diagnostics are written to the log and the run stops with **fatal error 1025
"INVALID TIMESTEP"**. Only the `PMAX` cut can get below the 0.0003 h floor of
3.4, so in practice this check catches extreme rainfall rates or data errors.

### 3.7 Remaining forcing for the chosen step

`METIN(2)` (`src/driver/rest.f90:1346`) then averages PE over the chosen step
(`OBSPE = PETOT/UZNEXT/3600`, `:849`), takes temperature as the value at the
end of the step, and interpolates the time-varying vegetation parameters. None
of this changes `UZNEXT`.

## 4. Reduction requests from overland/channel and subsurface

`OCFIX` (`src/overland_channel/OCmod2.f90:1702-1922`) is called at the end of
every `OCSIM` (`src/overland_channel/OCmod.f90:2368`). It makes up to
`NPASS = 100` passes (`:1703`) that remove physically inconsistent results:
negative depths, flow against the water-surface gradient, and tiny flows out
of nearly dry cells. Doing this can create or destroy water. It raises
warnings, and after the pass loop it records a request in
`mod_timestep_control` (`src/overland_channel/OCmod2.f90:1908-1916`):

| Error | Raised at | Condition | Request | Next step |
|:------|:----------|:----------|:--------|:----------|
| 1030 | `OCmod2.f90:1874` | Discharge correction created depth `|DHQ| > HERROR = 1e-5 m`, or any correction on the last pass | `TSREQ_oc_adjusted` | ÷100 |
| 1024 | `OCmod2.f90:1895` | A small/negative depth was set to zero and the created depth was `> HERROR`, or this happened on the last pass | `TSREQ_oc_adjusted` | ÷100 |
| 1060 | `OCmod2.f90:1912` | Flow criteria still not met after 100 passes | `TSREQ_oc_unresolved` | ÷10 |

How the requests work (`src/core/mod_timestep_control.f90:58-94`):

* `OCFIX` decides once, after the pass loop. It tests `.NOT. AOK` first: on
  the last pass every remaining correction also raises 1024/1030, so a failed
  `OCFIX` always requests `TSREQ_oc_unresolved`.
* VSS registers `TSREQ_vs_unresolved` whenever the column solver
  (`src/subsurface/VSmod.f90:1177`, error 1036) or the global solver
  (`:4570`, error 1039) hits its iteration limit, also once the messages are
  no longer printed. `timestep_select_base` applies **no cut** for it yet.
* The reasons are numbered in priority order. When several are pending,
  `take_timestep_reduction` returns the lowest number and clears all of
  them. A VSS request therefore never displaces an OC request.
* `RAISE_ERROR` only reports and does not touch the requests. Until
  2026-11-15 it set two flags in `sglobal` from the error number and cleared
  both on every call, so any later diagnostic in the same step cancelled the
  request.

## 5. What each component does with the step

| Component | Controls the step? | How it uses the step | Reference |
|:----------|:-------------------|:---------------------|:----------|
| **Frame input** (`:FR20`) | Yes, by configuration | Supplies `TMAX` (≤ 2 h), `PALFA`, `PMAX`, `BSOFT` | `FRmod.f90:5454-5464` |
| **Hotstart** | Initial value only | Restores `UZNEXT`; turns off the soft start | `FRmod.f90:1360`, `mod_timestep_control.f90:136` |
| **Meteorology / rainfall** (`METIN`, `TMSTEP`) | **Yes, same step** | `PMAX` depth limit; precip and PE averaged over the step | `rest.f90:1288-1347`, `:751-849` |
| **Snow** (SM, via `BEXSM`) | **Yes, cap** | `TSNOW = 0.5 h` while melt is possible; `SMmod` uses `DTUZ` for its energy and melt terms | `mod_timestep_control.f90:141-156`; `SMmod.f90:346-728` |
| **ET** (`ETSIM`) | No | Converts the step: `DTUZ = 3600·UZNEXT`, `TIMEUZ += UZNEXT`. Interception and drainage use `DTUZ` | `ETmod.f90:930-932` |
| **VSS** (`VSSIM`) | **No (request only)** | Implicit solve over `DTUZ`. Non-convergence (column 1036, global 1039, `NITMAX = 10`) produces warnings or errors and registers `TSREQ_vs_unresolved`, but **no cut is applied yet** (section 4) | `VSmod.f90:4270`, `:4443-4575`, `:1176-1182` |
| **VSS boundary series** (`FINPUT`/`HINPUT`) | No | Fluxes averaged over `[UZNOW, UZNOW+UZNEXT]`; heads interpolated to the mid-step | `VSmod.f90:3200-3281`; `utilsmod.f90:147`, `:279` |
| **OC** (`OCSIM`) | **Yes, next step** | One implicit step of `DTOC = 3600·OCNEXT`; `OCFIX` errors feed back (section 4). OC boundary series are handled like the VSS ones | `OCmod.f90:2232`, `:2368`; `OCmod.f90:1274-1284` |
| **OC blow-up** (`QMAX`) | No | Fatal error 1029 if any channel face flow exceeds `QMAX` | `OCmod.f90:2412-2426` |
| **Link evaporation** | No | `ESWA = MIN(EPOT, ARXL/(A·DTUZ))` | `run_sim.f90:287` |
| **ZQ (sluice tables)** | No | Uses `UZNOW − UZNEXT` to detect crossing a day boundary | `ZQmod.f90:342` |
| **Sediment** (`SYMAIN`) | No (sub-steps internally) | `DTSY = DTUZ/NEPS`; `NEPS ≥ 1` comes from SY input | `SYmod.f90:3484-3485`, `:2202` |
| **Contaminant** (`CMSIM`) | No | One step; `TSE = D0·DTUZ/Z2SQ` | `CMmod.f90:681` |
| **Nitrate** (MN) | No | `DTUZ` passed in directly | `MNmod.f90:223`, `:803` |
| **Water balance** (`BALWAT`, `FRMB`) | No | Rate × `DTUZ` → depth | `rest.f90:308`; `FRmod.f90:1684-1700` |
| **Output** (`FRRESP`, `FROUTPUT`, hotstart dump) | No | Written when `UZNOW ≥` the target time; `FROUTPUT` splits steps at hour boundaries to build hourly averages | `run_sim.f90:357-397`; `FRmod.f90:2646-2653` |

## 6. What the step is *not* aligned to

The step is never shortened to land exactly on any of these times. Each of
them is checked with `≥` against `UZNOW` after the step:

* **Simulation end.** The last step can overshoot `TTH − TIH` by up to one
  full step (`src/driver/run_sim.f90:404`).
* **Met record boundaries** (`METIME`, `EPTIME`). Forcing is averaged across
  them instead (3.5, 3.7). In full-met mode (`BMETAL=.FALSE.`), radiation,
  wind, temperature and humidity take the values of the last record read.
* **Boundary-condition breakpoints.** Averaged or interpolated by
  `FINPUT`/`HINPUT`.
* **Sediment and contaminant start times** (`TSH`, `TCH`). Each starts on the
  first step whose end is at or after the start time
  (`src/driver/run_sim.f90:301-302`).
* **Output times and hotstart times.** `HOTIME += BHOTST` after each dump
  (`:387`), so dump times follow step ends, not exact multiples.

## 7. Observations from reading the code

Items 1, 3 and 5 were fixed on 2026-11-15, and items 2, 4 and 8 have `TODO`
comments in `src/core/mod_timestep_control.f90:161-177`. The rest are
unchanged. They are listed so they can be reviewed.

1. **Fixed: a request to reduce the step could be lost.** Every
   `RAISE_ERROR` call used to clear both flags, so any error or warning raised
   after `OCSIM` in the same step (for example from `SYMAIN` or `CMSIM`)
   cancelled the pending reduction. Requests now live in
   `mod_timestep_control` and are only cleared when `timestep_select_base`
   takes them (section 4).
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
   them. The requests in `mod_timestep_control` start as none.
6. **The snow cap is coarse.** It applies to the whole catchment, it uses
   last step's `TA`, and it is a fixed 0.5 h with no user control (3.2).
7. **`TMAX > 2 h` is silently capped.** The only notice is a line in the log
   (`src/frame/FRmod.f90:5459-5462`).
8. **VSS convergence does not affect the step.** When the subsurface solver
   hits `NITMAX`, a message is printed (capped at 1000 messages,
   `errcntallowed`, `VSmod.f90:164`) and `TSREQ_vs_unresolved` is registered,
   but no cut is applied for it yet. The step continues with the partly
   converged solution. `TODO` in the module: choose a divisor and how it
   combines with an OC request.
9. **`PREST` is dead state** (`src/frame/FRmod.f90:5464`).
