# Snow module: timestep issues and logic defects, measured

## Status and method

* **Scope.**
  1. The snow-related observations of
     [`../overview_current.md`](../overview_current.md) (observations 6, 12,
     13 and 16, plus the slug-release note in its section 6), and further
     snow/timestep interactions found while measuring them (issues 3, 5, 6,
     8–10).
  2. A logical review of the whole snow module: `src/snow/SMmod.f90` and its
     coupling to `ETIN`, `METIN`, `TMSTEP`, the mass balance (`FRMB`), the
     input (`INSM`) and the hotstart. It found four further defects
     (issues 11–14), which are not timestep issues. It also checks the snow
     findings of the code-only reviews
     [`../../code_analysis/analysis_smmod.md`](../../code_analysis/analysis_smmod.md)
     and
     [`../../code_analysis/analysis_etmod.md`](../../code_analysis/analysis_etmod.md)
     against measurements ([Relation to the code reviews](#relation-to-the-code-reviews)).
* **Code base.** Branch `dev_tstep` at `41377d5`. `src/` is unchanged since
  `cf9cd54`, so all line numbers match `overview_current.md`.
* **Two tools.**
  1. `scripts/snowcol.py` is a line-by-line Python port of `SM` and of the
     parts of `SMIN`/`SMET` that decide whether `SM` runs. It lets the step
     vary freely, which a real model does not allow because the step is
     global. **Validated against SHETRAN**: driven with SHETRAN's own step
     sequence, it reproduces the per-step meltwater release to within
     5·10⁻⁷ mm and the snow water equivalent to within 2·10⁻⁵ mm (rounding of
     the diagnostic output). That holds for degree-day runs with steps from
     0.02 to 2 h and for energy-budget runs with mixed steps
     (`results/shetran/column_step_dependence.csv`; energy budget: maximum
     difference 3·10⁻⁸ mm). One difference is by design: the port removes
     released slugs by filtering, while SHETRAN removes the first `NCC` slugs
     of the store. Both give the same result as long as slugs are released
     in the order they were made. The port flags every step where that is
     not so; no such step occurred (table P8, issue 10).
  2. An **experimental SHETRAN build** (`scripts/snowexp.patch`, built
     outside the repository). It writes one line of snow diagnostics per
     step (`snow_diag.csv`: step, snow cap, melt, slug input and release,
     snow and in-transit water, slug count). It also writes:
     * the net-rain and root-extraction volumes that `ETIN` passes on from
       earlier calls when `SMET` skips ET (issue 11);
     * the snow evaporation `ESM` (issue 14);
     * the number of elements whose snow depth is NaN (issue 12).

     It makes the snow cap configurable through environment variables:
     value (`SHETRAN_SNOWCAP_H`, ≤ 0 = off) and test
     (`SHETRAN_SNOWCAP_MODE`: 0 = current, 1 = per element). Four further
     variables switch on experimental versions of the fixes for issues
     11–14, so that each fix's impact can be measured:
     * `SHETRAN_SNOWFIX_STALE=1`: zero `PNET`, `DRAIN` and `ERUZ` when
       `SMET` skips ET (issue 11, F9);
     * `SHETRAN_SNOWFIX_UMIN=0.5`: wind floor in m/s for the energy budget
       (issue 12, part of F10);
     * `SHETRAN_SNOWFIX_VAPOUR=1`: air pressure in hPa like `ESAT`; `=2`:
       also the Magnus formula (over water) for `ESAT` (issue 14, F12);
     * `SHETRAN_SNOWFIX_HOT=1`: allocate the slug arrays before the hotstart
       read (issue 13, F11).

     **Checked against the release build** on `timestep-snow-ta-warm`: with
     no variables set, every text output and all 17 HDF5 datasets are
     identical. Only the run path in the PRI/CPR headers differs. Each
     extension of the patch was checked the same way against the previous
     version: rerunning all 34 original runs with the issue 11–14
     diagnostics reproduces every result table and figure byte for byte
     (only the wall-clock times differ), and the version with the fix
     switches gives identical outputs for three reference runs (column,
     energy budget, Aire).
* **Models.** All runs are copies of example models with documented edits
  (`scripts/shetran_runs.py`, 75 runs):
  * `Aire_at_Kildwick_Bridge-AllOptions-withdates`, the only example with
    snow on real data. It has 284 grid elements, 24 stations, daily rain/PE
    and daily max/min temperature for 1980, and uses degree-day snow
    (`DDF` = 2·10⁻⁴ mm/s/°C, `RHOS` = 0.65). Its FR20 values are `TMAX` 2 h,
    `PALFA` 0.15 and `PMAX` 0.2 mm. Snow lies in three periods (days 1–5,
    10–22 and 31–38), with at most 10 mm catchment-mean water equivalent and
    22.9 mm of melt in the year.
  * The Aire with its temperatures lowered by 2 and 4 °C (more and longer
    cold spells), with hotstart dumps every 24 h, and with energy-budget
    snow (issues 11–13).
  * `Slapton`, the only example driven by measured hourly wind, radiation
    and humidity (full-met mode, 1 met station, 3 rain stations,
    1989-11-16 to 12-16, 376 grid elements). Its air temperature (median
    7.3 °C) was lowered by 6 °C (degree-day snow, no initial pack; 35 % of
    the hours at or below 0 °C) or by 8 °C (energy-budget snow, 500 mm pack
    at density 0.3; 64 % at or below 0 °C), and the snow component switched
    on (issues 11, 12 and 14).
  * The 1-D Slapton column used by the `timestep-snow-*` examples, with
    snow packs of 0–3000 mm, constant or diurnal forcing, both met modes,
    calm records, and hotstart write/read pairs.
* **Units.** Snow depth `SD` is in mm of snow. Water amounts (melt, release,
  snow water equivalent "SWE") are in mm of water. `T` is the slug travel
  time `(0.7448·d + 1.429)·d` h for a pack depth `d` in m
  (`src/snow/SMmod.f90:483`): 0.15 h for 100 mm, 0.40 h for 250 mm, 2.2 h for
  1 m, 5.8 h for 2 m and 11 h for 3 m.

## Summary

### Timestep issues (1–10)

| # | Issue | Where | Measured impact | Severity |
|:--|:------|:------|:----------------|:---------|
| 1 | No temperature input in `BMETAL` mode: `TA` stays 0 °C (obs. 12) | `rest.f90:576`, `:850` | Aire: **all 1388 mm of precipitation stays as snow**, ET drops from 482 to 1.8 mm, discharge from 1224 to 582 mm (−52 %). No warning | High (silent, total) |
| 2 | Nitrate sets the global `TA` to 10 °C (obs. 13) | `MNmod.f90:663`, `:838-841` | Full-met mode at −7.5 °C: **the whole 130 mm SWE pack melts** (it grows to 192 mm without MN). `BMETAL` mode: 1.9× the steps, results unchanged | High (full-met), medium (`BMETAL`) |
| 3 | Energy budget: thin-pack limiter adds a fixed amount of heat **per step** | `SMmod.f90:406-408` | Melt rate ∝ 1/step for packs ≤ 100 mm when `TA > TS`: 39.6 mm in 24 h at 0.02 h steps against 24.5 mm at 0.5 h (+62 %, SHETRAN) | High (energy budget only) |
| 4 | 400-slug store, then `ERR_STOP(255)` (obs. 16) | `SMmod.f90:465-468` | Run stops when a step stays below `T`/400 for `T` hours: 20 s for a 1 m pack, 99 s for 3 m. Confirmed with 18 h of 10 mm/h rain on a 3 m pack (`PMAX` 0.2 mm), stopped after 8 h. One example's real step sequence reaches 392 slugs for a 3 m pack | Medium (crash, deep packs) |
| 5 | Slug routing delay replaced by the step | `SMmod.f90:483`, `:494` | Effective delay is `dt·⌈T/dt⌉` instead of `T`. 200 mm pack: intended 0.15 h, actual 0.48 h with the 0.5 h cap and 1.3–2.0 h with 2 h steps | Medium (process), low (Aire discharge) |
| 6 | Water in transit in the slug store is missing from the mass balance | `FRmod.f90:1724` | Balance residual of up to 5 mm in the tests; it jumps back when the pack disappears. Scales with melt rate × delay | Low |
| 7 | Snow cap is catchment-wide, fixed at 0.5 h, and tests `TA > 0` (obs. 6) | `rest.f90:1109-1124` | Aire: +3.8 % steps, +1.5–3.3 % runtime. 40 % of the capped steps have no melt and no rain on snow anywhere. Discharge unchanged (NSE ≥ 0.9995 between all cap variants) | Low (cost only) |
| 8 | Snow cap tests the **previous** step's `TA` | `rest.f90:1109-1124` | The first warm step is uncapped. Degree-day (Aire): 0.3 % of melt. Energy budget with mixed steps: +11 % melt over 5 days | Low (degree-day), medium (energy budget) |
| 9 | Full-met mode: `TA` of the record at the step **end** is used for the whole step | `rest.f90:865`, `:877` | Exact totals while the step ≤ record length. With 2 h steps and hourly records: daily melt error 2.5–9 % RMS, total within ±2.6 % | Low |
| 10 | Slugs of an element without snow are not released (`SM` is not called), and released slugs are removed by position, not by release time | `SMmod.f90:505-518`, `:717-750` | Not observed in any of the SHETRAN runs or 72 port scenarios. Needs a layer whose travel time exceeds the step to melt within one step (> 700 mm of snow per hour) | Latent |

### Further defects found by the logic review (11–14)

| # | Issue | Where | Measured impact | Severity |
|:--|:------|:------|:----------------|:---------|
| 11 | When `SMET` skips ET (snow, or `TA ≤ 0`), the element keeps its last root extraction `ERUZ`, and `PNET`/`DRAIN` of the last element that set them | `SMmod.f90:648-666`, `ETmod.f90:799-818`, `VSmod.f90:4413` | Catchments: 0.5–0.85 mm/year of unreported root extraction in the Aire (also at −2 and −4 °C), **3.8 mm in 30 days in Slapton at −6 °C, more than all reported transpiration (3.2 mm)**. Discharge changes by ≤ 1.1 mm with the fix (NSE ≥ 0.9995). No net-rain leak in any catchment. Constructed columns: 71 mm of unreported extraction in 25 cold days; 216 mm of net rain that never fell | Medium (silent balance error; small in discharge) |
| 12 | Energy budget divides by `U²`: `U` = 0 gives NaN; in `BMETAL` mode `U`, `RN` and `VPD` are never read | `SMmod.f90:357-367`; `rest.f90:877`, `:928` | **Aire with energy-budget snow: all 498 snow elements NaN after 24.6 h**, no melt for the rest of the year, 24 mm of discharge lost, "Normal completion". Slapton (measured wind, no calm record): runs; with its 5 records below 1 m/s set to calm, NaN in the first of them. Step dependence ≤ 1 % at Slapton's wind (median 4.4 m/s); port: −5 to −21 % at `U` ≤ 0.5 m/s | High (energy budget; silent) |
| 13 | Hotstart with water in transit: `SMELT`/`TMELT` are read before they are allocated | `FRmod.f90:1358-1372`, `SMmod.f90:711` | Segmentation fault in `FRINIT` if **any** record read up to the restart time holds a slug. Aire: 18 of the 24 daily dumps with snow hold slugs, so no restart after day 2 works, even from a dump without snow. The fix restores restarts to the accuracy of a run without snow | High (crash; no restart after the first melt) |
| 14 | Energy-budget vapour flux: hPa/Pa mix (×100 too small), `ESAT` fit negative below −7 °C, snow evaporation not in the mass balance | `SMmod.f90:383-399`, `:433-440` | Slapton (measured forcing): snow evaporation 0.35 mm in 30 days today; **19 mm with the units fixed (melt −9 %), 27 mm with Magnus `ESAT` too (melt −34 %)**, and all of it missing from the mass balance (residual 2 → 21–29 mm). Port: −17 to +8 % melt | Medium–high (energy budget; fixing it changes calibrated results) |

**The snow cap itself** costs little and changes little in the one real
catchment. It does not protect against the problems that matter (issues 1–4
and 11–14). For the snow model, it mainly limits the routing error of
issue 5. Degree-day melt does not depend on the step at all. Energy-budget
melt changes by less than 1 % between 0.01 h and 2 h fixed steps once
issue 3 is excluded (port, table P4), **but only at moderate wind**
(3 m/s). At 0.25–0.5 m/s, 2 h steps give 5–21 % less melt in 24 h than
0.01 h steps (table P9b, issue 12).

**The largest errors are not timestep issues.** Issues 1, 2 and 12 are
silent and change the water balance of a whole catchment by tens of
percent. Issue 11 is silent too and affects every model that uses the
snow component and has cold spells, but in the example catchments it
changes discharge by about 1 mm; its effect shows mainly in the reported
ET and the balance residual. A design decision next to it is larger: with
the snow component on, ET (including interception loss) stops at
`TA ≤ 0` everywhere, also on snow-free ground. Together with the snow
cover itself, this lowers ET against the run without the snow component
by 2–16 % in the Aire (9–80 mm in the year, depending on the temperature
shift) and by 29 % in Slapton at −6 °C (Other snow observations; D7 in
the proposal).

## Issue 1: no temperature input in `BMETAL` mode (observation 12)

**Mechanism.** In `BMETAL` mode `METIN` sets `TA(1:NM) = (TAHIGH+TALOW)/2`
on every call (`rest.f90:850`). `TAHIGH`/`TALOW` are local arrays without
`SAVE` (`rest.f90:576`) that are filled only when `ISTA` is true and a new PE
record is read. Without TAH/TAL files, gfortran keeps them in static,
zero-filled storage, so `TA` = 0 °C for the whole run. `TA ≤ 0` has three
consequences:

* all precipitation is added to the pack as snow (`SMmod.f90:338`);
* degree-day melt is zero (`TA < 2`, `:347`);
* `SMIN` sends every land element to `SMET` (`:739`), which sets
  `ERZ = ESOIL = EINT = AE = PE = 0` (`:651-655`). So there is no
  evapotranspiration either.

**Measured.** Aire with entries 45/46 blank (`aire-noTA`), all else equal:

| Run | Precipitation (mm) | ET (mm) | Discharge (mm) | Snow store at end (mm) |
|:----|---:|---:|---:|---:|
| With TAH/TAL (current) | 1393.4 | 482.0 | 1223.6 | 0.0 |
| Without TAH/TAL | 1393.4 | **1.8** | **582.3** | **1388.2** |
| Snow component off | 1393.4 | 491.0 | 1216.1 | 0.0 |

The remaining discharge comes from draining the initial soil water. The run
finishes normally, and nothing in the PRI file points at the cause. The
`timestep-snow-ta-missing` example shows the same signature on one column.

**Relation to the timestep.** The cap never triggers (`TA > 0` is never
true), so the run is also faster. Any build that puts these locals on the
stack (`-frecursive`, OpenMP, `-auto`) would give random `TA` values instead.

**The same storage question applies with TAH/TAL files.** `METIN(2)`
recomputes `TA` from `TAHIGH`/`TALOW` on every call, also when no new record
is read, so `TA` between records is whatever the locals kept. The same holds
for `PEIN` (`rest.f90:575`), from which `OBSPE` is recomputed on every call.
This works only because the arrays are large (`NVEE` = 250 000, 2 MB each),
above gfortran's limit for stack arrays, so gfortran places them in static
storage. Correct results with temperature files therefore also depend on how
the compiler stores locals.

## Issue 2: nitrate overwrites `TA` (observation 13)

**Mechanism.** `MNCONT` sets `TA(1:NV) = 10` at every contaminant step
(`MNmod.f90:838-841`; also `MNINITIALISE`, `:663`). MN uses only `TA(1)`
itself, as the soil-temperature boundary in `MNTEMP` (`:5065`). The next
`TMSTEP` reads the overwritten value. What the snow routine then sees depends
on the met mode:

* **`BMETAL` mode.** `METIN(2)` restores `TA` before `ETSIM`, so only the cap
  test is affected.
* **Full-met mode.** `METIN(2)` returns immediately (`rest.f90:865`), and `TA`
  is re-read only when `METIN(1)` reads a new MED record. Every step that
  needs no new record runs the snow model at **10 °C**.

**Measured.** 1-D column, 200 mm pack (130 mm SWE), constant −7.5 °C,
2 mm/day precipitation, 744 h:

| Met mode | MN | Steps | Steps at 0.5 h | Melt (mm) | SWE at end (mm) |
|:---------|:---|---:|---:|---:|---:|
| `BMETAL`, daily TA | off | 814 | 0 | 0 | 172.0 |
| `BMETAL`, daily TA | on | 1536 | 1458 | 0 | 172.0 |
| Full-met, hourly MED | off | 814 | 0 | 0 | 192.0 |
| Full-met, hourly MED | **on** | 1400 | 778 | **166.3** | **0.1** |
| Full-met, daily MED | off | 814 | 0 | 0 | 192.0 |
| Full-met, daily MED | **on** | 861 | 70 | **132.5** | **0.1** |

(The `BMETAL` input has 10 dry days, so it gets 20 mm less precipitation.)
In full-met mode the pack melts completely at −7.5 °C, and precipitation
falls as rain instead of snow. With daily MED records nearly every step sees
10 °C. The same overwrite reaches the ET component in full-met mode; that was
not measured here.

## Issue 3: energy budget, the thin-pack limiter is per step

**Mechanism.** `SMmod.f90:406-408`:

```fortran
IF ((SD(IEL) <= 100.0d0) .AND. (LTZERO(HFT))) THEN
   HFT = (TA(MS) - TS(IEL))*(CPI*RHOS*SD(IEL))
END IF
```

The comment says it stops "excessive energy fluxes in/out of thin
snowpacks". When the pack is losing heat (`HFT < 0`) but the air is warmer
than the snow (`TA > TS`), the replacement is **positive**: a heat loss
becomes a gain. The gain is the heat needed to bring the pack to air
temperature. It is a fixed amount per **step**, not per hour. With `TS` at
0 °C it all goes into melt: `0.0063·TA·SD` mm of snow per step. This
happens every clear evening in spring: net radiation below zero, air still
above 0 °C, pack at 0 °C.

**Measured.** 1-D column, full-met mode, energy budget (`MSM` = 2,
`RHOS` = 0.3), hourly diurnal forcing (`TA` −6 to +4 °C, net radiation −40
to +310 W/m², `U` = 3 m/s), 150 mm pack (45 mm SWE):

| Step control | Steps (120 h) | Melt in first 24 h (mm) | Pack gone at (h) |
|:-------------|---:|---:|---:|
| `TMAX` 0.02 h | 6070 | **39.6** | 33.7 |
| cap 0.1 h | 310 | 29.4 | 36.0 |
| cap 0.5 h (current) | 196 | 24.5 | 38.0 |
| cap off, `TMAX` 1 h | 190 | 24.5 | 38.3 |

![Energy-budget melt for a 150 mm pack](results/figures/eb_thin_pack.png)

All of the difference appears between 16 and 20 h, when net radiation is
negative and `TA` is still positive. The port gives the same numbers and
shows the trend continuing: 43.6 mm at 0.01 h. Any step reduction (`PMAX`
during rain, the ÷10/÷100 cuts after overland-flow errors) speeds up the
melt of thin packs by the same factor.

## Issue 4: the 400-slug store (observation 16)

**Mechanism.** Every step with melt, or with rain on snow at `TA > 0`, adds
one slug per element. The slug stays until the first step end at or after
its release time `TMELT` = step end + `T`. More than 400 slugs in an element
stop the run with `ERR_STOP(255)`. The message goes to standard output only
(`SMmod.f90:465-468`). In steady state the store holds about `T/dt` slugs.

**Where the limit lies** (port, constant step, rain on snow at +1 °C, no
melt; `results/port/p2_slug_limit.csv`):

| Pack (mm) | `T` (h) | Overflows below a step of | Rain rate that forces that step, `PMAX` 0.2 / 0.5 / 1 mm |
|---:|---:|---:|:---|
| 500 | 0.90 | 8.1 s | 89 / 221 / 443 mm/h |
| 1000 | 2.2 | 19.6 s | 37 / 92 / 184 mm/h |
| 2000 | 5.8 | 53 s | 13.7 / 34 / 68 mm/h |
| 3000 | 11.0 | 99 s | 7.3 / 18 / 36 mm/h |
| 5000 | 25.8 | 232 s | 3.1 / 7.7 / 15 mm/h |

The rain has to last about `T` hours.

**Confirmed in SHETRAN.** 18 h of 10 mm/h rain at +1 °C with
`PMAX` = 0.2 mm (the Aire value) gives 0.02 h steps:

* on a **2 m** pack, 292 slugs, and the run finishes;
* on a **3 m** pack, the run stops at 32.0 h (8 h into the rain) with exit
  code 255.

**Other sources of small steps** (port; `results/port/p2b_oc_cut.csv`). A
single ÷100 cut from the 0.5 h cap, after which the step grows back by
`1+PALFA` per step, peaks at 17–126 slugs, depending on `PALFA` (0.05–0.25)
and the pack (0.5–5 m). Ten consecutive cuts peak at 39–193, so the
overland-flow cuts alone are not enough.

**Real step sequences** (`results/port/p3_real_step_sequences.csv`). The
largest number of steps in any window of length `T` in the existing example
runs is the slug count each would reach if melt went on throughout:

| Model | 1 m pack | 2 m pack | 3 m pack |
|:------|---:|---:|---:|
| `reservoir-ZQmodule-example` | 103 | 236 | **392** |
| `Cobres` | 44 | 117 | 171 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 28 | 75 | 141 |
| `foston100m` | 61 | 80 | 93 |
| `38014-100m-SurfaceErrors` | 55 | 74 | 87 |

A model with a deep pack and the step behaviour of the reservoir example would
be within a few slugs of the limit. The cap would not change this, because
its steps are already below 0.5 h.

## Issue 5: the routing delay is replaced by the step

**Mechanism.** A slug is created at the step end `t₁` with
`TMELT = t₁ + T`. It is released at the first step end at or after `TMELT`,
and then delivered as a rate over that step. Melt from a step is therefore
delayed by `dt·⌈T/dt⌉`, not by `T`. That is never less than one step and
never less than `T`. Melt totals are not affected.

**Measured** (port P1 with constant steps; SHETRAN 1-D runs with the soft
start, `results/shetran/column_step_dependence.csv`). The table gives the
mean delay between melt and release, in hours:

| Steps | 200 mm pack, port | 200 mm pack, SHETRAN | 1000 mm pack, port | 1000 mm pack, SHETRAN |
|:------|---:|---:|---:|---:|
| intended (`T`, melt-weighted) | 0.15 | | 0.96 | |
| 0.02 h | 0.16 | 0.16 | 0.97 | |
| 0.1 h (cap 0.1) | 0.20 | 0.20 | 1.01 | 1.01 |
| 0.5 h (current cap) | 0.50 | 0.48 | 1.23 | 1.22 |
| 1 h (cap off, `TMAX` 1) | 0.99 | 0.86 | 1.51 | 1.48 |
| 2 h (cap off, `TMAX` 2) | 1.99 | 1.32 | 2.12 | 2.07 |

![Meltwater released by the slug store](results/figures/port_release_timing.png)

For shallow packs (`T` < step) the routing is lost entirely, and the delay
is just the step length. **This is the main thing the 0.5 h cap protects.**

**In the Aire** the effect on discharge is small. The snow is shallow
(`T` ≈ 0) and rain on snow is spread over many elements. Compared with a run
capped at 0.1 h, hourly outlet discharge in the first 60 days has NSE
0.99946 without the cap and 0.99982 with the 0.5 h cap. The largest hourly
differences are 1.5 and 0.75 m³/s at a peak of 49 m³/s; annual discharge
differs by 0.1 mm.

![Aire discharge difference](results/figures/aire_discharge_difference.png)

## Issue 6: water in transit is missing from the mass balance

**Mechanism.** The snow storage in the mass balance is
`SD·RHOSAR` (`FRmod.f90:1724`). Water in the slug store (`SMELT`) is not
counted anywhere until it is released.

**Measured.** In the 1-D runs the balance residual jumps when the pack
disappears and the store empties. The jump equals the water that was in
transit (`results/shetran/column_massbalance.csv`):

| Run | In transit just before (mm) | Residual jump (mm) |
|:----|---:|---:|
| 200 mm, cap 0.5 h | 0.70 | −0.83 |
| 200 mm, `TMAX` 2 h, no cap | 2.81 | −2.83 |
| 1000 mm, `TMAX` 2 h, no cap | 2.81 | −2.81 |

The water in transit is about melt rate × effective delay (issue 5). Over
the runs it reaches 0.46 mm (200 mm pack, 0.02 h steps) to 5.0 mm (1000 mm
pack, 2 h steps), and 0.22 mm (0.54 mm without the cap) in the Aire.
Alpine melt rates of 1–2 mm/h over a 2 m pack would put about 10 mm out of
sight. The Aire's own residual of about 15 mm is the same with snow switched
off, so it has another cause (the 0.85 mm difference at the end of the year
is issue 11).

## Issue 7: the snow cap is catchment-wide and coarse (observation 6)

**Mechanism.** One met station with `TA > 0` and one land element with snow
anywhere cap the step at 0.5 h for the whole catchment
(`rest.f90:1109-1124`). The value is hard-coded. The test uses `TA > 0` for
every melt method, although degree-day melt needs `TA ≥ 2` °C (rain on snow
at `TA > 0` does create slugs).

**Measured** (Aire, `results/shetran/aire_cap_variants.csv`; runtimes from
runs made one at a time. A repeat of the four timed runs changed each
runtime by 1–2 s and gave +3.3 % instead of +1.5 % for the 0.5 h cap, so
differences of a few percent are noise):

| Snow cap | Steps | Steps where the cap binds | … with no melt and no rain on snow anywhere | Runtime (s) | Snow-period NSE vs cap 0.1 |
|:---------|---:|---:|---:|---:|---:|
| off | 14161 | 0 | 0 | 133.7 | 0.99946 |
| 1.0 h | 14294 | 342 | 209 | | 0.99956 |
| **0.5 h (current)** | **14696** | **1079** | **427 (40 %)** | **135.7** | **0.99982** |
| 0.25 h | 15816 | 2376 | 953 | | 0.99997 |
| 0.1 h | 19768 | 6916 | 2387 | 178.8 | 1 |
| 0.5 h, per element (snow **and** own station > 0 °C) | 14484 | 791 | 139 (18 %) | 134.3 | 0.99977 |

![Aire snow and step length](results/figures/aire_snow_and_steps.png)

On days 11–19 the catchment holds 0.2–1 mm of snow, and the cap keeps the
step at 0.5 h for eight days. On most other snow days the step is already
below 0.5 h because of the rainfall limit (`PMAX` 0.2 mm). That is why the
cap costs only 3.8 % more steps here. With `TMAX` 2 h and a long dry spell
with lying snow, it would cost up to four times as many steps.

## Issue 8: the cap tests the previous step's `TA`

**Mechanism.** `TMSTEP` runs before `METIN` has read the forcing of the step
it chooses, so it tests the `TA` of the previous step. The first step that
turns warm is not capped. By then the step has often grown back to `TMAX`.

**Measured.**

* **Degree-day (Aire).** Three steps longer than the cap had melt or rain on
  snow; they carried 0.07 mm of the 22.9 mm melt (0.3 %).
* **Energy budget, 1000 mm pack** (1-D, diurnal forcing). With the 0.1 h cap
  the step grows back to 1 h every night. The first warm hour of each day is
  a single 1 h step. It melts 2.8 mm where uniform 0.02 h steps melt 0.14 mm,
  because:
  * it applies the step-end forcing record (stronger radiation) to the whole
    hour;
  * it keeps the cold start-of-step snow temperature for the whole hour, so
    it overestimates sensible heat;
  * it removes the pack's cold content too early.

  Over 5 days, melt is **107.2 mm with the 0.1 h cap**, against 96.7 mm with
  0.02 h steps, 97.7 mm with the 0.5 h cap and 96.2 mm without a cap.

The energy budget is therefore sensitive to *mixed* step lengths, not to the
step length itself. With fixed steps from 0.01 to 2 h, the port's 24 h melt
for 300 and 1000 mm packs varies by less than 1 % (table P4). That holds for
the 3 m/s wind of these tests; at low wind the fixed step matters too
(issue 12).

## Issue 9: full-met mode uses `TA` of the record at the step end

**Mechanism.** In full-met mode all met values for a step come from the last
MED record read. That is the record that covers the step end
(`rest.f90:865`, `:877`). Section 7 of `overview_current.md` already notes
that the step is not aligned to met records.

**Measured** (port P5, degree-day; hourly records with a diurnal cycle plus
autocorrelated noise; 20 series × all step phases;
`results/port/p5_ta_sampling.csv`):

| Step | Total melt error (worst case) | Daily melt error (RMS) |
|:-----|---:|---:|
| 0.5 h, 1 h | 0 | 0 (shifted by at most one step) |
| 2 h | 0.9–2.6 % | 2.5–9.4 % |

Without the cap, steps of up to 2 h would skip every other hourly
temperature record during melt. The error is unbiased on average. The same
mechanism applies to ET.

## Issue 10: stranded slugs and the removal order

**Mechanism: stranding.** `SM` runs for an element only while it has snow,
or when precipitation falls on it at `TA ≤ 0` (`SMIN`/`SMET`,
`SMmod.f90:663`, `:717-750`). Once the pack is gone, slugs still in the store
are not released until it snows on the element again. This holds whatever
the temperature: at `TA > 0` `SMIN` sets `NSMT = 1` and the second call
skips `SM` because `SD = 0`; at `TA ≤ 0` without precipitation `SMET` does
not call `SM`.

**Mechanism: removal order.** A step adds every slug with
`TIMEUZ ≥ TMELT` to the release, wherever it sits in the store, but then
removes the **first** `NCC` slugs (`SMmod.f90:505-518`). That is right only
if the released slugs are the oldest ones. If a younger slug is due before
an older one, the older slug's water is deleted and the younger one stays in
the store and is released a second time later.

**When it can happen.** Both defects need the same trigger: a slug whose
travel time is longer than the step must still be in transit when the pack
disappears within one step. The last slug of a pack has `T = 0` (it is
created with `SD = 0`). The slug before it has the travel time of the layer
that melts in the final step. For shallow packs `T ≈ 1.43 h` per m of snow,
so that travel time exceeds the step only if the layer melts faster than
about **700 mm of snow per hour**. For a partial melt (no melt-out) the
travel time must drop by more than one step between two steps: about
227 mm of snow per hour for a 2 m pack. Degree-day melt with the example
`DDF` would need `TA` of about 1000 °C. Energy-budget melt cannot do it at
realistic energy inputs either.

**Measured.** No slug was stranded and no release was out of order:

* SHETRAN: all 64 runs with snow, including the Aire (also at −2 and
  −4 °C), Slapton, the melt-out of all 1-D packs (0.02–2 h steps) and the
  energy-budget runs (`n_stranded` = 0 throughout).
  An out-of-order release at melt-out would leave a slug behind and show up
  here;
* port P6: 32 scenarios, 50–200 mm packs, ±rain, 5–10 °C, 0.02–0.5 h steps;
* port P8 (`results/port/p8_fifo.csv`): 72 scenarios covering P1, P4 and P6,
  0 out-of-order releases.

This is a latent defect, cheap to remove together with issue 4.
`analysis_smmod.md` (C1) concludes from a worked example in which 400 mm of
snow melts in 15 min that it happens at every melt-out. The precondition it
states (`f(SD_prev) > DTUZ`) is right. But `SD_prev` is the depth that melts
in the last step, so it is bounded by the melt rate. The retention-based
compaction proposed there is still the right code (it is part of F7 in the
proposal).

## Issue 11: `SMET` leaves `PNET`, `DRAIN` and `ERUZ` from earlier calls

**Mechanism.** With the snow component on, `ETIN` first calls `SMIN`
(`ETmod.f90:799-807`). For an element with snow, or with `TA ≤ 0`, `SMIN`
calls `SMET`. Unless a partly buried canopy sees `TA > 0`
(`SMmod.f90:629-637`), `SMET` then skips ET: it sets `ERZ`, `ESOIL`, `EINT`,
`AE` and `PE` to zero (`:651-655`), and calls `SM` only if there is snow or
precipitation (`:663-666`). `ETIN` then exports three values that this path
does not set:

| Value | Normally set by | Used by | On the `SMET` path it keeps |
|:------|:----------------|:--------|:----------------------------|
| `ERUZ(IEL,:)`, root extraction per cell (array per element) | `ET` (`ETmod.f90:641`) | VSS sink `CQ = −ERUZ·area` (`VSmod.f90:4413`) | the element's own last ET value, for as long as the element stays on the path |
| `PNET`, net rain (one scalar for all elements) | `ET`, `SM` | `PNETTO(IEL)` (`ETmod.f90:814`): VSS, OC, CM, MN, SY | the value of the last element, in loop order and possibly in an earlier step, that ran `ET` or `SM`. Only when `SM` is not called: no snow, no precipitation, `TA ≤ 0` |
| `DRAIN`, canopy drainage (scalar) | `ET` | `DRAINA(IEL)` (`:817`): sediment drip erosion, output | as `PNET`, on every `SMET` path |

The mass balance takes transpiration from `ERZA`, which is 0 on this path
(`FRmod.f90:1687`), so the root extraction that VSS still applies is not
reported. The leaked net rain is not counted as precipitation. Both show up
only as balance residual. (`SMET` also zeroes `S(1:NRD)`, the bottom cells
rather than the root cells, but `S` is never read; `analysis_etmod.md` P2.)

**Measured** (`results/shetran/stale_smet_state.csv`; "fix" =
`SHETRAN_SNOWFIX_STALE=1`, which sets the three values to zero on this
path).

1-D column, no snow at any time:

| Case | Run | Precipitation (mm) | Reported transpiration (mm) | Unreported (mm) | Residual at end (mm) |
|:-----|:----|---:|---:|---:|---:|
| Root extraction: 5 days at +5 °C, then 25 days at −5 °C; dry, PE 3 mm/day | current | 0 | 14.2 | **71.2** extraction | **71.5** |
| | fix | 0 | 14.2 | 0 | 0.04 |
| | snow component off | 0 | 85.2 | – | 0.30 |
| Net rain: 24 h of 1 mm/h rain at +5 °C, then 9 days dry at −5 °C; 1 h steps aligned to the hourly records | current | 24 | 0 | **216** net rain | **−192.5** |
| | fix | 24 | 0 | 0 | 0.93 |
| | snow component off | 24 | 0 | – | 0.92 |

In the first case the cold days keep the transpiration rate of the last warm
step (2.85 mm/day). The soil loses as much water as with the snow component
off (where ET simply goes on below 0 °C), but none of it is reported, and
the code's intent, no ET below freezing, is not met. In the second case the
throughfall of the last warm step (1 mm/h) is applied in every one of the
216 cold, dry hours, 9 times the real rain.

**Impact in the example catchments**
(`results/shetran/stale_smet_catchments.csv`). The Aire at its real
temperatures and lowered by 2 and 4 °C, and Slapton (hourly full-met data)
lowered by 6 °C with degree-day snow; each run with the current code, with
the fix, and with the snow component off:

| | Aire | Aire −2 °C | Aire −4 °C | Slapton −6 °C (30 days) |
|:--|---:|---:|---:|---:|
| Precipitation (mm) | 1393 | 1393 | 1393 | 135 |
| Largest catchment snow store (mm) | 10 | 68 | 169 | 6 |
| Steps with stale root extraction | 1021 of 14696 | 805 of 14970 | 364 of 15835 | 320 of 826 |
| **Unreported root extraction (mm)** | **0.85** | **0.50** | **0.55** | **3.80** |
| Reported transpiration (mm) | 114.6 | 113.1 | 102.5 | 3.2 |
| Net-rain leak (mm) | 0 | 0 | 0 | 0 |
| Discharge: current / fix (mm) | 1223.6 / 1224.3 | 1243.0 / 1243.5 | 1283.5 / 1283.9 | 197.0 / 198.1 |
| Discharge NSE, fix vs current | 0.999996 | 0.999999 | 0.999998 | 0.9995 |
| Largest hourly discharge difference (m³/s) | 0.16 (peak 49) | 0.04 (peak 62) | 0.11 (peak 47) | 0.004 (peak 0.24) |
| Balance residual at end: current / fix / no snow (mm) | −7.15 / −8.00 / −7.97 | −7.29 / −7.80 / −7.97 | −6.74 / −7.30 / −7.97 | 6.10 / 2.31 / 2.28 |
| ET: current / fix / no snow (mm) | 482.0 / 482.0 / 491.0 | 459.0 / 459.1 / 491.0 | 411.5 / 411.5 / 491.0 | 24.1 / 24.1 / 33.9 |

* **Root extraction.** In the Aire at its real temperatures and in
  Slapton, the unreported extraction accounts for the residual difference
  to the run without snow (0.85 against 0.82 mm, 3.80 against 3.82 mm).
  At −2 and −4 °C, with much more snow, the fix closes 0.5 of 0.7 mm and
  0.6 of 1.2 mm; the remaining 0.2–0.7 mm has another, snow-related cause
  that was not investigated. The amount does not grow with colder
  weather: what matters is how often an element passes from a warm step
  with transpiration into a cold or snow-covered spell, and how much it
  transpired in that last warm step. In the Aire that is 0.5–0.85 mm a
  year, under 1 % of transpiration. In Slapton (Nov–Dec, temperature
  around 0 °C, 320 of 826 steps affected) it is 3.8 mm in 30 days, **more
  than the whole reported transpiration**.
* **Net rain.** No leak in any catchment. In Slapton (3 rain gauges with
  almost the same totals, one met station) and the Aire (24 stations), the
  elements turn cold or warm together, and cold elements without snow are
  rarely dry while an earlier element in the loop is wet. The leak needs
  spatial patterns that these examples do not have (code reading:
  mountain catchments with several temperature stations and convective
  rain would).
* **Discharge** changes by at most 1.1 mm (Slapton: +0.5 %).
* **ET.** The difference between the snow and no-snow runs (−9 to −80 mm
  in the Aire, −10 mm in Slapton) is not this defect: it is the design
  decision that ET stops at `TA ≤ 0` (Other snow observations), and the
  fix does not change it.

The constructed column cases above are therefore the upper bound of the
mechanism; in the examples the defect is a silent balance error of
0.5–4 mm and a matching underreporting of ET.

**Relation to the timestep.** The root-extraction part does not depend on
the step. The net-rain part does. It needs a step that ends exactly where
the rain stops and the cold starts. If a step straddles the change, the rain
in it falls at the step-end temperature (≤ 0 °C) and forms a thin pack, and
`SM` then resets `PNET` in every following step. Steps are not aligned to the
met records (section 7 of `overview_current.md`), so in a 1-D model the leak
is rare. In a catchment it also occurs when a cold, dry, snow-free element
follows, in the element loop, one that ran `ET` in rain or released
meltwater (code reading). In the Aire the diagnostics show no leaked net
rain. The `@warning` in the `ETIN` header documents the `PNET`/`DRAIN` behaviour and
leaves it unrepaired; `ERUZ` is not mentioned there or in
`analysis_etmod.md` (C1).

## Issue 12: energy budget at low or zero wind speed

**Mechanism.** `SM` computes the exchange coefficient as `DN = k·U` with a
Richardson-number correction, `Ri ∝ (TA − TS)/U²` (`SMmod.f90:357-367`). This
has three consequences:

* **`U` = 0 gives NaN.** `Ri` is ±∞, or 0/0 when `TA = TS`. For `TA > TS`
  (stable) `DN = 0/∞ = 0` and the run goes on. For `TA ≤ TS`,
  `DN = 0·∞ = NaN`. Then `TS`, the melt and the snow depth become NaN and stay
  NaN: every later comparison with NaN is false, so the element never melts
  or releases water again, and precipitation added to it is lost. Calm
  records are common in hourly data, and the end-of-MED fallback also sets
  `U` = 0 (`rest.f90:888`).
* **`BMETAL` mode has no wind, radiation or humidity input.** `METIN` reads
  `RN`, `U` and `VPD` only from the MED file (`rest.f90:877`, `:928`). In
  `BMETAL` mode they keep their initial value 0. The energy budget then gives
  NaN as soon as `TA ≤ TS`, and otherwise receives only the ground heat flux
  (2 W/m²) and the heat of rain. Nothing checks `MSM` = 2 against the met
  mode.
* **Low wind.** For `TA < TS` (unstable; the snow is warmer than the air,
  typical at night) the factor `1 − 10·Ri` grows like 1/U², so `DN` grows
  like `U + c/U` as `U` → 0. The sensible heat loss of a pack 5 K warmer than
  the air is 76 W/m² at 3 m/s, 268 W/m² at 0.25 m/s and 660 W/m² at 0.1 m/s
  (table P9a). `TS` is updated explicitly from the start-of-step value, so
  with long steps the pack overshoots below air temperature. It then lands
  on the stable side, where exchange almost stops.

**Measured, SHETRAN** (`results/shetran/eb_wind.csv`):

| Run | Setup | Result |
|:----|:------|:-------|
| `eb-calm` | As `eb1000-cap0.5` (1000 mm pack, diurnal forcing), but `U` = 0 in the 02–03 h record of each day | NaN from 2.04 h. No melt or outflow in the remaining 5 days, where `eb1000-cap0.5` melts 97.7 mm. Snow storage NaN in the mass balance |
| `eb-bmetal-cold` | 200 mm pack (60 mm SWE), `BMETAL`, `TA` −7.5 °C | NaN from the first step; the 42 mm of precipitation vanish |
| `eb-bmetal-warm` | same, `TA` +5 °C | 18.3 mm melt in 31 days: ground heat and rain heat only; no sensible heat exchange with the air |

All three runs end with exit code 0 and "Normal completion".

**Measured, port** (P4 forcing with the wind speed varied; melt with 2 h
steps relative to 0.01 h steps; `results/port/p9b_low_wind_steps.csv`):

| `U` (m/s) | 1000 mm pack, 24 h | 1000 mm pack, 10 days | 300 mm pack, 24 h |
|---:|---:|---:|---:|
| 3 | −0.4 % | −1.1 % | −0.1 % |
| 1 | −2.7 % | −4.2 % | −3.8 % |
| 0.5 | −5.2 % | −5.7 % | −9.0 % |
| 0.25 | −11.2 % | −8.0 % | −21.1 % |

With 1 h steps the differences are a third or less of these (at most
−4 %). Independently of the step, at `U` ≤ 1 m/s the 300 mm pack cools to
−25 to −26 °C (−9.4 °C at 3 m/s): once it is colder than the air, the
stable correction removes almost all sensible heat exchange and radiation
cools it freely. That is a physics question (no minimum exchange), not a
step issue.

**Impact in the example catchments** (`results/shetran/eb_wind.csv`,
`slapton_energy_budget.csv`, `slapton_wind.csv`). No example uses the
energy budget, so two of them were switched to it:

* **Aire, `MSM` = 2** (its own `BMETAL` inputs, no initial snow): the run
  ends with exit code 0 and "Normal completion". From 24.6 h, when the
  first snow lies on a cold step, **all 498 elements with snow have a NaN
  snow depth**, for the rest of the year. Melt and release are zero;
  precipitation falling on these elements at `TA ≤ 0` vanishes into the
  NaN pack (precipitation at `TA > 0` passes through the `ET` path because
  `SD > 0` is false for NaN). Discharge is 1199.3 mm against 1223.6 mm with
  degree-day snow (−24 mm, NSE 0.992), and the snow storage and the
  balance residual are NaN.
* **Slapton, `MSM` = 2** (measured hourly wind, radiation and humidity;
  `TA` −8 °C; 500 mm pack at density 0.3):

  | Run | Steps | Melt (mm) | Melt vs 0.05 h steps | Snow evaporation (mm) | Residual at end (mm) | First NaN |
  |:----|---:|---:|---:|---:|---:|---:|
  | current (cap 0.5 h, `TMAX` 1 h) | 1033 | 171.3 | +0.7 % | 0.35 | 2.09 | – |
  | `TMAX` 0.05 h | 14470 | 170.0 | 0 | 0.35 | 0.51 | – |
  | cap off (1 h steps) | 792 | 171.8 | +1.0 % | 0.35 | 3.00 | – |
  | wind floor 0.5 m/s | 1033 | 171.3 | +0.7 % | 0.35 | 2.09 | – |
  | 5 records below 1 m/s set to 0 | 1026 | 170.4 | +0.2 % | 0.35 | NaN | 708.8 h |
  | as above, wind floor 0.5 m/s | 1033 | 171.3 | +0.7 % | 0.35 | 2.09 | – |

  Slapton's wind never drops to 0 (minimum 0.47 m/s, median 4.4 m/s; 5 of
  721 hours below 1 m/s, 21 below 2 m/s). At that wind the energy budget
  barely depends on the step (≤ 1 %) and the wind floor changes nothing.
  The 5 records below 1 m/s all fall in the last 13 hours (708–714 h).
  Setting them to calm, as an anemometer with a 1 m/s starting threshold
  would report them, turns the pack NaN in the first of them (708.8 h);
  the wind floor prevents that.

**Relation to the timestep.** The low-wind step dependence is a timestep
issue of the same kind as issue 8 (explicit `TS` update). The NaN and the
missing `BMETAL` input are not.

## Issue 13: hotstart with water in transit crashes

**Mechanism.** `SMELT` and `TMELT` are allocated by `initialise_smmod`,
which is called only from `SMIN` (`SMmod.f90:711`), that is, in the first ET
step. `FRINIT` reads the hotstart record before that (`FRmod.f90:1358-1372`),
including `(SMELT(K,IEL), K=1,NSMC(IEL))`. If any element has a slug in
transit in the dump, the read writes into an unallocated array.

**Measured** (`results/shetran/hotstart_transit.csv`). A 1000 mm pack at
+5 °C always has slugs in transit. Dumps every 24 h; the restart from the
48.05 h dump (4 slugs in transit) stops with a segmentation fault in
`FRINIT` (exit code −11). The same pair with a 200 mm pack at −7.5 °C (no
slugs) restarts and finishes normally.

With the fix (`SHETRAN_SNOWFIX_HOT=1`, slug arrays allocated before the
read) the same restart runs normally.

**Impact in the Aire** (`results/shetran/hotstart_aire_dumps.csv`,
`hotstart_aire_restarts.csv`; dumps every 24 h for the first 40 days):

* **18 of the 24 dumps taken while snow lies hold water in transit.** With
  shallow degree-day packs every element with snow that melts or gets rain
  at `TA > 0` creates a slug at the step end, released in the next step. So
  every dump at a warm step has slugs in all its snow elements (76–498);
  only dumps at cold steps have none.
* **The read passes through every earlier record of the file**
  (`hotstart_read` loop until `HOTIME` ≥ the restart time). A restart
  therefore crashes if any record up to the restart time holds a slug,
  even when the restart record itself has none: the restart from 288 h
  (dump with snow but no slugs) crashes as well. In the Aire, the first
  slug is in the 48 h dump, so **no restart later than day 2 works** with a
  dump file that starts at the beginning of the run.
* **With the fix** both restarts (72 h and 288 h) run. They differ from the
  continuous run by up to 0.83 and 1.84 m³/s (NSE 0.9998 and 0.998, peak
  49 m³/s). The same restart with the snow component off differs by
  1.76 m³/s (NSE 0.998), so this is the general accuracy of a SHETRAN
  restart, not a snow effect.

**Relation to the timestep.** None directly. `analysis_smmod.md` (C4)
found this by reading the code.

## Issue 14: energy-budget vapour flux

**Mechanism.**

* **Units.** `ESAT` from the polynomial is in hPa (17.0 at 15 °C), but the
  air pressure `PO` is converted to Pa (`SMmod.f90:384-393`). The specific
  humidities `Q` and `QA` are therefore 100 times too small, and so are the
  evaporation/condensation flux `E` and its heat term `HFE`.
* **`ESAT` fit.** The polynomial is centred on +15 °C. It is 19 % low at 0 °C
  (4.9 against 6.1 hPa) and turns negative below −7.0 °C (−2.4 hPa at
  −10 °C, against 2.9 hPa over water and 2.6 hPa over ice). `TS` is never
  above 0 °C, and in the port's energy-budget runs (table P4) it goes down
  to −7.4 °C for the 1000 mm pack and −10 °C for the 300 mm pack.
* **Not in the mass balance.** `E` removes snow (`ESM`, `:440`), but the
  amount is reported nowhere: `SMET` sets `PE` = `AE` = 0, and `ESM` is a
  private module variable. Deposition onto a pack below 0 °C adds snow, also
  unreported. Condensation onto a pack at 0 °C adds its latent heat (`HFE`)
  but its water is dropped (`E` = 0 at `:435`).

**Measured.** In the SHETRAN energy-budget runs the snow evaporation is
0.0025–0.011 mm/day (`results/shetran/eb_vapour.csv`), all of it unreported.
Port P10 (P4 forcing, 10 days, 0.1 h steps, 1000 mm pack;
`results/port/p10_sublimation.csv`):

| Variant | Evaporation, `VPD` 2 hPa (mm/day) | Melt, `VPD` 2 hPa (mm) | Evaporation, `VPD` 0.5 hPa (mm/day) | Melt, `VPD` 0.5 hPa (mm) |
|:--------|---:|---:|---:|---:|
| SHETRAN | 0.010 | 200.5 | 0.003 | 201.0 |
| units fixed | 0.57 | 181.0 (−10 %) | 0.19 | 216.9 (+8 %) |
| units fixed, Magnus `ESAT` (over water) | 0.70 | 167.3 (−17 %) | 0.18 | 206.8 (+3 %) |

Fixing the units changes more than the sublimation. Through the latent heat,
the energy-budget melt changes by −17 to +8 % in this forcing, so models
calibrated with the energy budget will change. Up to 0.7 mm/day would then go
missing from the mass balance unless `ESM` is reported. `analysis_smmod.md`
(C2, C3, C6) describes the same three points from the code.

**Impact on measured forcing** (`results/shetran/slapton_energy_budget.csv`;
Slapton, energy budget, `TA` −8 °C, 500 mm pack at density 0.3 = 150 mm
SWE, 30 days of measured hourly radiation, wind and humidity, `VPD` median
1.8 hPa):

| Variant | Snow evaporation (mm) | Melt (mm) | SWE at end (mm) | Discharge (mm) | Residual at end (mm) |
|:--------|---:|---:|---:|---:|---:|
| current | 0.35 | 171.3 | 4.9 | 272.8 | 2.1 |
| units fixed | **18.7** (0.62 mm/day) | 155.5 (−9 %) | 1.9 | 266.9 | **20.9** |
| units fixed, Magnus `ESAT` (over water) | **26.6** (0.89 mm/day) | 112.9 (−34 %) | 36.9 | 248.3 | **29.0** |

On real forcing the effect is larger than in the port's synthetic cases:
the corrected latent heat loss cools the pack and cuts melt by 9 %, or by
a third with the better `ESAT` (which no longer goes negative below
−7 °C, where it suppressed sublimation). The evaporated 19–27 mm, 12–18 %
of the initial SWE, leave the model without appearing in any balance term,
so the residual grows by the same amount. F4 (reporting) must come with
F12.

**Relation to the timestep.** None.

## Relation to the code reviews

The snow findings of the code-only reviews compared with the measurements
above:

| Review finding | Issue here | Status |
|:---------------|:-----------|:-------|
| `analysis_smmod.md` C1, slug compaction assumes release order; "fires at every melt-out" | 10 | Mechanism confirmed; frequency **not** confirmed. Needs > 700 mm of snow per hour; 0 cases in 64 snow runs and 72 scenarios |
| `analysis_smmod.md` C2/C3, `ESAT` fit and hPa/Pa mix | 14 | Confirmed. Measured effect of the fix on melt: −17 to +8 % |
| `analysis_smmod.md` C4, slug arrays unallocated at the hotstart read | 13 | Confirmed: segmentation fault; in the Aire no restart after day 2 works, because every earlier record is read too |
| `analysis_smmod.md` C5, 400-slug limit | 4 | Consistent; measured in SHETRAN |
| `analysis_smmod.md` C6, condensation heat without mass | 14 | Confirmed by reading; small today |
| `analysis_smmod.md` C8, `U` = 0 and the unbounded correction, rated "low, edge cases only" | 12 | Confirmed, **severity higher**: permanent, silent NaN from one calm record, and `BMETAL` mode always has `U` = 0 (Aire with the energy budget: all snow elements NaN after one day) |
| `analysis_etmod.md` C1, `PNET`/`DRAIN` leak on the snow path | 11 | Confirmed (216 mm in a constructed case), usually masked in practice. The larger, always active part (`ERUZ`) is not in the review, and its fix (zero `PNET`/`DRAIN` before `SMIN`) does not cover it |
| `analysis_etmod.md` P2, `S` never read | 11 | Consistent: the `S(1:NRD)` zeroing in `SMET` is harmless |

## Other snow observations (code reading; not measured unless stated)

* **End of met data.** When the MED file ends, `TA` is set to 10 °C and `U`
  to 0 (`rest.f90:888-890`, `:938-940`), although the log line says "All
  remaining values will be zero". A snow run that outlasts its met data
  melts at 10 °C. With the energy budget, `U` = 0 also triggers issue 12.
* **No ET below 0 °C, with or without snow.** With the snow component on,
  every element with `TA ≤ 0` goes through `SMET`, which switches ET off
  even without snow, including the evaporation of intercepted rain. Without
  the snow component, ET goes on. Measured (`stale_smet_catchments.csv`),
  together with the effect of the snow cover itself: Aire 482 mm against
  491 mm without the snow component (−2 %), −6.5 % with temperatures 2 °C
  lower, −16 % with 4 °C lower (mostly interception loss: 257 against
  324 mm); Slapton at −6 °C −29 % in 30 days (24 against 34 mm). Switching
  the snow component on thus changes ET well beyond the snow-covered area.
  It is a design decision, but it should be documented, and decided (D7 in
  the proposal); after the fix of issue 11 it is actually enforced.
* **The degree-day factor acts on snow depth.** `USM = DDF·(TA − 2)·dt` is in
  mm of snow (`SMmod.f90:346`), so the melt in water equivalent scales with
  `RHOS`. The Aire's `DDF` of 2·10⁻⁴ mm/s/°C is 17.3 mm of snow, or 11.2 mm of
  water at `RHOS` 0.65, per day and °C above 2 °C. Degree-day factors from
  the literature are usually given in water equivalent above 0 °C, so the
  manual should state the convention.
* **No snow albedo.** The energy budget uses the station's net radiation
  `RN`, the same value as the Penman ET of the vegetation.
* **Missing input checks.** Any `MSM` other than 1 selects the energy budget;
  any `NSD` other than 0 reads spatial depths, but only `NSD` = 1 uses the
  spatial density. A positive `TSIN` with `MSM` = 2 is accepted
  (`analysis_smmod.md` C9). With `NSD` = 1 and `RHOSAR(IEL)` = 0, `SMET` uses
  the default density, but the mass balance counts that element's snow as
  `SD·0` = 0 (`FRmod.f90:1724`).
* **Unused inputs and state.** `IMET` is read and never used (its purpose went
  with `EFFDEP` in 1992). `ISPACK` is written and never read. `EE`, `MR`, `N`
  and `TOPNET` are dead (`analysis_smmod.md` M4, M5, M7).
* **Air pressure.** `PO = 1012·(1 − 0.0065·z/288)` lacks the barometric
  exponent (5.26), so it is 10 % too high at 1000 m. It only enters `Q`.
* **Channel links get no snow.** Precipitation on links is passed on as
  liquid water whatever the temperature (`run_sim.f90:284`).
* **Energy discarded.** The −50 °C floor on `TS` and the melt cap at `SD`
  drop energy without a trace (`analysis_smmod.md` C10). Mass is not
  affected.

## Reproducing

```bash
# 1. experimental build (outside the repository; `src/` stays untouched)
mkdir -p /tmp/snowexp && rsync -a --exclude build --exclude examples \
    --exclude docs --exclude .git ./ /tmp/snowexp/src-tree/
patch -d /tmp/snowexp/src-tree -p1 < docs/time_control/snow/scripts/snowexp.patch
cmake -S /tmp/snowexp/src-tree -B /tmp/snowexp/build -DCMAKE_BUILD_TYPE=Release \
    -DCMAKE_Fortran_COMPILER=gfortran -DFYPP=<path to fypp>
cmake --build /tmp/snowexp/build -j 8

# 2. runs (75 runs, about 45 min with 5 parallel runs; the Aire runs
#    dominate; run directories in /tmp/snowexp/runs, override with
#    SNOWEXP_RUNROOT).
#    The hotstart read runs start after their write runs.
cd docs/time_control/snow/scripts
python shetran_runs.py --list
python shetran_runs.py -j 5
# runtimes in aire_cap_variants.csv: rerun these one at a time
python shetran_runs.py -j 1 aire-cap-off aire-cap-0.5 aire-cap-0.5-elem aire-cap-0.1

# 3. tables and figures (needs numpy, pandas, matplotlib)
python exp_port.py        # port experiments; needs the examples' compute/ outputs for P3
python analyse_runs.py    # SHETRAN runs
```

| Result file | Content |
|:------------|:--------|
| `results/port/p1_release_timing.csv` | Issue 5, constant steps |
| `results/port/p2_slug_limit.csv`, `p2b_oc_cut.csv`, `p3_real_step_sequences.csv` | Issue 4 |
| `results/port/p4_energy_budget.csv` | Issues 3 and 8, constant steps |
| `results/port/p5_ta_sampling.csv` | Issue 9 |
| `results/port/p6_stranded.csv` | Issue 10 |
| `results/port/p7_delay_line.csv` | Proposal F7 (delay line) |
| `results/port/p8_fifo.csv` | Issue 10, release order |
| `results/port/p9a_stability_flux.csv`, `p9b_low_wind_steps.csv` | Issue 12 |
| `results/port/p10_sublimation.csv` | Issue 14 |
| `results/shetran/aire_cap_variants.csv` | Issues 5, 7 and 8 (Aire) |
| `results/shetran/aire_no_temperature.csv` | Issue 1 |
| `results/shetran/aire_massbalance_residual.csv` | Aire balance residual with and without snow |
| `results/shetran/column_step_dependence.csv` | Issue 5 (SHETRAN) and port validation |
| `results/shetran/column_massbalance.csv` | Issue 6 |
| `results/shetran/nitrate_ta_overwrite.csv` | Issue 2 |
| `results/shetran/rain_on_snow_slug_limit.csv` | Issue 4 (SHETRAN) |
| `results/shetran/energy_budget_thin_pack.csv` | Issues 3 and 8 (SHETRAN) |
| `results/shetran/stale_smet_state.csv` | Issue 11 |
| `results/shetran/eb_wind.csv` | Issue 12 (SHETRAN) |
| `results/shetran/hotstart_transit.csv` | Issue 13 |
| `results/shetran/eb_vapour.csv` | Issue 14 (SHETRAN) |
| `results/shetran/stale_smet_catchments.csv` | Issue 11, Aire (0, −2, −4 °C) and Slapton |
| `results/shetran/hotstart_aire_dumps.csv`, `hotstart_aire_restarts.csv` | Issue 13, Aire |
| `results/shetran/slapton_energy_budget.csv`, `slapton_wind.csv` | Issues 12 and 14 on measured forcing (Slapton) |
