# Proposal: fixing the snow module issues

Issue numbers refer to [`analysis.md`](analysis.md): issues 1–10 are the
timestep issues, issues 11–14 the further defects found by the logic review.
Nothing in `src/` had been changed when this was written.

**Where the fixes are done** (commits of
[`../work_plan01/`](../work_plan01/README.md); table in
[`../work_plan_basis.md`](../work_plan_basis.md), section 4):

| Fix | Commit | | Fix | Commit |
|:----|:-------|:-|:----|:-------|
| F1 | 1.5, 3.2 | | F10 | 1.5 (input), 1.6 (NaN check); wind floor and stability bounds later |
| F2 | 3.1 | | F11 | 4.3 |
| F3 | 3.8 | | F13 | 1.5 |
| F4 | 3.9 | | F5, F7, F8, F12 | Later work package; a full slug store stays fatal (1078) |
| F6 | 1.6 | | F9 | 3.7 |

## Principles

1. **Fix the defects first.** Issues 1–3 and 11–13 give wrong results, or
   stop the run, whatever the step control does. Each is a small change with
   a narrow effect.
2. **No silent failure.** Issues 1, 11 and 12 change results by tens of
   percent and leave no trace in the PRI file. Fixes must turn invalid
   input into an input error, and a non-finite snow state into a fatal
   error at the step where it appears.
3. **Make the snow model step-independent, then drop snow-specific step
   caps.** The 0.5 h cap is a workaround for the slug routing (issue 5).
   Degree-day melt already does not depend on the step. Energy-budget melt
   varies by less than 1 % between 0.01 h and 2 h fixed steps once issue 3 is
   fixed, at moderate wind. At low wind it does not (issue 12; F10 and
   Stage 3(b)). Once the routing is fixed too, snow no longer needs its own
   cap.
4. **Base any remaining snow step limit on the element and on the step being
   taken**, in the same way as the rainfall limit (`PMAX`). A catchment-wide
   switch based on the previous step's temperature does not meet that.
5. **Keep physics changes separate from defect fixes.** F12 (vapour flux)
   corrects a units error, but it changes energy-budget melt by −17 to +8 %.
   It needs its own decision and a recalibration note.
6. **Every fix gets an example model** with an expected signature, in the
   same way as the existing `timestep-*` examples.

## Overview

| Fix | Issues | Change | Results change for | Depends on |
|:----|:-------|:-------|:-------------------|:-----------|
| F1 | 1 | Keep TAH/TAL and PE values between calls; fatal input error for snow without temperature in `BMETAL` mode | Only models that are misconfigured today (they now stop at input) | – |
| F2 | 2 | MN uses its own 10 °C scalar, not the global `TA` | Snow + MN models; large in full-met mode | – |
| F3 | 3 | The thin-pack limiter may limit a heat loss but never turn it into a gain | Energy-budget models with packs ≤ 100 mm | – |
| F4 | 6, 14 | Count water in transit as snow storage in the mass balance; report snow evaporation | Mass-balance output only | – (adapt after F7) |
| F5 | 10 | Release all slugs when the pack disappears; remove released slugs by flag, not by position | None in practice | – (built into F7) |
| F6 | 4 | Interim: slug overflow reported through `RAISE_ERROR` (PRI file) with time, element and pack depth | Message only | – |
| **F7** | 4, 5, 6, 10 | **Delay line** with fixed memory instead of one slug per step | All snow models (release timing); discharge changes are small | F4, F5, F11 |
| **F8** | 7, 8, 9 | Remove the hard-coded 0.5 h cap; limit the step by snowmelt water input per element, plus an energy-budget accuracy limit | Step counts; small result changes | F3, F7, F10 |
| F8′ | 7 (part) | Interim if F8 is postponed: per-element cap test, cap value as input | Step counts | – |
| **F9** | 11 | Set `PNET`, `DRAIN` and the element's `ERUZ` to zero on the snow/frozen path that skips ET | All snow models with cold spells: balance residual −0.5 to −3.8 mm, discharge ≤ +1.1 mm in the examples | – |
| **F10** | 12 | Energy budget: wind floor, bounded stability correction, fatal input error in `BMETAL` mode, NaN check | Energy-budget models with calm or low-wind records; unchanged at Slapton's measured wind | D8, D9 |
| **F11** | 13 | Allocate the slug arrays before the hotstart read | None (restarts that crash today now run) | – |
| F12 | 14 | Vapour flux: hPa/Pa units, `ESAT` valid below 0 °C, condensation mass | All energy-budget models (Slapton: melt −9 % or −34 %, 19–27 mm sublimation in 30 days) | F4, D10 |
| F13 | other | Input checks for `MSM`, `NSD`, `TSIN`, `RHOSAR`; end-of-met fallback | Misconfigured models only | – |

## Stage 1: defects

### F1: temperature input in `BMETAL` mode (issue 1)

* Move `TAHIGH`, `TALOW`, `TAHIGHT`, `TALOWT` and `PEIN`
  (`rest.f90:575-576`) to module scope (or give them `SAVE`). `TA` and
  `OBSPE` are then the last record read in every build, not values that
  survive only because gfortran puts large local arrays in static storage.
* Input check after the ET and snow inputs have been read: if `BEXSM` and
  `BMETAL` are set but `ISTA` is not, stop with a fatal error, for example
  "the snow component needs max/min air temperature (rundata entries 45/46)
  in separate-file met mode".
* Consider the same check for any ET mode that needs `TA` (not analysed
  here).
* Example: `timestep-snow-ta-missing` then stops at input. Its expected exit
  code becomes 1, and `check_timestep_findings.py` reports observation 12 as
  fixed.

### F2: nitrate must not write the global `TA` (issue 2)

* MN reads only `TA(1)` (`MNTEMP`, `MNmod.f90:5065`). Its `TA(NV)` dummy is
  an artefact: `NV` is the number of vegetation types, `TA` is indexed by met
  station, and the extent most likely comes from the shared `NVEE` capacity
  (`overview_current.md`, observation 13). The fix therefore removes the
  array rather than copying it:
  * a scalar air temperature in `MNMAIN`/`MNTEMP`, set to 10 °C in MN
    (module parameter or MN-module variable);
  * `TA` removed from the `MNINITIALISE`/`MNCONT` argument lists and from the
    `USE AL_D, ONLY: TA` in `CMSIM` (`CMmod.f90:655`, `:691`, `:696`);
  * the writes at `MNmod.f90:663` and `:838-841` deleted.
* This keeps MN's results unchanged. It removes the side effect on the snow
  cap and, in full-met mode, on the snow model and the snow/frozen ET switch
  (`SMmod.f90:739`).
* Correct the MN comments that call `NV` "vegetation/meteorological entries"
  (`MNmod.f90:744`, `:786`, `:3353`, `:3372`, `:5034`).
* Examples:
  * `timestep-snow-ta-cold-nitrate` then has 0 capped steps, as `-ta-cold`
    does;
  * `timestep-snow-nitrate-fullmet` keeps its pack (192.0 mm water
    equivalent at the end instead of 0.08 mm).
* Whether MN should use the real air temperature is a separate decision
  (D2). If it should, the scalar needs a defined source and a guard:
  * which station to use (station 1, an area-weighted mean, or per element
    through `NMC` with one soil profile per station);
  * a guard against `BMETAL` mode without TAH/TAL files (issue 1). Without
    one, MN would get 0 °C or undefined values, giving a 2 °C soil surface;
  * a note that results change: MN currently runs at a constant 12 °C soil
    temperature, because 10 + 2 °C equals the initial profile.

  This fix is N6 in [`../mn/proposal.md`](../mn/proposal.md); the real
  temperature is N8 there (decision DM1), with the measured effect on MN.

### F3: energy-budget thin-pack limiter (issue 3)

Smallest correct change at `SMmod.f90:406-408`:

```fortran
! limit the heat loss of thin packs so that they do not get colder than the
! air; never turn a loss into a gain (the old form added (TA-TS)*C per step)
IF ((SD(IEL) <= 100.0d0) .AND. (LTZERO(HFT))) THEN
   HFT = MAX(HFT, MIN(TA(MS) - TS(IEL), 0.0d0)*(CPI*RHOS*SD(IEL)))
END IF
```

* When `TA < TS`, this is the old behaviour: the loss is limited to what
  brings the pack to air temperature.
* When `TA ≥ TS`, the loss becomes zero: the pack neither cools nor melts in
  that step. The old code added heat and melted snow, an amount per step.
* The alternative is to apply the limiter only when `TA < TS` and keep the
  full radiative loss otherwise. That lets thin packs cool below air
  temperature on clear nights (down to the −50 °C floor). This is a
  modelling choice (D5).
* Example: an energy-budget column with a 150 mm pack, run with `TMAX`
  0.02 h and with 1 h. Melt in the first 24 h must agree within about 1 %
  (today 39.6 against 24.5 mm).

### F9: clear the ET outputs on the snow/frozen path (issue 11)

When `SMIN` leaves `NSMT = 0`, no ET was computed for the element, so the
outputs that `ET` would have set must be zero. In `ETIN`
(`ETmod.f90:799-807`), before the first `SMIN` call:

```fortran
NSMT = 0
IF (BEXSM) THEN
   ! the snow/frozen path (SMET) computes no ET: do not pass on the values
   ! of an earlier element or step. ET or SM set them again where they run.
   PNET = zero
   DRAIN = zero
   ERUZ(IEL, :) = zero
   CALL SMIN(IEL)
END IF
```

* `ET` sets all three when it runs (also after the first `SMIN` call sets
  `NSMT = 1`), and `SM` sets `PNET`, so only the path that runs neither is
  affected.
* Remove the `S(1:NRD)` loop in `SMET` (`SMmod.f90:657-659`): `S` is never
  read, and the loop covers the bottom cells, not the root cells. Update
  the `@warning` in the `ETIN` header.
* Effect (measured with the experimental version, `SHETRAN_SNOWFIX_STALE`):
  * Aire at 0, −2 and −4 °C: 0.5–0.85 mm a year less soil-water
    extraction, discharge +0.4 to +0.7 mm (NSE ≥ 0.999996), balance
    residual equal to the run without snow at the real temperatures (0.03 mm),
    0.2–0.7 mm apart at −2 and −4 °C (another snow-related cause);
  * Slapton at −6 °C: 3.8 mm less extraction in 30 days (more than the
    reported transpiration), discharge +1.1 mm (NSE 0.9995), residual
    6.1 → 2.3 mm (2.3 mm without snow);
  * the two `col-stale-*` cases: residual from 71.5 and −192.5 mm to 0.04
    and 0.93 mm.
* Consequence: with the snow component, ET is then truly zero at
  `TA ≤ 0` even on snow-free ground. Whether that is wanted is D7.
* Examples: `timestep-snow-stale-eruz` (column, cold and dry after warm days)
  and `timestep-snow-stale-pnet` (column, cold and dry after rain, steps
  aligned to hourly records), each with a residual of less than 1 mm as the
  expected signature.

### F10: energy budget at low and zero wind (issue 12)

* **Input check.** `MSM` = 2 needs `U`, `RN` and `VPD`, which only the MED
  file supplies. Stop with a fatal input error for `MSM` = 2 in `BMETAL` mode
  (D8).
* **Wind floor.** Use `U_eff = MAX(U, U_min)` in `DN` and `RICH`, with
  `U_min` of the order of 0.5 m/s (D9). This also covers calm records and
  the end-of-met fallback (`U` = 0).
* **Bounded correction.** Limit the unstable factor `1 − 10·Ri` to at
  most, for example, 2–3, and keep a small minimum exchange on the stable
  side, so that a pack colder than the air cannot decouple completely
  (port: −25 to −26 °C at `U` ≤ 1 m/s). The values need a check against the
  literature (D9).
* **NaN check.** After the `TS` and `SD` update, a non-finite value is a
  fatal error that names the element, the time and the forcing. Today the
  run reports "Normal completion" with a NaN pack.
* Effect: `eb-calm` no longer produces NaN, and `eb-bmetal-cold` and the
  Aire with `MSM` = 2 (today: all 498 snow elements NaN after one day,
  24 mm of discharge lost, "Normal completion") stop at input. Slapton
  with measured wind: the 0.5 m/s floor changes nothing (minimum wind
  0.47 m/s, one record affected, melt identical to 10⁻⁶); with its five
  lowest records set to calm it prevents the NaN and restores the result
  of the run without calm records. The low-wind step dependence (P9b: up
  to −21 % with 2 h steps at 0.25 m/s; −5 to −9 % at 0.5 m/s) shrinks with
  the floor and is addressed in full by Stage 3(b). At Slapton's wind the
  step dependence is already ≤ 1 %.
* Examples: `timestep-snow-eb-calm` (one calm record per day) runs and melts
  like the run without calm records within a few percent;
  `timestep-snow-eb-bmetal` stops at input.

### F11: hotstart with water in transit (issue 13)

* Allocate `SMELT`/`TMELT` (and set them to zero) in the snow input or
  initialisation, which runs before `FRINIT` reads the hotstart file. For
  example, call `initialise_smmod` from `INSM`, or before the hotstart read
  when `BEXSM` is set. The call in `SMIN` can stay; it does nothing after
  the first call.
* With F7 the arrays change, but the order problem stays: the delay-line
  state must also be allocated before the read.
* The read must work whatever earlier records the file holds: `FRINIT`
  reads every record up to the restart time, so a single earlier dump with
  slugs is enough to crash it (Aire: no restart after day 2 works today).
* Effect (experimental version, `SHETRAN_SNOWFIX_HOT`): the column restart
  and both Aire restarts (72 h, 288 h) run. They match the continuous run as
  closely as a restart without snow does (NSE 0.998–0.9998); the remaining
  differences are a general restart property, not a snow one.
* Example: `timestep-snow-hotstart-transit`, a write/read pair as
  `hot-write-slugs`/`hot-read-slugs`. The restart must run and continue the
  original run's discharge.

### F4: water in transit and snow evaporation in the mass balance (issues 6, 14)

* Add `Σ SMELT(1:NSMC(IEL), IEL)` (after F7: the water in the delay line)
  × area to `BALANC(14)` (`FRmod.f90:1724`). The mass-balance column keeps
  its name. Its meaning becomes "snow and liquid water in the snowpack".
* Store the snow evaporation per element (`ESM·RHOS`, today a private
  scalar) and add it to the actual evaporation that the balance reports
  (D11). Today it is 0.002–0.01 mm/day; after F12 it is up to 0.7 mm/day.
* With `NSD` = 1, use the density `SMET` actually applies (`RHODEF` where
  `RHOSAR` is 0), not `RHOSAR` itself (F13).
* Example: a 1-D melt run whose balance residual does not jump when the pack
  disappears.

### F5: release slugs when the pack disappears; remove by flag (issue 10)

* At the end of `SM`, if `SD(IEL)` has become 0, release all remaining
  slugs in that step. Once there is no pack, nothing is left to route
  through. `SM` is the only place where `SD` reaches 0, so this covers the
  case completely.
* Remove the released slugs by their flag (compact the store while keeping
  the slugs with `TMELT > TIMEUZ`), not by deleting the first `NCC` entries
  (`SMmod.f90:505-518`). This is what `analysis_smmod.md` (C1) proposes.
* Both are latent today (no case in 64 snow runs and 72 scenarios). Part of F7 if
  F7 is done.

### F6: interim handling of the slug overflow (issue 4)

Until F7 is in place, replace `WRITE(6,…)` + `ERR_STOP(255)`
(`SMmod.f90:465-468`) with a fatal `RAISE_ERROR`. It should name the
element, the time, the step and the snow depth, so that the cause shows up
in the PRI file. Raising `max_no_snowmelt_slugs` only moves the limit:
memory is 2 × 8 bytes × limit × elements.

### F13: input checks and the end of the met data (other observations)

* `INSM`: accept only `MSM` ∈ {1, 2} and `NSD` ∈ {0, 1}; reject `TSIN` > 0
  with `MSM` = 2; warn when `NSD` = 1 and `RHOSAR` has zeros (or apply the
  default density in the balance as well, F4).
* End of the MED file: the log says "All remaining values will be zero",
  but `TA` becomes 10 °C, `U` 0 and `VPD` 3 hPa. Either make the message
  match or stop the run (general time-control work). With the energy
  budget, `U` = 0 triggers issue 12 unless F10 is in place.
* Remove `IMET` and `ISPACK` or document them as unused.

## Stage 2: step-independent routing (F7; issues 4, 5, 6, 10)

**Concept kept:** meltwater (and rain on snow at `TA > 0`) reaches the
bottom of the pack after the travel time `T(SD)` (`SMmod.f90:483`).
**Changed:** how the water in transit is stored and released.

* **Store.** Per element, a ring buffer of `NB` release-time bins of fixed
  width `Δτ` on the absolute time axis, plus the time up to which water has
  been released.
* **Input.** The water entering the pack in a step `[t₀, t₁]` is spread
  evenly over the arrival window `[t₀ + T, t₁ + T]` and added to the bins it
  overlaps.
* **Release.** A step releases all bins that end before `t₁`, plus the
  matching fraction of the bin that contains `t₁`. The water is delivered as
  a rate over the step, as now.
* **No snow left.** All remaining water is released (F5).
* **Limits.** Memory is fixed. With `Δτ` = 0.1 h and `NB` = 400 the window
  is 40 h. That covers the arrival windows of packs up to 6.2 m with 2 h
  steps (6.4 m for short steps; `T` = 40 h at 6.43 m) and uses half the
  memory of today's two 400-element arrays. Arrivals beyond the window go
  into the last bin (one warning per run). An overflow stop is no longer
  possible.
* **Bookkeeping.** The sum of the bins is the water in transit (F4). The
  hotstart file stores the bins instead of `NSMC`/`SMELT`/`TMELT` (format
  change, D6), allocated before the read (F11).

**Prototype result** (port, `scripts/snowcol.py: DelayLine`,
`results/port/p7_delay_line.csv`; degree-day, +5 °C):

| Step | Delay, 200 mm pack (intended 0.15 h): slugs | delay line | Delay, 1000 mm pack (intended 0.96 h): slugs | delay line | Slugs needed, 1000 mm |
|:-----|---:|---:|---:|---:|---:|
| 0.01 h | 0.16 | 0.16 | 0.97 | 0.96 | 219 |
| 0.1 h | 0.20 | 0.15 | 1.01 | 0.96 | 23 |
| 0.5 h | 0.50 | 0.15 | 1.23 | 0.96 | 6 |
| 2 h | 1.99 | 0.15 | 2.12 | 0.96 | 3 |

The delay line is mass-conserving. It keeps the intended delay to within
`Δτ` for every step, and it needs no store that grows as the step shrinks.

**Alternative F7b: linear reservoir.** One liquid-water store per element,
with time constant `k = T(SD)`. The outflow over a step comes from the
analytical solution for a constant input. It is exact for any step, uses one
state variable and needs only a minimal hotstart change. It does change the
response from a pure delay to an exponential recession, which is a model
change (D3).

## Stage 3: replace the snow cap (F8; issues 7, 8, 9)

After F3, F7 and F10 the snow model no longer needs a short step. What
remains:

1. **The amount of liquid water delivered to the surface per step**, which
   matters for the coupled overland/subsurface solution. Rain is limited by
   `PMAX`. Snowmelt delivery is not.
2. **Energy-budget accuracy at forcing transitions and at low wind**
   (issues 8 and 12). The explicit snow-temperature update overshoots when a
   long step meets a sharp change in forcing or a large exchange
   coefficient.
3. **Forcing sampling** in full-met mode (issue 9). This is not specific to
   snow.

Proposed replacement for `rest.f90:1109-1124`:

* **(a) Snowmelt water limit, per element.** With the delay line, the water
  due in `[t, t + dt]` is known before the step for everything already in
  the line. `TMSTEP` shortens the candidate step so that no element receives
  more than `PMAX` mm from rain plus scheduled release. This works like the
  existing rainfall limit and runs with the forcing of the step being taken.
  It is per element and needs no temperature threshold. Melt from the
  current step that arrives within the same step (shallow packs, `T < dt`) is
  not seen in advance. It is limited from the next step on, as a cut in the
  current step would be.
* **(b) Energy budget only (`MSM` = 2): a snow-temperature change limit.**
  Shorten the step so that the snow temperature change predicted from the
  previous step's heat flux stays below, for example, 2 K. This targets
  issues 8 and 12, and costs steps only where the energy budget actually
  changes quickly. An implicit (or sub-stepped) `TS` update inside `SM` is
  the alternative that needs no step control at all.
* **(c) Forcing (general, not snow-specific).** In full-met mode, average
  `TA`, `RN`, `U` and `VPD` over the step, as precipitation already is. The
  alternative is to align steps to MED records. This belongs to the general
  time-control work (`overview_current.md`, section 7).
* **Remove** the hard-coded 0.5 h cap. In the Aire, all cap variants
  including "off" give the same discharge (NSE ≥ 0.9995 in the snow
  period).

### F8′: interim, if Stage 3 is postponed

* **Per-element test.** An element must have snow **and** its own station
  must be above 0 °C (`TA(NMC(IEL)) > 0`). This is mode 1 of the
  experimental patch. Aire: capped steps 1079 → 791, capped steps without
  melt 427 → 139, discharge unchanged (NSE 0.99977 against 0.99982).
* **Cap value as input** (optional FR20 field or snow input record), default
  0.5 h, so that existing results do not change.
* **Testing the coming step's temperature** would also need `METIN` to be
  split. In `BMETAL` mode the temperature record is read in `METIN(2)`, which
  needs the chosen step. That is not worth doing just for an interim cap.

## Stage 4: energy-budget physics (F12; issue 14)

F12 fixes a units error, but its effect is a change of model physics, so it
is kept apart from the defect fixes (principle 5).

* **Units.** Compute `Q`/`QA` with `ESAT` and `PO` in the same unit
  (`SMmod.f90:384-393`). This raises the vapour flux 100-fold, to up to
  0.7 mm/day in the tests.
* **`ESAT`.** Replace the polynomial with a Magnus form, over ice for the
  snow surface (`TS ≤ 0`), valid down to the −50 °C floor. The fit is 19 %
  low at 0 °C and negative below −7 °C. (Port P10 used the form over water,
  which is up to 10 % higher at −10 °C.)
* **Air pressure.** Use the barometric formula
  (`PO = 1013.25·(1 − 0.0065·z/288.15)^5.26`) instead of the linear form,
  which is 10 % high at 1000 m.
* **Condensation.** Add the condensed water to the pack (or to the liquid
  water) when it adds latent heat at `TS` = 0 (`:435`), so that heat and
  mass agree.
* **Reporting.** F4 must be in place first: otherwise up to 0.7 mm/day goes
  missing from the balance.
* **Effect.** Port P10 (1000 mm pack, 10 days): melt −10 % (units) or
  −17 % (units and Magnus) at `VPD` 2 hPa, +8 % or +3 % at `VPD` 0.5 hPa.
  SHETRAN on Slapton's measured forcing (`TA` −8 °C, 150 mm SWE, 30 days):
  sublimation 0.35 → 18.7 mm (units) or 26.6 mm (units and Magnus), melt
  −9 % or −34 %, discharge −6 or −25 mm; without F4 the balance residual
  grows from 2 to 21–29 mm. Models calibrated with the energy budget will
  need a note in the release notes, and probably a recalibration (D10).
* Example: an energy-budget column with dry air (`VPD` 2 hPa), whose
  sublimation must be of the order of 0.5 mm/day and appear in the balance.

## Tests and examples

| Example | Today | After the fix |
|:--------|:------|:--------------|
| `timestep-snow-ta-missing` | Runs, no melt, no ET | Fatal input error (F1) |
| `timestep-snow-ta-cold-nitrate` | 1458 of 1536 steps at 0.5 h | 0 capped, like `-ta-cold` (F2) |
| `timestep-snow-slug-limit` | Exit code 255 after 400 steps | Runs to the end (F7) |
| new: snow, nitrate, full-met | 130 mm pack melts at −7.5 °C | Pack grows (F2) |
| new: energy budget, 150 mm pack, `TMAX` 0.02 vs 1 h | 24 h melt 39.6 vs 24.5 mm | Agree within ~1 % (F3) |
| new: rain on a 3 m pack, `PMAX` 0.2 mm | Exit code 255 | Runs (F7) |
| new: melt-out mass balance | Residual jumps by the water in transit | No jump (F4) |
| new: routing delay at `TMAX` 0.1 vs 2 h | 0.20 vs 1.32 h | Equal within `Δτ` (F7) |
| new: `timestep-snow-stale-eruz` (as `col-stale-eruz`) | Residual 71.5 mm, 71 mm unreported root extraction | Residual < 1 mm (F9) |
| new: `timestep-snow-stale-pnet` (as `col-stale-pnet`) | Residual −192.5 mm, 216 mm of net rain from nothing | Residual < 1 mm (F9) |
| new: `timestep-snow-eb-calm` (as `eb-calm`) | NaN pack from the first calm record, exit code 0 | Melts within a few percent of the run without calm records (F10) |
| new: `timestep-snow-eb-bmetal` (as `eb-bmetal-cold`) | NaN from the first step, exit code 0 | Fatal input error (F10) |
| new: `timestep-snow-hotstart-transit` (as `hot-write/read-slugs`) | Segmentation fault in `FRINIT` | Restart runs (F11) |
| new: energy budget, dry air | 0.01 mm/day sublimation, not in the balance | ~0.5 mm/day, in the balance (F12, F4) |
| new: Aire, hotstart dumps every 24 h, restart at 288 h (as `aire-hot-read288`) | Segmentation fault (an earlier record holds slugs) | Restart runs (F11) |
| new: Slapton with energy-budget snow, `TA` −8 °C, lowest wind records calm (as `slap-eb-calm`) | NaN pack at 708.8 h, exit code 0 | Same result as without calm records (F10) |
| new: Slapton with degree-day snow, `TA` −6 °C (as `slap-dd`) | Residual 6.1 mm, 3.8 mm unreported extraction | Residual equal to the run without snow (F9) |

`check_timestep_findings.py` and `_methods/settings.py`
(`expected_exit_codes`) need the matching updates. The run definitions in
`scripts/shetran_runs.py` (`col-stale-*`, `eb-calm`, `eb-bmetal-*`,
`hot-*`, `aire-hot-*`, `slap-*`) are the starting point for the new
examples. The experimental build's fix switches (`SHETRAN_SNOWFIX_*`)
show the expected signatures before the real fixes are written.

## Suggested order

1. F9, F11, F2 and F3: small changes, the largest silent errors and the
   hotstart crash removed.
2. F10 and F1 (with F13): input checks, wind floor, NaN check, persistent
   arrays.
3. F4/F5 (or directly F7, which includes them), with F6 only if F7 is
   postponed.
4. F7: delay line, with the hotstart change.
5. F8: snow cap replaced, together with the general time-control work.
6. F12, after F4, with a snow-physics review (D5, D9, D10) and release
   notes.

## Decisions needed

| # | Question | Recommendation |
|:--|:---------|:---------------|
| D1 | Snow without temperature input in `BMETAL` mode: fatal error or warning plus fallback? | Fatal error |
| D2 | MN temperature: keep MN's fixed 10 °C internally, or let MN use the real air temperature? | Keep 10 °C internally (no change to MN results); decide the physics separately (`../mn/proposal.md`, DM1) |
| D3 | Routing: delay line (keeps the pure-delay concept) or linear reservoir (simpler, changes the response shape)? | Delay line |
| D4 | Snow cap: replace with the per-element water-input limit (F8), or keep a cap that is configurable and tested per element (F8′)? | F8′ now (cheap), F8 together with the general time-control rework |
| D5 | Thin-pack limiter when the air is warmer than the pack: no cooling (minimal fix) or full radiative cooling? | Minimal fix now; a snow-physics review later |
| D6 | Is a hotstart format change acceptable for F7? | Yes, with a version tag in the hot file |
| D7 | With the snow component on, ET (including interception loss) is switched off at `TA ≤ 0` also on snow-free ground (F9 enforces this). Measured against the run without the snow component: ET −2 % (Aire), −6.5 % (Aire −2 °C), −16 % (Aire −4 °C), −29 % (Slapton −6 °C, 30 days). Keep that, or run ET on snow-free elements whatever the temperature? | Decide before F9 is released, because F9 makes the rule exact. Suggested: run ET on snow-free elements as without the snow component, so that switching the snow component on changes ET only where snow lies; review with the snow physics |
| D8 | Energy budget in `BMETAL` mode: fatal input error, or new input of wind, radiation and humidity for that mode? | Fatal error now |
| D9 | Values of the wind floor and the stability bounds (F10) | `U_min` 0.5 m/s, unstable factor ≤ 3, small stable minimum; check against the literature in the physics review |
| D10 | F12 changes energy-budget melt by −17 to +8 %. Accept as a correction of a units error, or keep the old behaviour behind an option? | Accept, with release notes; no option |
| D11 | Snow evaporation in the balance: add to the existing actual-evaporation term, or a separate column? | Existing term, with a note in the manual |

The remaining items of "Other snow observations" in `analysis.md` (degree-day
factor in mm of snow, no albedo, channel links without snow, energy
discarded at the −50 °C floor) are documentation or physics questions, not
defects. They should go into `docs/problems/` or the user manual and be
handled with the snow-physics review.
