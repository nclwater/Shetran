# Nitrate component (MN): assumptions, limitations and coupling errors, measured

## Status and method

* **Scope.** A critical review of `src/nitrate/MNmod.f90` and its coupling
  to the rest of SHETRAN: the contaminant component (`CMSIM`, `COLMSM`), the
  met input (`TA`), ET (`CLAI`, `PLAI`, `PNETTO`, `RDF`, `NRD`), the
  timestep, the hotstart and the input. It started from observation 13 of
  [`../overview_current.md`](../overview_current.md) (MN overwrites `TA`) and
  from the question of what `Z2` is in the soil-temperature routine
  `MNTEMP`. The defect in the snow model caused by the overwrite is in
  [`../snow/analysis.md`](../snow/analysis.md), issue 2; this document covers
  what the overwrite and the other assumptions do to MN itself.
* **Code base.** Branch `dev_snow` at `c8eb2b8`. `src/` is unchanged.
* **Sources.**
  1. Birkinshaw & Ewen (2000a), *Nitrogen transformation component for
     SHETRAN catchment nitrate transport modelling*, J. Hydrol. 230, 1–17
     ([`docs/publications/birkinshaw-nitrateequations-journalhydrology.pdf`](../../publications/birkinshaw-nitrateequations-journalhydrology.pdf);
     "NITS paper").
  2. Birkinshaw & Ewen (2000b), *Modelling nitrate transport in the Slapton
     Wood catchment using SHETRAN*, J. Hydrol. 230, 18–33
     ([doi:10.1016/S0022-1694(00)00173-6](https://doi.org/10.1016/S0022-1694%2800%2900173-6), not in the repository;
     "Slapton paper").
  3. The MN interface specification
     (`docs/module_docs/Nitrate Component MNmod.md`), the in-code
     documentation of `MNmod.f90`, `CHANGELOG.md` (entry `071025`).
* **Three tools.**
  1. `scripts/mntemp_port.py`: line-by-line Python port of `MNTEMP` and of
     the segmented temperature factors `MNEMT`/`MNENT`. **Validated against
     SHETRAN**: driven with SHETRAN's own `TA(1)`/`DTUZ` sequence, it
     reproduces the top-cell and bottom-cell soil temperature to 5·10⁻⁵ °C
     (the output resolution) over 8828 steps (`TMAX` 1 h) and 35108 steps
     (`TMAX` 0.25 h). The port also contains a fine-grid reference solution
     (0.02 m nodes) of the same heat-conduction problem. It matches the
     erfc solution of a step change to 10⁻³ °C.
  2. An **experimental SHETRAN build** (`scripts/mnexp.patch`, built outside
     the repository). It writes one line per MN step (`mn_diag.csv`: time,
     `DTUZ`, `TA(1)`, top/bottom soil temperature, event flags and the
     column integrals of every MN process rate of the first land element).
     Three switches: `SHETRAN_MN_TA=1` leaves `TA` as read,
     `SHETRAN_MN_FERT=1` applies additions in the step that contains the
     scheduled time, `SHETRAN_MN_NANINIT=1` fills every real MN work array
     with NaN after allocation. **With no switch set, all outputs (text and
     every HDF5 dataset) are identical to the release build.**
  3. `scripts/mn_runs.py` and `scripts/analyse_runs.py`: 14 variants of
     `examples/Slapton-1D-1year-nitrate` (1990, BMETAL, `TMAX` 1 h, one
     land column, winter-wheat canopy table, 250 kg N/ha fertiliser on
     1 April, three litter additions in November).
* **Stand-in temperature.** The Slapton example has no temperature input.
  Where a real temperature is needed, the daily max/min of the Aire example
  (station 1, 1990 for SHETRAN; 1980–2001 for the port) is used. The Aire is
  colder than Devon; the numbers show the mechanism, not Slapton's values.

## Summary

| # | Issue | Where | Measured / assessed impact | Severity |
|:--|:------|:------|:---------------------------|:---------|
| 1 | `TA` overwritten with 10 °C: soil temperature is a constant 12 °C, the temperature response of every rate is switched off | `MNmod.f90:663`, `:838-841`, `:5065`, `:5057` | Temperature input has **no effect** on MN (outputs bit-identical with and without TA files). With the real air temperature: annual mineralisation −2.5 %, nitrification −2.4 %, CO₂ −16 %, but winter rates −40 to −90 % and summer rates +40 to +75 %; nitrate at 0.25 m +57 % in August, +13 % annual mean | High (process disabled, silent) |
| 2 | `MNTEMP` takes its diffusion length from `Z2`, the contaminant component's scaling length | `MNmod.f90:5061`; `FRmod.f90:4391` | Effective diffusivity `DIFF·(10/Z2)²` = 8·10⁻⁷ m²/s with `Z2` = 50 m: plausible for moist soil. Any other `Z2` changes it quadratically (`Z2` = 10 m: 2·10⁻⁵ m²/s, annual damping depth 14 m instead of 2.8 m). `Z2` is not an input; CM results do not depend on it | Low today, latent |
| 3 | Soil-temperature model: one profile for the catchment from station 1, +2 °C, no snow, 10 m column with 1 m nodes, 12 °C start, zero flux at the base | `MNmod.f90:5021-5137` | Port, 21 years: the 1 m nodes change mean `EMT` by ≤ 0.5 %, phase lag at 0.3 m 4.6 instead of 6.2 days, synoptic variability at 0.3–0.5 m +30 %. Station spread in the Aire: `EMT` 0.234–0.257 (±5 %). The docstring calls the base a "fixed deep boundary temperature"; it is zero flux | Low (with daily forcing) |
| 4 | Plant uptake stops when the canopy table ends; the table runs on days since the run start, not on a crop calendar | `MNmod.f90:4275-4285` | Table ending at day 140: uptake after day 140 is 0 (base: 69 kg N/ha); mean nitrate at 1 m **×11**, at 0.5 m ×6.9. Every run longer than its table (any multi-year run with a one-year table) has zero uptake demand after the table | High (silent; multi-year runs) |
| 5 | Plant uptake demand is not the limit: potential uptake is 74× the actual uptake | `MNmod.f90:4285-4320`, `MNNIT`/`MNAMM` | 27 280 against 369 kg N/ha/a; one step at the table end alone has 12 750 kg N/ha potential. Uptake is in practice the first-order sink `KPLNIT·θ·N` (`KPLAMM`), switched on while the canopy grows | Medium (model behaviour differs from its description) |
| 6 | Plant data not taken from ET/CM: `CLAIMX` = 2, `PFONE` frozen at the initial `PLAI`, second compartment = vegetation type 1, `CDI` stored in row `NV`, `ISCROP` unset, `NRD+1` cells | `MNmod.f90:4207-4221`, `:4289`, MNP11 read loop | Code reading; partly documented in the code. With a time-varying ET `CLAI` the canopy seasonality is applied twice | Medium (multi-vegetation, time-varying CLAI) |
| 7 | Additions are applied one step early, event times are truncated to the hour, only one event of each kind per step | `MNmod.f90:4891-4957` | All 4 events in all 10 current-code runs fall in the step that **ends before** the scheduled time (0.07–1.37 h early). Totals change by < 0.8 % | Low |
| 8 | No hotstart for CM or MN; on a restart past addition events are applied again, one per step | `docs/Hotstart.md`; `MNRED2` | Code reading, not run | High for hotstarted nitrate runs (silent) |
| 9 | With `NCON` > 1, every contaminant's plant uptake is replaced by MN's `SSS1`/`SSS2`, which is zero for contaminants 2… | `CMmod.f90:1333-1347`; `CONT_CC.F90:52` | Code reading. No input check that nitrate is contaminant 1 | Medium (silent; `NCON` > 1 with MN) |
| 10 | Wet deposition is computed from `PNETTO` (net of interception, plus snowmelt and well transfers) | `MNmod.f90:2858`; `run_sim.f90:284-289` | Code reading. Irrigation water carries rain chemistry; intercepted rain carries none | Low |
| 11 | Explicit coupling of MN sources to CM; MN gives no step limit | `CMmod.f90:1333-1340`; `MNmod.f90:3778`, `:3787` | `TMAX` 0.1–2 h: all MN process totals within 0.8 %, profile maxima within 0.1 %. Mean nitrate at 1 m +17 % at 2 h, the same with the event fix: CM transport, not MN | Low |
| 12 | `ICMREF` dummies `(NEL,4,2:2)` / `(NELEE,4,2:2)` receive `ICMREF(1:NEL,5)` | `MNmod.f90:621`, `:790`, `:1455`, `:3357`, `:4374`, `:4846` | Works by sequence association (same pattern as `CMmod`, `mod_load_filedata`). `MNCONT` alone declares `NEL` | Latent |
| 13 | MN work arrays are not initialised after `ALLOCATE` | `MNALLOCATE` (`:444-599`) | NaN fill: **outputs bit-identical**. Unset values only below `NBOTCE`, which MN neither computes nor reads. The `ISBOTC` docstring states the test the wrong way round | None measured |
| 14 | `Z2`-based, cell-index and fixed constants: `NBOTCE` is a cell index, `PPHI` = 0.5 duplicates CM's `PHI`, `Q10M`/`Q10N` unset without Q10 | `MNmod.f90:2716-2720`, `:2874`; `CMmod.f90:2657` | Code reading; `PPHI`/`PHI` agree today | Low |

**The two largest effects are not timestep issues.** Issue 1 switches off
the temperature response of the whole component: the soil sits at 12 °C, all
year, in every model. Issue 4 removes plant uptake after the canopy table
ends, which in a one-year table means from the second year on. Both are
silent. The step dependence of MN itself is small (issue 11).

**What the original design intended** can be read from the NITS paper: "the
temperature of the soil is calculated using the heat conduction equation,
with air temperature data and with a zero flux plane at a specified depth".
The code has the heat-conduction equation and the zero-flux plane, but the
air temperature is fixed at 10 °C ("temp code (sb 1/3/01)", one year after
both papers), and the depth is not specified but fixed at 10 m and mixed
with `Z2`. The Slapton paper used hourly meteorological data (p. 25) but says
nothing on soil temperature or `Z2`.

## What `Z2` is and how it is determined

* **Definition.** `Z2` is the length scale of the contaminant component's
  non-dimensional equations, with `D0` the diffusivity scale:
  `Z2SQ = Z2²`, `Z2OD = Z2/D0`, `Z2SQOD = Z2²/D0`, and the non-dimensional
  step `TSE = D0·DTUZ/Z2²` (`CMmod.f90`, `CMSIM` documentation). The NITS
  paper's symbol table has "z: Length of a soil column (m)"; the MN interface
  specification calls `Z2` the "reference soil column length".
* **Value.** Hard-coded `Z2 = 50.0D0`, `D0 = 1.0D-3` in `INCM`
  (`FRmod.f90:4389-4392`, "New by SB 18/11/04, contam.f removed. z2 and d0
  (scaling variables) needed here"). It is already in the first git commit
  (`3f71f57`, v4.4.5, `sv4/code/FRmod.f90:3120-3123`). It is not an input.
  `MNERR1` only checks `Z2 > 0` (`MNmod.f90:1584-1585`).
* **Use 1: `MNNIT`, legitimate.** MN's dimensional nitrate source rates are
  turned into CM's non-dimensional source terms:
  `SSS1 = −s₁·Z2²/(D0·MNCREF)`, `SSS2 = −s₂·Z2²/(D0·MNCREF)`
  (`MNmod.f90:3778`, `:3787`). This must use CM's scaling, so `Z2` belongs
  here.
* **Use 2: `MNTEMP`, a physical length.** The heat-conduction solver uses
  `k = DIFF·((NUM−1)/Z2)²` with `DIFF = 2·10⁻⁵`, `NUM = 11`
  (`MNmod.f90:5053`, `:5061`). That is the 1-D diffusion equation on
  `NUM−1` intervals of length `Z2/(NUM−1)` = 5 m, i.e. a 50 m column. The
  result is then mapped onto the cells as if the nodes were 1 m apart over
  `DEPTHC` = 10 m (`:5052`, `:5096-5099`). In the mapped geometry the
  effective diffusivity is
  `D_eff = DIFF·(DEPTHC/Z2)²` = 2·10⁻⁵·(10/50)² = **8·10⁻⁷ m²/s**.
* **Assessment.** 8·10⁻⁷ m²/s is a realistic thermal diffusivity of a moist
  mineral soil (typically 4·10⁻⁷–1·10⁻⁶ m²/s). It gives damping depths of
  2.8 m for the annual and 0.15 m for the daily cycle (table T2). `DIFF`
  alone would be 25× too large. Either `DIFF` was chosen for `Z2` = 50 m, or
  the column length of the temperature model and the scaling length of CM
  were mixed up and the product happens to be plausible. The source does not
  tell which. In both cases the soil physics depends on a numerical scaling
  constant to which CM results are invariant: halving `Z2` quadruples the
  diffusivity (T2: `Z2` = 10 m gives 2·10⁻⁵ m²/s and a 14 m annual damping
  depth; the profile at 1 m then follows the air within 0.5 K, table T1).
  The `MNTEMP` dummy description "vertical length scale for the temperature
  diffusion calculation" hides this.

## Issue 1: `TA` overwritten, soil temperature fixed at 12 °C

**Mechanism.** `MNINITIALISE` and `MNCONT` set `TA(1:NV) = 10`
(`MNmod.f90:663`, `:838-841`). `MNTEMP` sets the surface node to
`TA(1) + 2` (`:5054`, `:5065`) and starts from a profile of 12 °C (`:5057`).
10 + 2 = 12, so the profile never changes: every cell is at 12 °C, every
step, in every model. With the segmented response (`ISQ10` false, as in the
examples), `EMT` = `ENT` = 0.26. The bound `NV` (vegetation types) and the
side effect on the snow model are covered in `overview_current.md`
observation 13 and `snow/analysis.md` issue 2.

**Measured.** Text outputs and every HDF5 dataset are identical between the
release build, the experimental build, a run with `TA` = 10 °C from files
and the override removed (`ta10-file`), and a run with the Aire 1990
temperatures in the input but the override in place (`ta-aire-override`).
With the override removed and the Aire temperatures (`ta-aire`):

| Month | `TA` (°C) | Mineralisation 10 °C / real (kg N/ha) | Nitrification | CO₂ (kg C/ha) | Nitrate at 0.25 m (mg N/l) |
|:--|--:|:--|:--|:--|:--|
| Jan | 4.7 | 6.3 / 3.7 | 4.8 / 2.5 | 89 / 54 | 1.85 / 1.66 |
| Apr | 7.1 | 5.8 / 4.5 | 80.8 / 63.7 | 66 / 53 | 30.0 / 26.6 |
| Jul | 14.9 | 4.9 / 7.7 | 7.9 / 11.6 | 54 / 86 | 1.44 / 2.12 |
| Aug | 16.8 | 4.7 / 8.2 | 6.6 / 10.3 | 52 / 92 | 5.23 / 8.21 |
| Sep | 11.6 | 4.5 / 5.3 | 6.0 / 6.6 | 50 / 61 | 9.94 / 14.8 |
| Dec | 3.6 | 3.4 / 0.2 | 3.1 / 1.3 | 255 / 125 | 0.13 / 0.07 |
| Year | 9.3 | 59.3 / 57.8 (−2.5 %) | 178.6 / 174.3 (−2.4 %) | 1040 / 871 (−16 %) | 5.51 / 6.23 (+13 %) |

(`results/shetran/monthly_base_vs_ta-aire.csv`, `summary.txt`.) Over a year
the totals change little because the mean `EMT` hardly changes (0.254
against 0.26). The timing changes a lot: mineralisation moves into late
summer, when the canopy table gives no uptake (August–September), and the
extra nitrate is in the soil at the start of the drainage season. Mean
nitrate rises by 13 % at 0.25 m and 19 % at 0.5 m. The port gives the same
picture over 21 years (table T4): monthly `EMT` at 0.1 m from 0.10 (January)
to 0.41 (August) against the constant 0.26.

**Severity.** High. A documented process of the component (NITS paper,
eq. 13 and p. 10) is switched off in every model, and the temperature
input has no effect on MN. Annual totals at a temperate site change by a few
percent, so the error is easy to miss; seasonal fluxes change by up to a
factor of 2. Removing the override changes calibrated results
(decision DM1 in the proposal).

## Issue 2: `Z2` sets the soil thermal diffusivity

See [What `Z2` is](#what-z2-is-and-how-it-is-determined). Table T2
(`results/port/T2_diffusivity.csv`):

| `Z2` (m) | `D_eff` (m²/s) | Annual damping depth (m) | Daily damping depth (m) |
|--:|--:|--:|--:|
| 10 | 2.0·10⁻⁵ | 14.2 | 0.74 |
| 20 | 5.0·10⁻⁶ | 7.1 | 0.37 |
| **50 (code)** | **8.0·10⁻⁷** | **2.8** | **0.15** |
| 100 | 2.0·10⁻⁷ | 1.4 | 0.07 |

**Severity.** Low today: `Z2` has been 50 m since at least 2004 and is not
an input. Latent: a change of the CM scaling, which should be invisible,
would change the soil temperature. It also hides that the zero-flux depth
is fixed (`DEPTHC` = 10 m), while the NITS paper describes it as specified.

## Issue 3: simplifications of the soil-temperature model

Assessed with the port on 21 years of Aire temperatures (only relevant once
issue 1 is fixed):

* **One profile for the whole catchment, from station 1.** `TEMPR` is a
  single `SAVE`d profile (`MNmod.f90:5057`). Every element gets the same
  temperature, whatever its met station (`NMC`) and elevation. The 9
  distinct Aire stations have mean air temperatures of 8.5–9.4 °C and mean
  `EMT` at 0.1 m of 0.234–0.257 (T3). In catchments with more relief the
  spread is larger. The snow model already uses `TA(NMC(IEL))`
  (`SMmod.f90:323`).
* **+2 °C everywhere, no snow.** The surface is `TA + 2` (`DIFFGA`,
  `:5054`), also under a snow pack, where the soil surface stays near 0 °C.
  Below 0 °C `EMT` is 0 anyway, so the effect is limited to the length of
  frozen spells.
* **Grid.** 11 nodes, 1 m apart, linear interpolation to the cells. Against
  the 0.02 m reference (T5):

  | Depth (m) | Annual amplitude MNTEMP / reference (K) | Phase lag (days) | SD of daily anomaly (K) | Daily RMSE (K) | Mean `EMT` |
  |--:|:--|:--|:--|--:|:--|
  | 0.01 | 6.20 / 6.20 | 0.1 / 0.2 | 2.20 / 2.17 | 0.06 | 0.2349 / 0.2348 |
  | 0.1 | 6.01 / 6.01 | 1.4 / 2.1 | 2.01 / 1.77 | 0.47 | 0.2337 / 0.2333 |
  | 0.3 | 5.60 / 5.60 | 4.6 / 6.2 | 1.60 / 1.22 | 0.88 | 0.2316 / 0.2311 |
  | 0.5 | 5.21 / 5.22 | 8.3 / 10.3 | 1.19 / 0.89 | 0.88 | 0.2299 / 0.2296 |
  | 1.0 | 4.36 / 4.37 | 20.3 / 20.5 | 0.40 / 0.44 | 0.15 | 0.2267 / 0.2267 |

  With daily mean forcing the coarse grid is a minor error: mean factors
  within 0.5 %, the seasonal cycle exact, day-to-day variability in the top
  0.5 m about 30 % too large. With hourly full-met forcing the linear
  interpolation passes about 90 % of the diurnal surface amplitude to 0.1 m,
  where conduction leaves e^(−0.1/0.15) ≈ 51 % (estimate, not run).
* **Initial profile 12 °C, zero flux at about 10.5 m.** The one-sided base
  equation (`:5071`, `:5077-5078`) is a zero-flux face half a spacing below the last
  node. The deep profile relaxes to the mean surface temperature with a time
  constant L²/D ≈ 4 years, so below 2 m the start value persists for years.
  Rates there are small (decay tables).
* **No hotstart of `TEMPR`** (see issue 8).
* **Docstring.** `MNTEMP`'s description (`:4968`) says "fixed deep boundary
  temperature"; the code has a zero-flux base.

**Severity.** Low. The station rule and the snow cover are the parts that
matter in real catchments; the grid does not.

## Issue 4: plant uptake stops at the end of the canopy table

**Mechanism.** `MNPLANT` interpolates the canopy density function `CDI` at
`UZNOW/24`, the days since the run start (`MNmod.f90:4275-4282`). After the
last table time it sets `cdfnc = 1.0` (`:4285`). Plant mass `MASSB` is
`CLAI·DELONE·cdfnc/CLAIMX·PFONE·area·RHOPL` (`:4289-4292`); uptake demand
`PLUP` is proportional to its positive change. After the table end, with a
constant ET `CLAI`, the mass is constant, `PLUP` = 0 and the uptake
`min(PLUP·…, θ·KPLNIT·N)` is 0 for the rest of the run. The jump of
`cdfnc` to 1 at the table end gives one step with a large demand.

**Measured.** The example's table ends at day 365, the last step of the
run. Cut at day 140 (`plant-table-140d`):

| | Base (table to day 365) | Table to day 140 |
|:--|--:|--:|
| Uptake, year (kg N/ha) | 369.3 | 299.8 |
| Uptake after day 140 (kg N/ha) | 69.5 | **0.0** |
| Largest potential uptake in one step (kg N/ha) | 12 750 (day 365.01) | 3 004 (day 140.01) |
| Mean nitrate at 0.5 m / 1 m (mg N/l) | 1.56 / 0.29 | 10.8 / 3.17 |
| CO₂ (kg C/ha) / immobilisation (kg N/ha) | 1040 / 1.9 | 1297 / 10.9 |

(`results/shetran/plant_table_end.csv`, `nitrate_profile.csv`.) More
mineral N also removes the N limitation of decomposition (CO₂ +25 %,
immobilisation ×5.8).

**Consequences.**
* A multi-year run with a one-year table (the example's format) has no
  uptake after year 1. The table holds at most `NVALEE` = 30 points, so a
  table covering a long run with realistic crop cycles is not possible.
* The table is tied to the run start, not to the calendar or a sowing date.
  The same input gives different crop timing for runs starting on different
  dates. A hotstart (issue 8) restarts the table.
* The Slapton paper's runs covered November 1989–March 1991 (16 months), so
  they needed a table of more than one year.

**Severity.** High for any run longer than its table: silent, and nitrate
leaching rises by an order of magnitude in this example.

## Issue 5: uptake demand does not limit uptake

`PLUP` integrates to 27 280 kg N/ha in the base year, against 369 kg N/ha
of actual uptake (`process_totals.csv`, `plpot`/`plupt`). Uptake is
therefore always limited by the kinetic term `θ·KPLNIT·N` (`KPLAMM` for
ammonium). The demand formulation of the NITS paper (p. 10: new plant
material × N fraction, distributed by the root profile) only decides
**whether** the canopy is growing (`chgmas > 0`), not how much N is taken
up. The size of `RHOPL` (500, `plant_cc.f90:81`), `DELONE`, `CLAIMX` and the
N fractions `f_N` hardly matter in this example. The sizes come from CM's
plant-contaminant model, whose units are not those of a crop biomass (CM
uses `GMCPBB` as a "dimensionless compartment-B mass factor",
`plant_cc.f90:77`).

The `f_N` age bands compare `UZNOW − CROPTM` in **hours** with 360, 720 and
1080 (`MNmod.f90:4303-4313`): 15, 30 and 45 days after emergence. The NITS
paper gives no numbers. For cereals N concentration falls over 100 days or
more; days may have been intended (decision DM5).

**Severity.** Medium. The uptake is plausible in total (calibrated), but its
behaviour differs from the documented model: it follows mineral-N
concentration and the kinetic constants, not crop demand.

## Issue 6: plant data not taken from ET or CM

| MN assumption | Where | What SHETRAN has elsewhere |
|:--------------|:------|:---------------------------|
| `CLAIMX` = 2 for every plant type | `MNmod.f90:4207` | CM normalises by `PF2MAX(jplty)` (2, 6, 10 for types 1–3, `FRmod.f90:5753`); the ET `CLAI` table has its own maximum |
| `CLAI` × `CDI` | `:4289` | `CLAI` is ET's current value (`TERPO1`, `rest.f90:995`). With a time-varying CLAI table the seasonal cycle is applied twice |
| `PFONE` = `PLAI` at the start | `:4211` | `PLAI` can vary in time (`FRmod.f90:5118-5131`); ET uses the current `CPLAI = min(CLAI,1)·PLAI` (`ETmod.f90:796`) |
| Second compartment (1 − `PLAI`) is vegetation type 1 | `:4216-4221` | ET treats 1 − `PLAI` as bare soil (no transpiration) |
| Uptake distributed by `RDF` over `NRD`+1 cells | `:4315-4318` | ET's root extraction uses `RDF` over `NRD` cells and gives the actual extraction `ERUZ` per cell |

Further, documented in the code header (`:36-44`): every vegetation type's
table is stored in row `NV` of `CDI`/`CDIT`, so only the last table is used
for all types; `ISCROP` is tested before it is set. The 1-D example has one
vegetation type and is not affected; `Slapton-3D-1year-nitrate` has three.

**Severity.** Medium for multi-vegetation models and models with a
time-varying CLAI; none for the examples.

## Issue 7: timing of additions

**Mechanism.** CMSIM runs after `UZNOW = UZNOW + UZNEXT`
(`run_sim.f90:277`, `:334`), so inside MN `UZNOW` is the end of the step.
`MNRED2` applies an event when `UZNOW + DTUZ/3600 > INTIM` (`:4903`,
`:4928`), i.e. when the event lies before the end of the **next** step. Event
times are `INT(hours − TIH)` (`:4891`, `:4898`, `:4920`, `:4957`), so minutes
are dropped. Each call reads one new event, so two events within one step are
applied in consecutive steps.

**Measured** (`results/shetran/event_timing.csv`; one N event, three C events):

| `TMAX` | Current code: event before step end by (h) | Fix `UZNOW > INTIM`: event in step |
|:--|:--|:--|
| 0.1 h | 0.07 | – |
| 0.25 h | 0.17 | yes |
| 0.5 h | 0.34 | – |
| 1 h | 0.69 | yes |
| 2 h | 0.37–1.37 | yes |

In all 40 current-code event applications (10 runs) the scheduled time is
after the end of the step that receives the addition. The fix puts every event in the step
that contains it. Process totals change by < 0.8 %, nitrate profiles by
< 0.2 %.

**Severity.** Low for annual results; it matters for event studies (rain
directly after application).

## Issue 8: hotstart

The hot file holds the water state only (`docs/Hotstart.md`). On a restart
MN starts again from its input: carbon and nitrogen pools from the initial
profiles, `TEMPR` = 12 °C, the canopy table from day 0 of the restarted run
(issue 4), and `MNRED2` reads the addition files from the first event. Every
event before the restart time then satisfies the test of issue 7 and is
applied, one per step, in the first steps after the restart. CM
concentrations restart from their initial values too. Code reading; not run.

**Severity.** High for hotstarted nitrate runs (silent re-application of a
season's fertiliser); none otherwise.

## Issue 9: other contaminants lose plant uptake

`COLMSM` replaces the plant source terms of **every** contaminant when MN is
on: `EDCAP = SSS1(:,:,NCONT)`, `ESCAP = SSS2(:,:,NCONT)` and the implicit
parts are zeroed (`CMmod.f90:1333-1340`). MN writes only the first slice
(its dummies are `(NEL, NCETOP+1)`; CM allocates `(NEL, NCETOP+1, NCON)`,
`CONT_CC.F90:52`, `:92`). Contaminants 2… therefore get zero plant uptake.
Surface inputs are zeroed for contaminant 1 only (`:1343-1347`). MN also
assumes that nitrate **is** contaminant 1 (`CCCC`, `SSSS` slices); there is
no check in `MNERR0`. Code reading.

**Severity.** Medium (silent), only for `NCON` > 1 with MN.

## Issue 10: wet deposition on `PNETTO`

Wet deposition is `NITWDR·PNETTO·1000` (`MNmod.f90:2858`). `PNETTO` is the
net rain reaching the ground (`ETmod.f90:814`) plus well/irrigation transfers
(`run_sim.f90:289`); with snow it includes melt. Intercepted rain therefore
deposits nothing, and irrigation water is given rain chemistry. Code
reading.

**Severity.** Low.

## Issue 11: coupling to CM and to the step

MN evaluates its rates from the state at the start of the step and hands
them to CM as fixed sources (`SSS1`/`SSS2`, `EDCAPC` = `EDCAPT` = 0). Negative
concentrations are a fatal error (3067 → 3013, `MNmod.f90:2144`, `:2155`,
`:2276`). For the example's rate constants (`KUNIT` 3·10⁻⁶ s⁻¹,
`KPLNIT` 1.8·10⁻⁶ s⁻¹) `k·Δt` is 0.02 at 2 h, far from the positivity limit.
The first `CMSIM` call only initialises MN (`CMmod.f90:688`), one step without
sources. MN gives no limit to the step.

**Measured** (`summary.txt`): `TMAX` 0.1, 0.25, 0.5, 1 and 2 h change every
process total by < 0.1 % except immobilisation (< 0.8 %), and the profile
maxima by < 0.1 %. The mean nitrate at 1 m is +17 % at 2 h, with and without
the event fix; the front arrives earlier with the coarser transport step. No
MN warning (3015–3018) was raised in any run, so the clearing of the OC
step-reduction flags by `RAISE_ERROR` (overview observation 1) did not occur.

**Severity.** Low. MN does not need its own step limit at these rates.

## Issue 12: `ICMREF` dummy arguments

`CMSIM` passes `ICMREF(1:NEL,5)` of `AL_G::ICMREF(NELEE,12)`. The MN dummies
are `ICMREF(NELEE,4,2:2)` (`:621`, `:1455`, `:3357`, `:4374`, `:4846`), which
by sequence association are columns 5–8 (the neighbours). `MNCONT` declares
`ICMREF(NEL,4,2:2)` (`:790`) and only passes it on, so the base address is
unchanged. `CMmod` (`:171`) and `mod_load_filedata` (`:146`, `:373`, `:489`)
use the same pattern. Non-conforming (the actual argument is a one-column
section), but correct with both compilers as long as no copy-in is made.
The in-code warning (`:762-767`) describes it.

**Severity.** Latent; fix together with the other users.

## Issue 13: unset work arrays

`MNALLOCATE` does not initialise the arrays it allocates. The diagnostic sums
over `NCOLMB:NCETOP` showed run-to-run differences of order 10⁻³⁰⁷ in
immobilisation. With every real MN work array set to NaN after allocation
(`base-nan`): HDF5 output and MN totals bit-identical to `base`; NaN only in
the diagnostic sums, i.e. below `NBOTCE` = 20 (the 2.2 m soil base), which MN
neither computes nor reads (`ISBOTC` true). So no unset value is used in this
example. Models with `ISBOTC` false compute all cells from `NCOLMB`.

The `MNINIT` docstring (`:2527-2528`) says `ISBOTC` requires `NBOTCE` "at or
below every land column bottom"; the code (`:2716-2720`) requires
`NBOTCE ≥ NCOLMB`, i.e. at or **above** it (cells count upwards). One
element with a column shorter than `NBOTCE` switches the truncation off
everywhere.

**Severity.** None measured; initialising after `ALLOCATE` is cheap.

## Issue 14: other fixed values

* `NBOTCE` (MN60) is a cell index. With element-dependent cell thicknesses
  it is not a depth.
* `PPHI` = 0.5 (`MNmod.f90:2874`) duplicates CM's mobile fraction
  `PHI(JSOIL,THETA)` = 0.5 (`CMmod.f90:2657`). They agree today; they would
  diverge if `PHI` became soil- or θ-dependent.
* `Q10M`/`Q10N` are unset when `ISQ10` is false but still checked
  (documented in the code header).
* `MNOUT` labels: "total nitrogen" is MN's pools only (organic N and
  ammonium, no nitrate); "lost" is volatilisation + ammonium uptake +
  nitrification; "added" includes nitrate immobilisation; the extraN file
  also receives a CO₂ line (documented in the code).

## Other observations

* **Denitrification is practically zero** in the example (0.005 kg N/ha/a).
  It needs saturation above 0.8 (`mnedth`); the Slapton paper says the
  simulated denitrification is probably too low. A parameter or model
  question, not a defect.
* **Volatilisation is zero** in the example (`KVOL` table).
* **The CO₂ peaks in November–December** come from the litter additions.

## Relation to existing documents

| Document | Statement | Status |
|:---------|:----------|:-------|
| `overview_current.md` obs. 13 | MN overwrites `TA(1:NV)` | Confirmed; effect on MN itself: issue 1 |
| `snow/analysis.md` issue 2, `snow/proposal.md` F2/D2 | Snow melts in full-met mode; D2 keeps 10 °C inside MN for now | Issue 1 quantifies what D2 defers |
| `MNmod.f90` header warning | `CDI(NV,*)`, `ISCROP`, `Q10M`/`Q10N`, `MNOUT` labels | Confirmed by reading; not measured (1-D example) |
| `MNmod.f90:762-767` warning | `ICMREF` section | Confirmed; same pattern elsewhere |
| `MNTEMP` docstring (`:4968`) | "fixed deep boundary temperature" | Wrong: zero flux |
| `MNINIT` docstring (`:2527`) | `ISBOTC` "at or below" | Reversed |
| NITS paper p. 10 | Air temperature drives the soil temperature; zero-flux plane at a specified depth | Not implemented as described (issues 1, 2) |

## Reproducing

```bash
# 1. experimental build (outside the repository; `src/` stays untouched)
mkdir -p /tmp/mnexp && rsync -a --exclude build --exclude examples \
    --exclude docs --exclude .git ./ /tmp/mnexp/src/
patch -d /tmp/mnexp/src -p1 < docs/time_control/mn/scripts/mnexp.patch
(cd /tmp/mnexp/src && ./build.sh -c gfortran -t Release)

# 2. runs (14 variants plus 'base-release', a few seconds each;
#    run directories in /tmp/mnexp/runs, override with MNEXP_RUNROOT)
cd docs/time_control/mn/scripts
python mn_runs.py            # all variants, then 'base-release' with the release build

# 3. tables (numpy, h5py)
python mntemp_port.py --validate /tmp/mnexp/runs/ta-aire/mn_diag.csv
python mntemp_port.py --experiments      # T0-T5, about 1 min
python analyse_runs.py
```

| Result file | Content |
|:------------|:--------|
| `results/port/T1_soil_temperature.csv` | Issues 1 and 2: soil temperature and factors by depth, override against air temperature, `Z2` 50 and 10 |
| `results/port/T2_diffusivity.csv` | Issue 2 |
| `results/port/T3_station_spread.csv` | Issue 3, station rule |
| `results/port/T4_monthly_factors.csv` | Issue 1, monthly factors |
| `results/port/T5_grid_resolution.csv` | Issue 3, grid |
| `results/shetran/process_totals.csv`, `summary.txt` | Issues 1, 4, 7, 11 |
| `results/shetran/monthly_base_vs_ta-aire.csv` | Issue 1 |
| `results/shetran/event_timing.csv` | Issue 7 |
| `results/shetran/nitrate_profile.csv` | Issues 1, 4, 11 |
| `results/shetran/plant_table_end.csv` | Issues 4, 5 |
| `results/shetran/mn_totals.csv` | MN's own totals |
| `results/shetran/nan_check.txt` | Issue 13 |
