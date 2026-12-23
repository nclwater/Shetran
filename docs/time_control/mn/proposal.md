# Proposal: fixing the nitrate component issues

Issue numbers refer to [`analysis.md`](analysis.md). Fixes are numbered N1…
to keep them apart from the snow fixes F1… in
[`../snow/proposal.md`](../snow/proposal.md). Nothing in `src/` had been
changed when this was written.

**Where the fixes are done** (commits of
[`../work_plan01/`](../work_plan01/README.md); table in
[`../work_plan_basis.md`](../work_plan_basis.md), section 4):

| Fix | Commit | Note |
|:----|:-------|:-----|
| N1 | 3.10 | The rule for several additions in one step is in [3.10](../work_plan01/3.10_fertiliser_timing.md); it replaces "adding the amounts" below |
| N2 | 3.13 | Only the warning at the end of the table; the last value holds. The cyclic table comes later |
| N3 | 3.11 | |
| N4 | 3.12 | Clean-up only: it cannot occur today, because `MNERR0` requires `NCON` = 1 (error 3032) |
| N5 | 1.7 | Interim, until 4.7 |
| N6 | 3.1 | Same as snow F2 |
| N13 | 4.7 | |
| N7–N12, N14 | – | Later work package |

## Principles

1. **Separate defect fixes from physics changes.** N1–N7 remove defects and
   leave results of valid models unchanged or change them narrowly. Using the
   real temperature (N8) and ET's canopy state (N11) change calibrated
   results and need decisions, release notes and a recalibration note.
2. **No silent failure.** Issues 4, 8 and 9 change results by large amounts
   without any message. Configurations MN cannot handle (hotstart, a run
   longer than a non-cyclic canopy table, `NCON` > 1, `BMETAL` without
   temperature) must give an input error or a PRI warning.
3. **Use the state SHETRAN already has.** MN carries its own air temperature,
   canopy, mobile fraction, cell depths and plant scaling. Each has a
   counterpart elsewhere in the code (table below). Taking it from there
   removes a whole class of inconsistencies.
4. **Keep CM's scaling out of the physics.** `Z2` and `D0` belong only where
   MN's dimensional rates are converted to CM's non-dimensional terms
   (`MNNIT`).
5. **Every fix gets an example model** with an expected signature, as the
   `timestep-*` examples have.

## Where the assumptions can come from elsewhere in the code

| MN assumption | In MN | Already in SHETRAN | Used by fix |
|:--------------|:------|:-------------------|:------------|
| Air temperature 10 °C, one value for the catchment | `MNmod.f90:663`, `:838-841`, `:5065` | `AL_D::TA(1:NM)` per met station, element → station map `NMC(IEL)` (`FRmod.f90:5634`); the snow model already uses `TA(NMC(IEL))` (`SMmod.f90:323`) | N6, N8 |
| Soil surface = `TA` + 2 °C, also under snow | `:5054`, `:5065` | Snow depth `SD(IEL)` and pack temperature `TS(IEL)` from `SMmod` | N10 |
| Temperature column 10 m with 1 m nodes; cells mapped by accumulated depth | `:5052`, `:5096-5137` | Cell geometry `ZVSNOD`, `DELTAZ`, `NCOLMB:NCETOP` (already passed in); layer boundaries `NLYRBT` | N9 |
| Thermal diffusivity `DIFF·((NUM−1)/Z2)²` | `:5053`, `:5061` | Nothing physical: SHETRAN has no soil thermal properties. `Z2` is CM's scaling length (`FRmod.f90:4391`). Needs an MN input; default 8·10⁻⁷ m²/s keeps today's result | N9 |
| Initial soil temperature 12 °C | `:5057` | Mean of the air-temperature input (`TAH`/`TAL` or MED file) + offset | N9 |
| Saved profile `TEMPR` (local `SAVE`) | `:5057` | MN's module state (`MN_CONFIG`, `MN_PLANT_STATE`) and the hot file | N8, N13 |
| Mobile fraction `PPHI` = 0.5 | `:2874` | CM's `PHI(JSOIL, THETA)` (`CMmod.f90:2657`) | N14 |
| `CLAIMX` = 2 for every plant type | `:4207` | CM's `PF2MAX(jplty)` (`plant_cc.f90:103`, used in `FRmod.f90:5753`); maximum of ET's CLAI table (`RELCLA`/`TIMCLA`) | N11 |
| Canopy growth from `CLAI × CDI(days since start)` | `:4275-4292` | ET's current `CLAI` (`TERPO1`, `rest.f90:995`) and `PLAI` (`FRmod.f90:5118-5131`), as ET uses them in `CPLAI = min(CLAI,1)·PLAI` (`ETmod.f90:796`) | N2, N11 |
| Plant fraction `PFONE` = initial `PLAI`; second compartment = vegetation type 1 | `:4211-4221` | Current `PLAI(NVC(IEL))`; ET treats 1 − `PLAI` as bare soil | N11 |
| Uptake over `NRD`+1 cells, weighted by `RDF` | `:4315-4318` | ET's root zone: `NRD` cells from the top (`ETmod.f90:541`, `:563-565`); actual root extraction per cell `ERUZ(IEL,II)` (`:641`) | N3, N11 |
| Event times `INT(hours − TIH)`, test against the end of the next step | `:4891-4957` | `hour_from_date` returns real hours including minutes (`utilsmod.f90:386`); `UZNOW` is the end of the current step in `CMSIM` (`run_sim.f90:277`, `:334`) | N1 |
| Wet deposition on `PNETTO` (net of interception, plus wells, plus melt) | `:2858` | Gross precipitation `precip_m_per_s(iel)` (`run_sim.f90:284`); well transfers separately (`QVSWEL`, `:289`) | N12 |
| `NBOTCE` as a global cell index | MN60, `:2716-2720` | Depth from `ZVSNOD`/`DELTAZ`, or a soil-layer boundary `NLYRBT` | N14 |
| Nitrate = contaminant 1, MN sources replace every contaminant's plant uptake | `CMmod.f90:1333-1347` | CM's own plant uptake for contaminants 2… (`EDCAP`/`ESCAP` from the plant routine) | N4 |
| `Z2`, `D0` in `MNNIT` | `:3778`, `:3787` | Correct use of CM's scaling; take from `COLM_C1` instead of the argument list | N7 |

## Overview

| Fix | Issues | Change | Results change for | Depends on |
|:----|:-------|:-------|:-------------------|:-----------|
| N1 | 7 | Apply additions in the step that contains the event, with real-valued event times; apply every event due in a step | Models with additions: timing ≤ 1 step earlier/later, totals < 1 % | – |
| **N2** | 4 | Canopy table: no jump to 1 after the last point; annual cycle or hold (DM4); PRI warning when a non-cyclic table ends | Runs longer than the table: large (uptake in every year) | DM4 |
| N3 | 6 | `MNP11` into row `i`; `ISCROP`/`CROPTM` initialised; `NRD` cells as ET; `NVALUE ≤ NVALEE` check | Multi-vegetation models (undefined today); 1-D example slightly (one cell less) | – |
| **N4** | 9 | MN source terms only for contaminant 1; other contaminants keep their plant uptake | Models with `NCON` > 1 and MN | DM8 |
| **N5** | 8 | Interim: fatal input error for hotstart with MN | Hotstarted nitrate runs stop instead of being silently wrong | DM7 |
| N6 | 1 (part) | MN no longer writes the global `TA`; scalar 10 °C inside MN (= snow F2) | None for MN (shown bit-identical) | snow F2 |
| N7 | 12, 13, 14 | Initialise MN arrays after `ALLOCATE`; `ICMREF` as a proper 4-column argument; fix the docstrings (`MNTEMP` base, `ISBOTC`, `Z2` dummy, `NV`/`TA` comments) and the `MNOUT` labels | None | – |
| **N8** | 1, 3 | Real air temperature, one profile per met station, surface from `TA(NMC)`; guard for `BMETAL` without temperature | All MN models: seasonal timing (±40–90 % per month), annual totals a few % | N6, snow F1, DM1 |
| N9 | 2, 3 | Thermal diffusivity, zero-flux depth, offset and initial temperature as MN input (defaults = today's effective values); finer near-surface grid; `Z2` out of `MNTEMP` | None with defaults (grid: `EMT` ≤ 0.5 %) | N8, DM2 |
| N10 | 3 | Optional: soil surface ≤ 0 °C under snow | Snow + MN models | N8, DM3 |
| N11 | 5, 6 | Plant growth from ET's canopy state; `CLAIMX` from CM/ET; bare-soil fraction as ET | Multi-vegetation models, time-varying CLAI | N2, N3, DM5, DM6 |
| N12 | 10 | Wet deposition on gross precipitation, no deposition on well water | Models with interception or irrigation: small | – |
| N13 | 8 | Hotstart of CM and MN state | Hotstarted nitrate runs become equal to continuous runs | N5, snow D6 (hot-file format) |
| N14 | 14 | `NBOTCE` as depth, `PPHI` from CM's `PHI`, defaults for `Q10M`/`Q10N` | Models with element-dependent cell thicknesses | – |

## Stage 1: defects (N1–N7)

### N1: timing of additions (issue 7)

**Change.** In `MNRED2`:

* Event times as `DOUBLE PRECISION`, `hour_from_date(...) − TIH`, without
  `INT`.
* Test `TEVENT ≤ UZNOW` (the step is `(UZNOW − DTUZ/3600, UZNOW]`).
* Loop while the next event is due, adding the amounts, so that several
  events in one step are all applied in that step.

**Results change.** Measured with the experimental switch (`fert-fix-*`):
the event moves into the step that contains it at `TMAX` 0.25, 1 and 2 h;
process totals change by < 0.8 %, nitrate profiles by < 0.2 %.

### N2: canopy table end (issue 4)

**Change.** In `MNPLANT`:

* No jump to `cdfnc = 1` after the last point.
* Option per plant type (DM4): **cyclic** table, evaluated at the day of the
  year (needs the start date, from `TIH`), or **hold** the last value.
* A PRI warning, once per plant type, when a non-cyclic table ends before
  the run.
* Document in the input guide that the table is in days since the run
  start (if not cyclic).

**Results change.** The pulse at the table end disappears (one step of
3 000–12 750 kg N/ha potential uptake, limited by the kinetic term). With
"hold", uptake after the table end stays zero, which is correct for a
harvested crop. With "cyclic", a multi-year run gets uptake every year
instead of only in year 1: nitrate leaching changes by an order of
magnitude (analysis, issue 4: mean nitrate at 1 m ×11 when uptake stops at
day 140).

### N3: plant-table and root-zone defects (issue 6)

**Change.** Read `MNP11` into row `i` of `CDI`/`CDIT`; check
`NVALUE(i) ≤ NVALEE`; initialise `ISCROP = .FALSE.` and `CROPTM = 0`; root
loop over `NCETOP − NRD + 1 … NCETOP` as ET (`ETmod.f90:563-565`).

**Results change.** Multi-vegetation models (today only the last table is
used for all types). The 1-D example changes through the root loop (one cell
less); this needs a new reference.

### N4: other contaminants with MN (issue 9)

**Change.** In `COLMSM`, apply the MN branch (`EDCAP = SSS1`, …) only for
`NCONT == 1`. Contaminants 2… keep their own plant uptake. Document that MN
uses contaminant 1; check `NCON ≥ 1` in `MNERR0`.

**Results change.** Models with `NCON` > 1 and MN: contaminants 2… get plant
uptake again.

### N5: hotstart with MN, interim (issue 8)

**Change.** Fatal input error when a hotstart is read and the nitrate
component is on, until N13 is done (DM7).

### N6: MN must not write the global `TA` (issue 1, part)

Same change as snow F2: `MNTEMP` receives a scalar air temperature, the two
writes go. MN results stay bit-identical (`ta10-file` = `base`). This is
the minimal step; N8 then replaces the scalar.

### N7: housekeeping (issues 12, 13, 14)

* Set every MN work array to zero after `ALLOCATE` (`MNALLOCATE`). The NaN
  test shows no unset value is read today; this keeps it so.
* `ICMREF`: pass `ICMREF(:,5:8)` and declare a `(NEL,4)` dummy (in MN, CM and
  `mod_load_filedata` together).
* Docstrings: `MNTEMP` has a zero-flux base, not a fixed deep temperature
  (`:4968`); `ISBOTC` needs `NBOTCE ≥ NCOLMB`, i.e. at or above the column
  base (`:2527`); `Z2` in `MNTEMP` is CM's scaling length (`:5036`); `NV` is
  the number of vegetation types (`:744`, `:786`, `:3353`, `:3372`, `:5034`).
* `MNOUT` labels: say "MN pools (organic N, ammonium)" and list the terms of
  "added" and "lost"; move the CO₂ line out of the nitrogen file.
* Take `Z2`/`D0` in `MNNIT` from `COLM_C1` instead of the argument list.

## Stage 2: soil temperature (N8–N10)

### N8: real air temperature per met station (issues 1, 3)

**Change.**

* MN gets `NM`, `NMC` and `TA(1:NM)` (module `USE`, not via argument).
* `TEMPR(NUM, NM)` as module state, one profile per station; the surface
  node is `TA(ms) + offset`; the cell loop interpolates column `NMC(IEL)`.
  Cost: `NM` tridiagonal solves with 10 unknowns per step.
* `NM` = 1 reproduces "station 1 for every element".
* Guard: MN with no temperature input in `BMETAL` mode is a fatal input error
  (with snow F1, which needs the same test). Without it MN would run at
  `TA` = 0 °C and a 2 °C soil (snow issue 1).
* Full-met mode uses the `TA` of the record at the step end (snow issue 9);
  no change needed for MN, whose response is slow.

**Results change.** All MN models. Measured with the Aire 1990 temperatures
on the Slapton column: mineralisation −2.5 %, nitrification −2.4 %, CO₂
−16 % over the year; per month −40 to −90 % in winter and +40 to +75 % in
summer; mean nitrate +13 % at 0.25 m, +19 % at 0.5 m (analysis, issue 1).
Calibrated models need recalibration; release notes.

### N9: thermal parameters as input, `Z2` out (issues 2, 3)

**Change.**

* New optional MN record with the thermal diffusivity (default
  8·10⁻⁷ m²/s, today's effective value), the zero-flux depth (default 10 m),
  the surface offset (default 2 °C) and the initial temperature (default:
  mean air temperature of the input plus the offset).
* Remove `Z2` from `MNTEMP`; `k = D/Δz²` on the real node spacing.
* Grid: nodes refined towards the surface (for example 0.05 m first
  spacing, growing geometrically to the zero-flux depth), or the column's own
  cells. The 1 m grid is adequate for daily forcing (analysis T5:
  `EMT` ≤ 0.5 %), not for hourly forcing (diurnal amplitude at 0.1 m about
  90 % instead of about 50 %).

**Results change.** None beyond the grid effect with the defaults.

### N10: snow insulation (issue 3, optional)

**Change.** With the snow component on and `SD(IEL)` above a threshold, the
surface temperature is `min(TA + offset, 0)`. This makes the profile
element-dependent where snow lies (cost `NEL` × small tridiagonal solves).
A physics decision (DM3), best taken with the snow-physics review.

## Stage 3: plant uptake and deposition (N11, N12)

### N11: plant growth from ET's canopy (issues 5, 6)

**Change.**

* Growth from ET's current canopy: `d/dt[min(CLAI,1)·PLAI]` per vegetation
  type. If ET's CLAI is time-varying, the `CDI` table is not applied on top
  (or the combination is an input error).
* `CLAIMX` from `PF2MAX(jplty)` or from the maximum of ET's CLAI table.
* Fraction from the current `PLAI(NVC(IEL))`; 1 − `PLAI` is bare soil without
  uptake, as in ET.
* `f_N` age bands in the unit decided in DM5.
* Optional: distribute uptake by ET's actual root extraction `ERUZ`
  instead of `RDF` (DM6).

**Results change.** Multi-vegetation models and models with a time-varying
CLAI. Uptake is limited by the kinetic term in the examples (issue 5), so
the demand-side changes matter only where demand becomes the limit.

### N12: wet deposition (issue 10)

**Change.** Wet deposition on gross precipitation (`precip_m_per_s`, before
interception), no deposition on well transfers. Snowfall deposits at the
time of the snowfall.

**Results change.** Small: a few kg N/ha/a at most.

## Stage 4: hotstart (N13)

**Change.** Write and read the CM concentrations (`CCCC`, `SSSS`, plant
compartments) and the MN state (all pools, `TEMPR`, plant state `MASSB`,
`ISCROP`, `CROPTM`, the next event times, the `MNOUT` accumulators) in the
hot file, with the version tag of snow D6. On a restart, `MNRED2` skips
events before the restart time.

**Results change.** A restarted nitrate run equals the continuous run.

## Tests and examples

| Example | Today | After the fix |
|:--------|:------|:--------------|
| `mn-temperature-ignored` (as `ta-aire-override`) | Bit-identical to the run without temperature input | Seasonal `EMT`; mineralisation −2.5 %, CO₂ −16 % against the 12 °C run (N8) |
| `mn-event-timing` (as `tmax-2`) | N event applied in the step 2164.6–2166.6 h, scheduled 2168 h | Applied in the step containing 2168 h (N1) |
| `mn-plant-table-short` (as `plant-table-140d`) | Uptake 0 after day 140; 3004 kg N/ha potential in one step | No pulse; with a cyclic table uptake continues (N2) |
| new: two-year run with a one-year canopy table | No uptake in year 2 | Year 2 uptake ≈ year 1 (N2, cyclic) |
| new: Slapton-3D with three tables | All types use the last table | Each type its own table (N3) |
| new: nitrate plus a second contaminant with plant uptake | Second contaminant has no plant uptake | Same uptake as without MN (N4) |
| new: hotstart on 1 June after the 1 April fertiliser | Fertiliser applied again after the restart | Fatal input error (N5); later equal to the continuous run (N13) |
| new: MN, `BMETAL`, no temperature files, override removed | MN at 0 °C (2 °C soil), no message | Fatal input error (N8) |
| `base-nan` (experimental build) | Bit-identical to `base` | Unchanged (N7 regression) |

The variants in `scripts/mn_runs.py` are the starting points. The
experimental switches (`SHETRAN_MN_TA`, `SHETRAN_MN_FERT`) show the expected
signatures of N1 and N8 before the real fixes are written.

## Suggested order

1. N6 (together with snow F2), N1, N3, N4, N5, N7: small changes, the silent
   errors of issues 8 and 9 turned into errors or removed.
2. N2 with DM4: the largest effect on long runs, independent of the rest.
3. N8 and N9 together (DM1, DM2), with snow F1 (`BMETAL` guard), release
   notes and a recalibration note for the Slapton examples.
4. N11, N12 with a review of the MN plant model (DM5, DM6).
5. N13 together with the hot-file change of snow F7 (one format change).
6. N10, N14 as needed.

## Decisions needed

| # | Question | Recommendation |
|:--|:---------|:---------------|
| DM1 | Use the real air temperature in MN (snow D2)? | Yes: it is the documented model (NITS paper). Physics change with release notes; keep a "fixed soil temperature" input option to reproduce calibrated runs |
| DM2 | Thermal parameters as input with defaults equal to today's effective values (8·10⁻⁷ m²/s, 10 m, +2 °C)? | Yes |
| DM3 | Snow insulation of the soil surface? | Later, with the snow-physics review |
| DM4 | Canopy table after its last point: cyclic, hold, or error? | Cyclic when flagged (or when the table spans one year), otherwise hold with a PRI warning |
| DM5 | `f_N` age bands: hours (as coded: 15/30/45 days) or days (360/720/1080 days)? | Ask SB; the paper gives no numbers |
| DM6 | Plant uptake: keep it limited by the kinetic term (document it), or make the demand bind / distribute by `ERUZ`? | Document now; review with the MN plant model |
| DM7 | Hotstart with MN before N13: fatal error or warning? | Fatal error |
| DM8 | `NCON` > 1 with MN: support (N4) or forbid? | Support (one condition) |
| DM9 | Was `DIFF` = 2·10⁻⁵ chosen for `Z2` = 50 m? | Ask SB; N9 keeps the effective value either way |

Questions for SB (author of MN, of the 2001 temporary code and of the
coupling in v4.5.3): DM5, DM9, the intent of the 10 °C override
(`overview_current.md`, open question 5), and whether the runs of the Slapton
paper used a canopy table longer than one year.
