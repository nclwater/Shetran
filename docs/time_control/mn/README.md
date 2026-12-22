# Nitrate component (MN): assumptions, limitations and coupling

This folder reviews `src/nitrate/MNmod.f90` and its coupling to the rest of
SHETRAN. It started from observation 13 of
[`../overview_current.md`](../overview_current.md) (MN sets the global air
temperature to 10 °C) and from the question of what `Z2` is in the
soil-temperature routine. The snow-model side of the `TA` overwrite is in
[`../snow/`](../snow/README.md) (issue 2, fix F2). The folder also proposes
fixes, including where each of MN's own assumptions can be taken from
elsewhere in the code.

| File | Content |
|:-----|:--------|
| [`analysis.md`](analysis.md) | Method, what `Z2` is, the fourteen issues with mechanism, measurements and severity, relation to existing documents, how to reproduce |
| [`proposal.md`](proposal.md) | Where MN's assumptions can come from elsewhere in the code; fixes N1–N14 in four stages; tests; order; decisions needed |
| `scripts/` | Python port of `MNTEMP`, SHETRAN run driver, analysis, and the patch for the experimental build |
| `results/port/` | Tables from the port (T1–T5) |
| `results/shetran/` | Tables from 15 SHETRAN runs (Slapton 1-D nitrate column) |

## Main results

* **`Z2` is the contaminant component's scaling length** (50 m, hard-coded
  in `INCM` since at least 2004, not an input). MN uses it correctly to
  scale its nitrate sources for CM. `MNTEMP` also uses it as the length of
  the temperature column: the effective thermal diffusivity is
  `DIFF·(10/Z2)²` = 8·10⁻⁷ m²/s. That is plausible for a moist soil, but
  only for `Z2` = 50 m; CM results do not depend on `Z2`, MN's soil
  temperature does, quadratically.
* **The soil temperature is a constant 12 °C in every model.** MN sets the
  air temperature to 10 °C ("temp code (sb 1/3/01)") and adds 2 °C at the
  surface, which equals the initial profile. The temperature response of
  every nitrogen and carbon rate is switched off, and temperature input has
  no effect on MN (outputs bit-identical). The NITS paper describes the
  soil temperature as driven by air temperature data. With a real
  temperature (Aire 1990 as stand-in) the annual totals change by a few
  percent (mineralisation −2.5 %, CO₂ −16 %), but per month by −40 to −90 %
  in winter and +40 to +75 % in summer; mean nitrate at 0.25–0.5 m rises by
  13–19 %.
* **Plant uptake stops when the canopy table ends.** The table runs on days
  since the run start. After its last point the canopy is held at full
  density, so it no longer grows and uptake demand is zero. Cutting the
  example's table at day 140 gives zero uptake for the rest of the year and
  11× the mean nitrate at 1 m. Any multi-year run with a one-year table has
  no uptake after year 1.
* **Uptake demand never limits uptake.** Potential uptake is 74× the actual
  uptake; uptake is in practice a first-order sink switched on while the
  canopy grows.
* **Further silent errors (code reading):** a hotstart re-applies all past
  fertiliser events; with `NCON` > 1, every other contaminant loses its
  plant uptake; MN ignores ET's time-varying `PLAI` and uses a fixed
  `CLAIMX`.
* **Timestep effects are small.** Additions are applied one step early
  (0.07–1.4 h, all 40 event applications), and `TMAX` 0.1–2 h changes MN's
  process totals by < 0.8 %. MN needs no step limit of its own.
* **The soil-temperature grid (1 m nodes) is adequate for daily forcing**
  (mean factors within 0.5 % of a 0.02 m reference), not for hourly
  forcing.
* **No unset memory is read:** with all MN work arrays set to NaN after
  allocation, outputs are bit-identical.

## Tools in short

* `scripts/mntemp_port.py`: line-by-line port of `MNTEMP` and the
  temperature factors, plus a fine-grid reference solution. It reproduces
  SHETRAN's soil temperature to the output resolution (5·10⁻⁵ °C).
* `scripts/mnexp.patch`: experimental build. Per-step MN diagnostics
  (`mn_diag.csv`) and three switches: the `TA` override off, additions in
  the step containing the event, NaN fill of the work arrays. With no switch
  set its outputs are identical to the release build. Applied only to a
  copy of the source outside the repository.
* `scripts/mn_runs.py`, `scripts/analyse_runs.py`: build the variants of
  `examples/Slapton-1D-1year-nitrate`, run them and produce the tables. See
  "Reproducing" in `analysis.md`.
