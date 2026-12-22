# Snow and the timestep

This folder measures the real impact of the snow-related timestep issues in
[`../overview_current.md`](../overview_current.md) (observations 6, 12, 13
and 16) and of further snow/timestep issues found along the way. A logical
review of the whole snow module (`SMmod` and its coupling to ET, the met
input, the step control, the mass balance and the hotstart) added four
defects that are not timestep issues. The folder also proposes how to fix
all of them.

| File | Content |
|:-----|:--------|
| [`analysis.md`](analysis.md) | Method, the fourteen issues with mechanism, measurements and severity, comparison with the code reviews in `docs/code_analysis/`, side observations, how to reproduce |
| [`proposal.md`](proposal.md) | Fixes F1–F13 in four stages, tests, order, decisions needed |
| [`history.md`](history.md) | When each issue entered the code (git history) |
| [`slug_approaches.md`](slug_approaches.md) | Meltwater routing through the pack: field evidence, the approaches of other snow models and of land surface models (Noah-MP, CLM, JULES, ISBA-ES, ECLand, VIC, CLASS, SUMMA), delay line against linear reservoir (D3) |
| `scripts/` | Python port of the snow routine, SHETRAN experiment driver, analysis, and the patch for the experimental build |
| `results/port/` | Tables from the Python port (P1–P10) |
| `results/shetran/` | Tables from 75 SHETRAN runs (Aire and Slapton catchments, 1-D columns) |
| `results/figures/` | Figures used in `analysis.md` |

## Main results

* **The snow cap changes little.** In the only example with snow on real
  data (Aire, 1980), the 0.5 h cap costs 3.8 % more steps (+1.5–3.3 %
  runtime). It leaves discharge practically unchanged (NSE ≥ 0.9995
  between "no cap" and a 0.1 h cap). 40 % of the capped steps have no melt
  and no rain on snow anywhere in the catchment.
* **What the cap protects is the slug routing.** Meltwater is released at
  the first step end after its travel time, so the effective delay is
  `dt·⌈T/dt⌉`. For a 200 mm pack the intended delay is 0.15 h. It is 0.48 h
  with the cap and 1.3–2 h with 2 h steps. A fixed-size delay line
  (prototype in the port) keeps the intended delay for any step.
* **Three defects matter more than the cap:**
  1. **No temperature files in separate-file met mode:** `TA` = 0 °C for the
     whole run. All precipitation stays as snow and ET stops. In the Aire,
     discharge halves (1224 → 582 mm), and there is no warning.
  2. **The nitrate component sets the global `TA` to 10 °C.** In full-met
     mode the snow model then melts a 130 mm SWE pack completely at −7.5 °C.
  3. **Energy-budget thin-pack limiter.** For packs ≤ 100 mm it adds a fixed
     amount of heat per step when the air is warmer than the snow. Melt then
     grows as the step shrinks: +62 % in 24 h at 0.02 h steps against 0.5 h.
* **The 400-slug store** stops the run when steps stay short for longer than
  the travel time. For example, 7.3 mm/h of rain with `PMAX` 0.2 mm on a 3 m
  pack (confirmed in SHETRAN). One example's real step sequence would reach
  392 slugs.
* **Water in transit is not in the mass balance.** That is up to 5 mm in the
  tests, and it reappears as a jump when the pack disappears.
* **Four further defects (logic review, not timestep issues):**
  1. **Stale ET outputs on the snow/frozen path.** When `SMET` skips ET, the
     element keeps its last root extraction (`ERUZ`), which VSS still
     applies, and `PNET`/`DRAIN` keep the value of an earlier element. A
     column with 25 cold, dry days loses 71 mm of unreported soil water; a
     constructed case receives 216 mm of net rain that never fell. In the
     example catchments the effect is smaller: 0.5–0.85 mm a year in the
     Aire, 3.8 mm in 30 days in Slapton at −6 °C (more than the reported
     transpiration); discharge changes by ≤ 1 mm.
  2. **Energy budget at low or zero wind.** One calm record turns the pack
     into NaN for the rest of the run, which still ends normally. In
     separate-file met mode wind, radiation and humidity are never read:
     the Aire with the energy budget has every snow element NaN after one
     day and loses 24 mm of discharge. At 0.25–0.5 m/s, 2 h steps melt
     5–21 % less than 0.01 h steps; at Slapton's measured wind ≤ 1 %.
  3. **Hotstart during melt crashes.** The slug arrays are read before they
     are allocated (segmentation fault). Every earlier record is read too,
     so in the Aire no restart after day 2 works.
  4. **Energy-budget vapour flux 100× too small** (hPa/Pa mix), with an
     `ESAT` fit that is negative below −7 °C and snow evaporation missing
     from the balance. Fixing it changes energy-budget melt by −17 to +8 %
     in the port and by −9 to −34 % on Slapton's measured forcing, where
     19–27 mm sublimate in 30 days without appearing in the balance.
* **Switching the snow component on stops ET at `TA ≤ 0` everywhere**
  (design decision, not a defect): ET −2 % in the Aire, −16 % with 4 °C
  colder temperatures, −29 % in Slapton at −6 °C.
* **The code reviews in `docs/code_analysis/` are mostly confirmed.** Two
  ratings change: the slug-removal-order defect needs more than 700 mm of
  snow melting per hour and never occurred, while the zero-wind defect is
  more severe than rated.

## Tools in short

* `scripts/snowcol.py`: line-by-line Python port of `SM`/`SMIN`/`SMET`. It
  reproduces SHETRAN to within 5·10⁻⁷ mm when driven with SHETRAN's own steps.
* `scripts/snowexp.patch`: experimental build. It adds per-step snow
  diagnostics (including the stale ET outputs, snow evaporation and NaN
  packs), a configurable cap (value and per-element test) and experimental
  versions of the fixes for issues 11–14 (switched by environment
  variables) to measure their impact. With default settings its outputs are
  identical to the release build. The patch is applied only to a copy of the
  source outside the repository.
* `scripts/shetran_runs.py`, `scripts/analyse_runs.py`, `scripts/exp_port.py`:
  build the model variants, run them, and produce every table and figure.
  See "Reproducing" in `analysis.md`.
