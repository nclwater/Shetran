# Which findings change model results

## Status and method

This document goes through every finding in the code reviews in
`docs/code_analysis/`, the snow analysis in `docs/time_control/snow/`
(`analysis.md`, `proposal.md`) and `docs/time_control/overview_current.md`,
section 9. For each one it answers: does fixing it change model results, and
by how much? Where it does, there is an example model in `examples/` that
shows the effect. `examples/check_changes_findings.py` checks that the effect
is still there.

The answers were checked in two independent ways:

1. **Source.** Each finding was traced in the current source (`dev_snow`,
   `3c5a5b7`), and where relevant in the original v4 source (`3f71f57`,
   `sv4/code/`), to see whether the code path is reachable and with which
   input.
2. **Measurement.** An instrumented copy of the source, built outside the
   repository, has a switch for each proposed fix (environment variable
   `SHETRAN_FIX`, and `SHETRAN_SNOWFIX_*` for the snow fixes) and counters for
   the conditions the findings describe (for example "the ZQ table is read
   above its last row", "error 1060 cut the step"). Each fix was run on the
   standard example models and on purpose-built models. With no fix switched
   on, the build gives results identical to the release build
   (`build/release/bin/shetran`) for every model used here.

`src/` is unchanged. The fixed values quoted below come from the
instrumented build. They show what a fix written as proposed would give, not
the final implementation.

### Classes

| Class | Meaning |
|:------|:--------|
| **A** | Changes results for valid input. Has an example model |
| **B** | Changes results only at rounding level (last digits; comparable to a `-march=native` build) |
| **C** | Output or diagnostics only; the simulation is unchanged |
| **D** | Crash, stop or silent acceptance of invalid input; the fix changes whether, or how, the run ends |
| **E** | Latent: the code path is not reached with any example or constructed input, or is unreachable |
| **F** | Already fixed in the current source |
| **G** | Design or model decision; the "fix" is a choice, not a correction |
| P | Performance, memory or clean-up only (no result change by construction; not listed one by one) |

Rounding floor for comparison: building with `-march=native` changes Aire
(all options) discharge by up to 3.4·10⁻⁴ m³/s and the contaminant output by
up to 0.012. Other models change only in the last digits of the HDF5 output.

## Conclusion up front

**Large effects on valid input (class A or D, with an example):**

| Finding | Effect | Example |
|:--------|:-------|:--------|
| Snow F9 / ETmod C1: stale `ERUZ`, `PNET` on cold steps | Residual 71.6 mm and −193.5 mm in 30 / 10 days | `timestep-snow-stale-eruz`, `-stale-pnet` |
| Snow F2 / obs. 13: nitrate sets `TA` = 10 °C | Whole 130 mm pack melts at −7.5 °C (full-met) | `timestep-snow-nitrate-fullmet` |
| Snow F10: energy budget with `U` = 0, or in `BMETAL` mode | NaN pack, exit code 0 | `timestep-snow-eb-calm`, `-eb-bmetal` |
| Snow F3: thin-pack limiter per step | Snow at 24 h 20.5 vs 5.4 mm, depending only on `TMAX` | `timestep-snow-eb-thin-1h`, `-002h` |
| Snow F11: hotstart with water in transit | Segmentation fault | `timestep-snow-hotstart-transit` |
| Snow F7: slug store | Exit code 255 also through rainfall | `timestep-snow-rain-slugs` |
| Snow F12 (smmod C2, C3, C6) | Melt +12 to +27 % in dry air; condensed water dropped | `timestep-snow-eb-vapour`, `-eb-condensation` |
| CMmod 1.3: history aged in the contaminant loop | Second of two identical contaminants: 37.65 instead of 18.21 | `change-cm-history` |
| ocmod2 A6: constant ZQ derivative | Reservoir outflow +42 % (0.605 vs 0.427 mm), step-dependent | `change-zq-derivative` |
| ZQ table without interpolation (new, see N2) | Outflow +13 % with coarse rows | `change-zq-interpolation` |
| ZQ level above the table (new, N2) | −999 m³/s, outflow ×9, > 10000 steps | `change-zq-above-table` |
| ETmod C2: `NRD` = 0 | Soil evaporation 15.8 vs 18.4 mm | `change-et-no-roots` |
| rest 1.7: vegetation tables updated only at each new `MED` record in full-met mode | Canopy evaporation 66.5 vs 68.4 mm | `change-met-vegetation` |
| rest 1.4: bad MED record accepted | Transpiration 44.8 → 762.9 mm, no message | `change-met-bad-record` |
| rest 1.5: dates of dated files ignored | A 2-day gap shifts the rest of the series, no message | `change-met-date-gap` |
| rest 1.6: blank last line | Fatal error 4820 instead of the end of the data | `change-met-blank-line` |
| Non-linear adsorption with exponent < 1 (new, N1) | NaN concentrations, exit code 0 | `change-cm-freundlich-nan` |
| SYmod 1.1: `QSEDB` never set | Specified sediment inflow ignored | `change-sy-boundary` (+ `-zero`) |

**Small but real (class A, small):** CMmod 1.14 (`FCPSW1`, 5·10⁻⁵
relative, example `change-cm-freundlich`), FRmod 1.10 (`FRSORT` key; Aire up
to 0.09 in the contaminant output, 1·10⁻³ m³/s in discharge), `NXSCEE`
(ocmod2 M1; up to 0.055 m³/s in Cobres) and observation 2 (÷10/÷100; 0.1 %
of discharge in the above-table model, 0.017 m³/s in a 38014 storm).

**One proposal should not be made as written:** VSmod C6 (`CETA`). It
changes results a lot, but the mass-balance residual gets worse in 5 of 6
models (section "VSmod"). This is a decision, not a fix.

**Everything else** is rounding (B), output only (C), unreachable or not
reached (E), already fixed (F), or performance (P). The tables below list
each item.

## New findings from this check

| # | Finding | Class | Evidence |
|:--|:--------|:------|:---------|
| N1 | With non-linear adsorption and a Freundlich exponent below 1, `FRET` computes `C**(GN-2)` with a slightly negative link concentration, giving NaN. Link concentrations have no floor (cells do: `MAX(1D-16, …)`) | D | `change-cm-freundlich-nan`: NaN at the outlet from the first hour, 2927 `SNL3` messages, "Normal completion" |
| N2 | The ZQ table is used as a step function (no interpolation), and above its last row the flow is −999 m³/s | A | `change-zq-interpolation`, `change-zq-above-table` |
| N3 | In the non-linear branch of the retardation, `F = TH + DUMKO*C` uses `TH`, the linear branch `THO` (also in the v4 source, line 3015) | E/G | Not separable from 1.14 in the measurements; noted for the review |
| N4 | CM57 mobile-water fractions are read and ignored; `PHI` is always 0.5 | G | Already stated in the `CMmod` header; no result change possible without implementing it |
| N5 | `SUMD`/`SUMS` in `LINKSM` (bed vs surface): `GINFD = GINFS` always, so the swap suspected in the review has no effect | E | `cm_sumd` switch: 0 differences in Aire and Slapton |
| N6 | Link evaporation can be 0 when `MEASPE` = 0 (`run_sim.f90`) | G | Code reading only |

## Snow (`docs/time_control/snow/proposal.md`, `analysis.md`)

| Fix / issue | Class | Effect | Example |
|:------------|:------|:-------|:--------|
| F1 / issue 1, obs. 12 | D | Misconfigured models stop at input | existing `timestep-snow-ta-missing` |
| F2 / issue 2, obs. 13 | A | `BMETAL`: steps only; full-met: pack 0.08 → 192.0 mm | existing `timestep-snow-ta-cold-nitrate`; new `timestep-snow-nitrate-fullmet` |
| F3 / issue 3 | A | Snow at 24 h 20.5 / 5.4 mm (1 h / 0.02 h); fixed 21.7 / 21.0 mm | `timestep-snow-eb-thin-1h`, `-002h` |
| F4 / issues 6, 14 | C | Balance only (water in transit, snow evaporation) | existing `timestep-snow-ta-warm`; `timestep-snow-eb-vapour` |
| F5 / issue 10, smmod C1 | E | Not reached in any run | – |
| F6 / issue 4 | C | Message only | existing `timestep-snow-slug-limit` |
| F7 / issues 4, 5, 6, 10, smmod C5 | A/D | Release timing; runs that stop today continue | existing `timestep-snow-slug-limit`; new `timestep-snow-rain-slugs` |
| F8, F8′ / issues 7–9 | A (small) | Step counts; discharge NSE ≥ 0.9995 in the Aire | existing `timestep-snow-ta-warm`, `-ta-cold-nitrate` |
| F9 / issue 11, ETmod C1 | A | Residual 71.55 → 0.04 mm and −193.51 → −0.07 mm | `timestep-snow-stale-eruz`, `-stale-pnet` |
| D7 (ET at `TA` ≤ 0 on snow-free ground) | G | Transpiration 0 → 85.2 mm in 30 days at −2 °C | `timestep-snow-et-snowfree` |
| F10 / issue 12, smmod C8 | D | NaN pack → 222.4 mm with a wind floor; `BMETAL`: NaN → fatal error (or 102.0 mm with a floor) | `timestep-snow-eb-calm`, `-eb-bmetal` |
| F11 / issue 13, smmod C4 | D | Segfault → restart runs (514.97 vs 515.15 mm continuous) | `timestep-snow-hotstart-write`, `-hotstart-transit` |
| F12 / issue 14, smmod C2, C3 | A | Snow at 240 h 96.1 → 107.7 (units) / 121.8 mm (Magnus); residual +5.5 / +6.9 mm until F4 | `timestep-snow-eb-vapour` |
| smmod C6 (condensation) | A (with F12) | Alone +0.02 mm; with the units fix −2.6 mm subsurface storage in 10 days | `timestep-snow-eb-condensation` |
| F13 | D | Misconfigured models only | – (not built) |
| smmod C7 | E | Unreachable today | – |
| smmod C9 (`TSIN` > 0) | D | First step only, invalid input | – |
| smmod C10 (−50 °C floor) | G | Energy discarded; physics review | – |

Not built as separate examples (the cases are in
`docs/time_control/snow/scripts/shetran_runs.py`): the Aire hotstart restart
(`aire-hot-read288`, crashes like `timestep-snow-hotstart-transit` but needs
the 1-year Aire run), Slapton with calm records (`slap-eb-calm`, same
signature as `timestep-snow-eb-calm`), Slapton degree-day at −6 °C
(`slap-dd`, same mechanism as `timestep-snow-stale-eruz`), and the routing
delay at `TMAX` 0.1 vs 2 h (F7; release timing only).

## `analysis_cmmod.md`

| # | Class | Result |
|:--|:------|:-------|
| 1.1 `XXI` never assigned | G | Always 0 (as in v4). The term it scales is switched off; what value was meant is a model decision |
| 1.2 `ESSCAP…` never assigned | G | Always 0 (as in v4); same as 1.1 |
| **1.3** history aged inside the contaminant loop | **A** | Only with ≥ 2 contaminants. Two identical contaminants (Kd 10): highest river concentration 18.21 and 37.65 in 12 days (57.9 vs 28.8 in 20 days). Contaminant 1 is not affected. `change-cm-history` |
| 1.4 rain/dry deposition history aged in the sweep | E | Affects the first step only (code reading; not measured separately) |
| 1.5, 1.8, 4.3 plant path | E | Unreachable: `ISPLT` is never set |
| 1.6 `CDUM` implicit `SAVE` | E | No effect |
| 1.7 `ISFLXB`/`ISADNL` | F | Fixed in `3ff5140` |
| 1.9 stale halo, 0/0 in `COLM` | E | Switch `cm_lat0`: 0 differences in Aire and Slapton |
| 1.10–1.12 | E | Latent (index bounds; not reached) |
| 1.13 `LINKW` uses bank 2's base cell | E | Not reachable: both banks always get the same layers and the same cell (tried with 0.45 m different bank levels) |
| **1.14** `FCPSW1` indexed with the contaminant number | **A (small)** | Only with non-linear adsorption: last outlet value 17.34339 → 17.34244 (exponent 1.8, Kd 10); 10⁻⁵ with exponent 1.2. `change-cm-freundlich` |
| 1.15 `NWELL`/`QQQDUM` | F | Fixed in `3ff5140` |
| 1.16 `NCOLMB` not validated | D | Invalid input only |
| 1.17 order-dependent sweep | G | Design |
| 4.2 `SNL3` fixed 103 iterations | B | Switch `cm_snl3` (stop at convergence): 0 differences |
| 5.4 lateral weighting is a mean | E | No effect (sign mismatch cancels) |
| 1·10⁻¹⁶ floor on cell concentrations | G | Clips up to −6.4 relative concentration in isolated cells (2 cells below −10⁻³ in 20 days); no visible output change (switch `cm_nofloor`) |
| Parts 2–5 otherwise | P | – |

## `analysis_etmod.md`

| # | Class | Result |
|:--|:------|:-------|
| C1 | A | = snow F9 (above) |
| **C2** `NRD` = 0 | **A** | Soil evaporation 15.771 → 18.383 mm in Cobres1D with `NRD` = 0. `change-et-no-roots` |
| C3 mode 3 `<` vs `<=` | E | Needs an `FE` table value exactly at a boundary; not reached |
| C4 `PSI4` below `NLYRBT` | E | Not reached in the examples (not measured separately) |
| C5 division before the repair | E | Benign |
| C6 `EXP` overflow in the canopy branch | B | Rounding level in all models. Overflow needs `CB`·excess > 709, i.e. `CB` ≥ 36/mm; `CB` = 200 still gave no difference |
| C7 `PNET` after `PNETTO` | E | Benign |
| C8, M, P | P | – |

## `analysis_frmod.md`

| # | Class | Result |
|:--|:------|:-------|
| 1.1 stale `ITYPE` in `NBFACE` | E | Only consumer is the SY boundary (see SYmod 1.1); no effect |
| 1.2 `found_adjacent` | E | Isolated bank element; not tested (no example builds one) |
| 1.3 code grids probed outside | E | Active cell moved to every corner and edge of a 3×3 grid: results identical apart from coordinates |
| 1.4 `FRRESP` reset | C | Output type 44 only |
| 1.5 `PREVTM`/`GNUCUM` | E | Zero-filled in practice |
| 1.6–1.8 | C | Output, dead code |
| 1.9 two outlet guards | E | Latent |
| **1.10** `FRSORT` keys | **A (small)** | Aire (all options): contaminant ≤ 0.09 (rounding floor 0.012), discharge ≤ 9.5·10⁻⁴ m³/s, balance 0.001 mm; Aire simple: discharge ≤ 9·10⁻⁵ m³/s, phreatic depth 0.050 → 0.046 m in one cell; Slapton 10⁻⁵; Cobres rounding; 1-D models none. Order of the sort, so the right key is a decision. Shown by the regular comparison of the Aire models; no extra example |
| 1.11 `DXIN(0)` | E | Only with `NX` or `NY` = 1 |

## `analysis_mnmod.md`

| # | Class | Result |
|:--|:------|:-------|
| 1.1–1.3 | E/D | Latent, or invalid input |
| 1.4 `mnemph`/`mnenph` identical | B | 1.2·10⁻⁷ |
| 3.2 write-only accumulators | C | Totals output only |
| Others | P | – |

## `analysis_ocmod.md`, `analysis_ocmod2.md`, `analysis_ocqdqmod.md`

The OC fixes were also run on a storm version of 38014 (7 days, rain ×10 and
×40, `TMAX` 2 h). There, the table index went below 1 (ocmod2 C1) 6 times,
and the capped `OCNODE` path (C3/C4) was reached 4 times.

| # | Class | Result |
|:--|:------|:-------|
| OCmod S2, S3 | B | Rounding |
| OCmod A2, C2, C3 | E | Latent |
| OCmod I3 | C | Output only |
| ocmod2 C1 table index below 1 | B | Reached in the storm; fix changes discharge by ≤ 3.5·10⁻³ in 2.0 m³/s (rounding level, `-march=native` gives 3.2·10⁻³) |
| ocmod2 C2, C5–C7 | E | Latent |
| ocmod2 C3, C4 capped path, `FN` = 0 | E/B | Capped path reached in the ×40 storm; switches `oc_corr` and `oc_zero` gave 0 differences |
| ocmod2 A1 | C | Documentation |
| ocmod2 A2 | E | No consumer |
| ocmod2 A3 | – | Confirmed sound |
| ocmod2 A4 | B | Finite-difference accuracy limited by the `OCNODE` tolerance; not measured separately, expected at rounding level |
| ocmod2 A5 `DQ(LO,LO)` cut-off | B | Cobres ≤ 5.8·10⁻⁴ in 684 m³/s; 0 in the storm |
| **ocmod2 A6** constant ZQ derivative | **A** | 100 mm table, 20 days: outflow 0.605 → 0.427 mm (−29 %). Step-dependent today (1 mm table: 0.605 / 0.518 / 0.415 mm at 1 / 0.2 / 0.05 h); with the table slope 0.41 mm at every step, so the fix is right. `change-zq-derivative` |
| ocmod2 A7 | E | Latent |
| ocmod2 M1 `NXSCEE` 100000 → 1000 | B/G | Not rounding: Cobres 0.055 m³/s, Aire (all) 0.003 m³/s and contaminant 0.3, Aire simple 0.0023, Slapton 4·10⁻⁵. Table resolution; decide with the reduction |
| OCQDQMOD C1 | E | Not reachable |
| OCQDQMOD C6 | G | The ZQ table overrides an internal weir; by design |
| OCQDQMOD others | E | Latent |
| **N2** ZQ interpolation and above-table value | **A** | See "New findings" |

## `analysis_rest.md`

| # | Class | Result |
|:--|:------|:-------|
| 1.1 implicit `SAVE` | E | Works with both compilers today; = snow F1 for the effect |
| 1.2 `TA` without `ISTA` | D | = observation 12 (`timestep-snow-ta-missing`) |
| 1.3 fatal errors exit with 0 | F | Fixed in `3ff5140` |
| **1.4** non-dated MED ignores `IOSTAT` > 0 | **D** | One bad value: precipitation 96 → 118 mm, transpiration 44.8 → 762.9 mm, no message. `change-met-bad-record` (+ `-ref`) |
| **1.5** dates read and discarded | **D** | A 2-day gap: transpiration 42.878 → 41.568 mm, aquifer flow −112.757 → −119.542 mm. Without a gap a dated file gives the same result as the undated one. `change-met-date-gap` |
| **1.6** blank last line | **D** | Fatal error 4820 at 479 h, exit code 1. `change-met-blank-line` |
| **1.7** vegetation update in every step only in `BMETAL` mode; in full-met mode only at each new `MED` record | **A** | Canopy evaporation 66.520 → 68.423 mm, soil evaporation 27.002 → 26.101 mm. `change-met-vegetation` |
| 1.8 `BMETP` diagnostic | C | Diagnostic only |
| 1.9–1.11 | E | Latent |
| 3.4 `precip_m_per_s` | B | Last bit |
| Others | P | – |

## `analysis_smmod.md`

See "Snow" above: C1 = F5 (E), C2/C3 = F12 (A), C4 = F11 (D), C5 = F7 (D),
C6 (A with F12), C7 (E), C8 = F10 (D), C9 (D), C10 (G).

## `analysis_symod.md`

| # | Class | Result |
|:--|:------|:-------|
| **1.1** `QSEDB` never written | **D** | A specified steady boundary inflow (type 1, 10⁻² for all size classes) gives output identical to a zero inflow. The input is ignored, not misused. The fix is to implement the boundary or to reject the input. `change-sy-boundary` (+ `-zero`) |
| 1.2, 1.4, 1.5 | – | No effect |
| 1.3 `FPCLAY` etc. not validated | D | Invalid input only |
| 1.6 `DTUZ` = 0 | E | Latent |
| 1.7 | C | Documentation |

## `analysis_vsmod.md`

| # | Class | Result |
|:--|:------|:-------|
| C3 partly assigned `INTENT(OUT)` | E | Latent |
| C4 build flags | P | – |
| C5 iteration counts (`NITMAX` reached) | B | Fix: Aire (all) 3.4·10⁻⁴ (rounding level), 0 elsewhere. Capped steps: Aire (all) 7, dunsop 1, foston 20, reservoir 1795 |
| **C6** `CETA` (storage derivative) | **G** | Large and step-independent: Cobres peak 493 → 478 m³/s, Aire (all) contaminant 395 → 265, phreatic depth up to 3 m, balance 5.7 mm. **The residual gets worse** in Cobres1D (1.59 → 2.30 mm), Slapton 1-D, Cobres, Aire simple and Aire (all); it is better only at the end of Slapton. For van Genuchten soils `VSPDET` = 0, so `CDETA` = 0 and there is no Jacobian inconsistency. The residual comes from the ψ-form storage term, which is not conservative. Recommendation: do not change it as proposed. Tracked on `Cobres1D` (soil evaporation 17.872 vs 17.717 mm), check `vs-ceta` |
| V, I | P | – |

## `overview_current.md`, section 9

| Obs. | Class | Result |
|:-----|:------|:-------|
| 1 flags lost by a later error | E | Counter `flag_lost` = 0 in every model, including the storms |
| 2 ÷10 after 1060, ÷100 after 1024/1030 | G | `change-zq-above-table`: discharge 5.571 → 5.578 mm, 1060 count 6 → 2; 38014 storm (rain ×10): daily discharge up to 0.017 m³/s (0.731 → 0.748). Intent unknown (open question 2) |
| 3 no rollback | G | Design |
| 4 floor lengthens the step | E | Counter `cut_floor_longer` = 0 everywhere |
| 5 flags not initialised | E | Zero-filled in practice |
| 6 snow cap coarse | A (small) | = F8 |
| 7, 14 `TMAX` > 2 h, FR20 not checked | D | Invalid input |
| 8, 17 | G | Design |
| 9, 15 | C | Dead state, header text |
| 10, 11, 12, 13, 16 | A/D | Existing `timestep-*` examples (`check_timestep_findings.py`) |

## Example models and checks

All 27 new models are in the `short` list of `examples/_methods/settings.py`
and in the table in `examples/README.md`. Three have an expected non-zero
exit code: `timestep-snow-rain-slugs` (255), `timestep-snow-hotstart-transit`
(−11, segmentation fault) and `change-met-blank-line` (1).

```bash
cd examples
python check_changes_findings.py --run   # about 3 minutes, one model at a time
```

With the release build (`3c5a5b7`) all 24 checks report `REPRODUCED`. Each
fix must change its check to `NOT REPRODUCED`. Where there is no invariant,
the check compares with the current value; its threshold is a quarter of the
difference to the fixed value. When a fix changes an exit code (F10 in
`BMETAL` mode, F11, F7, rest 1.4–1.6), `expected_exit_codes` must change too.

## Decisions needed

| # | Question | Recommendation |
|:--|:---------|:---------------|
| 1 | VSmod C6 (`CETA`): change it? | No, not as proposed. A conservative storage form would be a separate piece of work |
| 2 | CMmod 1.1/1.2: what are `XXI` and `ESSCAP…` meant to be? | Keep 0 (v4 behaviour) and document it, unless the original intent can be found |
| 3 | Obs. 2: ÷10 or ÷100 after error 1060 | Use ÷100 for both (the effect is small); decide with the time-control rework |
| 4 | Snow D1–D11 (`proposal.md`), especially D7 (ET on snow-free ground) and D10 (accept F12 as a units correction) | As in `proposal.md` |
| 5 | FRmod 1.10: which sort key is right? | Use one key for both lists; which one is intended needs the original design. The changes are small |
| 6 | 1·10⁻¹⁶ concentration floor: keep, or replace by a mass-conserving limiter | Keep; no visible effect |
| 7 | ZQ above the table: last row, extrapolation, or fatal error? Interpolate between rows? | Interpolate; above the table: fatal input error or extrapolation |
| 8 | SYmod 1.1: implement the sediment boundary or reject the input | Reject with a message until it is implemented |
| 9 | N1: link concentration floor, or guard `FRET` for exponents < 1 | Guard in `FRET`, and a floor as for cells |
| 10 | `NXSCEE` reduction (ocmod2 M1) changes results beyond rounding | Accept with the performance work, with new baselines |
| 11 | Should the latent (E) and rounding (B) items get example models too? | No; they are listed here, and the counters in the instrumented build found none of them reached |

## Reproducing

The instrumented build and the run scripts are outside the repository (in a
local cache directory). The model edits are reproduced exactly by the
committed example models. The fixed values in the Readmes come from the
switches listed above.
