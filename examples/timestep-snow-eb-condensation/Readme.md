# Snow finding: energy budget, condensation on the pack

Covers C6 in `docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

With saturated air the vapour flux points to the pack. The energy term uses
the computed flux; the mass term is clamped to zero, so condensed water is
lost.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 1 h |
| `input_med.txt` | New: 264 hourly records: diurnal air temperature −1 ± 5 °C, diurnal net radiation −40 to 310 W/m², wind 3 m/s, `VPD` 0, no rain, no PE |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_smd.txt` | Energy-budget snow model (`MSM` = 2) with density 0.3, SM05 (`ZOS` 0.001, `ZDS` 0, `ZUS` 2 m) and SM06; initial depth 200 → 1000 mm |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-11 (240 h) |

## Expected signature

* Current code: the effect is only 0.02 mm of subsurface storage, because the
  hPa/Pa mix makes the flux about 100 times too small.
* Together with the units fix (F12) the clamp removes 2.6 mm of subsurface
  storage in 10 days and 0.8 mm of aquifer flow. Snow storage at 240 h: 95.5
  mm now, 63.5 mm with the units fix.
* This model therefore belongs to F12. Fix both together.

The run finishes normally (exit code 0).
