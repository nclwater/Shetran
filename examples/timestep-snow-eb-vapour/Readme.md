# Snow finding: energy budget, vapour flux in dry air

Covers F12 and F4 (issues 6, 14) in `docs/time_control/snow/proposal.md`, and
C2/C3 in `docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

The humidity formula mixes hPa and Pa, so the vapour flux is about 100 times
too small. `ESAT` is also a fit for warm air and becomes negative below −7 °C.
F4 is fixed: the mass balance contains the evaporation from the snow and the meltwater
in the pack.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 1 h |
| `input_med.txt` | New: 264 hourly records: diurnal air temperature −1 ± 5 °C, diurnal net radiation −40 to 310 W/m², wind 3 m/s, `VPD` 2 hPa, no rain, no PE |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_smd.txt` | Energy-budget snow model (`MSM` = 2) with density 0.3, SM05 (`ZOS` 0.001, `ZDS` 0, `ZUS` 2 m) and SM06; initial depth 200 → 1000 mm |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-11 (240 h) |

## Expected signature

* Snow storage at 240 h: 96.1 mm. With the units fixed 107.7 mm, with a Magnus
  `ESAT` as well 121.8 mm.
* Evaporation from the snow: 0.10 mm (`Cumulative_Soil_Evaporation`). Before F4 it was
  not reported; with the units fixed the residual would then grow to 5.5 or 6.9 mm.

The run finishes normally (exit code 0).
