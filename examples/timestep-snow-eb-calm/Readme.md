# Snow finding: energy budget with calm hours

Covers F10 (issue 12) in `docs/time_control/snow/proposal.md` and C8 in
`docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

The energy budget divides by `U²`. One hourly record per day has no wind. The
pack becomes NaN in the first of them.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 1 h |
| `input_med.txt` | New: 120 hourly records: diurnal air temperature −1 ± 5 °C, diurnal net radiation −40 to 310 W/m², wind 3 m/s but 0 in the third hour of each day, `VPD` 2 hPa, no rain, no PE |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_smd.txt` | Energy-budget snow model (`MSM` = 2) with density 0.3, SM05 (`ZOS` 0.001, `ZDS` 0, `ZUS` 2 m) and SM06; initial depth 200 → 1000 mm |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-05 (96 h) |

## Expected signature

* The run stops with fatal error 1078 in the first hour without wind.
* Before the check, snow storage in the mass balance was NaN, no melt reached the
  soil, and the run ended with "Normal completion".
* With a wind floor of 0.5 m/s: 222.4 mm at 96 h.

The run stops with an error (exit code 1).
