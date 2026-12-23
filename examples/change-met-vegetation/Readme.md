# Code review finding: time-varying vegetation in full-met mode

Covers 1.7 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

The time-varying `PLAI`/`CLAI` tables are updated in every time step only in
`BMETAL` mode. In full-met mode they are updated only when a new `MED` record is
read, here once per day, and stay constant in between.

Base model: `Slapton-1D-1year-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET9–ET13 | `PLAI` from 0.1 to 1.0 and `CLAI` from 0.1 to 6.0 in 30 days |
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 24 h |
| `input_med.txt` | New: 40 daily records: 6 mm/day rain, 10 °C, 4 mm/day PE, wind 2 m/s, `VPD` 3 hPa |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_frd.txt` FR6 | End time → 1990-02-01 (744 h) |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate component off; its files are removed |

## Expected signature

* Cumulative canopy evaporation 66.520 mm; with the fix 68.423 mm. Soil
  evaporation 27.002 mm; with the fix 26.101 mm.

The run finishes normally (exit code 0).
