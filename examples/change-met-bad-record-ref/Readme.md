# Code review finding: unreadable meteorological record (reference)

Covers 1.4 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

Reference run for `change-met-bad-record`, with a correct file.

Base model: `Slapton-1D-1year-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 24 h |
| `input_med.txt` | New: 40 daily records: 6 mm rain every second day, 10 °C, 4 mm/day PE, wind 2 m/s, `VPD` 3 hPa |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_frd.txt` FR6 | End time → 1990-02-01 (744 h) |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate component off; its files are removed |

## Expected signature

* Precipitation 96.0 mm, transpiration 44.8 mm.

The run finishes normally (exit code 0).
