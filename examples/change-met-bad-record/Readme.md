# Code review finding: unreadable meteorological record is accepted

Covers 1.4 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

Fixed: an unreadable record is a fatal error. Before, the undated MED reader
only tested for the end of the file. A record with a read error was accepted, and
the following records were read out of step.

Base model: `Slapton-1D-1year-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 24 h |
| `input_med.txt` | New: 40 daily records: 6 mm rain every second day, 10 °C, 4 mm/day PE, wind 2 m/s, `VPD` 3 hPa. Record 12 has the rain value `0.O` (letter O) instead of `0.000000` |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_frd.txt` FR6 | End time → 1990-02-01 (744 h) |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate component off; its files are removed |

## Expected signature

* The run stops with fatal error 0024 when it reads record 12, at 264 h.
* Before the fix, the run ended normally. Precipitation was 118.1 mm (96.0 mm in
  `change-met-bad-record-ref`) and transpiration 762.9 mm (44.8 mm).

The run stops with an error (exit code 1).
