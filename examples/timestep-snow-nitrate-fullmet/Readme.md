# Snow finding: nitrate must not change the air temperature in full-met mode

Covers F2 (issue 2) in `docs/time_control/snow/proposal.md` and observation 13
in `docs/time_control/overview_current.md`. Check it with
`check_changes_findings.py`.

Fixed: the nitrate component uses a constant temperature of its own. Before,
`MNCONT` set the global `TA` to 10 °C. With daily MED records this value stayed in
place for the rest of the record, so the pack melted at −7.5 °C.
`timestep-snow-ta-cold-nitrate` covers the same defect in `BMETAL` mode, where only
the step length changed.

Base model: `timestep-snow-ta-cold-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 24 h |
| `input_med.txt` | New: 40 daily records: 2 mm/day rain, −7.5 °C, 1 mm/day PE, wind 2 m/s, `VPD` 3 hPa |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |

## Expected signature

* Initial snow 130 mm water equivalent, 62 mm of precipitation at −7.5 °C.
  Snow storage at the end: 192.0 mm. Before the fix: 0.08 mm.

The run finishes normally (exit code 0).
