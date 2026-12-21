# Snow finding: energy budget without full meteorological data

Covers F10 (issue 12) in `docs/time_control/snow/proposal.md`. Check it with
`check_changes_findings.py`.

In `BMETAL` mode (rain, PE and temperature files only) wind, net radiation and
vapour pressure deficit are never read, so the energy budget divides by zero
in the first step.

Base model: `timestep-snow-ta-cold`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Energy-budget snow model (`MSM` = 2) with density 0.3, SM05 (`ZOS` 0.001, `ZDS` 0, `ZUS` 2 m) and SM06; initial depth 200 → 200 mm |
| `input_rain.txt`, `input_PE.txt`, `input_slap_tmax.txt`, `input_slap_tmin.txt` | Cut to 40 daily values |

## Expected signature

* Snow storage is NaN from the first mass-balance row with snow on, exit code
  0.
* The proposed fix is a fatal input error. When it is in place, the expected
  exit code in `_methods/settings.py` must change to 1. A wind floor alone
  gives 102.0 mm.

The run finishes normally (exit code 0).
