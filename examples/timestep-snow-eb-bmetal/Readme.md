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

* The run stops at input with fatal error 1077: the energy budget needs wind,
  radiation and vapour pressure from the MED file.
* Before the fix, snow storage was NaN from the first mass-balance row with snow
  on, and the run ended normally.

The run stops with an error (exit code 1).
