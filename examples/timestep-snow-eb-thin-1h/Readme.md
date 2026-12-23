# Snow finding: energy budget, thin-pack limiter per step (TMAX 1 h)

Covers F3 (issue 3) in `docs/time_control/snow/proposal.md`. Check it with
`check_changes_findings.py`.

Fixed: for packs up to 100 mm, a limiter reduces the heat loss of a step, but never
turns it into a gain. Before, it could add a fixed amount of heat **per step**, so melt
depended on the step length. This model and `timestep-snow-eb-thin-002h` differ only in
`TMAX`.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 1 h |
| `input_med.txt` | New: 120 hourly records: diurnal air temperature −1 ± 5 °C, diurnal net radiation −40 to 310 W/m², wind 3 m/s, `VPD` 2 hPa, no rain, no PE |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_smd.txt` | Energy-budget snow model (`MSM` = 2) with density 0.3, SM05 (`ZOS` 0.001, `ZDS` 0, `ZUS` 2 m) and SM06; initial depth 200 → 150 mm |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-05 (96 h) |

## Expected signature

* Snow storage at 24 h: 21.7 mm with `TMAX` = 1 h (0.5 h during melt because
  of the snow cap) and 21.0 mm with `TMAX` = 0.02 h.
* Before the fix: 20.5 and 5.4 mm.

The run finishes normally (exit code 0).
