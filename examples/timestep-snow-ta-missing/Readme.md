# Timestep finding: snow without temperature files

Covers observation 12 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 12-snow-ta-missing` (this also
uses `timestep-snow-ta-cold` and `timestep-snow-ta-warm` for comparison).

Base model: `Slapton-1D-1year-nitrate` (1 column, 2 mm/day rain, 1 mm/day PE,
met data in `BMETAL` mode, i.e. `ET1` third flag T). All `timestep-snow-*`
examples share the changes below; this one is the variant **without**
temperature files and without the nitrate component.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_frd.txt` FR6 | End time 1991-01-01 → 1990-02-01 (744 h) |
| `input_slap_frd.txt` FR24 | `T F F T`: snowmelt component on (contaminant component stays on) |
| `input_slap_smd.txt` | New: degree-day snow model (DDF 2e-4, density 0.65, TSIN −1 °C), uniform initial snow depth 200 mm (130 mm water equivalent) |
| `rundata_slap.txt` entry 15 | `input_slap_smd.txt` |
| `rundata_slap.txt` entries 45/46 | Labels changed to TAH/TAL; **no file given** |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate (MN) component off; the `input_slap_mn*.txt` files are removed |

## Expected signature

* The run stops at input with fatal error 1077: the snow component needs files for
  maximum and minimum air temperature.
* Before the fix, the run ended normally with `TA` = 0 °C throughout, because the
  arrays for `TAH` and `TAL` were never filled. The snow cap never triggered, no
  snow melted (130.0 → 172.0 mm water equivalent), and the outputs were identical
  to `timestep-snow-ta-cold` (constant −7.5 °C). `timestep-snow-ta-warm` (constant
  +5 °C) shows the expected behaviour.

The run stops with an error (exit code 1).
