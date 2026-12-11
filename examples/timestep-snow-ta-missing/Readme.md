# Timestep finding: snow cap never triggers without temperature files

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

Without TAH/TAL files `ISTA` is false. `METIN` still sets
`TA = (TAHIGH + TALOW)/2` (`rest.f90:850`), but these local, non-`SAVE`d
arrays are never filled. With gfortran they sit in static, zero-filled
storage, so `TA` = 0 °C throughout, and:

* the snow cap (`TA > 0` and snow present → step ≤ 0.5 h) never triggers.
  The steps grow to `TMAX` = 1 h, with no step at 0.5 h;
* no snow melts. All precipitation is added to the snow store (130.0 →
  172.0 mm water equivalent);
* the outputs are identical to `timestep-snow-ta-cold` (constant −7.5 °C),
  814 steps.

`timestep-snow-ta-warm` (constant +5 °C) shows the expected behaviour for
comparison. A build that puts these locals on the stack would give undefined
results here.

The run finishes normally (exit code 0).
