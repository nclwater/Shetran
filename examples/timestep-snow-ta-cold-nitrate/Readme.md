# Timestep finding: nitrate must not change the air temperature

Covers observation 13 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 13-snow-ta-nitrate` (this needs the
outputs of `timestep-snow-ta-cold` as well).

Base model: `Slapton-1D-1year-nitrate`. Same as `timestep-snow-ta-cold`
(constant −7.5 °C), but with the nitrate (MN) component of the base left on.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_frd.txt` FR6 | End time 1991-01-01 → 1990-02-01 (744 h) |
| `input_slap_frd.txt` FR24 | `T F F T`: snowmelt component on |
| `input_slap_smd.txt` | New: degree-day snow model, uniform initial snow depth 200 mm (130 mm water equivalent) |
| `rundata_slap.txt` entry 15 | `input_slap_smd.txt` |
| `rundata_slap.txt` entries 45/46 | `input_slap_tmax.txt` / `input_slap_tmin.txt` |
| `input_slap_tmax.txt`, `input_slap_tmin.txt` | New: constant −5 °C / −10 °C, so `TA` = −7.5 °C |

## Expected signature

Fixed: the nitrate component uses a constant temperature of its own. The steps are
the same as without nitrate:

| Run | Steps at 0.5 h | Steps in total |
|:----|---------------:|---------------:|
| `timestep-snow-ta-cold` (MN off) | 23 | 824 |
| this run (MN on) | 23 | 824 |
| this run before the fix | 1458 | 1536 |

The 23 steps belong to the growth of the step after the start.

Before, `MNCONT` set the global `TA` to 10 °C, and the test for melting snow at the
start of the next step limited the step to 0.5 h. No snow melts, with or without the
fix (130.0 → 172.0 mm water equivalent).

The run finishes normally (exit code 0).
