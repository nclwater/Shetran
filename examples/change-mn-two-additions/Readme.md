# Nitrate additions: two in one step, one before the start

Tests the time of the nitrogen and carbon additions, see commit 3.10 in
`docs/time_control/work_plan01/3.10_fertiliser_timing.md`. Check it with
`check_changes_findings.py`.

All additions with a date in a step are applied in this step, each with its own depth and
composition. Additions before the start of the nitrate simulation are skipped.

Base model: `Slapton-1D-1year-nitrate`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_frd.txt` FR6 | End time → 1990-01-11 (240 h) |
| `input_slap_mnfn.txt` | Three nitrogen additions, see below |
| `input_slap_mnfc.txt` | Two carbon additions, see below |

| File | Date | Amount [kg/m²] | Depth [m] | Composition |
|:-----|:-----|---:|---:|:------------|
| `mnfn` | 1989-12-15 08:00 | 0.025 N | 0.5 | Ammonium 0.5 |
| `mnfn` | 1990-01-05 12:10 | 0.010 N | 0.1 | Ammonium 1.0 |
| `mnfn` | 1990-01-05 12:15 | 0.005 N | 0.5 | Ammonium 0.2 |
| `mnfc` | 1990-01-05 12:10 | 0.10 C | 0.2 | Litter 1.0, C:N 20 |
| `mnfc` | 1990-01-05 12:15 | 0.05 C | 0.5 | Litter 0.6, C:N 80; manure 0.4, C:N 15 |

## Expected signature

* Nitrogen added (last entry of `mn-extraN`) 0.017748 kg/m²: ammonium 0.01100, litter and
  manure 0.00671, deposition 0.00004. This file does not count the added nitrate
  (0.00400).
* Before the commit 0.030248 kg/m², because the addition of 1989 was applied as well.
* Carbon added (`mn-extraC`) 0.15000 kg/m².
* One warning 1079, for `input_slap_mnfn.txt`.

The run finishes normally (exit code 0).
