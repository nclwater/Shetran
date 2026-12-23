# Timestep finding: rain in the first step after a hotstart

Covers observation 10 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 10-hotstart-rain`.

Base model: `Cobres1D`. The run restarts from the 120.3333 h dump of
`timestep-hotstart-rain-continuous` and runs to the end (1460 h).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR20 | `PMAX` 1 → 9999, so that the offset `PMAX` cut does not stop the run (that case is `timestep-hotstart-rain-restart-fatal`) |
| `input_cob_frd.txt` FR26 | `T F 120.3 0.`: read the hotstart record at 120.3 h |
| `rundata_cob.txt` entry 28 | `input_output_cob_hot.txt` |
| `input_output_cob_hot.txt` | New: the single dump at 120.3333 h (`UZNEXT` = 0.05 h) |

## Expected signature

Fixed: the rain series moves to the restart time before the first step.

* First step 120.3333 → 120.3858 h (0.0525 h);
* rain in that step by the input series and in the first row of `output_cob_mb.csv`:
  0.0525 h × 20 mm/h = 1.05 mm.

Before, the first step got the rain from the start of the record (120 h) on:
7.716 mm. The excess of (120.3333 − 120) h × 20 mm/h = 6.666 mm had already been
applied before the dump.

The run finishes normally (exit code 0).

## The hot file

The hot file has the format before version 2, which holds water and snow only. The run
therefore warns (1081) that it is not an exact continuation.
Only an executable from before commit 4.3 of `docs/time_control/work_plan01/` can write it
again: run `timestep-hotstart-rain-continuous` with it and copy the second dump.
