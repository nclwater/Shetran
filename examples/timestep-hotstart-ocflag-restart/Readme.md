# Timestep finding: restart from an old hot file with a pending OC step reduction

Covers observation 11 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 11-hotstart-ocflag` (this needs
the outputs of `timestep-hotstart-ocflag-continuous` as well).

Base model: `foston100m`. The run restarts from the 255.78309 h dump of
`timestep-hotstart-ocflag-continuous` and runs to 258 h.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR6 | End time 1980-03-01 → 1980-01-11 18:00 (258 h) |
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR26 | `T F 255.5 0.`: read the hotstart record at 255.5 h |
| `rundata_Foston_Beck_at_Foston_Mill.txt` entry 28 | `input_output_Foston_Beck_at_Foston_Mill_hot.txt` |
| `input_output_Foston_Beck_at_Foston_Mill_hot.txt` | New: the single dump at 255.78309 h (`UZNEXT` = 1.0 h), about 9 MB |

## Expected signature

The step that ended at the dump raised warning 1024 in the continuous run. Old hot
files do not contain the cut that it requests, so the run warns (1081) and does not take
it. Files in the current format contain it (`check_hotstart.py`, case `pending-cut`).

| Run | Step after 255.78309 h |
|:----|:-----------------------|
| `timestep-hotstart-ocflag-continuous` | 0.01 h (÷100 cut), to 255.79309 h |
| this run | 1.0 h, to 256.78309 h |

From its first step on, the restarted run differs from the continuous run. In
this run the next warning 1024 comes at 257.78 h (element 133), and only then
is the step cut.

The run finishes normally (exit code 0).

## The hot file

The hot file has the format before version 2, which holds water and snow only. The run
therefore warns (1081) that it is not an exact continuation.
Only an executable from before commit 4.3 of `docs/time_control/work_plan01/` can write it
again: run `timestep-hotstart-ocflag-continuous` with it and copy the second dump.
