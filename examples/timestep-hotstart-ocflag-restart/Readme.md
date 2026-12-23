# Timestep finding: restart from an old hot file after a failed overland/channel step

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

In the original program, the step that ended at the dump raised warning 1024, and the next step had to be cut to 1/100
(0.01 h). The hot file did not contain this cut, so the restarted run went on with 1.0 h.

Now a step with such a correction is repeated at once, so no cut can be pending (see
`timestep-hotstart-ocflag-continuous`). The run still tests that a file in the old format can be read: it warns (1081) and
continues from 255.78309 h to the next multiple of `TMAX`.

The run finishes normally (exit code 0).

## The hot file

The hot file has the format before version 2, which holds water and snow only. The run
therefore warns (1081) that it is not an exact continuation.
Only an executable from before commit 4.3 of `docs/time_control/work_plan01/` can write it
again: run `timestep-hotstart-ocflag-continuous` with it and copy the second dump.
