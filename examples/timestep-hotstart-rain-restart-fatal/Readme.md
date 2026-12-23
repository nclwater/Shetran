# Timestep finding: PMAX limit in the first step after a hotstart

Covers observation 10 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 10-hotstart-rain-fatal`.

Base model: `Cobres1D`. The run restarts from the 120.3333 h dump of
`timestep-hotstart-rain-continuous` with the **unchanged** timestep settings
of the base (`PMAX` = 1 mm).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR26 | `T F 120.3 0.`: read the hotstart record at 120.3 h |
| `rundata_cob.txt` entry 28 | `input_output_cob_hot.txt` |
| `input_output_cob_hot.txt` | New: the single dump at 120.3333 h, the same file as in `timestep-hotstart-rain-restart` |

## Expected signature

Fixed: the limit measures from the restart time. The first step is
`PMAX` / 20 mm/h = 0.05 h, and the run finishes normally (exit code 0).

Before, it measured from `MELAST` = 120 h, the start of the rain record:

`UZTEST = MELAST − UZNOW + PMAX/PINP = 120 − 120.3333 + 1/20 = −0.2833 h`

The first `TMSTEP` therefore ended with fatal error 1025 (`INVALID TIMESTEP`,
`UZNEXT = -0.283300`).

## The hot file

The hot file has the format before version 2, which holds water and snow only. The run
therefore warns (1081) that it is not an exact continuation.
Only an executable from before commit 4.3 of `docs/time_control/work_plan01/` can write it
again: run `timestep-hotstart-rain-continuous` with it and copy the second dump.
