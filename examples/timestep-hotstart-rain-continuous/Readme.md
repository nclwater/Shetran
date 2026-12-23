# Timestep finding: hotstart during rain, continuous reference run

Continuous run that writes the hotstart dumps used by
`timestep-hotstart-rain-restart` and `timestep-hotstart-rain-restart-fatal`.
It covers observation 10 in `docs/time_control/overview_current.md`.

Base model: `Cobres1D` (1460 h, base head boundary condition, hourly rain).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR26 | `F T 0. 120.3`: write hotstart dumps every 120.3 h |
| `rundata_cob.txt` entry 28 | `input_output_cob_hot.txt` |

## What it shows

The run writes a dump at the first step end after each multiple of 120.3 h, and one at the
end. The first dump is at 120.3333 h. That is
inside the 120–121 h rain record (20 mm/h), with a step of 0.05 h
(`PMAX / PINP = 1 / 20`).

In this run the step after the dump ends at 120.3833 h. By the input series
it gets 0.05 h × 20 mm/h = 1.0 mm of rain, which was already applied before the
dump.

The run finishes normally (exit code 0).

## The hot files of the restart examples

They have the old format and hold only the dump at 120.3333 h. Only an executable from
before commit 4.3 of `docs/time_control/work_plan01/` can write them again. `check_hotstart.py`
restarts this model from its own dumps (case `rain`).
