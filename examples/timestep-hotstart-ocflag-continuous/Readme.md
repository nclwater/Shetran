# Timestep finding: failed overland/channel step, continuous run

Covers observations 3 and 11 in `docs/time_control/overview_current.md`. The step from 257 h to
258 h needs a correction of the overland flow that creates water (warning 1024). Check it with
`python check_timestep_findings.py -f 11-hotstart-ocflag` (this needs the outputs of
`timestep-hotstart-ocflag-restart` as well).

Base model: `foston100m` (Foston Beck at Foston Mill, 100 m grid). The run is
shortened to 258 h, so that it ends with this step. It takes about 1 minute.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR6 | End time 1980-03-01 → 1980-01-11 18:00 (258 h) |
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR26 | `F T 0. 257.5`: write a hotstart dump at 257.5 h |
| `rundata_Foston_Beck_at_Foston_Mill.txt` entry 28 | `input_output_Foston_Beck_at_Foston_Mill_hot.txt` |

## Expected signature

* The step is undone and computed again with 0.5 h, to 257.5 h. The PRI file has no warning 1024.
* Ten other steps are repeated because the subsurface does not converge (error 1039), since commit 5.6. The PRI file says
  at its end `Repeats of time steps without a valid solution: 11`.
* Before commit 5.7, this was the step from 255 h. The time depends on the steps before it.
* Before commit 5.5 of `docs/time_control/work_plan01/`, the step was accepted with the warning, and only the next one was cut to
  1/100. A hot file written in between lost this cut (observation 11). Now nothing is pending between two steps.

The dump at 257.5 h is the end of the repeated step. `check_hotstart.py` restarts the model there (case `repeat`).

The run finishes normally (exit code 0).

## The hot file of the restart example

It has the old format and holds a dump at 255.78309 h (about 9 MB), the time at which the failed step ended with the
old time steps. Only an executable from before commit 4.3 can write it again.
