# Timestep finding: pending OC reduction, continuous reference run

Continuous run that writes the hotstart dump used by
`timestep-hotstart-ocflag-restart`. It covers observation 11 in
`docs/time_control/overview_current.md`.

Base model: `foston100m` (Foston Beck at Foston Mill, 100 m grid). The run is
shortened to 258 h so that it ends shortly after the first overland/channel
warning. It still takes about 2 minutes.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR6 | End time 1980-03-01 → 1980-01-11 18:00 (258 h) |
| `input_Foston_Beck_at_Foston_Mill_frd.txt` FR26 | `F T 0. 255.5`: write hotstart dumps every 255.5 h |
| `rundata_Foston_Beck_at_Foston_Mill.txt` entry 28 | `input_output_Foston_Beck_at_Foston_Mill_hot.txt` |

## What it shows

The run writes a dump after its first step, and a second one at 255.78309 h,
the first step end after 255.5 h. The step that ends there (254.78309 →
255.78309 h, 1.0 h) raises the run's only overland/channel warning:

```
WARNING 1024 at time =      255.78 hours, iel =  130
```

The warning sets the reduction flag, so the next step is cut ÷100 to 0.01 h
(→ 255.79309 h). The restarted run loses that flag.

The run finishes normally (exit code 0).

## Regenerating the restart hot file

The restart example uses only the dump at 255.78309 h (about 9 MB). After
running this model:

```sh
awk '/time=/{n++} n==2' compute/input_output_Foston_Beck_at_Foston_Mill_hot.txt \
    > ../timestep-hotstart-ocflag-restart/model/input_output_Foston_Beck_at_Foston_Mill_hot.txt
```
