# Snow finding: hotstart with water in transit (writes the hot file)

Covers F11 (issue 13) in `docs/time_control/snow/proposal.md` and C4 in
`docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

Reference run for `timestep-snow-hotstart-transit`. It writes a hotstart
record every 24 h while meltwater is in transit in the pack.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 → 1000 mm |
| `input_rain.txt` | No rain (40 daily values of 0) |
| `input_PE.txt` | No PE |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-05 (96 h) |
| `input_slap_frd.txt` FR26 | Hotstart write on, every 24 h |
| `rundata_slap.txt` entry 28 | `hot.txt` (output) |

## Expected signature

* Runs to the end. `compute/hot.txt` holds the records; copy it to
  `timestep-snow-hotstart-transit/model/hot.txt` to refresh the restart model.

The run finishes normally (exit code 0).
