# Snow finding: hotstart with water in transit (restart)

Covers F11 (issue 13) in `docs/time_control/snow/proposal.md` and C4 in
`docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

The hotstart reader fills `SMELT`/`TMELT` before the snow module has allocated
them. Any record that holds meltwater in transit stops the run.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 → 1000 mm |
| `input_rain.txt` | No rain (40 daily values of 0) |
| `input_PE.txt` | No PE |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-05 (96 h) |
| `input_slap_frd.txt` FR24 | Contaminant component off, because a hotstart with it stops with error 1082 |
| `input_slap_frd.txt` FR26 | Hotstart read on, start time 48 h |
| `hot.txt` | New: written by `timestep-snow-hotstart-write` |
| `rundata_slap.txt` entry 28 | `hot.txt` (input) |

## Expected signature

* Segmentation fault in `FRINIT`. With F11 the restart runs; snow storage at
  96 h is 514.97 mm (continuous run: 515.15 mm).

Expected exit code −11 (segmentation fault; Python reports signal 11 as −11 on
Linux, a shell shows 139. On Windows the code is different, so the run is
reported as unexpected there); see `expected_exit_codes` in
`_methods/settings.py`.
