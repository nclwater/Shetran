# Snow finding: hotstart with water in transit (restart)

Covers F11 (issue 13) in `docs/time_control/snow/proposal.md` and C4 in
`docs/code_analysis/analysis_smmod.md`. Check it with
`check_changes_findings.py`.

Fixed: the arrays of the meltwater slugs exist before the hotstart file is read. Before, a
record with meltwater in transit stopped the run with a segmentation fault.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 → 1000 mm |
| `input_rain.txt` | No rain (40 daily values of 0) |
| `input_PE.txt` | No PE |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-05 (96 h) |
| `input_slap_frd.txt` FR24 | Contaminant component off, because the old hot file does not contain its state |
| `input_slap_frd.txt` FR26 | Hotstart read on, start time 48 h |
| Visualisation plan | Item with the contaminant removed |
| `hot.txt` | New: written by `timestep-snow-hotstart-write` |
| `rundata_slap.txt` entry 28 | `hot.txt` (input) |

## Expected signature

* The run starts at 48.04 h and ends normally. Snow storage at 96 h: 517.8 mm (continuous run:
  518.0 mm).
* The hot file has the format before version 2, which holds water and snow only. The run
  therefore warns (1081) that it is not an exact continuation. Only an executable from before
  commit 4.3 of `docs/time_control/work_plan01/` can write it again.

Exact restarts with the current format are in `check_hotstart.py` (case `snow`).

The run finishes normally (exit code 0).
