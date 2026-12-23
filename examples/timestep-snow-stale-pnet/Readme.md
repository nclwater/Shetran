# Snow finding: net rain on cold days

Covers F9 (issue 11) in `docs/time_control/snow/proposal.md` and C1 in
`docs/code_analysis/analysis_etmod.md`. Check it with
`check_changes_findings.py`.

As `timestep-snow-stale-eruz`, but for the net rain `PNET`. The last warm step has
rain. Before the fix, its value was applied in every cold step, although there is no
rain.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 mm → 0 |
| `input_slap_etd.txt` ET1, ET3 | Full-met mode (`BMETAL` = F), MED record length 1 h |
| `input_med.txt` | New: 240 of 288 h used; hourly records: 24 h with 1 mm/h at +5 °C, then no rain at −5 °C; no PE |
| `rundata_slap.txt` entry 19 | `input_med.txt` |
| `rundata_slap.txt` entries 20, 21, 45, 46 | Blank; the rain, PE and temperature files are removed |
| `input_slap_frd.txt` FR20 | `PMAX` 99999 mm, `BSOFT` = F, so that the last warm step ends while it rains |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-11 (240 h) |

## Expected signature

* Precipitation 24 mm. Mass-balance residual at the end −0.03 mm.
* Before the fix, subsurface storage rose by 170 mm; residual ≈ −193.5 mm.

The run finishes normally (exit code 0).
