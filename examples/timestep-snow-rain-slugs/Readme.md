# Snow finding: rain on a deep pack overflows the slug store

Covers F7 and F6 (issue 4) in `docs/time_control/snow/proposal.md`, C5 in
`docs/code_analysis/analysis_smmod.md`, and observation 16 in
`docs/time_control/overview_current.md`. Check it with
`check_changes_findings.py`.

`timestep-snow-slug-limit` reaches the limit with a short `TMAX`. This model
reaches it through rainfall: `PMAX` shortens the steps, every step adds one
slug, and the water needs about 11 h to pass a 3 m pack.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 → 3000 mm |
| `input_slap_frd.txt` FR20 | `PMAX` 5 → 0.2 mm |
| `input_slap_etd.txt` ET3 | Rain record length 24 → 1 h |
| `input_rain.txt` | Hourly: 24 h dry, 18 h with 10 mm/h, then dry |
| `input_slap_tmax.txt` / `input_slap_tmin.txt` | 2 / 0 °C (`TA` = 1 °C); 10 values |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-04 (72 h) |

## Expected signature

* The run stops about 8 h after the rain starts with "NO OF MELTWATER SLUGS
  IS" in `compute/shetran_stdout.log`.

Expected exit code 255 (`ERR_STOP(255)`); see `expected_exit_codes` in
`_methods/settings.py`.
