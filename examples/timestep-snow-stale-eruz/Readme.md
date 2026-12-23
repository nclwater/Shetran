# Snow finding: root extraction on cold days

Covers F9 (issue 11) in `docs/time_control/snow/proposal.md` and C1 in
`docs/code_analysis/analysis_etmod.md`. Check it with
`check_changes_findings.py`.

Fixed: when no ET is computed (snow, or `TA` ≤ 0 °C), the root extraction `ERUZ` is
zero. Before, the element kept the value of the last warm step. VSS took that water out
of the soil, but it was not reported as evapotranspiration.

Base model: `timestep-snow-ta-warm`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_smd.txt` | Initial snow depth 200 mm → 0 |
| `input_rain.txt` | No rain (40 daily values of 0) |
| `input_PE.txt` | Constant 3 mm/day |
| `input_slap_tmax.txt` / `input_slap_tmin.txt` | 10 / 0 °C for 5 days, then 0 / −10 °C (`TA` = 5 → −5 °C); 40 values |
| `input_slap_frd.txt` FR6 | End time 1990-02-01 → 1990-01-31 (720 h) |

## Expected signature

* Mass-balance residual at the end 0.04 mm. Before the fix ≈ 71.6 mm: 25 cold days ×
  2.9 mm/day of unreported extraction.
* Subsurface storage at the end 4147.6 mm (before 4112.9 mm).

The run finishes normally (exit code 0).
