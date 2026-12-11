# Timestep finding: snowmelt slug limit depends on the step

Covers observation 16 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 16-snow-slug-limit`.

Base model: `Slapton-1D-1year-nitrate`. Same as `timestep-snow-ta-warm`
(constant +5 °C, MN off), but with deep snow and a small maximum step.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_slap_frd.txt` FR6 | End time 1991-01-01 → 1990-02-01 (744 h) |
| `input_slap_frd.txt` FR20 | `TMAX` 1 → 0.02 h |
| `input_slap_frd.txt` FR24 | `T F F T`: snowmelt component on |
| `input_slap_smd.txt` | New: degree-day snow model, uniform initial snow depth **3000 mm** (1950 mm water equivalent) |
| `rundata_slap.txt` entry 15 | `input_slap_smd.txt` |
| `rundata_slap.txt` entries 45/46 | `input_slap_tmax.txt` / `input_slap_tmin.txt` |
| `input_slap_tmax.txt`, `input_slap_tmin.txt` | New: constant 10 °C / 0 °C, so `TA` = 5 °C |
| `rundata_slap.txt` entries 53–60 | Blank: nitrate (MN) component off; the `input_slap_mn*.txt` files are removed |

## Expected signature

Every step with melt adds one meltwater slug. With 3 m of snow a slug takes
about `(0.7448·3 + 1.429)·3 ≈ 11` h to arrive, so any sustained step below
11 h / 400 ≈ 0.0275 h overflows the store of 400 slugs. With `TMAX` = 0.02 h
the run stops after 400 steps, at 6.61 h:

```
NO OF MELTWATER SLUGS IS 401 AT ELEMENT 1 WHICH EXCEEDS AVAILABLE MEMORY STORE SIZE
```

The message goes only to the console. The example infrastructure saves it in
`compute/shetran_stdout.log`.

With the base `TMAX` = 1 h the same model runs the full 744 h. The step is
then 0.5 h (snow cap), and about 1045 mm water equivalent melts.

**Expected exit code: 255** (`ERR_STOP(255)`; set in `_methods/settings.py`,
`expected_exit_codes`). The partial outputs are compared as usual.
