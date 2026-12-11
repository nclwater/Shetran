# Timestep finding: offset PMAX cut stops a hotstart with error 1025

Covers observation 10 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 10-hotstart-rain-fatal`.

Base model: `Cobres1D`. The run restarts from the 120.3333 h dump of
`timestep-hotstart-rain-continuous` with the **unchanged** timestep settings
of the base (`PMAX` = 1 mm).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR26 | `T F 120.3 0.`: read the hotstart record at 120.3 h |
| `rundata_cob.txt` entry 28 | `input_output_cob_hot.txt` |
| `input_output_cob_hot.txt` | New: the single dump at 120.3333 h, the same file as in `timestep-hotstart-rain-restart` |

## Expected signature

The `PMAX` cut measures from `MELAST` = 120 h instead of from the restart
time:

`UZTEST = MELAST − UZNOW + PMAX/PINP = 120 − 120.3333 + 1/20 = −0.2833 h`

The first `TMSTEP` therefore ends with fatal error 1025. `output_cob_pri.txt`
shows `INVALID TIMESTEP` with `UZNEXT = -0.283300`, `MELAST = 120.000` and
`METIME = 121.000`. The continuous run passes the same time without problems.

**Expected exit code: 1** (set in `_methods/settings.py`,
`expected_exit_codes`). The partial outputs are compared as usual.

## Regenerating the hot file

Run `timestep-hotstart-rain-continuous`, then copy its second dump record (see
its Readme).
