# Timestep finding: first hotstart step gets extra rain

Covers observation 10 in `docs/time_control/overview_current.md`. Check it
with `python check_timestep_findings.py -f 10-hotstart-rain`.

Base model: `Cobres1D`. The run restarts from the 120.3333 h dump of
`timestep-hotstart-rain-continuous` and runs to the end (1460 h).

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_frd.txt` FR20 | `PMAX` 1 → 9999, so that the offset `PMAX` cut does not stop the run (that case is `timestep-hotstart-rain-restart-fatal`) |
| `input_cob_frd.txt` FR26 | `T F 120.3 0.`: read the hotstart record at 120.3 h |
| `rundata_cob.txt` entry 28 | `input_output_cob_hot.txt` |
| `input_output_cob_hot.txt` | New: the single dump at 120.3333 h (`UZNEXT` = 0.05 h) |

## Expected signature

On hotstart, `METIN` leaves `MELAST` = 120 h, the start of the rain record
that contains the restart time. The first step then accumulates rain from
`MELAST` instead of from the restart time:

* first step 120.3333 → 120.3858 h (0.0525 h);
* rain in that step by the input series: 0.0525 h × 20 mm/h = 1.05 mm;
* rain applied (first row of `output_cob_mb.csv`): 7.716 mm;
* the excess is (120.3333 − 120) h × 20 mm/h = 6.666 mm. That rain was
  already applied before the dump.

The run finishes normally (exit code 0).

## Regenerating the hot file

Run `timestep-hotstart-rain-continuous`, then copy its second dump record (see
its Readme).
