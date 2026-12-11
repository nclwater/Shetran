# dunsop-hot2: restarting from a hotstart dump

`dunsop` restarted mid-run from the dump series of `dunsop-hot1`. It tests
hotstart reading and the continuity of the restarted run.

## Set-up

Identical to `dunsop` (see its Readme), except:

| File | Change |
|:-----|:-------|
| `input_dunsop_frd.txt` FR26 | `T F 500.0 0.0`: restart from the first dump with `HOTIME` ≥ 500 h (`src/frame/FRmod.f90:1391`), i.e. 504.77 h |
| `rundata_dunsop.txt` entry 28 | `input_output_dunsop_hot.txt` (input) |
| `input_output_dunsop_hot.txt` | Committed (25 MB): the full dump series (9 dumps, 0.05–1344.65 h) of a `dunsop-hot1` run, regenerated 2026-12-11 with the current release build |

The run covers 504.77 h to 1416 h. Runtime ≈ 52 s (release build); list `short`.

## Tested

- Hotstart reading: selection of the record, restoring the state, the
  restarted step size and the met-record position.
- Continuity with the continuous run: the restarted run takes exactly the
  same step times as `dunsop`.

## Notes

- The restart is **not bit-identical**. Outlet discharge differs from `dunsop`
  by up to 7.6·10⁻⁴ m³/s (0.07 %) from the first restarted step on (324 of
  1171 steps differ at output precision). The hot file comes from the same
  build as the continuous run, so the offset is not caused by a stale hot file.
  The previous hot file, written by an older build, gave the same offset.
  There is no rain at the restart time, so it is not observation 10 of
  `docs/time_control/overview_current.md`. The cause has not been identified.
- To regenerate the hot file (for example after a change to the hot file
  format or to the state it holds), run `dunsop-hot1` and copy
  `dunsop-hot1/compute/input_output_dunsop_hot.txt` to `model/`. Then update
  the expected results of this model.
- Cumulative mass-balance terms restart from zero at 504.77 h.
