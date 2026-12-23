# dunsop-hot2: restarting from a hotstart dump

`dunsop` restarted mid-run from an old dump series of `dunsop-hot1`. It tests
reading of old hotstart files and the continuity of the restarted run.

## Set-up

Identical to `dunsop` (see its Readme), except:

| File | Change |
|:-----|:-------|
| `input_dunsop_frd.txt` FR26 | `T F 500.0 0.0`: restart from the first dump with `HOTIME` ≥ 500 h (`mod_hotstart:find_dump`), i.e. 504.77 h |
| `rundata_dunsop.txt` entry 28 | `input_output_dunsop_hot.txt` (input) |
| `input_output_dunsop_hot.txt` | Committed (25 MB): the full dump series (9 dumps, 0.05–1344.65 h) of a `dunsop-hot1` run, written 2026-12-11, old format |

The run covers 504.77 h to 1416 h. Runtime ≈ 52 s (release build); list `short`.

## Tested

- Hotstart reading: selection of the record, restoring the state, the
  restarted step size and the met-record position.
- Continuity with the continuous run: the restarted run takes exactly the
  same step times as `dunsop`.

## Notes

- The hot file has the format before version 2. The restart is therefore **not exact**, and the
  run warns (1081). Outlet discharge differs from `dunsop` by up to 7.6·10⁻⁴ m³/s (0.07 %) from
  the first restarted step on, because the file does not contain the relative conductivity, the
  water content and the flow area of the channels. With the current format the restart is exact
  (`check_hotstart.py`, case `banks`).
- Only an executable from before commit 4.3 of `docs/time_control/work_plan01/` can write the file
  again.
- Cumulative mass-balance terms restart from zero at 504.77 h.
