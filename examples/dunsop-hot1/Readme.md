# dunsop-hot1: writing hotstart dumps

`dunsop` with hotstart output switched on. It checks that writing dumps does
not change the simulation.

## Set-up

Identical to `dunsop` (see its Readme), except:

| File | Change |
|:-----|:-------|
| `input_dunsop_frd.txt` FR26 | `F T 0. 168.`: write a dump at the first step end after each multiple of 168 h, and at the end of the run |
| `rundata_dunsop.txt` entry 28 | `input_output_dunsop_hot.txt` (output) |

Runtime ≈ 85 s (release build); list `short`.

## Tested

- Hotstart writing (9 dumps, 168 h to 1416 h). The results match
  `dunsop` exactly. The text outputs are byte-identical except for the run
  directory echoed in the PRI file, and all HDF5 datasets are identical.

## Notes

- The hot file is not compared, because its name does not start with
  `output_`.
- `check_hotstart.py` (case `banks`) restarts this model from its own dumps. `dunsop-hot2` uses
  a file in the old format.
