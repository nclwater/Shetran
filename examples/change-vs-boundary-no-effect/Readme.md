# Boundary types without effect

Lateral head gradient data (type 5) and free drainage (type 8) can be given in the input, but have no
effect. Warning 1082 tells this once for each of them.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_vsd.txt` VS11, VS14 to VS18 | Type 5 at the side and type 8 at the base, instead of a head at the base |
| `input_cob_lgb.txt` | New: gradient of 0.01. The file has no title line, because the program does not skip one in this file (unlike in the other boundary files) |
| `rundata_cob.txt` entries 34 and 36 | `input_cob_lgb.txt` instead of `input_cob_bhb.txt` |
| `input_cob_frd.txt` FR6 | End time 1977-12-01 → 1977-10-11 (240 h) |

## Expected signature

* Two warnings 1082 in the PRI file, and none of the lines `unfinished code for boundary type 5` that earlier versions
  wrote to the console in every iteration (2898 in this run).
* `Cumulative_Aquifer_Flow` is 0, and the results are those of a closed column.
* Once one of the types is implemented, its warning must go, and the results change.

The run finishes normally (exit code 0).
