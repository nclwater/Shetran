# Springs: water applied to the target element

The water of five springs goes to the elements given in `VS13a`, because the optional record
`VS13c` is 1. Reference without this record: `change-vs-spring-lost`.

Base model: `Cobres`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_vsd.txt` VS11, VS13a, VS13b | Five springs: two into the same channel (83), one into another channel (82), one onto a land element (251), one out of the catchment (0). Source 5 m and discharge point 3 m below ground |
| `input_cob_vsd.txt` VS13c | 1: the water goes to the target elements |
| `input_cob_frd.txt` FR6 | End time 1977-12-01 → 1977-10-21 (480 h) |
| `input_cob_frd.txt` FR24, `rundata_cob.txt` entries 17 and 24 | No sediment |
| `input_cob_visualisation_plan.txt` | Net rain (with the spring water) and phreatic depth of the elements with springs and their targets |

## Expected signature

Totals at 480 h (mm):

| Model | Discharge | Subsurface storage | Channel storage |
|:------|----------:|-------------------:|----------------:|
| `change-vs-spring-lost` | 51.705 | 1180.288 | 0.964 |
| `change-vs-spring-applied` | 52.285 | 1180.338 | 0.988 |

* `net_rain` of element 251 contains 29 mm of spring water, and that of elements 82 and 83 far more, because their area is small.
* Versions without `VS13c` ignore the record, as it is the last one in the file. The results are then those of
  `change-vs-spring-lost`.

The run finishes normally (exit code 0).
