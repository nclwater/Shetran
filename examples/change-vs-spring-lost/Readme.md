# Springs: water is lost (default)

Reference for `change-vs-spring-applied`, without the record `VS13c`: the water of the five springs leaves the
catchment, whatever target element is given in `VS13a`.

Base model: `change-vs-spring-applied`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_vsd.txt` VS13c | Record left out |

## Expected signature

* The results are the same as with versions that do not know `VS13c`.
* The totals are in the Readme of `change-vs-spring-applied`.

The run finishes normally (exit code 0).
