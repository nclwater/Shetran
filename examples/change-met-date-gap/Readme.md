# Code review finding: gap in a dated meteorological file

Covers 1.5 in `docs/code_analysis/analysis_rest.md`. Check it with
`check_changes_findings.py`.

Fixed: the time stamps determine when a record applies. In a gap, rain is zero and PE
is interpolated. Before, the dates were not used, and a gap shifted all later records
to earlier times.

Base model: `Cobres1D`.

## Changes from the base

| File | Change |
|:-----|:-------|
| `input_cob_etd.txt` ET1 | Dated rain and PE files (fourth flag T) |
| `input_wet_prd.txt`, `input_wet_epd.txt` | Dated; the rows for 1977-10-10 and 1977-10-11 are missing |

## Expected signature

* One warning 1079 per file, which names the stamp after the gap (1977-10-12) and its
  length (48 h). The PRI file gives the number of gaps at the end.
* The results are those of `change-met-date-gap-ref`, where the missing records are
  written out:

| [mm] | This run | Without the gap (`Cobres1D`) | Before the fix |
|:-----|---:|---:|---:|
| Transpiration | 42.818 | 42.878 | 41.568 |
| Soil evaporation | 17.081 | 17.872 | 18.547 |
| Aquifer flow | −113.574 | −112.757 | −119.542 |

The run finishes normally (exit code 0).
