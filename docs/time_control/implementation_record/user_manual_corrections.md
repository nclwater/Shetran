# Corrections for the user manual

Collected during the work plan. References are to the V4.6 user guide.

## Step settings (FRD file, FR20; the guide prints them under `:FR21:`)

The guide says that `PMAX` and `PALFA` are hardcoded and that the values in the file are ignored.
They are read and used. The explanations of `QMAX`, `TMAX` and `BSOFT` are shifted by one row.

| Name | Meaning | Allowed | Usual |
|:-----|:--------|:--------|:------|
| `PMAX` | Largest depth of rain in one step (mm) | > 0 | 1.0 |
| `PALFA` | Largest relative growth from one step to the next | ≥ 0; 0 and ≥ 1 give a warning | 0.15 |
| `QMAX` | Largest channel discharge (m³/s); the run stops above it. 0 switches the check off | – | – |
| `TMAX` | Longest step (h) | > 0 and ≤ 2 | – |
| `BSOFT` | Soft start: short steps at the start of the run. Not used in a hotstart | T or F | – |

Values outside the allowed range stop the run (error 1070). `TMAX` above 2 h was reduced to 2 h before.
The end of the simulation (FR6) must be after its start (FR4).

## Input that now stops the run

| Input | Rule | Error |
|:------|:-----|:------|
| Met files, boundary series | Must reach the end of the run (tolerance 0.01 h) | 1075 |
| Vegetation tables | At least one row, times increase, the last one is not before the end of the run | 1075 |
| Tabulated soil curves | Must cover the range of ψ that is used | 1075 |
| Sluice (ZQ) table | Levels and thresholds increase; the level must not rise above the last row | 1074 |
| Vegetation tables, PSI/RCF/FET tables, boundary categories, soil curves, cells per column and soil zone, MN canopy table | Limited by fixed array sizes; the message gives the limit | 1076 |
| Combinations of options that leave input undefined or unread | See the record of commit 1.5 | 1077 |
| Hotstart file | Must have a complete record at or after the start time | 1080 |
| Hotstart with sediment, contaminants or nitrate | Not possible yet | 1082 |

During the run, a snow pack that is not finite or has more than 400 meltwater slugs stops it (1078).
