# Corrections for the user manual

Collected during the work plan. References are to the V4.6 user guide.

## Step settings (FRD file, FR20; the guide prints them under `:FR21:`)

The guide says that `PMAX` and `PALFA` are hardcoded and that the values in the file are ignored.
They are read and used. The explanations of `QMAX`, `TMAX` and `BSOFT` are shifted by one row.

| Name | Meaning | Allowed | Usual |
|:-----|:--------|:--------|:------|
| `PMAX` | Largest depth of rain in one step (mm), at any station. The step is halved until it holds | > 0 | 1.0 |
| `PALFA` | How fast the step can grow, see below | ≥ 0; 0 and ≥ 1 give a warning | 0.15 |
| `QMAX` | Largest channel discharge (m³/s). Above it the step is computed again with half the length. 0 switches the check off | – | – |
| `TMAX` | Longest step (h) | > 0 and ≤ 2 | – |
| `BSOFT` | Soft start: short steps at the start of the run. Not used in a hotstart | T or F | – |

Values outside the allowed range stop the run (error 1070). `TMAX` above 2 h was reduced to 2 h before.
The end of the simulation (FR6) must be after its start (FR4).

### Length of the steps

* A step has the length `TMAX`, `TMAX`/2, `TMAX`/4 and so on. Every multiple of `TMAX` is the end of a step.
* **Output and hotstart intervals** that are multiples of `TMAX` are reached exactly. With other intervals, a balance row or a
  dump comes at the end of the first step after the time, and the regular output is averaged over parts of steps (note in the PRI file).
* The step doubles if the last *n* steps were valid, and if the computed values are low or the last *n* steps had the same length.
  *n* = ln 2 / ln(1 + `PALFA`), rounded up:

| `PALFA` | 0.05 | 0.10 | 0.15 | 0.25 | ≥ 1 |
|:--------|---:|---:|---:|---:|---:|
| *n* | 15 | 8 | 5 | 4 | 1 |

* With `PALFA` = 0 the step never grows again.
* A step without a valid solution is computed again with half the length. This happens if a correction of the overland or channel flow
  creates more than 10⁻⁵ m of water or does not converge (1024, 1030, 1060), if the subsurface does not converge (1039), or if the
  flow in a channel is above `QMAX` (1029). Below 0.0003 h the run stops with error 1073, which names the reason.
* The PRI file gives the number of repeats at its end. It contains no messages from a step that was computed again.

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
| Missing value in a met file (`,,`) | Not allowed in a record that the run needs | 1075 |
| Dated met file | Must start at the start of the run or earlier; stamps must increase | 1079 |
| Intervals of the met files (ET3) | Above 0 h for each file in use | 1077 |

During the run, a snow pack that is not finite or has more than 400 meltwater slugs stops it (1078).

## Met files with dates (`BMETDATES`, fourth flag of ET1)

* A time stamp is the **start** of the interval to which the record applies. The length of the interval
  comes from ET3. Files with stamps at the end of the interval have to be moved by one interval.
* The stamps determine when a record applies. Rounding of up to 0.01 h does not matter.

| Next stamp | Rain | Potential evaporation | Temperature |
|:-----------|:-----|:----------------------|:------------|
| Later than one interval (gap), warning 1079 | Zero in the gap | Interpolated in the gap | Last value holds |
| Earlier, warning 1079 | The whole depth falls before it | Same | Next value from its stamp |

Files without dates have no gaps: the records follow each other.

## Nitrate: additions (MNFN, MNFC)

* An addition is applied in the time step that contains its date, including the minutes. Several
  additions in one step are allowed.
* Additions before the start of the nitrate simulation (the later of `TCH` and the start of the run) are
  skipped, with warning 1079. The initial carbon and nitrogen of the input should contain them. An addition
  exactly at the start is applied.
* Each file needs a date after its last addition.

## Nitrate: canopy table (MNP11)

* There is one table per vegetation type. The times are days since the start of the run.
* After the last row the last value holds, so there is no more uptake; warning 1075 if the table ends
  before the run. The table does not repeat every year.

## Hotstart (FR26, rundata entry 28)

* `BHOTST` is the interval between dumps. They are written at the end of the first step that reaches a
  multiple of it (exactly there, if it is a multiple of `TMAX`), and at the end of the run. With 0, there is only the dump at the end. There is no
  dump after the first step.
* `BHOTTI` selects the first dump at or after this time.
* A restarted run continues exactly like the run that wrote the dump. Files in the old format can
  still be read, but not exactly (warning 1081).
* The output files of a restarted run contain only the time after the restart. Totals and output times continue.
  The first record of the visualisation is the state at the restart, with flows of 0.
* A mode can follow after the two times, and a date after mode 2:

| Mode | Use of the dump | Start of the run | Totals |
|:-----|:----------------|:-----------------|:-------|
| 0, or no mode | Continue the run that wrote it | Time of the dump | Continue |
| 1 | Initial state: water levels, pressure heads, canopy storage, snow | Start of the simulation (FR4) | From zero |
| 2 | As mode 1 | Date after the mode: year, month, day, hour, minute | From zero |

```
      T      F 480.00   0.00      2   1977     10     26      0      0
```

* In modes 1 and 2, sediment, contaminants and nitrate start from their input files (warning 1081).
* If met files have no dates and begin before the new start, only mode 2 reads them at the right place.
* A run in mode 1 or 2 that writes dumps writes them to a new file with `_new` at the end of its name,
  because its times are not those of the first run.
* More details are in `docs/Hotstart.md`.
