# Hotstart

A run can write its state to a hotstart file ("hot file") at regular times. A later run can start from such a dump:

* to **continue** the first run, for example over a longer period or after it was stopped;
* to use the water and the snow as the **initial state** of another run, for example after a spin-up period.

## Set-up

Both need the file in the rundata file:

```
28: hostart file
input_output_dunsop_hot.txt
```

and the settings in the `frd` file:

```
:FR26 - HOTSTART PARAMETERS
      T      F 480.00   0.00      2   1977     10     26      0      0
```

| Column | Value | Meaning |
|:-------|:------|:--------|
| 1–7 | T or F | Start from a dump |
| 8–14 | T or F | Write dumps |
| 15–21 | Hours | Start from the first dump at or after this time |
| 22–28 | Hours | Interval between dumps. With 0, there is only a dump at the end of the run |
| From 29 | 0, 1 or 2 | Mode, see below. Without a number here, the mode is 0 |
| After the mode | Year, month, day, hour, minute | Start date, only for mode 2 |

## Writing dumps

A dump is written at the end of the first step that reaches a multiple of the interval, and at the end of the run. If the interval is a
multiple of `TMAX` (FR20), the dumps are exactly at these times. Otherwise they are up to one step later. Writing does not change the results.

Example: `examples/dunsop-hot1`.

## Starting from a dump

| Mode | Purpose | Read from the dump | The run starts | Totals of the water balance |
|:-----|:--------|:-------------------|:---------------|:----------------------------|
| 0 | Continue the run | Everything | At the time of the dump | Continue |
| 1 | Initial state at the start of a run | Water levels, pressure heads, canopy storage, snow | At the start of the simulation (FR4) | From zero |
| 2 | Initial state at a date within the simulation | As mode 1 | At the date on the FR26 line | From zero |

### Mode 0: continue a run

The restarted run gives **exactly** the results of the first run after the dump, if both have the same input. This includes sediment,
contaminants and nitrate.

* To run longer, change only the end of the simulation (FR6). FR4 must not change.
* The output files contain only the time after the restart. Run it in another folder, or it overwrites the results of the
  first run.
* The first record of the visualisation file is the state at the restart, with flows of 0.
* If the run also writes dumps, it writes to the same hot file: the dumps up to the one that was read stay, later ones are removed.

Example: `examples/dunsop-hot2`, but with a hot file in the old format.

### Modes 1 and 2: initial state

The time of the dump does not matter here, only its state. All else is as in a run without a hotstart: the soft
start, the output times, and the start of sediment, contaminants and nitrate, which use their own input files (warning 1081).

Which one to use depends on the input files:

| Input | Mode 1 with a new FR4 | Mode 2 |
|:------|:----------------------|:-------|
| Met files with dates, boundary series, nitrate additions | Read at the right place | Read at the right place |
| Met files without dates | Read **from the first record**: only right if the file begins at the new start | Read at the right place |
| Vegetation tables, visualisation plan | Begin again at 0 | Continue at the right place |

If the run also writes dumps, it writes them to a new file with `_new` at the end of its name (`hot.txt` → `hot_new.txt`), because they
do not belong to the first run.

Examples: `examples/timestep-hotstart-initial-write` (spin-up), `-date` (mode 2) and `-start` (mode 1).

## Checks

| Message | Reason |
|:--------|:-------|
| Error 1080 | No complete dump at or after the given time; another grid, or other numbers of soils, vegetation types, sediment sizes or contaminants; in mode 0, another start date or a dump at or after the end of the run; in mode 2, no date or one outside the simulation |
| Warning 1081 | In mode 0, the run is not an exact continuation: other components or step settings (FR20, FR24), another output interval, a file in the old format, or one with missing values. In modes 1 and 2, something is not taken from the dump |

**Changed parameter values are not detected,** for example of soils or vegetation. This is allowed, but the results are then those of another
simulation.

## The file

The hot file is a text file. Each dump begins with its time and the last step (both in hours), the number of cells in a column and the version of the format. Each value
has a name, a type and its shape, and `end_dump` closes the dump:

```
 time=  4.8000000000000000E+002  5.0000000000000000E-001 24 version= 5
item run/time real
 4.8000000000000000E+002
...
end_dump
```

* `n*value` stands for *n* equal values.
* A dump without `end_dump` is incomplete, for example after a crash, and is not used.
* **Do not change the time of a dump by hand.** This was the way to use a dump at another date. Many values now belong to
  this time, so mode 0 rejects such a dump. Use mode 1 or 2.
* Values can be changed by hand, for example a water level (`oc/water_level`).

### Files in the old format

Files without `version=` hold only the water and the snow. They can still be used in all modes. In mode 0 the run is close to the
continuous run, but not exact (warning 1081): the totals start at zero, and sediment, contaminants and nitrate start from their input files.

### Files with `version= 2` to `4`

Version 2 does not hold the position of the step between two multiples of `TMAX`. In mode 0 the first step ends at the next multiple or before
it. Version 3 does not hold the number of steps since the last failed step, so the step can grow earlier.
Version 4 does not hold the computed values of the last step, so the step can grow later. Mode 0 is then not exact, and warning 1081 names the missing items. Modes 1 and 2 are not affected.

## Tests

`examples/check_hotstart.py` compares restarted runs with the continuous run, without a tolerance, for all components, and modes 1 and 2 with
each other.
