# Example and Test Models

This directory contains SHETRAN example models that are used for:

- Functional coverage of model features.
- Regression testing between SHETRAN versions/builds.

The expected output files are not stored in Git because they are usually large.
You generate them locally and then compare fresh runs against them.

## Directory Layout Per Model

Each model has its own subdirectory (for example, `Cobres/`), containing:

- `model/`: input files used to run SHETRAN.
- `compute/`: simulation run directory created/refreshed by scripts. The
  console output of the run is saved there as `shetran_stdout.log`.
- `output_should/`: expected output baseline.
- `diff_delta/`: detailed comparison output for detected differences.

Only `model/` (and usually a `Readme.md` describing the model) is expected to
exist initially.

## Expected Exit Codes

Most models are expected to finish with exit code 0. Models that reproduce a
known failure are listed in `expected_exit_codes` in `_methods/settings.py`,
with the exit code they are expected to stop with (for example 1 for a fatal
SHETRAN error, 255 for `ERR_STOP(255)`). For all scripts:

- a run counts as *finished as expected* if its exit code matches the expected
  one. The outputs it wrote (possibly partial) are copied or compared as usual;
- any other exit code (including 0 for a model that is expected to fail) is
  reported as unexpected.

## Prerequisites

Run commands from this `examples/` directory.

- A built SHETRAN executable (`shetran` on Linux/macOS, `shetran.exe` on Windows).
- Python 3 with required packages used by these scripts:
  - `pandas`, `numpy`, `h5py`, `matplotlib`, `tqdm`

Example install:

```bash
pip install pandas numpy h5py matplotlib tqdm
```

## Recommended Workflow

1. Create or refresh baseline outputs:

   ```bash
   python setup_results_check.py --use-release-exe
   ```

2. Run consistency checks against that baseline:

   ```bash
   python check_results_consistency.py
   ```

3. If needed, clean generated data:

   ```bash
   python cleanup.py
   ```

## Script Overview

### `setup_results_check.py`

Runs selected models and copies `output_*` files from `compute/` to `output_should/`.

Important behavior:

- Requires exactly one executable selection:
  - `-e/--exe <path>` or
  - `--use-release-exe` (uses `_methods/settings.py` default).
- `-m/--model` can be repeated and overrides `-l/--list`.
- Model list defaults to `short`.
- Stops at the first model whose exit code differs from the expected one.
- Writes runtime summary to `setup_overview.csv`.

CLI options:

- `-m`, `--model <name>`: Select model(s) explicitly (repeatable).
- `-l`, `--list {all,long,medium,short}`: Predefined model set (default: `short`).
- `-e`, `--exe <path>`: Path to SHETRAN executable.
- `--use-release-exe`: Use default executable from settings.

Examples:

```bash
python setup_results_check.py --use-release-exe
python setup_results_check.py -l medium --use-release-exe
python setup_results_check.py -m Cobres -m dunsop -e ../build/release/bin/shetran
```

### `check_results_consistency.py`

Runs simulations and/or compares `compute/` outputs with `output_should/`.

Important behavior:

- `-m/--model` can be repeated and overrides `-l/--list`.
- Default model list is `short`.
- By default does both simulation and comparison.
- `--skip-simulation` performs comparison only.
- `--skip-comparison` performs simulation only.
- Writes per-model summary to `<model>/comparison_results.csv`.
- Writes overall summary to `comparison_overview.csv`.
- Models whose exit code differs from the expected one (see above) are
  reported and not compared; the remaining models still run.
- `output_*` files produced but missing from `output_should/` count as a difference.
- `comparison_overview.csv` contains the run time (`sim_duration` in s, wall
  clock) and the exit code of each model that was run, also if the exit code
  is not the expected one. Run times are only comparable if nothing else runs
  at the same time.
- Prints a summary of how many runs finished as expected (exit code matches),
  lists the models with an unexpected exit code, and how many show no
  differences to the expected results.

CLI options:

- `-m`, `--model <name>`: Select model(s) explicitly (repeatable).
- `-l`, `--list {all,long,medium,short}`: Predefined model set (default: `short`).
- `--shetran-exe <path>`: Path to SHETRAN executable (default from settings).
- `--skip-simulation`: Skip running SHETRAN.
- `--skip-comparison`: Skip file comparison.
- `--exact`: Compare without tolerances, to tell "identical" from "within
  tolerance":
  - text and CSV files byte by byte. Only the line with the run directory in the
    PRI file is ignored, because it is the only one that differs between runs
    of the same build;
  - HDF5 files dataset by dataset (type, shape, every value; NaN equals NaN). The
    files themselves always differ, because HDF5 stores creation times;
  - missing or additional files and datasets count as a difference;
  - no size limits;
  - `diff_delta/` lists the first differing lines of text files;
    `comparison_results.csv` gives the largest absolute difference per HDF5
    dataset. For plots and metrics, run without `--exact`.

Generated comparison details in `<model>/diff_delta/`:

- Table files: per-column delta CSV and plots.
- Text files: unified diff text output.
- HDF5 files: dataset-level delta tables and plots (where applicable).

Metrics in `comparison_results.csv` (defined in `_methods/metrics.py`), with the
expected results as reference O and the new results as simulation S:

| Column | Definition | Unit |
|:-------|:-----------|:-----|
| `abs_max_difference`, `abs_mean_difference` | max / mean of \|S − O\| | data unit |
| `perc_max_difference`, `perc_mean_difference` | max / mean of 100·\|S − O\|/\|O\| (O ≠ 0) | % |
| `RMSE` | √mean((S − O)²) | data unit |
| `MAE` | mean \|S − O\| | data unit |
| `MAPE` | 100·mean(\|S − O\|/\|O\|), O ≠ 0 | % |
| `PBIAS` | 100·Σ(O − S)/ΣO; positive = underestimation (Moriasi et al., 2007) | % |
| `NSE` | 1 − Σ(S − O)²/Σ(O − Ō)² (Nash & Sutcliffe, 1970) | – |
| `R²` | squared Pearson correlation of O and S (Legates & McCabe, 1999) | – |
| `KGE` | 1 − √((r − 1)² + (σ_S/σ_O − 1)² + (μ_S/μ_O − 1)²) (Gupta et al., 2009) | – |

NSE, R² and KGE are only reported for timeseries (tables and 1D HDF5
datasets). Delta CSVs contain `diff_abs` = S − O and `diff_pct` = 100·(S − O)/\|O\|.

### `update_should_results.py`

Copies current `compute/` outputs into `output_should/` for selected models.
Use this only when you intentionally accept new outputs as the new baseline.

Important behavior:

- Can optionally run simulations first with `--run-simulation`.
- Models whose exit code differs from the expected one (see above) are
  reported and not copied.
- Before copying, `compute/` is compared against the existing `output_should/`
  (same logic as `check_results_consistency.py`, details in `diff_delta/`).
- Prints a summary of how many runs finished as expected (exit code matches)
  and how many show no differences to the expected results.
- An overview `update_results_overview.csv` (expected and actual exit code,
  runtime, comparison result per model) is written.

CLI options:

- `-m`, `--model <name>`: Select model(s) explicitly (repeatable).
- `-l`, `--list {all,long,medium,short}`: Predefined model set (default: `short`).
- `--run-simulation`: Re-run selected models before copying.
- `--shetran-exe <path>`: Path to SHETRAN executable.

### `cleanup.py`

Removes generated directories and generated overview files.

Default behavior:

- Removes `compute/` and `diff_delta/` for selected models.
- Keeps `output_should/` unless explicitly requested.

CLI options:

- `-m`, `--model <name>`: Select model(s) explicitly (repeatable).
- `-l`, `--list {all,long,medium,short}`: Predefined model set (default: `all`).
- `--remove-expected-results`: Also remove `output_should/`.

### `check_timestep_findings.py`

Checks whether the timestep-control findings of
`docs/time_control/overview_current.md` (section 9) still reproduce. It reads
the `compute/` outputs of the `timestep-*` models (see below) and prints one of
`REPRODUCED`, `NOT REPRODUCED`, `PRECONDITION NOT MET` (the example no longer
sets up the situation, e.g. after an input change) or `NOT RUN` (outputs
missing) per finding, with the numbers behind it. After a fix, the status of
the corresponding finding should change to `NOT REPRODUCED`.

CLI options:

- `-f`, `--finding <name>`: Finding to check (repeatable, default: all).
- `--run`: Run the required models first (with their expected exit codes).
- `--shetran-exe <path>`: Path to SHETRAN executable (used with `--run`).

Examples:

```bash
python check_timestep_findings.py --run
python check_timestep_findings.py -f 11-hotstart-ocflag
```

### `check_changes_findings.py`

Same as `check_timestep_findings.py`, for the results-changing findings of
`docs/code_analysis/_changes_results.md` (code reviews and the snow
analysis). It reads the `compute/` outputs of the `change-*` models, the new
`timestep-snow-*` models, and `Cobres1D`. Where a finding has no invariant
(for example "two identical contaminants give the same result"), the check
compares with the value measured for the current code. The models' Readmes
give those values.

Same CLI options (`-f`, `--run`, `--shetran-exe`). Examples:

```bash
python check_changes_findings.py --run
python check_changes_findings.py -f cm-history -f zq-derivative
```

### `check_hotstart.py`

Checks that a run restarted from a hotstart file equals the continuous run. For
each case it runs a copy of an example that writes dumps, restarts it from some of
them, and compares all later dumps, the text output and the visualisation file,
without a tolerance. A
difference means that a variable is missing in the hotstart file, or that an input
file is not at the right position. The case `initial-state` starts two new runs from
one dump (modes 1 and 2) and compares them. The runs are in `_check_hotstart/`; the model
directories do not change.

CLI options:

- `-c`, `--case <name>`: Case to run (repeatable, default: all).
- `-m`, `--model <name>`: Run another model instead, with `-i` (hours between dumps),
  `-t` (restart times in hours) and `--without` (components to switch off).
- `-j`, `--jobs <n>`: Runs at the same time (default: 4).
- `-e`, `--shetran-exe <path>`: Path to SHETRAN executable.

Exit code 0 if all tests pass. The cases take about 3 minutes, most of it in
`repeat`; the others take a few seconds each (`banks` about one minute).

```bash
python check_hotstart.py
python check_hotstart.py -m Cobres1D -i 100 -t 100 300
```

## Timestep-Control Examples

The `timestep-*` models each reproduce one finding of
`docs/time_control/overview_current.md`. Each has a `Readme.md` with the
exact changes from its base model and the expected signature. They are in the
`short` list.

| Model | Base | Observation | Expected exit code |
|:------|:-----|:------------|:-------------------|
| `timestep-hotstart-rain-continuous` | `Cobres1D` | 10: reference run, writes a hot file | 0 |
| `timestep-hotstart-rain-restart` | `Cobres1D` | 10 (fixed): rain in the first step after a hotstart | 0 |
| `timestep-hotstart-rain-restart-fatal` | `Cobres1D` | 10 (fixed): `PMAX` limit in the first step after a hotstart | 0 |
| `timestep-hotstart-ocflag-continuous` | `foston100m` | 11 (fixed): a failed overland/channel step is repeated; writes a hot file (≈1 min) | 0 |
| `timestep-hotstart-ocflag-restart` | `foston100m` | 11 (fixed): restart from a hot file in the old format | 0 |
| `timestep-hotstart-well` | `Cobres1D` | Irrigation from a well, for `check_hotstart.py` | 0 |
| `timestep-hotstart-sluice` | `change-zq-derivative` | Gate that changes its state every day, for `check_hotstart.py` | 0 |
| `timestep-hotstart-initial-write` | `change-met-date-gap-ref` | Spin-up run that writes a dump with snow | 0 |
| `timestep-hotstart-initial-date` | `change-met-date-gap-ref` | The dump as initial state at a date (mode 2) | 0 |
| `timestep-hotstart-initial-start` | `change-met-date-gap-ref` | The dump as initial state at the start of a run (mode 1) | 0 |
| `timestep-snow-ta-missing` | `Slapton-1D-1year-nitrate` | 12 (fixed): snow without temperature files is a fatal error | 1 |
| `timestep-snow-ta-warm` | `Slapton-1D-1year-nitrate` | 12/13: reference, +5 °C | 0 |
| `timestep-snow-ta-cold` | `Slapton-1D-1year-nitrate` | 12/13: reference, −7.5 °C | 0 |
| `timestep-snow-ta-cold-nitrate` | `Slapton-1D-1year-nitrate` | 13 (fixed): the nitrate component must not change `TA` | 0 |
| `timestep-snow-slug-limit` | `Slapton-1D-1year-nitrate` | 16: small steps overflow the meltwater slug store | 1 |

The `-restart` models use a hot file that is committed in their `model/`
directory. These files have the format before version 2, so the models test that
old files can still be read. Only an executable from before commit 4.3 of
`docs/time_control/work_plan01/` can write them again. Exact restarts with the current
format are tested by `check_hotstart.py`.


## Results-Changing Findings Examples

The `change-*` models and the snow models below each reproduce one finding
of `docs/code_analysis/_changes_results.md`. They are small (≤ 112 kB of
input, ≤ 30 s run time each) and are in the `short` list. Each has a
`Readme.md` with the exact changes from its base model and the expected
signature, with and without the fix.

| Model | Base | Finding | Expected exit code |
|:------|:-----|:--------|:-------------------|
| `timestep-snow-stale-eruz` | `timestep-snow-ta-warm` | F9 (fixed): root extraction on cold days | 0 |
| `timestep-snow-stale-pnet` | `timestep-snow-ta-warm` | F9 (fixed): net rain on cold days | 0 |
| `timestep-snow-et-snowfree` | `timestep-snow-ta-warm` | D7: no ET at −2 °C on snow-free ground | 0 |
| `timestep-snow-eb-thin-1h` | `timestep-snow-ta-warm` | F3 (fixed): melt of a thin pack must not depend on the step (with `-002h`) | 0 |
| `timestep-snow-eb-thin-002h` | `timestep-snow-ta-warm` | F3: as above, `TMAX` 0.02 h | 0 |
| `timestep-snow-eb-calm` | `timestep-snow-ta-warm` | F10: calm hour gives a NaN pack, fatal error | 1 |
| `timestep-snow-eb-bmetal` | `timestep-snow-ta-cold` | F10 (fixed): energy budget in `BMETAL` mode is a fatal error | 1 |
| `timestep-snow-eb-vapour` | `timestep-snow-ta-warm` | F12: vapour flux units; F4 (fixed): evaporation from snow in the balance | 0 |
| `timestep-snow-eb-condensation` | `timestep-snow-ta-warm` | smmod C6: condensation mass dropped (with F12) | 0 |
| `timestep-snow-nitrate-fullmet` | `timestep-snow-ta-cold-nitrate` | F2 (fixed): nitrate must not change `TA` in full-met mode | 0 |
| `timestep-snow-rain-slugs` | `timestep-snow-ta-warm` | F7: rain on a 3 m pack overflows the slug store | 1 |
| `timestep-snow-hotstart-write` | `timestep-snow-ta-warm` | F11: reference, writes the hot file | 0 |
| `timestep-snow-hotstart-transit` | `timestep-snow-ta-warm` | F11 (fixed): restart with water in transit in the snow | 0 |
| `change-cm-history` | `Aire_at_Kildwick_Bridge-AllOptions-withdates` | CMmod 1.3 (fixed): two identical contaminants must agree | 0 |
| `change-cm-freundlich` | `Aire_at_Kildwick_Bridge-AllOptions-withdates` | CMmod 1.14: wrong `FCPSW1` index | 0 |
| `change-cm-freundlich-nan` | `Aire_at_Kildwick_Bridge-AllOptions-withdates` | N1: Freundlich exponent < 1 gives NaN | 0 |
| `change-sy-boundary` | `Aire_at_Kildwick_Bridge-AllOptions-withdates` | SYmod 1.1 (fixed): boundary sediment inflow is a fatal error | 1 |
| `change-sy-boundary-zero` | `Aire_at_Kildwick_Bridge-AllOptions-withdates` | SYmod 1.1: reference, zero inflow | 0 |
| `change-et-no-roots` | `Cobres1D` | ETmod C2: soil evaporation stale without roots | 0 |
| `change-met-vegetation` | `Slapton-1D-1year-nitrate` | rest 1.7 (fixed): vegetation tables in full-met mode are updated in every step | 0 |
| `change-veg-end-early` | `change-met-vegetation` | Vegetation tables that end before the run are a fatal error | 1 |
| `change-vs-spring-applied` | `Cobres` | Water of springs goes to the target elements (`VS13c`) | 0 |
| `change-vs-spring-lost` | `change-vs-spring-applied` | Reference, default: the water of springs is lost | 0 |
| `change-vs-boundary-no-effect` | `Cobres1D` | Head gradient and free drainage have no effect (warning 1082) | 0 |
| `change-mn-two-additions` | `Slapton-1D-1year-nitrate` | N1 (fixed): two nitrate additions in one step, one before the start | 0 |
| `change-mn-canopy-end` | `Slapton-1D-1year-nitrate` | N2 (fixed): the last value of the nitrate canopy table holds | 0 |
| `change-met-bad-record` | `Slapton-1D-1year-nitrate` | rest 1.4 (fixed): unreadable MED record is a fatal error | 1 |
| `change-met-bad-record-ref` | `Slapton-1D-1year-nitrate` | rest 1.4: reference | 0 |
| `change-met-date-gap` | `Cobres1D` | rest 1.5 (fixed): gap in dated met files | 0 |
| `change-met-date-gap-ref` | `change-met-date-gap` | Reference: the missing records are written out | 0 |
| `change-met-end-exact` | `Cobres1D` | Series that end exactly with the run are accepted; dates give exact times | 0 |
| `change-boundary-early-record` | `change-sy-boundary-zero` | Boundary record before the start of the run has no effect | 0 |
| `change-met-end-early` | `Cobres1D` | Rain series that ends before the run is a fatal error | 1 |
| `change-met-blank-line` | `Cobres1D` | rest 1.6 (fixed): blank last line of a dated file | 0 |
| `change-zq-derivative` | `reservoir-ZQmodule-example` | ocmod2 A6 (fixed): constant ZQ derivative | 0 |
| `change-zq-interpolation` | `reservoir-ZQmodule-example` | ocmod2 A6 (fixed): ZQ table used without interpolation | 0 |
| `change-zq-above-table` | `change-zq-derivative` | N2 (fixed): above its end, a ZQ table is continued as a straight line, warning 1087 | 0 |

The hot file of `timestep-snow-hotstart-transit` is committed in its
`model/` directory. It comes from `timestep-snow-hotstart-write` and has the old format.

## ZQ Connection Examples

The `zq-*` models test the connections of
[`mod_zq_network`](../src/overland_channel/zq/mod_zq_network.f90). They are in the `short` list.

| Model | Base | Content | Expected exit code |
|:------|:-----|:--------|:-------------------|
| `zq-link-to-link` | `Aire_at_Kildwick_Bridge-simple` | A table in the place of the channel flow: the results are those of the base model | 0 |
| `zq-reversing-flow` | `change-zq-derivative` | Flow in both directions, and a gate that moves every day. Also for `check_hotstart.py` | 0 |
| `zq-flap` | `zq-reversing-flow` | One definition for each direction: a flap, and two independent gates. Also for `check_hotstart.py` and the unit tests | 0 |
| `zq-short-interval` | `change-zq-derivative` | A check every 900 s: `TMAX` is reduced from 1 to 0.25 h, warning 1085 | 0 |
| `zq-discharge-check` | `change-zq-derivative` | An outlet that depends on the discharge of another link. Also for `check_hotstart.py` | 0 |
| `zq-back-and-forth` | `change-zq-derivative` | A gate that reacts to its own effect: warning 1086 | 0 |
| `zq-drowned-outlet` | `change-zq-derivative` | An outlet that drowns: the level of the target selects one of 9 tables | 0 |
| `zq-faulty-input` | `change-zq-derivative` | Five errors in the connection file, all listed: errors 1083 and 1085 | 1 |

## Model Selection Lists

The `short`, `medium`, and `long` sets are defined in `_methods/settings.py`.
Those lists are currently curated manually and can be adjusted depending on runtime expectations.

## Comparison Tolerances and Limits

In `_methods/settings.py`:

- `tolerance_numeric`: tolerance for numeric/HDF5 comparisons.
- `tolerance_table`: tolerance for table comparisons.
- `files_too_large_threshold_*`: skip thresholds to avoid expensive comparisons for very large files.

If a file exceeds size thresholds, it is marked as too large to compare in summary outputs.
