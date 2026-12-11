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
- Prints a summary of how many runs finished as expected (exit code matches),
  lists the models with an unexpected exit code, and how many show no
  differences to the expected results.

CLI options:

- `-m`, `--model <name>`: Select model(s) explicitly (repeatable).
- `-l`, `--list {all,long,medium,short}`: Predefined model set (default: `short`).
- `--shetran-exe <path>`: Path to SHETRAN executable (default from settings).
- `--skip-simulation`: Skip running SHETRAN.
- `--skip-comparison`: Skip file comparison.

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

## Timestep-Control Examples

The `timestep-*` models each reproduce one finding of
`docs/time_control/overview_current.md`. Each has a `Readme.md` with the
exact changes from its base model and the expected signature. They are in the
`short` list.

| Model | Base | Observation | Expected exit code |
|:------|:-----|:------------|:-------------------|
| `timestep-hotstart-rain-continuous` | `Cobres1D` | 10: reference run, writes the hot file | 0 |
| `timestep-hotstart-rain-restart` | `Cobres1D` | 10: first hotstart step gets extra rain | 0 |
| `timestep-hotstart-rain-restart-fatal` | `Cobres1D` | 10: offset `PMAX` cut gives error 1025 | 1 |
| `timestep-hotstart-ocflag-continuous` | `foston100m` | 11: reference run, writes the hot file (≈2 min) | 0 |
| `timestep-hotstart-ocflag-restart` | `foston100m` | 11: hotstart drops a pending OC step reduction | 0 |
| `timestep-snow-ta-missing` | `Slapton-1D-1year-nitrate` | 12: no temperature files, snow cap never triggers | 0 |
| `timestep-snow-ta-warm` | `Slapton-1D-1year-nitrate` | 12/13: reference, +5 °C | 0 |
| `timestep-snow-ta-cold` | `Slapton-1D-1year-nitrate` | 12/13: reference, −7.5 °C | 0 |
| `timestep-snow-ta-cold-nitrate` | `Slapton-1D-1year-nitrate` | 13: nitrate component sets `TA` = 10 °C | 0 |
| `timestep-snow-slug-limit` | `Slapton-1D-1year-nitrate` | 16: small steps overflow the meltwater slug store | 255 |

The restart models use a hot file that is committed in their `model/`
directory. It holds one dump record taken from the corresponding continuous
model's `compute/` output; the continuous model's `Readme.md` shows how to
regenerate it.

## Model Selection Lists

The `short`, `medium`, and `long` sets are defined in `_methods/settings.py`.
Those lists are currently curated manually and can be adjusted depending on runtime expectations.

## Comparison Tolerances and Limits

In `_methods/settings.py`:

- `tolerance_numeric`: tolerance for numeric/HDF5 comparisons.
- `tolerance_table`: tolerance for table comparisons.
- `files_too_large_threshold_*`: skip thresholds to avoid expensive comparisons for very large files.

If a file exceeds size thresholds, it is marked as too large to compare in summary outputs.
