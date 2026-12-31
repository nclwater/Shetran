# Unit tests

The test programs are independent of each other and are built when `SHETRAN_BUILD_TESTS=ON`. Each has a section below.
One test, `zq_flap.model`, runs SHETRAN itself.
The target `shetran_tests` builds all of them; `--test` of the build scripts
builds it and runs `ctest`. A new test program must be added to this target at
the end of `test/CMakeLists.txt`.

# Visualisation parser tests

Status: implemented.

The implementation plan is in
[`docs/problems/modernise_vis_read.md`](../docs/problems/modernise_vis_read.md).

## Scope

These tests cover the parser behind `R_C`, `R_I`, and `R_R`, plus the
`COPY`/`strip` preprocessing path in
`src/visualisation/visualisation_read.f90`.

The principal regression is a non-advancing character read that can fail to
move to the next Fortran record. The replacement parser reads complete
records and maintains its token position in memory. Tests assert both
correct values and forward progress at record boundaries and EOF.

The repository call graph uses this parser only for visualisation plans.
Other model files are not production inputs to `R_I` or `R_R`. Numeric forms
found in those files may be included as explicit grammar-extension cases,
but they will be labelled as synthetic parser inputs.

## Suites

`visualisation_read.unit` uses small fixtures under
`test/visualisation_read/data` to test:

- token progression within and across records;
- blank records, EOF, and a final record without a newline;
- keywords, fixed-length character results, and character-by-character
  masks;
- accepted and rejected integer and real tokens;
- conversion overflow and useful diagnostics;
- comment removal, separator splitting, title validation, and invalid input
  in `strip`;
- long records and bounds-sensitive failure paths.

`visualisation_read.examples` discovers visualisation plans under
`examples/<name>/model`, excluding example names beginning with `_`. It:

- copy each plan into a build-tree fixture directory;
- run the production `COPY`/`strip` path on the copy;
- scan the complete token stream;
- assert parser-position progress after every token;
- require clean EOF and a final `stop` token;
- exercise selected typed time, list, layer, mask-bound, and mask-row
  sequences.

Tests must not modify files under `examples/` or create parser temporaries in
the source tree.

## Test structure

The target is one executable, `visualisation_read_tests`, with a
command-line suite selector. It uses the shared assertion support described
under *Shared assertion support*. No external test framework is required.

Test module files, generated fixtures, temporary files, and output belong in
the selected CMake build directory.

## Running

Run the complete test flow on Linux with:

```sh
./build.sh --clean -t Debug -c gfortran --test
./build.sh --clean -t Debug -c ifx --test
```

Run a configured build directly with:

```sh
ctest --test-dir build --output-on-failure
ctest --test-dir build -R '^visualisation_read\.unit$' --output-on-failure
ctest --test-dir build -R '^visualisation_read\.examples$' --output-on-failure
ctest --test-dir build -R '^oc_row_width\.unit$' --output-on-failure
ctest --test-dir build -R '^input_series\.unit$' --output-on-failure
ctest --test-dir build -R '^time_control\.' --output-on-failure
ctest --test-dir build -R '^zq_' --output-on-failure
```

On Windows with Intel Fortran:

```bat
build.bat --clean -t Debug --test
```

Debug test targets must enable bounds and runtime checking. Release tests
must also be run before completion to catch configuration-dependent behavior.

# OC row width

Status: implemented.

`oc_row_width.unit` covers `MAX_ACTIVE_ROW_WIDTH` in
`src/modules/oc_row_width.f90`, which derives the widest active row of the
open-channel solver from the `NROWST` row-start pointers built by
`OCIND`. That value sizes the `OCSIM` workspace, so an off-by-one there
would either overrun the solver matrices or silently over-allocate them.

The suite asserts:

- degenerate input (no rows, one pointer, decreasing pointers) yields zero
  rather than a negative or spurious size;
- empty rows never raise the maximum;
- the widest row is found in the first, an interior, or the last position,
  the last case depending on the end-of-last-row marker `NROWST(NY+1)`; and
- agreement with the running maximum `OCIND` carried inline before the
  derivation was extracted, over several synthetic row patterns.

The module under test depends on nothing else, so the executable links only
that file and the shared assertion support; no model state or input files
are required.

# Levels in lakes

`lake_levels.unit` covers `OCQGRD` and the drowned weir of `OCQBNK` in `src/overland_channel/OCmod2.f90` for nearly equal
levels. It asserts for both:

- the flow is C·√Δz in both directions, also around the limit of 4 mm, and the two elements balance;
- below the limit, the derivatives are those of the secant, Q/Δz, and those of the tangent above it; and
- a lake, the link at its outlet and a table, computed with 400 linearised steps and the correction of `OCFIX`: no step has
  uphill flow, `OCFIX` changes nothing, and the discharge is that of the table. With the tangent, all steps have uphill
  flow, and the discharge is 30 % too high.

# Tables with two axes

`table2d.unit` covers `src/util/mod_table2d.f90`: value and slopes at the nodes, on borders between cells, inside, and
above one or both ends, with the slopes compared with differences; 2 × 2 cells; equal rows; a table where the value falls
above its end; the nine combinations of the order settings; and files with wrong counts, a tab, text, no content, line ends
from Windows and a line of 20 000 characters. It also reads the eight tables in `test/zq_input/data/zq_tables/`.

`strict_number.unit` covers `src/util/mod_strict_number.f90`: which texts are a number, for example not `96,5`, `3x8` or
`3*2`.

# Input files with fields

`field_rules.unit` covers the completeness check in `src/util/mod_field_rules.f90`: required, optional and alternative
fields, with none, one or two fields of a group; two groups after `add_rules`; empty rules and an empty list; names of the
greatest length; a field that is added twice; and three versions of an invented format, of which the right one is found.

`yaml.unit` covers the reader in `src/util/mod_yaml.f90`. The files in `test/yaml/data/` and the sample in
`test/zq_input/data/` must give the same tree as PyYAML. The expected trees (`*.tree`) are written by
`test/yaml/make_fixtures.py`, so the test itself needs no Python. The other cases are written by the test: repeated fields
on every level, wrong indentation to the left and to the right, tabs, quotes, brackets, `a: b: c`, long lines, an empty
file, and numbers such as `96,5`.

# ZQ connections

`zq_gate.unit` covers one gate, `src/overland_channel/zq/mod_zq_gate.f90`: length of a movement for different steps, the
mean opening of a step in which it ends, a new goal during a movement, the choice of the state with all kinds of
`value_return`, a value exactly at a threshold, both orders of the openings, one state, the discharge between two
tables, saving and restoring, and a restart with edited states.

`zq_connection.unit` covers the discharge between two elements, `src/overland_channel/zq/mod_zq_connection.f90`:

- all modes with the source higher, equal and lower;
- the discharge is continuous over equal levels, and the slopes agree with differences;
- a small element behind a table that rises steeply down its columns: its level never moves against the sum of its flows.
  Without the limit of the slope it does; and
- two basins with an inflow that changes sides every 12 h, computed with linearised steps like those of the solver. The
  discharge hardly depends on the width of the transition at equal levels. Without a transition it does.

`zq_input.unit` covers the reader of the connection file, `src/overland_channel/zq/mod_zq_input.f90`. The files in
`test/zq_input/data/` are the sample `zq_sample.yaml` with its tables, valid variants of it, and files with errors
(`x_*.yaml`), written by `test/zq_input/make_fixtures.py`. For each file with errors, the messages are asserted. More cases
are written by the test: several errors in one file, faulty tables, and tables in another folder, with `/` and `\`.
To see the messages for a file: `zq_input_tests show <file>`.

`zq_watch.unit` covers `src/overland_channel/zq/mod_zq_watch.f90`: when a gate that goes back and forth is reported (9 and
10 reversals, pauses of 2 and 3 checks, steady movement in one direction, only one warning), and the time of the movements.

`zq_network.*` covers `src/overland_channel/zq/mod_zq_network.f90` in a model of 7 links and 2 grid cells without a solver. The
test sets the levels and flows. The module keeps its state, so each case is a test of its own; the case is the argument of the
executable.

| Case | Asserts |
|:-----|:--------|
| `flows` | Connections at the faces; flows and slopes with the source or the target as first element; a flow that turns within the step is limited to the table for its new direction (closed, 1/100, or larger than the flow), only once per step, and not with `symmetric` |
| `checks` | Start at 05:30: daily check at 12:00 and one every 2 h; the checked discharge is the sum of the outflows; limit of the step during a movement; a repeated step uses the discharge before it |
| `tmax` | `TMAX` becomes the largest common divisor of the intervals below it |
| `errors_model`, `errors_times` | Connections that do not fit the model, and times of checks that do not fit `TMAX`, stop with 1083 and 1085 |
| `messages` | The log files of these two have each expected message once, and no other |
| `other_hotstart` | A hotstart file with another target stops with 1080 |

`zq_flap.model` runs the example `zq-flap` with the SHETRAN executable of the same build: no step has flow back through the closed
flap, and no volume is lost when it closes. It takes 3 s (Release) to 15 s (Debug). The run is in `test/zq_flap/` of the build directory.

# Input series

Status: implemented.

`input_series.unit` covers `TERPO1` in `src/util/utilsmod.f90`, which interpolates
in the vegetation tables. The suite asserts:

- interpolation in a table with uneven intervals, also if one step passes several
  rows; and
- the last value of a table holds after its last row, also in a table with one
  row.

# Time control

Status: implemented.

`time_control.*` covers `src/util/mod_time_control.f90`, which holds the length
of the time step and the simulation clock. The module keeps its state, so each
case is a test of its own; the case is the argument of the executable. Results
are compared exactly.

| Case | Asserts |
|:-----|:--------|
| `growth` | First step is `TMAX`; after repeats the step doubles after the waiting time, on its grid, up to `TMAX` |
| `soft_start` | Longest steps below the limit of the soft start up to `NSTEP` = 102, none afterwards |
| `melt` | 0.5 h while snow can melt |
| `shorten` | Shorter step for the rain; the waiting time goes on while the rain keeps the step short |
| `blocks` | Exact ends of the blocks, also for `TMAX` = 0.29 h; shorter last block; no block for a tiny rest |
| `dates` | The end of the run and the time of a date are whole hours, although the difference of the hour counts is slightly smaller or larger |
| `repeats` | A failed step goes back to its start with half the length; the next steps wait before they double; the largest reported value counts |
| `doubling` | Low computed values allow the step to double without the waiting time, up to the limit of each value, but not shortly after a repeat and not with `PALFA` = 0 |
| `no_solution` | A step that fails at its shortest length stops with error 1073 |
| `undo` | A half step that is undone changes neither the clock nor the later steps |
| `hotstart` | Old file: clock and step continue, the soft start is off, the first block ends at a multiple of `TMAX` |
| `restart` | Within a block: the same steps as the first run; a new block if `TMAX` has changed |
| `clock` | Order in which `TIMEUZ`, `UZNOW` and `OCNOW` move; end of the run |
| `step_limit` | A limit from the caller, also in the middle of a block and together with that for melting snow |
| `reduced_tmax` | `TMAX` divided by 2, 3 and 60: all ends of the old blocks remain, also if the run starts later (hotstart mode 2) |
| `multiples` | Which times are the end of a block, for `TMAX` = 0.29, 0.333, 1/3, 0.9 and 2 h |
| `late_limit`, `commit_twice`, `late_tmax` | A call outside the sequence stops with error 1071 |
| `invalid_step` | A step below 5·10⁻⁵ h stops with error 1025 |
| `warnings` | Unusual values of `PALFA` give warning 1072, usual ones do not |
| `tmax_zero`, `tmax_large`, `pmax_zero`, `palfa_negative` | Invalid settings stop with error 1070 |
| `window` | An end that is not after the start stops with error 1070 |

No example reaches the case `no_solution`.

# Time series

Status: implemented.

`time_series.*` covers `src/util/mod_time_series.f90`, which reads the met files and the boundary series.
The series are written to scratch files, so no input files are required. The case
is the argument of the executable; all cases but `all` must stop the program with
the given error.

| Case | Asserts |
|:-----|:--------|
| `all` | Sum within one record, over several and up to a boundary; the same interval asked twice, the second time shorter; growth of the buffer; value at a time, also at a boundary with a rounding error; move to a time inside a record; overshoot of the last step and a rounded end of the run; a record over several lines, blank lines, text after the last value; a missing value that is not needed; dated files, also with long lines or without a final line break; blank lines at the end; gaps and early stamps for rain, PE and temperature; a start inside a record or in a gap; regular but rounded stamps (daily, 1, 5 and 20 minutes) without a warning and with the exact depth; a layout with a reader of its own; boundary series: average flux and interpolated head, also over several records, in the overshoot of the last step, with a record before the start of the run and after a restart |
| `too_short` | The file ends before the run: 1075 |
| `missing_value` | The run needs a record with a missing value: 1075 |
| `flux_too_short`, `head_too_short` | A boundary series ends before the run: 1045 (the code is an argument) |
| `flux_missing_value` | The first record of a flux has no value: 1075 |
| `unreadable`, `dated_few_values` | Text or too few values: 24 |
| `dated_before_run` | The file ends before the start of the run: 1075 |
| `dated_late`, `dated_end_of_interval` | The file starts after the run: 1079 |
| `dated_long_name` | The same with a long file name in the message: 1079 |
| `dated_not_increasing` | A time stamp is not later than the one before: 1079 |
| `dated_blank_line` | A blank line before a record of a dated file: 24 |

# State store tests

`state_store.*` covers `src/util/mod_state_store.f90`, which writes and reads the hotstart file. The dumps are written
by the tests, so no input files are required. The case is the argument of the executable; all cases but `all` must stop
the program with error 1080 (dump) or 1071 (copy in memory).

| Case | Asserts |
|:-----|:--------|
| `all` | Integer, logical and real items, scalar to rank 3, come back without a change, also the largest and smallest numbers, −0 and 20000 random values over the range of the exponent; text of a dump, repeated values, length of the lines; an array without elements; a missing item keeps its value and is listed; items in another order; several dumps in a file, the last one not complete; dumps of the format before version 2 and a first line that cannot be read; writing after the dump that was read; a copy in memory comes back without a change, more than once, and a second one replaces it |
| `wrong_shape`, `wrong_type` | An item with another shape or type than the variable |
| `damaged` | An item with too few values |
| `list_longer`, `list_shorter` | Restoring more or fewer items than were saved |

# Message tests

`messages.*` covers the messages that `src/util/mod_error.f90` can hold until a time step is accepted.

| Case | Asserts |
|:-----|:--------|
| `all` | Held messages are printed later, once, in their order and with their own time; dropped ones do not appear |
| `counters` | The summary counts printed messages only |
| `fatal` | A fatal error prints the held messages first |

# Undoing a time step

With the environment variable `SHETRAN_TEST_UNDO=1`, SHETRAN computes and undoes a step of half the length before every
step. The results must be identical to those of a normal run. A difference shows a variable that is missing in a `*_state`
routine:

```bash
SHETRAN_TEST_UNDO=1 build/release/bin/shetran -f rundata_cob.txt
```

# Discharge through the ZQ connections

With the environment variable `SHETRAN_TEST_ZQ=1`, SHETRAN writes `zq_test.csv`: for each accepted step and each connection the
levels, the applied discharge, and the discharge of the table at the levels of the end of the step.
`examples/check_zq_connections.py` compares the last two, and two runs with each other.

# Shared assertion support

`test/support` holds the assertion code used by every test executable, split
so that each file covers one concern:

| File | Module | Contents |
|:-----|:-------|:---------|
| `test_support_core.f90` | `test_support_core` | Assertion and failure counters, `assert_true`, and `finish_tests`. |
| `test_support_integer.f90` | `test_support_integer` | `assert_equal_integer`. |
| `test_support_character.f90` | `test_support_character` | `assert_equal_character`. |
| `test_support_real.f90` | `test_support_real` | `assert_close_real`, with its documented relative/absolute tolerance. |
| `shetran_test_support.f90` | `shetran_test_support` | Facade re-exporting all of the above. |

Test programs use the facade, so a new assertion type does not require every
suite to add a `USE` statement. The type-specific modules formulate their
diagnostic and delegate the pass/fail decision to `assert_true`, which keeps
counting and exit status identical across suites.

The counters are module variables, so each test executable has its own
independent set; the sources are listed in `SHETRAN_TEST_SUPPORT_SOURCES` and
compiled into every test target.
