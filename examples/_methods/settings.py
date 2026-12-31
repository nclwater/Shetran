#
# Variables and settings used for example model runs & comparisons
#

import os

_METHODS_DIR = os.path.dirname(os.path.abspath(__file__))
_EXAMPLES_DIR = os.path.dirname(_METHODS_DIR)
_REPO_ROOT_DIR = os.path.dirname(_EXAMPLES_DIR)

# global variables
dir_inputs = "model"
dir_compute = "compute"
dir_results_should = "output_should"
dir_delta = "diff_delta"

#
# Model categories - these are cumulatively used in code, but separate here for
# clarity and to allow for easy modification. The categories are based on
# runtime, but could be modified to be based on other factors such as model
# complexity, size, etc.
#
# Guideline on my machine: <10min runtime = short, 10min-1h = medium, >1h = long.
#
list_long_running = [
    # "38014-100m-SurfaceErrors",
    # "Aire_at_Kildwick_Bridge-AllOptions-withdates",
    # "Aire_at_Kildwick_Bridge-simple",
    # "Cobres",
    # "Cobres1D",
    # "dano100m",  # very slow, suspected >10h runtime
    # "dunsop",
    # "dunsop-hot1",
    # "dunsop-hot2",
    # "foston100m",
    # "reservoir-ZQmodule-example",
    # "reservoir-step1-standard",
    # "reservoir-step2-lakes",
    # "Slapton",
    # "Slapton-1D-1year-nitrate",
    # "Slapton-3D-1year-nitrate",
    # "timestep-hotstart-ocflag-continuous",
    # "timestep-hotstart-ocflag-restart",
    # "timestep-hotstart-rain-continuous",
    # "timestep-hotstart-rain-restart",
    # "timestep-hotstart-rain-restart-fatal",
    # "timestep-hotstart-sluice",
    # "timestep-hotstart-initial-write",
    # "timestep-hotstart-initial-date",
    # "timestep-hotstart-initial-start",
    # "timestep-hotstart-well",
    # "timestep-snow-slug-limit",
    # "timestep-snow-ta-cold",
    # "timestep-snow-ta-cold-nitrate",
    # "timestep-snow-ta-missing",
    # "timestep-snow-ta-warm",
    # results-changing findings, see docs/code_analysis/_changes_results.md
    # "change-boundary-early-record",
    # "change-cm-freundlich",
    # "change-cm-freundlich-nan",
    # "change-cm-history",
    # "change-et-no-roots",
    # "change-met-bad-record",
    # "change-met-bad-record-ref",
    # "change-met-blank-line",
    # "change-met-date-gap",
    # "change-met-date-gap-ref",
    # "change-met-end-early",
    # "change-met-end-exact",
    # "change-met-vegetation",
    # "change-mn-two-additions",
    # "change-mn-canopy-end",
    # "change-sy-boundary",
    # "change-sy-boundary-zero",
    # "change-veg-end-early",
    # "change-vs-boundary-no-effect",
    # "change-vs-spring-applied",
    # "change-vs-spring-lost",
    # "change-zq-above-table",
    # "change-zq-derivative",
    # "change-zq-interpolation",
    # "zq-link-to-link",
    # "zq-reversing-flow",
    # "zq-flap",
    # "zq-short-interval",
    # "zq-discharge-check",
    # "zq-back-and-forth",
    # "zq-drowned-outlet",
    # "zq-faulty-input",
    # "timestep-snow-eb-bmetal",
    # "timestep-snow-eb-calm",
    # "timestep-snow-eb-condensation",
    # "timestep-snow-eb-thin-002h",
    # "timestep-snow-eb-thin-1h",
    # "timestep-snow-eb-vapour",
    # "timestep-snow-et-snowfree",
    # "timestep-snow-hotstart-transit",
    # "timestep-snow-hotstart-write",
    # "timestep-snow-nitrate-fullmet",
    # "timestep-snow-rain-slugs",
    # "timestep-snow-stale-eruz",
    # "timestep-snow-stale-pnet",
]
list_medium_runtime = [
    "38014-100m-SurfaceErrors",
    # "Aire_at_Kildwick_Bridge-AllOptions-withdates",
    # "Aire_at_Kildwick_Bridge-simple",
    # "Cobres",
    # "Cobres1D",
    # # "dano100m",
    # "dunsop",
    # "dunsop-hot1",
    # "dunsop-hot2",
    "foston100m",
    "reservoir-ZQmodule-example",
    # "reservoir-step1-standard",
    # "reservoir-step2-lakes",
    # "Slapton",
    # "Slapton-1D-1year-nitrate",
    # "Slapton-3D-1year-nitrate",
    # "timestep-hotstart-ocflag-continuous",
    # "timestep-hotstart-ocflag-restart",
    # "timestep-hotstart-rain-continuous",
    # "timestep-hotstart-rain-restart",
    # "timestep-hotstart-rain-restart-fatal",
    # "timestep-hotstart-sluice",
    # "timestep-hotstart-initial-write",
    # "timestep-hotstart-initial-date",
    # "timestep-hotstart-initial-start",
    # "timestep-hotstart-well",
    # "timestep-snow-slug-limit",
    # "timestep-snow-ta-cold",
    # "timestep-snow-ta-cold-nitrate",
    # "timestep-snow-ta-missing",
    # "timestep-snow-ta-warm",
    # results-changing findings, see docs/code_analysis/_changes_results.md
    # "change-boundary-early-record",
    # "change-cm-freundlich",
    # "change-cm-freundlich-nan",
    # "change-cm-history",
    # "change-et-no-roots",
    # "change-met-bad-record",
    # "change-met-bad-record-ref",
    # "change-met-blank-line",
    # "change-met-date-gap",
    # "change-met-date-gap-ref",
    # "change-met-end-early",
    # "change-met-end-exact",
    # "change-met-vegetation",
    # "change-mn-two-additions",
    # "change-mn-canopy-end",
    # "change-sy-boundary",
    # "change-sy-boundary-zero",
    # "change-veg-end-early",
    # "change-vs-boundary-no-effect",
    # "change-vs-spring-applied",
    # "change-vs-spring-lost",
    # "change-zq-above-table",
    # "change-zq-derivative",
    # "change-zq-interpolation",
    # "zq-link-to-link",
    # "zq-reversing-flow",
    # "zq-flap",
    # "zq-short-interval",
    # "zq-discharge-check",
    # "zq-back-and-forth",
    # "zq-drowned-outlet",
    # "zq-faulty-input",
    # "timestep-snow-eb-bmetal",
    # "timestep-snow-eb-calm",
    # "timestep-snow-eb-condensation",
    # "timestep-snow-eb-thin-002h",
    # "timestep-snow-eb-thin-1h",
    # "timestep-snow-eb-vapour",
    # "timestep-snow-et-snowfree",
    # "timestep-snow-hotstart-transit",
    # "timestep-snow-hotstart-write",
    # "timestep-snow-nitrate-fullmet",
    # "timestep-snow-rain-slugs",
    # "timestep-snow-stale-eruz",
    # "timestep-snow-stale-pnet",
]
list_short_runtime = [
    # "38014-100m-SurfaceErrors",
    "Aire_at_Kildwick_Bridge-AllOptions-withdates",
    "Aire_at_Kildwick_Bridge-simple",
    "Cobres",
    "Cobres1D",
    # "dano100m",
    "dunsop",
    "dunsop-hot1",
    "dunsop-hot2",
    # "foston100m",
    # "reservoir-ZQmodule-example",
    "reservoir-step1-standard",
    "reservoir-step2-lakes",
    "Slapton",
    "Slapton-1D-1year-nitrate",
    "Slapton-3D-1year-nitrate",
    # timestep-control findings, see docs/time_control/overview_current.md
    "timestep-hotstart-ocflag-continuous",
    "timestep-hotstart-ocflag-restart",
    "timestep-hotstart-rain-continuous",
    "timestep-hotstart-rain-restart",
    "timestep-hotstart-rain-restart-fatal",
    "timestep-hotstart-sluice",
    "timestep-hotstart-initial-write",
    "timestep-hotstart-initial-date",
    "timestep-hotstart-initial-start",
    "timestep-hotstart-well",
    "timestep-snow-slug-limit",
    "timestep-snow-ta-cold",
    "timestep-snow-ta-cold-nitrate",
    "timestep-snow-ta-missing",
    "timestep-snow-ta-warm",
    # results-changing findings, see docs/code_analysis/_changes_results.md
    "change-boundary-early-record",
    "change-cm-freundlich",
    "change-cm-freundlich-nan",
    "change-cm-history",
    "change-et-no-roots",
    "change-met-bad-record",
    "change-met-bad-record-ref",
    "change-met-blank-line",
    "change-met-date-gap",
    "change-met-date-gap-ref",
    "change-met-end-early",
    "change-met-end-exact",
    "change-met-vegetation",
    "change-mn-two-additions",
    "change-mn-canopy-end",
    "change-sy-boundary",
    "change-sy-boundary-zero",
    "change-veg-end-early",
    "change-vs-boundary-no-effect",
    "change-vs-spring-applied",
    "change-vs-spring-lost",
    "change-zq-above-table",
    "change-zq-derivative",
    "change-zq-interpolation",
    # ZQ connections, see docs/time_control/work_plan02_zq/
    "zq-link-to-link",
    "zq-reversing-flow",
    "zq-flap",
    "zq-short-interval",
    "zq-discharge-check",
    "zq-back-and-forth",
    "zq-drowned-outlet",
    "zq-faulty-input",
    "timestep-snow-eb-bmetal",
    "timestep-snow-eb-calm",
    "timestep-snow-eb-condensation",
    "timestep-snow-eb-thin-002h",
    "timestep-snow-eb-thin-1h",
    "timestep-snow-eb-vapour",
    "timestep-snow-et-snowfree",
    "timestep-snow-hotstart-transit",
    "timestep-snow-hotstart-write",
    "timestep-snow-nitrate-fullmet",
    "timestep-snow-rain-slugs",
    "timestep-snow-stale-eruz",
    "timestep-snow-stale-pnet",
]

# Models that are expected to end with a non-zero exit code. These document
# known problems: a matching exit code counts as "finished as expected", and the
# (partial) outputs are compared as usual. When a fix changes the exit code,
# the run is reported as failing until this entry is updated.
expected_exit_codes = {
    # fatal error 24, unreadable record in the MED file
    "change-met-bad-record": 1,
    # fatal error 1075, the rain series ends before the run
    "change-met-end-early": 1,
    # fatal error 1075, the vegetation tables end before the run
    "change-veg-end-early": 1,
    # fatal error 1083, errors in the file of the ZQ connections
    "zq-faulty-input": 1,
    # fatal error 1077, snow without temperature files
    "timestep-snow-ta-missing": 1,
    # fatal error 1077, energy budget without wind and radiation
    "timestep-snow-eb-bmetal": 1,
    # fatal error 1077, sediment boundary flux is not implemented
    "change-sy-boundary": 1,
    # fatal error 1078, more meltwater slugs than the store can hold
    "timestep-snow-slug-limit": 1,
    # fatal error 1078, more meltwater slugs than the store can hold
    "timestep-snow-rain-slugs": 1,
    # fatal error 1078, snow pack is not a finite number
    "timestep-snow-eb-calm": 1,
}


def get_expected_exit_code(model_name: str) -> int:
    return expected_exit_codes.get(model_name, 0)


# Indicators which files are for what comparison.
# TODO replace with pulling that from the model config files
list_table_files_indicators = [
    "_sim_daily.",
    "_sim_hourly.",
    "_discharge_everytimestep.",
    "_discharge_sim_everytimestep.",
    "_discharge_sim_regulartimestep.",
    "_mb.water_table_depth.",
    "_mb.txt",
]

# Tolerances for comparisons
tolerance_numeric = 1e-5
tolerance_table = 0.001

# Filename settings
shetran_executable_name = "shetran.exe" if os.name == "nt" else "shetran"
default_shetran_exe = fn_shetran = os.path.join(
    _REPO_ROOT_DIR, "build", "release", "bin", shetran_executable_name
)
fn_model_analysis = "model_analysis.csv"
fn_overall_analysis = "comparison_overview.csv"
fn_setup_overview = "setup_overview.csv"
fn_shetran_log = "shetran_stdout.log"  # console output, written to compute/

# Other Settings
files_too_large_threshold_text = 20 * 1024 * 1024
files_too_large_threshold_table = 50 * 1024 * 1024
files_too_large_threshold_hdf5 = 250 * 1024 * 1024
