#
# Checks whether the results-changing findings documented in
# docs/code_analysis/_changes_results.md still reproduce in their example
# models (change-* and the new timestep-snow-* models).
#
# Same approach as check_timestep_findings.py: each check reads the compute/
# outputs of its models and looks for the specific signature of the finding.
# After a fix, the status of that finding should change to NOT REPRODUCED.
# Where no invariant exists (the result is only "different"), the check
# compares with the value measured for the current code; these thresholds are
# documented in the model's Readme.md.
#
# (C) 2026, Sven Berendsen
#

# General Imports
import argparse
import csv
import math
import os
import re
import subprocess

# Local Imports
from _methods import compute as compute
from _methods import settings as settings
from check_timestep_findings import (MissingOutput, NOT_REPRODUCED, NOT_RUN,
                                     PRECONDITION, REPRODUCED, _fatal_error,
                                     _mass_balance,
                                     _model_file, _pri_text, _rundata_entry)


# ----------------------------------------------------------------------------
# Helpers
# ----------------------------------------------------------------------------
def _last(model: str) -> dict:
    mb = _mass_balance(model)
    if not mb:
        raise MissingOutput(f"{model}: mass balance has no rows")
    return mb[-1]


def _residual(row: dict, first: dict) -> float:
    """P - Ei - Es - Tr - Q + Aquifer_Flow - storage change (mm).

    The aquifer flow is reported negative for an outflow, so it is added."""

    def storage(r):
        return sum(v for k, v in r.items() if k.endswith("_Storage"))

    def balance(r):
        out = sum(v * (-1.0 if "Aquifer" in k else 1.0) for k, v in r.items()
                  if k.startswith("Cumulative_")
                  and k != "Cumulative_Precipitation")
        return r["Cumulative_Precipitation"] - out - storage(r)

    return balance(row) - balance(first)


def _end_residual(model: str) -> float:
    mb = _mass_balance(model)
    return _residual(mb[-1], mb[0])


def _snow_at(model: str, hour: float) -> float:
    rows = [r for r in _mass_balance(model) if r["Time(Hours)"] <= hour]
    if not rows:
        raise MissingOutput(f"{model}: no mass-balance row before {hour} h")
    return rows[-1]["Snow_Storage"]


def _log_text(model: str) -> str:
    fn = _model_file(model, settings.dir_compute, settings.fn_shetran_log)
    with open(fn, errors="replace") as f:
        return f.read()


def _outlet_concentration(model: str) -> list[float]:
    fn = _model_file(
        model, settings.dir_compute,
        _rundata_entry(model, 43).replace("mass_balance", "contaminant"))
    with open(fn) as f:
        rows = list(csv.reader(f))[2:]
    return [float(r[2]) for r in rows if len(r) > 2]


def _h5_max(model: str, item: str) -> float:
    import h5py
    import numpy as np

    dir_c = os.path.join(model, settings.dir_compute)
    fns = [f for f in os.listdir(dir_c) if f.endswith(".h5")] if os.path.isdir(
        dir_c) else []
    if not fns:
        raise MissingOutput(f"{dir_c}: no HDF5 output")
    with h5py.File(os.path.join(dir_c, fns[0])) as h:
        for k in h["VARIABLES"]:
            if k.strip().startswith(item + " "):
                return float(np.nanmax(h["VARIABLES"][k]["value"][...]))
    raise MissingOutput(f"{model}: HDF5 item {item} not found")


def _value_check(model: str, column: str, current: float, fixed: float,
                 unit: str = "mm") -> tuple[str, str]:
    """Final value of a mass-balance column against the value measured for
    the current code and for the fixed code."""

    v = _last(model)[column]
    details = (f"{column} at {_last(model)['Time(Hours)']:.0f} h = {v:.3f} "
               f"{unit} (current code {current:.3f}, with the fix {fixed:.3f})")
    if abs(v - current) < 0.25 * abs(fixed - current):
        return REPRODUCED, details
    return NOT_REPRODUCED, details


# ----------------------------------------------------------------------------
# Snow (docs/time_control/snow/proposal.md)
# ----------------------------------------------------------------------------
def check_stale_eruz() -> tuple[str, str]:
    r = _end_residual("timestep-snow-stale-eruz")
    details = f"mass-balance residual at the end {r:.3f} mm (fixed: < 1 mm)"
    return (REPRODUCED if r > 10.0 else NOT_REPRODUCED), details


def check_stale_pnet() -> tuple[str, str]:
    r = _end_residual("timestep-snow-stale-pnet")
    details = f"mass-balance residual at the end {r:.3f} mm (fixed: > -1 mm)"
    return (REPRODUCED if r < -10.0 else NOT_REPRODUCED), details


def check_et_snowfree() -> tuple[str, str]:
    row = _last("timestep-snow-et-snowfree")
    et = sum(row[k] for k in row if k.startswith("Cumulative_") and (
        "Evaporation" in k or "Transpiration" in k))
    details = (f"no snow, TA = -2 degC: evapotranspiration {et:.3f} mm "
               f"(85 mm if ET runs on snow-free ground, decision D7)")
    if row["Snow_Storage"] > 1e-6:
        return PRECONDITION, details + "; but there is snow"
    return (REPRODUCED if et < 1e-6 else NOT_REPRODUCED), details


def check_eb_thin() -> tuple[str, str]:
    a = _snow_at("timestep-snow-eb-thin-1h", 24.5)
    b = _snow_at("timestep-snow-eb-thin-002h", 24.5)
    details = (f"snow storage at 24 h: {a:.3f} mm (TMAX 1 h), {b:.3f} mm "
               f"(TMAX 0.02 h)")
    return (REPRODUCED if abs(a - b) > 0.2 * max(a, b) else
            NOT_REPRODUCED), details


def _nan_snow(model: str) -> tuple[str, str]:
    snow = [r["Snow_Storage"] for r in _mass_balance(model)]
    n = sum(math.isnan(s) for s in snow)
    details = f"{n} of {len(snow)} mass-balance rows with NaN snow storage"
    return (REPRODUCED if n else NOT_REPRODUCED), details


def check_eb_calm() -> tuple[str, str]:
    # the run stops, but the energy budget still gives a NaN pack without wind
    time = _fatal_error("timestep-snow-eb-calm", 1078)
    if time is not None:
        return REPRODUCED, f"stopped with error 1078 at {time:.2f} h"
    return _nan_snow("timestep-snow-eb-calm")


def check_eb_bmetal() -> tuple[str, str]:
    time = _fatal_error("timestep-snow-eb-bmetal", 1077)
    if time is not None:
        return NOT_REPRODUCED, f"stopped with error 1077 at {time:.2f} h"
    return _nan_snow("timestep-snow-eb-bmetal")


def check_eb_vapour() -> tuple[str, str]:
    return _value_check("timestep-snow-eb-vapour", "Snow_Storage", 96.066,
                        107.743)


def check_eb_condensation() -> tuple[str, str]:
    return _value_check("timestep-snow-eb-condensation", "Snow_Storage",
                        95.526, 63.469)


def check_nitrate_fullmet() -> tuple[str, str]:
    mb = _mass_balance("timestep-snow-nitrate-fullmet")
    s0, s1 = mb[0]["Snow_Storage"], mb[-1]["Snow_Storage"]
    details = (f"TA = -7.5 degC, snow storage {s0:.3f} -> {s1:.3f} mm "
               f"(should grow)")
    return (REPRODUCED if s1 < s0 else NOT_REPRODUCED), details


def check_rain_slugs() -> tuple[str, str]:
    time = _fatal_error("timestep-snow-rain-slugs", 1078)
    if time is not None:
        return REPRODUCED, f"stopped with error 1078 at {time:.2f} h"
    return NOT_REPRODUCED, "no error 1078 in the PRI file"


def check_hotstart_transit() -> tuple[str, str]:
    model = "timestep-snow-hotstart-transit"
    try:
        mb = _mass_balance(model)
    except (MissingOutput, IndexError):  # file missing, or no header line
        mb = []
    log = _log_text(model)
    if not mb:
        return REPRODUCED, ("no mass-balance rows written (crash while "
                            "reading the hot file)")
    return NOT_REPRODUCED, (f"restart ran to {mb[-1]['Time(Hours)']:.1f} h, "
                            f"snow storage {mb[-1]['Snow_Storage']:.3f} mm "
                            f"(log: {len(log)} characters)")


# ----------------------------------------------------------------------------
# Code reviews (docs/code_analysis/)
# ----------------------------------------------------------------------------
def check_cm_history() -> tuple[str, str]:
    model = "change-cm-history"
    c1, c2 = _h5_max(model, "17"), _h5_max(model, "19")
    details = (f"two identical contaminants, highest river concentration "
               f"{c1:.3f} and {c2:.3f}")
    return (REPRODUCED if abs(c1 - c2) > 1e-3 * max(c1, c2) else
            NOT_REPRODUCED), details


def check_cm_freundlich() -> tuple[str, str]:
    c = _outlet_concentration("change-cm-freundlich")[-1]
    current, fixed = 17.19714, 17.19629
    details = (f"last outlet concentration {c:.5f} (current code {current}, "
               f"with the fix {fixed})")
    return (REPRODUCED if abs(c - current) < 0.25 * abs(fixed - current) else
            NOT_REPRODUCED), details


def check_cm_freundlich_nan() -> tuple[str, str]:
    c = _outlet_concentration("change-cm-freundlich-nan")
    n = sum(math.isnan(x) for x in c)
    details = f"{n} of {len(c)} outlet concentrations are NaN"
    return (REPRODUCED if n else NOT_REPRODUCED), details


def check_sy_boundary() -> tuple[str, str]:
    time = _fatal_error("change-sy-boundary", 1077)
    if time is not None:
        return NOT_REPRODUCED, f"stopped with error 1077 at {time:.2f} h"
    files = []
    for model in ("change-sy-boundary", "change-sy-boundary-zero"):
        fn = _model_file(
            model, settings.dir_compute,
            _rundata_entry(model, 43).replace("mass_balance", "sediment_all"))
        with open(fn) as f:
            files.append(f.read())
    same = files[0] == files[1]
    details = ("sediment output with a boundary inflow of 1e-2 and of 0 is "
               + ("identical" if same else "different"))
    return (REPRODUCED if same else NOT_REPRODUCED), details


def check_et_no_roots() -> tuple[str, str]:
    return _value_check("change-et-no-roots", "Cumulative_Soil_Evaporation",
                        15.771, 18.383)


def check_met_vegetation() -> tuple[str, str]:
    return _value_check("change-met-vegetation",
                        "Cumulative_Canopy_Evaporation", 66.520, 68.423)


def check_met_bad_record() -> tuple[str, str]:
    time = _fatal_error("change-met-bad-record", 24)
    if time is not None:
        return NOT_REPRODUCED, f"stopped with error 0024 at {time:.2f} h"
    p = _last("change-met-bad-record")["Cumulative_Precipitation"]
    p0 = _last("change-met-bad-record-ref")["Cumulative_Precipitation"]
    details = (f"precipitation {p:.3f} mm, with a correct file {p0:.3f} mm; "
               f"run ended normally")
    return (REPRODUCED if abs(p - p0) > 0.01 else NOT_REPRODUCED), details


def check_met_date_gap() -> tuple[str, str]:
    t = _last("change-met-date-gap")["Cumulative_Transpiration"]
    t0 = _last("change-met-date-gap-ref")["Cumulative_Transpiration"]
    details = (f"transpiration {t:.3f} mm, with the missing records written "
               f"out {t0:.3f} mm")
    return (REPRODUCED if abs(t - t0) > 0.001 else NOT_REPRODUCED), details


def check_met_blank_line() -> tuple[str, str]:
    t = _last("change-met-blank-line")["Time(Hours)"]
    stopped = "4820" in _pri_text("change-met-blank-line")
    same = _mass_balance("change-met-blank-line") == _mass_balance("Cobres1D")
    details = (f"last mass-balance row at {t:.1f} h of 1464 h"
               + (", error 4820 in the PRI file" if stopped else "")
               + (", balance as Cobres1D" if same else ""))
    return (NOT_REPRODUCED if same else REPRODUCED), details


def check_met_end_exact() -> tuple[str, str]:
    rows = _mass_balance("change-met-end-exact")
    ref = _mass_balance("Cobres1D")
    differ = [r["Time(Hours)"] for r, r0 in zip(rows, ref) if r != r0]
    details = (f"{len(rows)} mass-balance rows, {len(ref)} in Cobres1D; "
               + (f"{len(differ)} rows differ, first at {differ[0]:.1f} h"
                  if differ else "all rows equal"))
    same = len(rows) == len(ref) and not differ
    return (NOT_REPRODUCED if same else REPRODUCED), details


def check_mn_two_additions() -> tuple[str, str]:
    model = "change-mn-two-additions"
    fn = _model_file(
        model, settings.dir_compute,
        _rundata_entry(model, 59))
    with open(fn) as f:
        added = [line for line in f if "nitrogen added" in line]
    if not added:
        raise MissingOutput(f"{model}: no added nitrogen in {fn}")
    n = float(added[-1].split("=")[1])
    current, fixed = 0.030248, 0.017748
    details = (f"nitrogen added {n:.6f} kg/m2 (with the addition before the "
               f"start {current}, without it {fixed})")
    return (NOT_REPRODUCED if abs(n - fixed) < 1e-5 else REPRODUCED), details


def check_zq_derivative() -> tuple[str, str]:
    return _value_check("change-zq-derivative", "Cumulative_Discharge", 0.605,
                        0.408)


def check_zq_interpolation() -> tuple[str, str]:
    return _value_check("change-zq-interpolation", "Cumulative_Discharge",
                        0.556, 0.458)


def check_zq_above_table() -> tuple[str, str]:
    # the tables are continued as straight lines, so the total is that of `change-zq-derivative`
    status, details = _value_check("change-zq-above-table",
                                   "Cumulative_Discharge", 5.571, 0.408)
    text = _pri_text("change-zq-above-table")
    n = {code: len(re.findall(rf"WARNING\s+{code}", text)) for code in (1060, 1087)}
    if n[1060] > 0 or n[1087] != 3:
        status = REPRODUCED
    return status, details + f"; {n[1060]} warnings 1060 (0), {n[1087]} warnings 1087 (3, one per table)"


def check_vs_ceta() -> tuple[str, str]:
    """Existing model: VSmod C6 (CETA) is a design decision; this tracks it."""

    return _value_check("Cobres1D", "Cumulative_Soil_Evaporation", 18.010,
                        17.858)


CHECKS = {
    "snow-stale-eruz": (check_stale_eruz, ["timestep-snow-stale-eruz"]),
    "snow-stale-pnet": (check_stale_pnet, ["timestep-snow-stale-pnet"]),
    "snow-et-snowfree": (check_et_snowfree, ["timestep-snow-et-snowfree"]),
    "snow-eb-thin": (check_eb_thin, [
        "timestep-snow-eb-thin-1h", "timestep-snow-eb-thin-002h"
    ]),
    "snow-eb-calm": (check_eb_calm, ["timestep-snow-eb-calm"]),
    "snow-eb-bmetal": (check_eb_bmetal, ["timestep-snow-eb-bmetal"]),
    "snow-eb-vapour": (check_eb_vapour, ["timestep-snow-eb-vapour"]),
    "snow-eb-condensation": (check_eb_condensation,
                             ["timestep-snow-eb-condensation"]),
    "snow-nitrate-fullmet": (check_nitrate_fullmet,
                             ["timestep-snow-nitrate-fullmet"]),
    "snow-rain-slugs": (check_rain_slugs, ["timestep-snow-rain-slugs"]),
    "snow-hotstart-transit": (check_hotstart_transit, [
        "timestep-snow-hotstart-write", "timestep-snow-hotstart-transit"
    ]),
    "cm-history": (check_cm_history, ["change-cm-history"]),
    "cm-freundlich": (check_cm_freundlich, ["change-cm-freundlich"]),
    "cm-freundlich-nan": (check_cm_freundlich_nan,
                          ["change-cm-freundlich-nan"]),
    "sy-boundary": (check_sy_boundary,
                    ["change-sy-boundary", "change-sy-boundary-zero"]),
    "et-no-roots": (check_et_no_roots, ["change-et-no-roots"]),
    "met-vegetation": (check_met_vegetation, ["change-met-vegetation"]),
    "met-bad-record": (check_met_bad_record, [
        "change-met-bad-record", "change-met-bad-record-ref"
    ]),
    "met-date-gap": (check_met_date_gap,
                     ["change-met-date-gap", "change-met-date-gap-ref"]),
    "met-blank-line": (check_met_blank_line,
                       ["change-met-blank-line", "Cobres1D"]),
    "met-end-exact": (check_met_end_exact,
                      ["change-met-end-exact", "Cobres1D"]),
    "mn-two-additions": (check_mn_two_additions, ["change-mn-two-additions"]),
    "zq-derivative": (check_zq_derivative, ["change-zq-derivative"]),
    "zq-interpolation": (check_zq_interpolation, ["change-zq-interpolation"]),
    "zq-above-table": (check_zq_above_table, ["change-zq-above-table"]),
    "vs-ceta": (check_vs_ceta, ["Cobres1D"]),
}


def main() -> None:

    parser = argparse.ArgumentParser(description=(
        "Report whether the results-changing findings of "
        "docs/code_analysis/_changes_results.md still reproduce in their "
        "example models (reads their compute/ outputs)."))
    parser.add_argument("-f", "--finding", action="append", default=[],
                        choices=sorted(CHECKS),
                        help="Finding to check. Can be repeated (default: all).")
    parser.add_argument("--run", action="store_true",
                        help="Run the required models first.")
    parser.add_argument("--shetran-exe", dest="fn_shetran",
                        default=settings.default_shetran_exe,
                        help="Path to the SHETRAN executable (used with --run).")
    args = parser.parse_args()

    findings = args.finding or list(CHECKS)

    if args.run:
        # the restart model needs no fresh hot file (it is committed), but the
        # write model is run first so that both reflect the same build
        models = list(dict.fromkeys(m for f in findings for m in CHECKS[f][1]))
        for model in models:
            print(f"\nRunning model {model}...")
            try:
                compute.run_model(
                    args.fn_shetran,
                    dir_input=os.path.join(model, settings.dir_inputs),
                    dir_simulation=os.path.join(model, settings.dir_compute),
                    expected_exit_code=settings.get_expected_exit_code(model),
                )
            except subprocess.CalledProcessError as e:
                print(f"  {e}")

    print("\nResults-changing findings (docs/code_analysis/"
          "_changes_results.md):")
    for finding in findings:
        func, _ = CHECKS[finding]
        try:
            status, details = func()
        except MissingOutput as e:
            status, details = NOT_RUN, str(e)
        print(f"\n  [{status}] {finding}")
        print(f"      {details}")


if __name__ == "__main__":
    main()
