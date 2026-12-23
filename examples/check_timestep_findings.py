#
# Checks whether the timestep-control findings documented in
# docs/time_control/overview_current.md (section 9) still reproduce in the
# timestep-* example models.
#
# The regular output comparison (check_results_consistency.py) only tells that
# an output changed. This script looks for the specific signature of each
# finding in the compute/ outputs, so that a fix can be confirmed (status
# changes to NOT REPRODUCED) and the findings can be re-checked with new builds.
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

REPRODUCED = "REPRODUCED"
NOT_REPRODUCED = "NOT REPRODUCED"
NOT_RUN = "NOT RUN"
PRECONDITION = "PRECONDITION NOT MET"

TOL_TIME = 1.0e-4  # h; the every-timestep output has 5 decimals
SNOW_CAP = 0.5  # h, hard-coded in TMSTEP (src/driver/rest.f90:1119)


class MissingOutput(Exception):
    pass


# ----------------------------------------------------------------------------
# File helpers
# ----------------------------------------------------------------------------
def _model_file(model: str, sub: str, filename: str) -> str:
    fn = os.path.join(model, sub, filename)
    if not os.path.isfile(fn):
        raise MissingOutput(f"{fn} not found")
    return fn


def _rundata_entry(model: str, number: int) -> str:
    """Returns the file name given for rundata entry `number` (e.g. 43)."""

    dir_model = os.path.join(model, settings.dir_inputs)
    fn = [f for f in os.listdir(dir_model) if f.startswith("rundata_")][0]
    with open(os.path.join(dir_model, fn)) as f:
        lines = f.read().splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"^\s*{number}\s*:", line):
            return lines[i + 1].strip()
    raise ValueError(f"rundata entry {number} not found for {model}")


def _value_after(lines: list[str], header_regex: str) -> list[str]:
    for i, line in enumerate(lines):
        if re.search(header_regex, line):
            return lines[i + 1].split()
    raise ValueError(f"no line matching {header_regex}")


def _frd_lines(model: str) -> list[str]:
    fn = _model_file(model, settings.dir_inputs, _rundata_entry(model, 10))
    with open(fn) as f:
        return f.read().splitlines()


def _fr20(model: str) -> dict:
    v = _value_after(_frd_lines(model), r"BASIC TIMESTEP|:FR20")
    return {
        "PMAX": float(v[0]),
        "PALFA": float(v[1]),
        "TMAX": float(v[3]),
    }


def _dtmet2(model: str) -> float:
    fn = _model_file(model, settings.dir_inputs, _rundata_entry(model, 13))
    with open(fn) as f:
        return float(_value_after(f.read().splitlines(), r"^:?ET3")[1])


def _hot_record(model: str) -> tuple[float, float]:
    """(HOTIME, UZNEXT) of the first dump in the model's hotstart file."""

    fn = _model_file(model, settings.dir_inputs, _rundata_entry(model, 28))
    with open(fn) as f:
        for line in f:
            m = re.search(r"time=\s*(\S+)\s+(\S+)", line)
            if m:
                return float(m.group(1)), float(m.group(2))
    raise ValueError(f"no hotstart record in {fn}")


def _step_times(model: str) -> list[float]:
    """Step end times from the every-timestep discharge output (entry 44)."""

    fn = _model_file(model, settings.dir_compute, _rundata_entry(model, 44))
    with open(fn) as f:
        rows = list(csv.reader(f))[2:]
    return [float(r[1]) for r in rows if len(r) > 1]


def _mass_balance(model: str) -> list[dict]:
    """Rows of the mass balance output (entry 43) as dicts."""

    fn = _model_file(model, settings.dir_compute, _rundata_entry(model, 43))
    with open(fn) as f:
        rows = list(csv.reader(f))[1:]
    header = [h.strip() for h in rows[0]]
    return [{
        k: float(v)
        for k, v in zip(header, r)
    } for r in rows[1:] if len(r) == len(header)]


def _pri_text(model: str) -> str:
    fn = _model_file(model, settings.dir_compute, _rundata_entry(model, 23))
    with open(fn, errors="replace") as f:
        return f.read()


def _rain_records(model: str) -> list[float]:
    """Precipitation depth per PRD record for the first rain station."""

    fn = _model_file(model, settings.dir_inputs, _rundata_entry(model, 20))
    with open(fn) as f:
        lines = f.read().splitlines()[1:]
    return [float(line.split()[0]) for line in lines if line.strip()]


def _rain_between(records: list[float], dt: float, t0: float,
                  t1: float) -> float:
    """Rain depth (mm) of the PRD series between model times t0 and t1."""

    total = 0.0
    k = int(math.floor(t0 / dt))
    while k * dt < t1 and k < len(records):
        a = max(t0, k * dt)
        b = min(t1, (k + 1) * dt)
        total += records[k] / dt * max(0.0, b - a)
        k += 1
    return total


def _record_start(t: float, dt: float) -> float:
    """MELAST after METIN skipped records until METIME >= t (rest.f90:647)."""

    return math.ceil(t / dt - 1e-12) * dt - dt


# ----------------------------------------------------------------------------
# Checks, one per finding
# ----------------------------------------------------------------------------
def check_hotstart_rain() -> tuple[str, str]:
    """Observation 10: first step after a hotstart gets extra rain."""

    model = "timestep-hotstart-rain-restart"
    h, _ = _hot_record(model)
    dt = _dtmet2(model)
    records = _rain_records(model)
    t1 = _step_times(model)[0]
    # The mass balance is written after the first step, then at intervals.
    first = _mass_balance(model)[0]
    if abs(first["Time(Hours)"] - t1) > 1.0e-3:
        return PRECONDITION, (f"first mass balance row ({first['Time(Hours)']}"
                              f" h) is not the first step ({t1:.5f} h)")
    actual = first["Cumulative_Precipitation"]
    expected = _rain_between(records, dt, h, t1)
    melast = _record_start(h, dt)
    predicted_extra = (h - melast) * records[int(round(melast / dt))] / dt
    details = (f"restart at {h:.4f} h, first step to {t1:.4f} h: rain "
               f"{actual:.3f} mm, input series gives {expected:.3f} mm; "
               f"predicted extra (H-MELAST)*PINP = {predicted_extra:.3f} mm")
    if predicted_extra <= 0.0:
        return PRECONDITION, details + " (restart not inside a rain record)"
    if actual - expected > 0.5 * predicted_extra:
        return REPRODUCED, details
    return NOT_REPRODUCED, details


def check_hotstart_rain_fatal() -> tuple[str, str]:
    """Observation 10: PMAX cut on the first restarted step becomes <= 0."""

    model = "timestep-hotstart-rain-restart-fatal"
    h, _ = _hot_record(model)
    dt = _dtmet2(model)
    records = _rain_records(model)
    melast = _record_start(h, dt)
    pinp = records[int(round(melast / dt))] / dt
    pmax = _fr20(model)["PMAX"]
    predicted = pmax / pinp - (h - melast) if pinp > 0 else math.inf
    pri = _pri_text(model)
    m = re.search(r"UZNEXT\s*=\s*(\S+)", pri)
    details = (f"restart at {h:.4f} h, PMAX/PINP - (H-MELAST) = "
               f"{predicted:.4f} h")
    if "INVALID TIMESTEP" in pri and m:
        return REPRODUCED, details + (f"; run stopped with error 1025, "
                                      f"UZNEXT = {float(m.group(1)):.4f} h")
    if predicted >= 5.0e-5:
        return PRECONDITION, details + " (the cut would not go below 5e-5 h)"
    return NOT_REPRODUCED, details + "; no error 1025 in the PRI file"


def check_hotstart_ocflag() -> tuple[str, str]:
    """
    Observation 11: a pending OC timestep reduction is lost on hotstart.

    The hot file of the restart model has the old format, which does not contain
    the reduction. The run must say so (1081). `check_hotstart.py` tests that files
    in the current format keep it.
    """

    model_cont = "timestep-hotstart-ocflag-continuous"
    model_rest = "timestep-hotstart-ocflag-restart"
    h, u_dump = _hot_record(model_rest)
    times_c = _step_times(model_cont)
    idx = [i for i, t in enumerate(times_c) if abs(t - h) < TOL_TIME]
    if not idx or idx[0] + 1 >= len(times_c):
        return PRECONDITION, (f"continuous run has no step ending at the dump "
                              f"time {h:.5f} h")
    step_cont = times_c[idx[0] + 1] - times_c[idx[0]]
    warnings = re.findall(
        rf"WARNING\s+(1024|1030|1060)\s+at time =\s+{h:.2f} hours", _pri_text(
            model_cont))
    step_rest = _step_times(model_rest)[0] - h
    details = (f"dump at {h:.5f} h (step {u_dump:.4f} h); warnings at the "
               f"dump step: {sorted(set(warnings)) or 'none'}; next step "
               f"continuous {step_cont:.5f} h, restarted {step_rest:.5f} h")
    if not warnings:
        return PRECONDITION, details
    if "WARNING 1081" in _pri_text(model_rest):
        return NOT_REPRODUCED, details + "; old hot file, warning 1081"
    if step_rest > 5.0 * step_cont:
        return REPRODUCED, details
    return NOT_REPRODUCED, details


def _fatal_error(model: str, code: int) -> float | None:
    """Simulation time of the fatal error `code` in the PRI file, if any."""

    m = re.search(rf"FATAL ERROR {code:04d} at time =\s*([\d.]+) hours",
                  _pri_text(model))
    return float(m.group(1)) if m else None


def _capped_steps(model: str) -> tuple[int, int]:
    times = _step_times(model)
    steps = [b - a for a, b in zip(times[:-1], times[1:])]
    return sum(abs(s - SNOW_CAP) < TOL_TIME for s in steps), len(steps)


def check_snow_ta_missing() -> tuple[str, str]:
    """Observation 12: without TAH/TAL files TA is never read (acts as <= 0)."""

    model = "timestep-snow-ta-missing"
    time = _fatal_error(model, 1077)
    if time is not None:
        return NOT_REPRODUCED, f"stopped with error 1077 at {time:.2f} h"
    mb = _mass_balance(model)
    snow = [r["Snow_Storage"] for r in mb]
    precip = mb[-1]["Cumulative_Precipitation"] - mb[0][
        "Cumulative_Precipitation"]
    gain = snow[-1] - snow[0]
    never_melts = all(b >= a - 1e-6 for a, b in zip(snow[:-1], snow[1:]))
    n_cap, n_steps = _capped_steps(model)
    details = (f"snow storage {snow[0]:.3f} -> {snow[-1]:.3f} mm (gain "
               f"{gain:.3f} mm, precipitation {precip:.3f} mm), steps at the "
               f"0.5 h snow cap: {n_cap} of {n_steps}")
    try:
        same_as_cold = (_mass_balance("timestep-snow-ta-cold") == mb)
        details += f"; identical to the -7.5 degC run: {same_as_cold}"
    except MissingOutput:
        pass
    if never_melts and gain >= 0.99 * precip and n_cap == 0:
        return REPRODUCED, details
    return NOT_REPRODUCED, details


def check_snow_ta_nitrate() -> tuple[str, str]:
    """Observation 13: MN sets TA=10 degC, so the snow cap triggers."""

    n_cap_mn, n_mn = _capped_steps("timestep-snow-ta-cold-nitrate")
    n_cap_ref, n_ref = _capped_steps("timestep-snow-ta-cold")
    details = (f"steps at the 0.5 h snow cap with -7.5 degC input: with "
               f"nitrate {n_cap_mn} of {n_mn}, without nitrate {n_cap_ref} "
               f"of {n_ref}")
    if n_cap_ref > 0:
        return PRECONDITION, details + " (reference run is capped too)"
    if n_cap_mn > 0:
        return REPRODUCED, details
    return NOT_REPRODUCED, details


def check_snow_slug_limit() -> tuple[str, str]:
    """Observation 16: small steps during melt exceed the slug store."""

    model = "timestep-snow-slug-limit"
    times = _step_times(model)
    time = _fatal_error(model, 1078)
    tmax = _fr20(model)["TMAX"]
    details = f"TMAX = {tmax} h, last step ended at {times[-1]:.4f} h"
    if time is not None:
        return REPRODUCED, details + "; stopped with error 1078 (limit 400)"
    return NOT_REPRODUCED, details + "; no error 1078 in the PRI file"


CHECKS = {
    "10-hotstart-rain": (check_hotstart_rain,
                         ["timestep-hotstart-rain-restart"]),
    "10-hotstart-rain-fatal": (check_hotstart_rain_fatal,
                               ["timestep-hotstart-rain-restart-fatal"]),
    "11-hotstart-ocflag": (check_hotstart_ocflag, [
        "timestep-hotstart-ocflag-continuous",
        "timestep-hotstart-ocflag-restart"
    ]),
    "12-snow-ta-missing": (check_snow_ta_missing, [
        "timestep-snow-ta-missing", "timestep-snow-ta-cold",
        "timestep-snow-ta-warm"
    ]),
    "13-snow-ta-nitrate": (check_snow_ta_nitrate, [
        "timestep-snow-ta-cold-nitrate", "timestep-snow-ta-cold"
    ]),
    "16-snow-slug-limit": (check_snow_slug_limit,
                           ["timestep-snow-slug-limit"]),
}


def main() -> None:

    parser = argparse.ArgumentParser(description=(
        "Report whether the timestep-control findings still reproduce in the "
        "timestep-* example models (reads their compute/ outputs)."))
    parser.add_argument(
        "-f",
        "--finding",
        action="append",
        default=[],
        choices=sorted(CHECKS),
        help="Finding to check. Can be repeated (default: all).",
    )
    parser.add_argument(
        "--run",
        action="store_true",
        help="Run the required models first.",
    )
    parser.add_argument(
        "--shetran-exe",
        dest="fn_shetran",
        default=settings.default_shetran_exe,
        help="Path to the SHETRAN executable (used with --run).",
    )
    args = parser.parse_args()

    findings = args.finding or sorted(CHECKS)

    if args.run:
        models = sorted({m for f in findings for m in CHECKS[f][1]})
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

    print("\nTimestep findings (docs/time_control/overview_current.md, "
          "section 9):")
    for finding in findings:
        func, _ = CHECKS[finding]
        try:
            status, details = func()
        except MissingOutput as e:
            status, details = NOT_RUN, str(e)
        print(f"\n  [{status}] observation {finding}")
        print(f"      {details}")


if __name__ == "__main__":
    main()
