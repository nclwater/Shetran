#
# Checks that a run restarted from a hotstart file equals the continuous run.
#
# For each case, the script runs a copy of an example model that writes dumps,
# restarts it from some of these dumps, and compares
#   - all later dumps of both runs, including the one at the end, value by value,
#   - the text output of the restarted run with the last rows of the continuous
#     run, character by character,
#   - the visualisation file (HDF5): all records after the restart.
# The case `initial-state` tests the use of a dump as the initial state of a new
# run (modes 1 and 2 of the hotstart).
# There is no tolerance, because a small difference is a sign of a variable that
# is missing in the hotstart file. The model directories are not changed; the
# runs are in `_check_hotstart/`, which git ignores.
#
# Usage, from examples/:
#   python check_hotstart.py                    all cases
#   python check_hotstart.py -c rain            one case
#   python check_hotstart.py -m Cobres1D -i 100 -t 100 300 --without sediment
#
# (C) 2026, Sven Berendsen
#

# General Imports
import argparse
import dataclasses
import glob
import os
import re
import shutil
import subprocess
import sys
from concurrent.futures import ThreadPoolExecutor

# Package Imports
import h5py
import numpy as np

# Local Imports
from _methods import settings as settings

DIR_RUNS = "_check_hotstart"
FN_HOT = "check_hotstart.txt"
TOL_TIME = 0.01  # h, as TIME_TOLERANCE in src/util/utilsmod.f90
TOL_ROW = 6.0e-3  # h, the times in some files have 2 decimals
TOL_BLOCK = 1.0e-4  # relative, the times of the nitrate budgets have 5 digits

# rundata entries with text output that has one row per time
ENTRIES_OUTPUT = {
    41: "discharge, every step",
    43: "water balance",
    44: "discharge, regular",
}
# rundata entries with a block of rows per time
ENTRIES_BLOCKS = {58: "carbon budget", 59: "nitrogen budget"}
ENTRY_FINAL_STATE = 42
ENTRY_HDF5 = 50

# position of the switches in FR24
COMPONENTS = {"snow": 0, "banks": 1, "sediment": 2, "contaminants": 3}


@dataclasses.dataclass
class Case:
    """
    A model, the interval between dumps [h] and the restart times [h]. With
    `again`, the first restarted run is itself restarted at the last time.
    """

    model: str
    interval: float
    times: list[float]
    without: tuple[str, ...] = ()
    again: bool = False


CASES = {
    "soft-start": Case("Cobres1D", 2.0, [2.0, 4.0]),
    "rain": Case("timestep-hotstart-rain-continuous", 120.0, [120.0, 240.0]),
    # the state of the gate changes at each daily check
    "sluice": Case("timestep-hotstart-sluice", 24.0, [72.0, 144.0]),
    # 37 h: 1 h after a check, during a movement of 4 h; 74 h: between two movements
    "zq-gate": Case("zq-reversing-flow", 37.0, [37.0, 74.0]),
    # two gates in one connection; 37 h: during a movement of one of them; 74 h: just before the flap closes
    "zq-flap": Case("zq-flap", 37.0, [37.0, 74.0]),
    # 356 h: the check at the restart needs the discharge of the last step before it
    "zq-discharge": Case("zq-discharge-check", 178.0, [178.0, 356.0]),
    # in the middle of an output interval, and with a reduced TMAX
    "zq-output": Case("zq-short-interval", 118.25, [118.25, 236.5]),
    "well": Case("timestep-hotstart-well", 24.0, [72.0, 168.0]),
    "springs": Case("change-vs-spring-applied", 24.0, [120.0, 240.0]),
    "banks": Case("dunsop-hot1", 168.0, [168.0, 504.0]),
    "repeat": Case("timestep-hotstart-ocflag-continuous", 257.5, [257.5]),  # end of a repeated step
    "snow": Case("timestep-snow-hotstart-transit", 24.0, [24.0, 48.0]),
    "sediment": Case("Cobres", 42.0, [126.0, 294.0]),  # 126 h: flood
    "contaminants": Case("Slapton", 100.0, [100.0, 300.0]),
    "two-contaminants": Case("change-cm-history", 72.0, [72.0, 144.0]),
    # carbon additions at 7713 h
    "nitrate": Case("Slapton-1D-1year-nitrate", 1000.0, [1000.0, 8000.0],
                    again=True),
    # additions at 108.17 h and 108.25 h, both just before the restart
    "two-additions": Case("change-mn-two-additions", 108.2, [108.2]),
}

# dump as initial state: run that writes it, and the runs in mode 2 and mode 1
INITIAL = "initial-state"
MODELS_INITIAL = [f"timestep-hotstart-initial-{n}" for n in ("write", "date", "start")]
TIME_INITIAL = 480.0  # h, dump
SHIFT_INITIAL = 600.0  # h, between the start of the runs in mode 2 and mode 1

# ----------------------------------------------------------------------------
# Input files
# ----------------------------------------------------------------------------
def _read(fn: str) -> list[str]:
    with open(fn, errors="replace") as f:
        return f.read().splitlines()


def _write(fn: str, lines: list[str]) -> None:
    with open(fn, "w") as f:
        f.write("\n".join(lines) + "\n")


def _fn_rundata(directory: str) -> str:
    return glob.glob(os.path.join(directory, "rundata_*.txt"))[0]


def _rundata_entry(directory: str, number: int) -> str:
    """File name of a rundata entry, or '' if it is not used."""

    lines = _read(_fn_rundata(directory))
    for i, line in enumerate(lines[:-1]):
        if re.match(rf"\s*{number}\s*:", line):
            return lines[i + 1].strip()
    return ""


def _data_line(lines: list[str], header: str) -> int:
    """Index of the line after the header."""

    for i, line in enumerate(lines[:-1]):
        if re.search(header, line, re.IGNORECASE):
            return i + 1
    raise ValueError(f"no line with {header}")


def _set_hotstart(directory: str, is_read: bool, start: float, interval: float,
                  without: tuple[str, ...]) -> None:
    """
    Sets FR26 and entry 28, and switches components off (FR24). The plan of the
    visualisation must not contain them.
    """

    fn = _fn_rundata(directory)
    lines = _read(fn)
    lines[_data_line(lines, r"^\s*28\s*:")] = FN_HOT
    _write(fn, lines)

    fn = os.path.join(directory, _rundata_entry(directory, 10))
    lines = _read(fn)
    lines[_data_line(lines, r":FR26|HOT-?\s*START")] = (
        f"{'T' if is_read else 'F':>7}{'T':>7}{start:7.2f}{interval:7.2f}")
    i = _data_line(lines, r":FR24|COMPONENT.*EXECUTION")
    flags = [f.strip() for f in re.findall(".{1,7}", lines[i])]
    for name in without:
        flags[COMPONENTS[name]] = "F"
    lines[i] = "".join(f"{f:>7}" for f in flags)
    _write(fn, lines)


def _copy_model(model: str, directory: str) -> None:
    shutil.copytree(os.path.join(model, settings.dir_inputs), directory, dirs_exist_ok=True)


def _run(exe: str, directory: str) -> None:
    fn_log = os.path.join(directory, "shetran.log")
    with open(fn_log, "w") as f:
        result = subprocess.run(
            [exe, "-f", os.path.abspath(_fn_rundata(directory))],
            cwd=directory, stdout=f, stderr=subprocess.STDOUT)
    if result.returncode != 0:
        raise RuntimeError(f"exit code {result.returncode}, see {fn_log}")


# ----------------------------------------------------------------------------
# Comparison
# ----------------------------------------------------------------------------
def _read_dumps(fn: str) -> list[tuple[float, dict[str, str]]]:
    """Time and items (name: text) of each dump."""

    with open(fn) as f:
        text = f.read()
    dumps = []
    for dump in re.split(r"(?m)^ *time=", text)[1:]:
        header, *items = dump.replace("\nend_dump", "").split("\nitem ")
        dumps.append((float(header.split()[0]),
                      {"header": header} | {i.split(None, 1)[0]: i for i in items}))
    return dumps


def _values(text: str) -> list[str]:
    """Values of an item, with the repeated ones written out."""

    result = []
    for word in text.split():
        n, _, value = word.rpartition("*")
        result += [value] * int(n or 1)
    return result


def _item_values(text: str) -> list[float]:
    """Numbers of an item without its name, type and shape."""

    return [float(v) for v in _values(text.split("\n", 1)[1])]


def _compare_dumps(expected: list, actual: list,
                   start: float) -> tuple[int, list[str]]:
    """Number of dumps after the restart, and the differences."""

    expected = [d for d in expected if d[0] > start]
    actual = [d for d in actual if d[0] > start]
    if [d[0] for d in actual] != [d[0] for d in expected]:
        return len(actual), [
            f"dump times {[d[0] for d in actual]} instead of "
            f"{[d[0] for d in expected]}"
        ]

    messages = []
    for (time, a), (_, b) in zip(actual, expected):
        if a == b:
            continue
        for name in sorted(set(a) | set(b)):
            if a.get(name) == b.get(name):
                continue
            text = f"{time:.4f} h: {name}"
            va, vb = _values(a.get(name, "")), _values(b.get(name, ""))
            if len(va) == len(vb):
                n = sum(x != y for x, y in zip(va, vb))
                text += f" ({n} of {len(vb)} values)"
            messages.append(text)
    return len(actual), messages


def _read_blocks(fn: str) -> list[str]:
    """Blocks of rows that start with 'time = ', as one line each."""

    blocks = re.split(r"(?m)^ *time = ", "\n".join(_read(fn)))[1:]
    return [",".join(re.sub(r" hours", "", b).split("\n")) for b in blocks]


def _row_time(line: str) -> float | None:
    """Time [h] of an output row; the first column may be a date."""

    for field in line.split(",")[:2]:
        try:
            return float(field)
        except ValueError:
            continue
    return None


def _compare_output(fn_continuous: str, fn_restart: str, start: float,
                    read=_read) -> tuple[int, list[str]]:
    """Number of rows after the restart, and the differences."""

    def rows(fn: str) -> list[tuple[float, str]]:
        times = [(_row_time(line), line) for line in read(fn)]
        return [(time, line) for time, line in times if time is not None]

    # The time of a row can be the start of its interval, so the first row may lie
    # before the restart.
    actual, expected = rows(fn_restart), rows(fn_continuous)
    tolerance = TOL_ROW if read is _read else TOL_BLOCK * start
    n_after = sum(time > start + tolerance for time, _ in expected)
    messages = []
    if not n_after <= len(actual) <= n_after + 1:
        messages.append(f"{len(actual)} rows, but {n_after} after the restart in "
                        "the continuous run")
    for (_, a), (_, b) in zip(reversed(actual), reversed(expected)):
        if a != b:
            messages.append(f"last different row: {a.strip()[:60]} | "
                            f"{b.strip()[:60]}")
            break
    return len(actual), messages


def _compare_visualisation(fn_continuous: str, fn_restart: str,
                           start: float) -> tuple[int, list[str]]:
    """
    Number of records after the restart, and the differences. The restarted file
    has one record more, with the state at the restart.
    """

    n_records, messages = 0, []
    with h5py.File(fn_continuous) as f, h5py.File(fn_restart) as g:
        if set(f["VARIABLES"]) != set(g["VARIABLES"]):
            return 0, ["other variables"]
        for name in f["VARIABLES"]:
            expected, actual = f["VARIABLES"][name], g["VARIABLES"][name]
            t_expected, t_actual = expected["time"][:], actual["time"][:]
            is_after = t_expected > np.float32(start)
            if t_actual[0] != np.float32(start):
                messages.append(f"{name}: first record at {t_actual[0]} h")
            if not np.array_equal(t_actual[1:], t_expected[is_after]):
                messages.append(f"{name}: other times")
            elif not np.array_equal(actual["value"][..., 1:],
                                    expected["value"][..., is_after],
                                    equal_nan=True):
                messages.append(f"{name}: other values")
            n_records += len(t_actual) - 1
    return n_records, messages


def _check_restart(name: str, case: Case, time: float, exe: str,
                   first: float | None = None) -> bool:
    """
    Restarts a case and prints the result. True if the restart is exact. With
    `first`, it continues the run that was restarted at this time.
    """

    label = f"{name} ({case.model}), restart at {time:g} h"
    dir_continuous = os.path.join(DIR_RUNS, name, "continuous")
    directory = os.path.join(DIR_RUNS, name, f"restart_{time:g}")
    fn_hot = os.path.join(dir_continuous, FN_HOT)
    fn_source = fn_hot
    if first is not None:
        label += f" of the run restarted at {first:g} h"
        directory += "_again"
        fn_source = os.path.join(DIR_RUNS, name, f"restart_{first:g}", FN_HOT)
    try:
        _copy_model(case.model, directory)
        shutil.copy2(fn_source, os.path.join(directory, FN_HOT))
        _set_hotstart(directory, True, time, case.interval, case.without)
        _run(exe, directory)
    except RuntimeError as err:
        print(f"{label}: run failed: {err}")
        return False

    expected = _read_dumps(fn_hot)
    start = min(d[0] for d in expected if d[0] >= time - TOL_TIME)
    n_dumps, messages = _compare_dumps(
        expected, _read_dumps(os.path.join(directory, FN_HOT)), start)
    n_rows = 0
    for number, text in ENTRIES_OUTPUT.items():
        fn = _rundata_entry(directory, number)
        if fn:
            n, differences = _compare_output(os.path.join(dir_continuous, fn),
                                             os.path.join(directory, fn), start)
            n_rows += n
            messages += [f"{text}: {m}" for m in differences]
    for number, text in ENTRIES_BLOCKS.items():
        fn = _rundata_entry(directory, number)
        if fn:
            n, differences = _compare_output(
                os.path.join(dir_continuous, fn), os.path.join(directory, fn),
                start, _read_blocks)
            n_rows += n
            messages += [f"{text}: {m}" for m in differences]

    # files with fixed names, one row per time
    for fn in sorted(glob.glob(os.path.join(dir_continuous, "output_*.csv"))):
        fn = os.path.basename(fn)
        if fn in [_rundata_entry(directory, i) for i in ENTRIES_OUTPUT]:
            continue
        n, differences = _compare_output(os.path.join(dir_continuous, fn),
                                         os.path.join(directory, fn), start)
        n_rows += n
        messages += [f"{fn}: {m}" for m in differences]

    fn = _rundata_entry(directory, ENTRY_FINAL_STATE)
    if fn and _read(os.path.join(directory, fn)) != _read(os.path.join(dir_continuous, fn)):
        messages.append("final state (entry 42): different")

    n_records = 0
    fn = _rundata_entry(directory, ENTRY_HDF5)
    if fn:
        n_records, differences = _compare_visualisation(
            os.path.join(dir_continuous, fn), os.path.join(directory, fn), start)
        messages += [f"visualisation: {m}" for m in differences]

    if n_dumps == 0 or n_rows == 0:
        messages.append("nothing to compare after the restart")

    lines = [f"{label}: {'DIFFERENT' if messages else 'exact'} "
             f"({n_dumps} dumps, {n_rows} output rows, {n_records} records)"]
    print("\n".join(lines + [f"    {m}" for m in messages[:20]]), flush=True)
    return not messages


def _check_initial_state(exe: str) -> bool:
    """
    Starts two runs from the same dump: in mode 2 at a date within the
    simulation, and in mode 1 with this date as the start of the simulation. The
    input files have dates, so both must give the same results.
    """

    dirs = [os.path.join(DIR_RUNS, INITIAL, m.rsplit("-", 1)[1]) for m in MODELS_INITIAL]
    messages = []
    try:
        for model, directory in zip(MODELS_INITIAL, dirs):
            _copy_model(model, directory)
            if directory != dirs[0]:
                shutil.copy2(os.path.join(dirs[0], _rundata_entry(dirs[0], 28)),
                             os.path.join(directory, _rundata_entry(directory, 28)))
            _run(exe, directory)
    except RuntimeError as err:
        print(f"{INITIAL}: run failed: {err}", flush=True)
        return False

    # the first record has the state of the dump
    dumps = _read_dumps(os.path.join(dirs[0], _rundata_entry(dirs[0], 28)))
    items = next(d[1] for d in dumps if d[0] >= TIME_INITIAL - TOL_TIME)
    columns = {"psi": _item_values(items["vss/psi"]), "snow_dep": _item_values(items["snow/depth"])}
    results = []
    for directory in dirs[1:]:
        with h5py.File(os.path.join(directory, _rundata_entry(directory, ENTRY_HDF5))) as f:
            results.append({n.split()[-1]: v["value"][:] for n, v in f["VARIABLES"].items()})
        for name, expected in columns.items():
            first = results[-1][name][..., 0]
            first = first[first != -1.0]  # the file has only the upper cells
            if first.size == 0 or not np.isin(first, np.float32(expected)).all():
                messages.append(f"{directory}: {name} at the start is not that of the dump")

    # both runs give the same results
    for name in results[0]:
        n = min(results[0][name].shape[-1], results[1][name].shape[-1])
        a, b = (r[name][..., :n] for r in results)
        if name != "theta" and not np.allclose(a, b, rtol=1.0e-6, atol=1.0e-6):
            messages.append(f"{name}: different results of the two runs")
    rows = [[line.split(",") for line in _read(os.path.join(d, _rundata_entry(d, 43)))[2:]]
            for d in dirs[1:]]
    if len(rows[0]) != len(rows[1]) or not rows[0]:
        messages.append("water balance: other number of rows")
    for a, b in zip(*rows):
        if abs(float(a[0]) - float(b[0]) - SHIFT_INITIAL) > 2.0e-3 or a[1:] != b[1:]:
            messages.append(f"water balance: different row at {a[0].strip()} h")
            break

    text = f"{INITIAL}: {'DIFFERENT' if messages else 'same'} ({len(rows[0])} rows of the balance)"
    print("\n".join([text] + [f"    {m}" for m in messages]), flush=True)
    return not messages


def _run_continuous(name: str, case: Case, exe: str) -> bool:
    directory = os.path.join(DIR_RUNS, name, "continuous")
    try:
        _copy_model(case.model, directory)
        _set_hotstart(directory, False, 0.0, case.interval, case.without)
        _run(exe, directory)
    except (RuntimeError, ValueError) as err:
        print(f"{name}: continuous run failed: {err}", flush=True)
        return False
    return True


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Checks that restarted runs equal the continuous run.")
    parser.add_argument("-c", "--case", action="append", choices=[*CASES, INITIAL],
                        help="case to run (default: all)")
    parser.add_argument("-m", "--model", help="run this model instead of the cases")
    parser.add_argument("-i", "--interval", type=float, default=24.0,
                        help="hours between dumps (with -m)")
    parser.add_argument("-t", "--times", type=float, nargs="+", default=[24.0],
                        help="restart times in hours (with -m)")
    parser.add_argument("--without", nargs="+", default=[], choices=COMPONENTS,
                        help="components to switch off (with -m)")
    parser.add_argument("-e", "--shetran-exe", default=settings.fn_shetran)
    parser.add_argument("-j", "--jobs", type=int, default=4,
                        help="runs at the same time")
    args = parser.parse_args()

    names = args.case or [*CASES, INITIAL]
    cases = {name: CASES[name] for name in names if name in CASES}
    if args.model:
        cases = {args.model: Case(args.model, args.interval, args.times,
                                  tuple(args.without))}
    exe = os.path.abspath(os.path.expanduser(args.shetran_exe))

    # the restarts of a case need its continuous run
    with ThreadPoolExecutor(args.jobs) as pool, ThreadPoolExecutor() as waiting:

        def check_case(item: tuple[str, Case]) -> list[bool]:
            name, case = item
            if not pool.submit(_run_continuous, name, case, exe).result():
                return [False]
            restarts = [pool.submit(_check_restart, name, case, time, exe)
                        for time in case.times]
            results = [r.result() for r in restarts]
            if case.again:
                results.append(pool.submit(_check_restart, name, case, case.times[-1],
                                           exe, case.times[0]).result())
            return results

        initial = None
        if INITIAL in names and not args.model:
            initial = pool.submit(_check_initial_state, exe)
        results = [r for rs in waiting.map(check_case, cases.items()) for r in rs]
        if initial:
            results.append(initial.result())
    print(f"{sum(results)} of {len(results)} tests passed")
    sys.exit(0 if all(results) else 1)


if __name__ == "__main__":
    main()
