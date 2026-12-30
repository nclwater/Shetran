"""
Checks the discharge through the ZQ connections of a run, and compares it with a second run.

The first run is tested alone: the applied discharge against that of the table at the levels
of the end of the step. If a reference is given, both runs are compared for each connection:
hourly discharge, mean discharge, and level of the source link. The limits are those of
docs/time_control/work_plan02_zq/README.md. They are meant for `reservoir-ZQmodule-example`
without its first two years (--skip 17520).

The runs need the test output of SHETRAN (environment variable SHETRAN_TEST_ZQ=1).

usage: python check_zq_connections.py <run directory> [<reference directory>] [--skip <hours>]

Exit code 0 if all limits are kept.

(C) 2026, Sven Berendsen
"""

# General Imports
import argparse
import glob
import os
import sys

# Package Imports
import numpy as np
import pandas as pd

LIMIT_NSE = 5.0e-5  # 1-NSE of an hourly discharge
LIMIT_MEAN = 1.0e-4  # relative difference of the mean discharge
LIMIT_LEVEL = 0.5  # mm, root mean square difference of the source level
LIMIT_TABLE = 0.01  # mean |applied - table|, as fraction of the mean discharge of the table

FN_TEST = "zq_test.csv"


def read_connections(folder: str) -> dict:
    """One table per connection, in the order of the input file."""
    data = pd.read_csv(os.path.join(folder, FN_TEST))
    return {name: group.reset_index(drop=True) for name, group in data.groupby("connection", sort=False)}


def read_outlet(folder: str) -> np.ndarray:
    """Hourly discharge at the catchment outlet."""
    files = glob.glob(os.path.join(folder, "output_*_discharge_sim_regulartimestep.txt"))
    return np.genfromtxt(files[0], delimiter=",", skip_header=2, usecols=2)


def hourly(table: pd.DataFrame, skip: float) -> tuple[np.ndarray, np.ndarray]:
    """Mean discharge of each hour, and level of the source at its end."""
    time = np.r_[0.0, table["time_h"]]
    volume = np.r_[0.0, np.cumsum(table["discharge"] * table["step_h"])]
    hours = np.arange(np.ceil(skip), np.floor(time[-1]) + 0.5)
    return np.diff(np.interp(hours, time, volume)), np.interp(hours[1:], time[1:], table["level_source"])


def one_minus_nse(new: np.ndarray, reference: np.ndarray) -> float:
    spread = ((reference - reference.mean())**2).sum()
    error = ((new - reference)**2).sum()
    if spread == 0.0:
        return 0.0 if error == 0.0 else np.inf
    return error / spread


def count_moves(table: pd.DataFrame) -> int:
    """Number of movements of the opening; one movement may take several steps."""
    change = np.sign(np.diff(table["state"]).round(6))
    return int(((change != 0) & (change != np.r_[0, change[:-1]])).sum())


class Checker:
    """Prints values with their limits and counts those above it."""

    def __init__(self):
        self.n_failed = 0

    def show(self, name: str, value: float, limit: float, unit: str = ""):
        is_ok = abs(value) <= limit
        self.n_failed += not is_ok
        print(f"    {name:44s} {value:11.3g} {unit:3s} limit {limit:<8.2g} {'ok' if is_ok else 'ABOVE THE LIMIT'}")


def check_run(checker: Checker, connections: dict, skip: float):
    for name, table in connections.items():
        used = table[table["time_h"] > skip]
        step = used["step_h"]
        mean = np.average(used["discharge"], weights=step)
        off = np.average((used["discharge"] - used["table_discharge"]).abs(), weights=step)
        bias = np.average(used["discharge"] - used["table_discharge"], weights=step)
        print(f"  {name}: mean {mean:.4f} m3/s, range {used['discharge'].min():.2f} to {used['discharge'].max():.2f}, "
              f"source level {np.average(used['level_source'], weights=step):.4f} m, movements {count_moves(table)}")
        scale = np.average(used["table_discharge"].abs(), weights=step)
        if scale > 0.0:
            checker.show("applied against table, mean |difference|", off / scale, LIMIT_TABLE)
            print(f"    {'applied minus table, mean':44s} {bias / scale:11.3g}")


def compare_runs(checker: Checker, new: dict, reference: dict, skip: float):
    if len(new) != len(reference):
        sys.exit(f"{len(new)} connections, but {len(reference)} in the reference")
    for (name, a), b in zip(new.items(), reference.values()):
        print(f"  {name}:")
        (discharge_a, level_a), (discharge_b, level_b) = hourly(a, skip), hourly(b, skip)
        n = min(len(discharge_a), len(discharge_b))
        checker.show("discharge, hourly, 1-NSE", one_minus_nse(discharge_a[:n], discharge_b[:n]), LIMIT_NSE)
        if discharge_b[:n].mean() != 0.0:
            checker.show("mean discharge, relative difference", discharge_a[:n].mean() / discharge_b[:n].mean() - 1.0, LIMIT_MEAN)
        checker.show("level of the source, root mean square", 1.0e3 * ((level_a[:n] - level_b[:n])**2).mean()**0.5,
                     LIMIT_LEVEL, "mm")


def main():
    parser = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    parser.add_argument("run")
    parser.add_argument("reference", nargs="?")
    parser.add_argument("--skip", type=float, default=0.0, help="hours at the start that are not used (default: 0)")
    args = parser.parse_args()

    checker = Checker()
    new = read_connections(args.run)
    print(f"{args.run}, from {args.skip:g} h")
    check_run(checker, new, args.skip)
    if args.reference:
        print(f"against {args.reference}")
        compare_runs(checker, new, read_connections(args.reference), args.skip)
        a, b = (read_outlet(folder)[int(args.skip):] for folder in (args.run, args.reference))
        n = min(len(a), len(b))
        print(f"  catchment outlet: largest discharge {a.max():.2f}, reference {b.max():.2f} m3/s")
        checker.show("discharge, hourly, 1-NSE", one_minus_nse(a[:n], b[:n]), LIMIT_NSE)
    print(f"{checker.n_failed} values above their limit")
    sys.exit(1 if checker.n_failed else 0)


if __name__ == "__main__":
    main()
