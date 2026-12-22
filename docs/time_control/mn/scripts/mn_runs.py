"""
Builds and runs the SHETRAN model variants used in the MN (nitrate) analysis.

Every variant is a copy of `examples/Slapton-1D-1year-nitrate/model`,
changed by a list of edits. The runs use the experimental build described in
`mnexp.patch` (applied to a copy of the source outside the repository). With
no environment variables set it behaves exactly like the release build, but
it also writes `mn_diag.csv` (one line per MN step, first land element) and
reads:

* `SHETRAN_MN_TA`: 0 = `TA` overwritten with 10 degC by MN (current code);
  1 = MN uses `TA(1)` as read from the met input.
* `SHETRAN_MN_FERT`: 0 = scheduled additions are applied when
  `UZNOW + DTUZ/3600 > event` (current code; `UZNOW` is already the end of the
  step); 1 = when `UZNOW > event`.
* `SHETRAN_MN_NANINIT`: 1 = every real MN work array is set to NaN right
  after allocation (test for reads of unset values).

`mn_diag.csv` columns: time (h, end of step), `DTUZ` (s), `TA(1)`, soil
temperature of the top and bottom cell, the two addition flags, and the
column totals over the step (kg N m-2, CO2 in kg C m-2) of nitrate addition
(including deposition), ammonium addition, gross mineralisation,
immobilisation, nitrification, denitrification, actual plant uptake,
volatilisation, CO2, potential plant uptake, and `EMT` of the top cell.

Usage:
    python mn_runs.py --exe /tmp/mnexp/src/build/release/bin/shetran \
                      [--release ../../../../build/release/bin/shetran] [names...]
    python mn_runs.py --list

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import argparse
import csv
import os
import re
import shutil
import subprocess
import time

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..",
                                    "..", ".."))
EXAMPLES = os.path.join(REPO, "examples")
BASE = os.path.join(EXAMPLES, "Slapton-1D-1year-nitrate", "model")
AIRE = os.path.join(EXAMPLES, "Aire_at_Kildwick_Bridge-AllOptions-withdates",
                    "model")
RUNROOT = os.environ.get("MNEXP_RUNROOT", "/tmp/mnexp/runs")


# ----------------------------------------------------------------------------
# edit helpers
# ----------------------------------------------------------------------------
def _rundata(d: str) -> str:
    return [os.path.join(d, f) for f in os.listdir(d)
            if f.startswith("rundata_")][0]


def set_entry(d: str, num: int, value: str) -> None:
    fn = _rundata(d)
    lines = open(fn).read().splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"^\s*{num}\s*:", line):
            lines[i + 1] = value
            break
    else:
        raise KeyError(num)
    open(fn, "w").write("\n".join(lines) + "\n")


def set_tmax(d: str, tmax: float) -> None:
    """FR20 is read as (4F7.0, L7): PMAX, PALFA, QMAX, TMAX, BSOFT."""
    fn = os.path.join(d, "input_slap_frd.txt")
    lines = open(fn).read().splitlines()
    i = [k for k, s in enumerate(lines) if s.startswith(":FR20")][0]
    f = lines[i + 1]
    lines[i + 1] = f[:21] + f"{tmax:7.3f}" + f[28:]
    open(fn, "w").write("\n".join(lines) + "\n")


def write_temperature(d: str, tmax_series, tmin_series, label: str) -> None:
    """Daily TAH/TAL files (one value per EPD record, DTMET3 = 24 h)."""
    for fn, ser, what in (("input_slap_tmax.txt", tmax_series, "maximum"),
                          ("input_slap_tmin.txt", tmin_series, "minimum")):
        with open(os.path.join(d, fn), "w") as f:
            f.write(f"Daily {what} air temperature (deg C), one value per EPD "
                    f"record (DTMET3 = 24 h): {label}\n")
            for v in ser:
                f.write(f"{v:.2f}\n")
    set_entry(d, 45, "input_slap_tmax.txt")
    set_entry(d, 46, "input_slap_tmin.txt")


def aire_1990_station1(ndays: int = 400):
    """Aire example, column 1, from 1990-01-01 (a UK annual cycle)."""
    out = []
    for fn in ("TimeSeries_MaxTemp_Aire_at_Kildwick_Bridge.csv",
               "TimeSeries_MinTemp_Aire_at_Kildwick_Bridge.csv"):
        with open(os.path.join(AIRE, fn)) as f:
            rows = list(csv.reader(f))[1:]
        i0 = [k for k, r in enumerate(rows) if r[0].startswith("1990-01-01")][0]
        out.append([float(r[1]) for r in rows[i0:i0 + ndays]])
    return out


# ----------------------------------------------------------------------------
# variants: name -> (edits, environment)
# ----------------------------------------------------------------------------
def _ta(d, kind):
    if kind == "10":
        write_temperature(d, [12.0] * 400, [8.0] * 400,
                          "constant 12 / 8, mean 10")
    elif kind == "aire":
        tx, tn = aire_1990_station1()
        write_temperature(d, tx, tn, "Aire example column 1, 1990")


def short_plant_table(d: str, nkeep: int = 5) -> None:
    """Keep the first `nkeep` CDI/CDIT rows of plant type 1 (table ends at
    day 140 for nkeep = 5)."""
    fn = os.path.join(d, "input_slap_mnpl.txt")
    with open(fn) as f:
        lines = f.read().splitlines()
    i = next(k for k, ln in enumerate(lines) if ln.startswith(":MNP10"))
    n = int(lines[i + 1].split()[0])
    lines[i + 1] = f"    {nkeep}"
    j = next(k for k, ln in enumerate(lines) if ln.startswith(":MNP11"))
    del lines[j + 1 + nkeep:j + 1 + n]
    with open(fn, "w") as f:
        f.write("\n".join(lines) + "\n")


VARIANTS = {
    "base": ([], {}),
    "tmax-0.1": ([lambda d: set_tmax(d, 0.1)], {}),
    "tmax-0.25": ([lambda d: set_tmax(d, 0.25)], {}),
    "tmax-0.5": ([lambda d: set_tmax(d, 0.5)], {}),
    "tmax-2": ([lambda d: set_tmax(d, 2.0)], {}),
    "fert-fix-1h": ([], {"SHETRAN_MN_FERT": "1"}),
    "fert-fix-2h": ([lambda d: set_tmax(d, 2.0)], {"SHETRAN_MN_FERT": "1"}),
    "fert-fix-0.25h": ([lambda d: set_tmax(d, 0.25)],
                       {"SHETRAN_MN_FERT": "1"}),
    "ta10-file": ([lambda d: _ta(d, "10")], {"SHETRAN_MN_TA": "1"}),
    "ta-aire-override": ([lambda d: _ta(d, "aire")], {}),
    "ta-aire": ([lambda d: _ta(d, "aire")], {"SHETRAN_MN_TA": "1"}),
    "ta-aire-tmax-0.25": ([lambda d: _ta(d, "aire"),
                           lambda d: set_tmax(d, 0.25)],
                          {"SHETRAN_MN_TA": "1"}),
    "base-nan": ([], {"SHETRAN_MN_NANINIT": "1"}),
    "plant-table-140d": ([short_plant_table], {}),
}


def prepare(name: str) -> str:
    d = os.path.join(RUNROOT, name)
    if os.path.isdir(d):
        shutil.rmtree(d)
    shutil.copytree(BASE, d)
    for e in VARIANTS[name][0]:
        e(d)
    return d


def run(name: str, exe: str) -> tuple[str, int, float]:
    d = prepare(name)
    env = dict(os.environ)
    for k in ("SHETRAN_MN_TA", "SHETRAN_MN_FERT", "SHETRAN_MN_NANINIT"):
        env.pop(k, None)
    env.update(VARIANTS[name][1])
    t0 = time.time()
    with open(os.path.join(d, "shetran_stdout.log"), "w") as log:
        p = subprocess.run([exe, "-f", _rundata(d)], cwd=d, env=env,
                           stdout=log, stderr=subprocess.STDOUT)
    return name, p.returncode, time.time() - t0


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--exe", default="/tmp/mnexp/src/build/release/bin/shetran")
    ap.add_argument("--release",
                    default=os.path.join(REPO, "build", "release", "bin",
                                         "shetran"),
                    help="release build; runs 'base' a second time as "
                         "'base-release' for the identity check")
    ap.add_argument("--list", action="store_true")
    ap.add_argument("names", nargs="*")
    a = ap.parse_args()
    if a.list:
        print("\n".join(VARIANTS))
        return
    names = a.names or list(VARIANTS)
    for n in names:
        print(*run(n, a.exe))
    if not a.names:
        VARIANTS["base-release"] = VARIANTS["base"]
        print(*run("base-release", a.release))


if __name__ == "__main__":
    main()
