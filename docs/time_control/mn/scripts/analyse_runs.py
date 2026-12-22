"""
Tabulate the MN experiment runs made by `mn_runs.py`.

Reads, per variant in RUNROOT:

* `mn_diag.csv` (experimental build, `mnexp.patch`): per MN step, `TA(1)`,
  `DTUZ`, top/bottom soil temperature, the event flags and the column
  integrals (kg m-2 per step) of the MN process rates of the first land
  element;
* `output_slap_mn-extraN.txt` / `-extraC.txt`: MN's own end-of-run totals;
* `output_slap-shegraph.h5`: the nitrate concentration profile `c_c_dr 1`
  (relative to `MNCREF` = 1e-2 kg m-3, i.e. x10 gives mg N/l).

Writes to ../results/shetran:

* `process_totals.csv`: annual column totals (kg N/ha, CO2 in kg C/ha);
* `event_timing.csv`: step in which each scheduled N/C event was applied;
* `nitrate_profile.csv`: mean/max nitrate (mg N/l) at fixed depths;
* `mn_totals.csv`: MN's end totals;
* `plant_table_end.csv`: uptake before/after the end of the canopy table
  (`base` against `plant-table-140d`);
* `nan_check.txt`: `base-nan` (MN work arrays NaN after allocation) against
  `base`;
* `monthly_base_vs_ta-aire.csv`: monthly process totals and nitrate at
  0.25 m, fixed 10 degC against the real air temperature;
* `summary.txt`: process totals and profile relative to `base`.

Usage:
    python analyse_runs.py [--runroot /tmp/mnexp/runs]

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import argparse
import csv
import os
import re
from datetime import datetime

import h5py
import numpy as np

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "..", "results", "shetran")
T0 = datetime(1990, 1, 1)
PROC = ["nanit", "naamm", "miner", "immob", "nitrif", "denit", "plupt",
        "volat", "co2", "plpot"]
DEPTHS = [0.05, 0.25, 0.5, 1.0, 2.0]
KGM2_TO_KGHA = 1.0e4
REL_TO_MGL = 1.0e-2 * 1.0e3          # MNCREF (kg/m3) -> mg/l


def _num(x: str) -> float:
    """ES14.6 drops the exponent letter for |exponent| > 99 (2.6-307)."""
    x = x.strip()
    if x in ("T", "F"):
        return float(x == "T")
    return float(re.sub(r"(\d)([+-]\d{3})$", r"\1E\2", x))


def read_diag(fn: str) -> dict[str, np.ndarray]:
    with open(fn) as f:
        rd = csv.reader(f)
        hdr = next(rd)
        rows = [[_num(v) for v in r] for r in rd]
    a = np.array(rows)
    return {h: a[:, i] for i, h in enumerate(hdr)}


def read_events(fn: str, key: str) -> list[float]:
    """Scheduled event times (hours from T0) of an MNFN/MNFC file."""
    out = []
    with open(fn) as f:
        lines = f.read().splitlines()
    for i, ln in enumerate(lines):
        if ln.startswith(key):
            y, mo, d, h, mi = (int(v) for v in lines[i + 1].split()[:5])
            out.append((datetime(y, mo, d, h, mi) - T0).total_seconds()
                       / 3600.0)
    return out


def read_totals(fn: str) -> dict[str, float]:
    """Last value of each 'label = value' line of an MN extra output."""
    out: dict[str, float] = {}
    with open(fn) as f:
        for ln in f:
            if "=" in ln and "time" not in ln:
                k, v = ln.split("=", 1)
                try:
                    out[k.strip()] = float(v)
                except ValueError:
                    pass
    return out


def nitrate_profile(fn: str) -> dict[str, float]:
    with h5py.File(fn) as f:
        thk = f["CONSTANTS/vert_thk"][()][1, 1, 0, :]
        c = f["VARIABLES/  2 c_c_dr 1/value"][()][1, 1, :, :]
    n = int(np.sum(thk > 0))
    zc = np.cumsum(thk[:n]) - 0.5 * thk[:n]   # top-down cell centres
    c = c[:n] * REL_TO_MGL
    out = {}
    for z in DEPTHS:
        j = int(np.argmin(np.abs(zc - z)))
        out[f"mean_{z:g}m"] = float(c[j].mean())
        out[f"max_{z:g}m"] = float(c[j].max())
    return out


def nan_check(runroot: str) -> list[str]:
    """base-nan against base: HDF5 identical? where are the NaNs?"""
    a = os.path.join(runroot, "base", "output_slap-shegraph.h5")
    b = os.path.join(runroot, "base-nan", "output_slap-shegraph.h5")
    diff = []
    with h5py.File(a) as fa, h5py.File(b) as fb:
        def cmp(name, obj):
            if isinstance(obj, h5py.Dataset):
                if not np.array_equal(obj[()], fb[name][()], equal_nan=True):
                    diff.append(name)
        fa.visititems(cmp)
    ta = read_totals(os.path.join(runroot, "base", "output_slap_mn-extraN.txt"))
    tb = read_totals(os.path.join(runroot, "base-nan",
                                  "output_slap_mn-extraN.txt"))
    d = read_diag(os.path.join(runroot, "base-nan", "mn_diag.csv"))
    nan_cols = [k for k, v in d.items() if np.isnan(v).any()]
    return ["# base-nan: every real MN work array = NaN after ALLOCATE",
            f"HDF5 datasets differing from base: {diff or 'none'}",
            f"MN nitrogen totals equal to base: {ta == tb}",
            "mn_diag.csv columns with NaN (diagnostic sums run over "
            f"NCOLMB:NCETOP, MN computes NBOTCE:NCETOP): {nan_cols}"]


def plant_table(runroot: str) -> list[list]:
    rows = []
    for v in ("base", "plant-table-140d"):
        d = read_diag(os.path.join(runroot, v, "mn_diag.csv"))
        day = d["uznow_h"] / 24.0
        u = d["plupt"] * KGM2_TO_KGHA
        p = d["plpot"] * KGM2_TO_KGHA
        i = int(np.argmax(p))
        rows.append([v, f"{u.sum():.2f}", f"{u[day < 140.0].sum():.2f}",
                     f"{u[day >= 140.1].sum():.2f}", f"{p.sum():.0f}",
                     f"{p[i]:.0f}", f"{day[i]:.3f}"])
    return rows


def monthly(runroot: str) -> list[list]:
    out = []
    data = {}
    for v in ("base", "ta-aire"):
        d = read_diag(os.path.join(runroot, v, "mn_diag.csv"))
        mon = np.minimum((d["uznow_h"] / 24.0 / 30.44).astype(int), 11)
        with h5py.File(os.path.join(runroot, v,
                                    "output_slap-shegraph.h5")) as f:
            thk = f["CONSTANTS/vert_thk"][()][1, 1, 0, :]
            c = f["VARIABLES/  2 c_c_dr 1/value"][()][1, 1, :, :]
            t = f["VARIABLES/  2 c_c_dr 1/time"][()]
        n = int(np.sum(thk > 0))
        zc = np.cumsum(thk[:n]) - 0.5 * thk[:n]
        j = int(np.argmin(np.abs(zc - 0.25)))
        cm = np.minimum((t / 24.0 / 30.44).astype(int), 11)
        data[v] = (d, mon, c[j] * REL_TO_MGL, cm)
    for m in range(12):
        row = [m + 1, f"{data['ta-aire'][0]['ta1_c'][data['ta-aire'][1] == m].mean():.2f}"]
        for k in ("miner", "nitrif", "plupt", "co2"):
            for v in ("base", "ta-aire"):
                d, mon = data[v][0], data[v][1]
                row.append(f"{d[k][mon == m].sum() * KGM2_TO_KGHA:.3f}")
        for v in ("base", "ta-aire"):
            row.append(f"{data[v][2][data[v][3] == m].mean():.3f}")
        out.append(row)
    return out


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--runroot", default=os.environ.get(
        "MNEXP_RUNROOT", "/tmp/mnexp/runs"))
    a = ap.parse_args()
    os.makedirs(OUT, exist_ok=True)
    variants = sorted(d for d in os.listdir(a.runroot)
                      if os.path.isfile(os.path.join(a.runroot, d,
                                                     "mn_diag.csv"))
                      and d != "base-nan")
    variants.remove("base")
    variants.insert(0, "base")

    tot, ev, prof, mnt = {}, [], {}, {}
    for v in variants:
        rd = os.path.join(a.runroot, v)
        d = read_diag(os.path.join(rd, "mn_diag.csv"))
        tot[v] = {p: float(np.sum(d[p])) * KGM2_TO_KGHA for p in PROC}
        tot[v]["steps"] = len(d["dtuz_s"])
        tot[v]["T_top_mean"] = float(np.sum(d["temp_top_c"] * d["dtuz_s"])
                                     / np.sum(d["dtuz_s"]))
        tot[v]["EMT_top_mean"] = float(np.sum(d["emt_top"] * d["dtuz_s"])
                                       / np.sum(d["dtuz_s"]))
        for flag, fn, key in (("isaddn", "input_slap_mnfn.txt", ":MNFN01"),
                              ("isaddc", "input_slap_mnfc.txt", ":MNFC01")):
            sched = [t for t in read_events(os.path.join(rd, fn), key)
                     if t < 8760.0]
            idx = np.nonzero(d[flag] > 0.5)[0]
            for k, t in enumerate(sched):
                if k < len(idx):
                    i = idx[k]
                    t1 = d["uznow_h"][i]
                    t0 = t1 - d["dtuz_s"][i] / 3600.0
                    ev.append([v, flag[-1].upper(), t, t0, t1,
                               t0 <= t <= t1, t - t1])
                else:
                    ev.append([v, flag[-1].upper(), t, None, None, False,
                               None])
        prof[v] = nitrate_profile(os.path.join(rd,
                                               "output_slap-shegraph.h5"))
        tn = read_totals(os.path.join(rd, "output_slap_mn-extraN.txt"))
        tc = read_totals(os.path.join(rd, "output_slap_mn-extraC.txt"))
        mnt[v] = {
            "N_total": tn.get("total nitrogen (kg n m-2)"),
            "N_added": tn.get("total nitrogen added (kg n m-2)"),
            "N_lost": tn.get("total nitrogen lost (kg n m-2)"),
            "C_total": tc.get("total carbon (kg c m-2)"),
            "C_added": tc.get("total carbon added (kg c m-2)"),
            "CO2_lost": tc.get("total co2 lost (kg c m-2)"),
        }

    cols = ["steps", "T_top_mean", "EMT_top_mean"] + PROC
    with open(os.path.join(OUT, "process_totals.csv"), "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["variant"] + cols)
        for v in variants:
            w.writerow([v] + [f"{tot[v][c]:.5g}" for c in cols])
    with open(os.path.join(OUT, "event_timing.csv"), "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["variant", "type", "scheduled_h", "step_start_h",
                    "step_end_h", "scheduled_in_step", "scheduled_minus_end_h"])
        for r in ev:
            w.writerow([r[0], r[1], f"{r[2]:.3f}"]
                       + ["" if x is None else f"{x:.3f}" for x in r[3:5]]
                       + [r[5], "" if r[6] is None else f"{r[6]:.3f}"])
    pk = list(prof[variants[0]].keys())
    with open(os.path.join(OUT, "nitrate_profile.csv"), "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["variant"] + pk)
        for v in variants:
            w.writerow([v] + [f"{prof[v][k]:.4g}" for k in pk])
    mk = list(mnt[variants[0]].keys())
    with open(os.path.join(OUT, "mn_totals.csv"), "w", newline="") as f:
        w = csv.writer(f)
        w.writerow(["variant"] + mk)
        for v in variants:
            w.writerow([v] + [f"{mnt[v][k]:.8g}" for k in mk])

    open(os.path.join(OUT, "nan_check.txt"), "w").write(
        "\n".join(nan_check(a.runroot)) + "\n")
    with open(os.path.join(OUT, "plant_table_end.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["variant", "uptake_kgNha", "uptake_day_lt_140",
                    "uptake_day_ge_140.1", "potential_kgNha",
                    "max_potential_step", "day_of_max"])
        w.writerows(plant_table(a.runroot))
    with open(os.path.join(OUT, "monthly_base_vs_ta-aire.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["month", "TA_mean"]
                   + [f"{k}_{v}" for k in ("miner", "nitrif", "plupt", "co2")
                      for v in ("base", "ta-aire")]
                   + ["NO3_0.25m_base", "NO3_0.25m_ta-aire"])
        w.writerows(monthly(a.runroot))

    # relative to base
    lines = ["# MN runs, relative change vs base (%); absolute base values "
             "in process_totals.csv / nitrate_profile.csv", ""]
    keys = ["miner", "immob", "nitrif", "denit", "plupt", "volat", "co2"]
    pkeys = ["mean_0.25m", "mean_1m", "mean_2m", "max_1m"]
    lines.append("variant".ljust(22) + "".join(k.rjust(11) for k in
                                                keys + pkeys))
    for v in variants:
        s = v.ljust(22)
        for k in keys:
            b = tot["base"][k]
            s += (f"{100.0 * (tot[v][k] - b) / b:11.2f}" if b else
                  f"{'n/a':>11}")
        for k in pkeys:
            b = prof["base"][k]
            s += f"{100.0 * (prof[v][k] - b) / b:11.2f}"
        lines.append(s)
    open(os.path.join(OUT, "summary.txt"), "w").write("\n".join(lines) + "\n")
    print("\n".join(lines))


if __name__ == "__main__":
    main()
