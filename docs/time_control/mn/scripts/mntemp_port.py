"""
Line-by-line Python port of `MNTEMP` (src/nitrate/MNmod.f90) and of the MN
temperature response factors `MNEMT`/`MNENT` (segmented form, `ISQ10` false).

Used for

* validating the port against SHETRAN (`--validate mn_diag.csv`): the
  experimental build (`mnexp.patch`, `SHETRAN_MN_TA=1`) writes `TA(1)`,
  `DTUZ` and the soil temperature of the top and bottom cell of the first land
  element at every MN step; the port is driven with the same `TA`/`DTUZ`
  sequence and must give the same temperatures;
* the experiments T1-T5 in `analysis.md` (`--experiments`): soil temperature
  and response factors for 22 years of daily max/min air temperature of the
  Aire example (1980-2001), for the current 10 degC override, the real air
  temperature, other values of `Z2`, and per station.

The cell geometry for the depth mapping is the 1-D Slapton nitrate column
(`examples/Slapton-1D-1year-nitrate`), read from its HDF5 output.

Usage:
    python mntemp_port.py --experiments [--out ../results/port]
    python mntemp_port.py --validate /tmp/mnexp/runs/<run>/mn_diag.csv

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import argparse
import csv
import os

import numpy as np

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..",
                                    "..", ".."))
AIRE = os.path.join(REPO, "examples",
                    "Aire_at_Kildwick_Bridge-AllOptions-withdates", "model")

# MNTEMP constants (MNmod.f90:5047-5057)
NUM = 11
DEPTHC = 10.0
DIFF = 2.0e-5
DIFFGA = 2.0
TEMPR_INIT = 12.0
Z2_CODE = 50.0          # FRmod.f90:4391


def tridag(a, b, c, r):
    """Thomas algorithm, as utilsmod.f90:TRIDAG."""
    n = len(b)
    u = np.zeros(n)
    gam = np.zeros(n)
    bet = b[0]
    u[0] = r[0] / bet
    for j in range(1, n):
        gam[j] = c[j - 1] / bet
        bet = b[j] - a[j] * gam[j]
        u[j] = (r[j] - a[j] * u[j - 1]) / bet
    for j in range(n - 2, -1, -1):
        u[j] = u[j] - gam[j + 1] * u[j + 1]
    return u


class MnTemp:
    """State and one step of MNTEMP; `tempr` is the SAVEd profile."""

    def __init__(self, z2: float = Z2_CODE, diff: float = DIFF,
                 tinit: float = TEMPR_INIT):
        self.kfct = diff * ((NUM - 1.0) / z2) ** 2
        self.tempr = np.full(NUM, tinit)
        self.depth = np.arange(NUM) * DEPTHC / (NUM - 1)

    def step(self, ta1: float, dtuz: float) -> np.ndarray:
        k = self.kfct
        t = self.tempr
        grdtem = ta1 + DIFFGA
        n = NUM - 1                       # unknowns: nodes 2..NUM
        a = np.full(n, -k * dtuz)
        b = np.full(n, 1.0 + 2.0 * k * dtuz)
        c = np.full(n, -k * dtuz)
        r = np.zeros(n)
        # first unknown (node 2), known surface value
        a[0] = 0.0
        r[0] = k * grdtem + k * (-2.0 * t[1] + t[2])
        # interior (Fortran NCE = 2..NUM-2 -> python 1..n-2)
        for i in range(1, n - 1):
            r[i] = k * (t[i] - 2.0 * t[i + 1] + t[i + 2])
        # bottom, one-sided
        b[n - 1] = 1.0 + k * dtuz
        c[n - 1] = 0.0
        r[n - 1] = (t[NUM - 2] - t[NUM - 1]) * k
        ome = tridag(a, b, c, r)
        t1 = np.empty(NUM)
        t1[0] = grdtem
        t1[1:] = t[1:] + ome * dtuz
        self.tempr = t1
        return t1

    def at_depth(self, z: np.ndarray) -> np.ndarray:
        """Linear interpolation as in the MNTEMP cell loop."""
        return np.interp(z, self.depth, self.tempr,
                         right=self.tempr[-1])


def emt(t):
    """MNEMT, segmented (MNmod.f90:1086-1097)."""
    t = np.asarray(t, dtype=float)
    return np.select([t >= 30, t > 20, t > 10, t > 0],
                     [1.0, -0.5 + 0.05 * t, -0.1 + 0.03 * t, 0.02 * t], 0.0)


def ent(t):
    """MNENT, segmented (MNmod.f90:1250-1261)."""
    t = np.asarray(t, dtype=float)
    return np.select([t >= 30, t > 20, t > 10, t > 2],
                     [1.0, -0.5 + 0.05 * t, -0.1 + 0.03 * t,
                      -0.05 + 0.025 * t], 0.0)


class FineColumn:
    """Reference: backward-Euler heat conduction on a fine uniform grid.

    Node 0 at the surface (Dirichlet), nodes every `dz` to `zbot`, zero flux
    at the base (ghost node), same diffusivity as MNTEMP's effective value.
    The surface value is held for a day (`nsub` steps of `dt`), so one day is
    an affine map; it and the day-mean output at `depths` are precomputed.
    """

    def __init__(self, d: float, depths: np.ndarray, dz: float = 0.02,
                 zbot: float = 10.5, dt: float = 3600.0, nsub: int = 24,
                 tinit: float = TEMPR_INIT):
        z = np.arange(0.0, zbot + 0.5 * dz, dz)
        n = len(z) - 1                            # unknowns: nodes 1..N
        rr = d * dt / dz ** 2
        m = np.diag(np.full(n, 1.0 + 2.0 * rr))
        m += np.diag(np.full(n - 1, -rr), 1) + np.diag(np.full(n - 1, -rr), -1)
        m[-1, -2] = -2.0 * rr                     # ghost node: zero flux
        a = np.linalg.inv(m)                      # one step: t' = a t + b ts
        b = rr * a[:, 0]
        ak = np.eye(n)
        bk = np.zeros(n)
        s_sum = np.zeros((n, n))
        r_sum = np.zeros(n)
        for _ in range(nsub):
            ak = a @ ak
            bk = a @ bk + b
            s_sum += ak
            r_sum += bk
        self.a_day, self.b_day = ak, bk
        # interpolation weights of the output depths onto [surface, unknowns]
        w = np.zeros((len(depths), n + 1))
        for i, zz in enumerate(depths):
            j = min(int(zz // dz), n - 1)
            f = (zz - z[j]) / dz
            w[i, j] += 1.0 - f
            w[i, j + 1] += f
        self.out_t = w[:, 1:] @ (s_sum / nsub)
        self.out_s = w[:, 1:] @ (r_sum / nsub) + w[:, 0]
        self.t = np.full(n, tinit)

    def day(self, tsurf: float) -> np.ndarray:
        """Advance one day at constant surface temperature; day-mean output."""
        out = self.out_t @ self.t + self.out_s * tsurf
        self.t = self.a_day @ self.t + self.b_day * tsurf
        return out


# ---------------------------------------------------------------------------
def read_aire():
    """Daily (TAH+TAL)/2 of the Aire example, distinct stations only."""
    def load(fn):
        with open(os.path.join(AIRE, fn)) as f:
            rows = list(csv.reader(f))
        dates = [r[0][:10] for r in rows[1:]]
        vals = np.array([[float(x) for x in r[1:25]] for r in rows[1:]])
        return dates, vals
    d1, tmax = load("TimeSeries_MaxTemp_Aire_at_Kildwick_Bridge.csv")
    d2, tmin = load("TimeSeries_MinTemp_Aire_at_Kildwick_Bridge.csv")
    assert d1 == d2
    tmean = 0.5 * (tmax + tmin)
    # the 24 columns repeat 9 distinct series
    _, idx = np.unique(tmean, axis=1, return_index=True)
    idx = np.sort(idx)
    return d1, tmax[:, idx], tmin[:, idx], tmean[:, idx]


def run_daily(tmean_daily, dt_h=1.0, depths=None, **kw):
    """Drive MNTEMP with hourly steps, TA held for the day (BMETAL mode)."""
    m = MnTemp(**kw)
    if depths is None:
        depths = np.array([0.01, 0.1, 0.3, 0.5, 1.0, 2.0])
    nsub = int(round(24.0 / dt_h))
    out = np.empty((len(tmean_daily), len(depths)))
    for i, ta in enumerate(tmean_daily):
        acc = np.zeros(len(depths))
        for _ in range(nsub):
            m.step(ta, dt_h * 3600.0)
            acc += m.at_depth(depths)
        out[i] = acc / nsub
    return depths, out


def experiments(outdir: str) -> None:
    os.makedirs(outdir, exist_ok=True)
    dates, tmax, tmin, tmean = read_aire()
    ta = tmean[:, 0]
    years = np.array([int(d[:4]) for d in dates])

    # T0: steady state check with the 10 degC override
    m = MnTemp()
    for _ in range(10000):
        m.step(10.0, 3600.0)
    t0_dev = float(np.max(np.abs(m.tempr - 12.0)))

    lines = ["# MNTEMP port experiments (Aire daily (TAH+TAL)/2, station 1, "
             "1980-2001, hourly steps)",
             f"T0 max |T-12| after 10000 h at TA=10: {t0_dev:.3e} degC", ""]

    # T1: real air temperature, Z2 = 50 (current code with the override removed)
    cases = {
        "override 10 degC": dict(series=np.full_like(ta, 10.0), z2=50.0),
        "air T, Z2=50 (code)": dict(series=ta, z2=50.0),
        "air T, Z2=10 (=DEPTHC)": dict(series=ta, z2=10.0),
    }
    rows = []
    for name, c in cases.items():
        depths, ts = run_daily(c["series"], z2=c["z2"])
        sel = years >= 1981            # skip the spin-up year
        for j, z in enumerate(depths):
            tz = ts[sel, j]
            e_m, e_n = emt(tz), ent(tz)
            # seasonal amplitude: mean of yearly (max - min) of 30-day means
            amp = []
            for y in range(1981, 2002):
                yy = tz[years[sel] == y]
                mm = np.convolve(yy, np.ones(30) / 30, mode="valid")
                amp.append(mm.max() - mm.min())
            rows.append([name, z, tz.mean(), tz.min(), tz.max(),
                         float(np.mean(amp)), e_m.mean(), e_m.min(),
                         e_m.max(), e_n.mean(),
                         float(np.mean(e_m == 0.0))])
    hdr = ["case", "depth_m", "T_mean", "T_min", "T_max", "T_amp30d",
           "EMT_mean", "EMT_min", "EMT_max", "ENT_mean", "frac_EMT0"]
    with open(os.path.join(outdir, "T1_soil_temperature.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(hdr)
        for r in rows:
            w.writerow([r[0]] + [f"{x:.4g}" for x in r[1:]])
    lines.append("T1: see T1_soil_temperature.csv")

    # T2: effective diffusivity and damping depths implied by Z2
    yr, day = 365.25 * 86400.0, 86400.0
    with open(os.path.join(outdir, "T2_diffusivity.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["Z2_m", "k_1_per_s", "D_eff_m2_s", "d_annual_m",
                    "d_daily_m"])
        for z2 in (10.0, 20.0, 50.0, 100.0):
            k = DIFF * ((NUM - 1.0) / z2) ** 2
            d = k * (DEPTHC / (NUM - 1)) ** 2
            w.writerow([z2, f"{k:.3e}", f"{d:.3e}",
                        f"{np.sqrt(2 * d / (2 * np.pi / yr)):.3g}",
                        f"{np.sqrt(2 * d / (2 * np.pi / day)):.3g}"])
    lines.append("T2: see T2_diffusivity.csv")

    # T3: station spread (annual mean air temperature per distinct station)
    with open(os.path.join(outdir, "T3_station_spread.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["station_col", "TA_mean", "EMT_mean_0.1m"])
        for s in range(tmean.shape[1]):
            depths, ts = run_daily(tmean[:, s], z2=50.0)
            sel = years >= 1981
            w.writerow([s + 1, f"{tmean[sel, s].mean():.3f}",
                        f"{emt(ts[sel, 1]).mean():.4f}"])
    lines.append("T3: see T3_station_spread.csv")

    # T4: monthly mean factors at 0.1 m, override vs air T (1981-2001)
    depths, ts_air = run_daily(ta, z2=50.0)
    months = np.array([int(d[5:7]) for d in dates])
    sel = years >= 1981
    with open(os.path.join(outdir, "T4_monthly_factors.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["month", "TA_mean", "T_0.1m", "EMT_0.1m", "ENT_0.1m",
                    "EMT_override", "ENT_override"])
        for mo in range(1, 13):
            s2 = sel & (months == mo)
            t01 = ts_air[s2, 1]
            w.writerow([mo, f"{ta[s2].mean():.2f}", f"{t01.mean():.2f}",
                        f"{emt(t01).mean():.3f}", f"{ent(t01).mean():.3f}",
                        f"{float(emt(12.0)):.3f}", f"{float(ent(12.0)):.3f}"])
    lines.append("T4: see T4_monthly_factors.csv")

    # T5: MNTEMP (1 m nodes, D_eff from Z2=50) vs a fine-grid reference with
    # the same diffusivity and boundary conditions (0.02 m nodes to 10.5 m,
    # zero flux at the base), hourly steps, 1981-2001 after a 1-year spin-up.
    d_eff = DIFF * ((NUM - 1.0) / Z2_CODE) ** 2 * (DEPTHC / (NUM - 1)) ** 2
    depths = np.array([0.01, 0.1, 0.3, 0.5, 1.0])
    ref = FineColumn(d_eff, depths, dz=0.02, zbot=10.5)
    _, t_m = run_daily(ta, z2=Z2_CODE, depths=depths)
    t_r = np.array([ref.day(tday + DIFFGA) for tday in ta])
    sel = years >= 1981
    doy = np.array([(np.datetime64(d) - np.datetime64(d[:4] + "-01-01"))
                    .astype(int) for d in dates])
    w_ann = 2.0 * np.pi * doy / 365.25

    def annual(x):
        """amplitude and phase (days) of the annual harmonic."""
        a = np.column_stack([np.ones(sel.sum()), np.cos(w_ann[sel]),
                             np.sin(w_ann[sel])])
        c = np.linalg.lstsq(a, x, rcond=None)[0]
        return np.hypot(c[1], c[2]), np.arctan2(c[2], c[1]) * 365.25 / (2 * np.pi)

    with open(os.path.join(outdir, "T5_grid_resolution.csv"), "w",
              newline="") as f:
        w = csv.writer(f)
        w.writerow(["depth_m", "T_mean_mntemp", "T_mean_ref",
                    "A_annual_mntemp", "A_annual_ref", "lag_days_mntemp",
                    "lag_days_ref", "sd_daily_anom_mntemp",
                    "sd_daily_anom_ref", "rmse_daily", "EMT_mean_mntemp",
                    "EMT_mean_ref"])
        _, ph_air = annual(ta[sel] + DIFFGA)
        for j, z in enumerate(depths):
            xm, xr = t_m[sel, j], t_r[sel, j]
            am_, pm_ = annual(xm)
            ar_, pr_ = annual(xr)
            # anomaly from a 31-day running mean = synoptic variability
            k31 = np.ones(31) / 31
            an_m = xm[15:-15] - np.convolve(xm, k31, mode="valid")
            an_r = xr[15:-15] - np.convolve(xr, k31, mode="valid")
            w.writerow([z, f"{xm.mean():.3f}", f"{xr.mean():.3f}",
                        f"{am_:.3f}", f"{ar_:.3f}",
                        f"{(pm_ - ph_air):.1f}", f"{(pr_ - ph_air):.1f}",
                        f"{an_m.std():.3f}", f"{an_r.std():.3f}",
                        f"{np.sqrt(np.mean((xm - xr) ** 2)):.3f}",
                        f"{emt(xm).mean():.4f}", f"{emt(xr).mean():.4f}"])
    lines.append(f"T5: see T5_grid_resolution.csv (D_eff = {d_eff:.2e} m2/s)")

    open(os.path.join(outdir, "summary.txt"), "w").write(
        "\n".join(lines) + "\n")
    print("\n".join(lines))


def validate(fn_diag: str) -> None:
    """Drive the port with SHETRAN's TA/DTUZ sequence; compare temperatures.

    The top-cell and bottom-cell depths are taken as fit parameters only in
    the sense that the comparison uses the same mapping; here the 1-D Slapton
    column: top cell centre 0.01 m (2 cm cell), bottom cell below 10 m.
    """
    with open(fn_diag) as f:
        rows = list(csv.DictReader(f))
    m = MnTemp()
    dmax_top = dmax_bot = 0.0
    for r in rows:
        t1 = m.step(float(r["ta1_c"]), float(r["dtuz_s"]))
        # top cell: centre at half the 0.02 m top cell
        dmax_top = max(dmax_top, abs(m.at_depth(np.array([0.01]))[0]
                                     - float(r["temp_top_c"])))
        # bottom cell lies below DEPTHC -> deepest node (MNTEMP cell loop)
        dmax_bot = max(dmax_bot, abs(t1[-1] - float(r["temp_bot_c"])))
    print(f"{len(rows)} steps; max |T port - SHETRAN|: top cell "
          f"{dmax_top:.2e}, bottom cell {dmax_bot:.2e} degC "
          f"(output resolution 1e-4)")


def main() -> None:
    ap = argparse.ArgumentParser()
    ap.add_argument("--experiments", action="store_true")
    ap.add_argument("--validate")
    ap.add_argument("--out", default=os.path.join(
        os.path.dirname(__file__), "..", "results", "port"))
    a = ap.parse_args()
    if a.validate:
        validate(a.validate)
    if a.experiments:
        experiments(a.out)


if __name__ == "__main__":
    main()
