"""
Experiments with the Python port of the snow routine (snowcol.py) and with
the step sequences of existing example runs.

Writes CSV tables to ../results/port/ and figures to ../results/figures/.

    python exp_port.py

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import csv
import math
import os

import numpy as np

import plotstyle
import snowcol as sc

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "..", "results", "port")
FIG = os.path.join(HERE, "..", "results", "figures")
EXAMPLES = os.path.join(HERE, "..", "..", "..", "..", "examples")

STEPS = [0.01, 0.02, 0.05, 0.1, 0.25, 0.5, 1.0, 2.0]


def write_csv(name: str, rows: list[dict]) -> None:
    os.makedirs(OUT, exist_ok=True)
    with open(os.path.join(OUT, name), "w", newline="") as f:
        w = csv.DictWriter(f, fieldnames=list(rows[0]))
        w.writeheader()
        for r in rows:
            w.writerow({
                k: (f"{v:.6g}" if isinstance(v, float) else v)
                for k, v in r.items()
            })


def centroid(rows, key, start="t_start", end="t_end"):
    """Time centroid of a per-step quantity spread evenly over its step."""

    m = sum(r[key] for r in rows)
    if m <= 0:
        return math.nan
    return sum(r[key] * 0.5 * (r[start] + r[end]) for r in rows) / m


# ----------------------------------------------------------------------------
# P1: degree-day melt of a pack at constant +5 degC, no rain
# ----------------------------------------------------------------------------
def p1_release_timing():
    rows = []
    series = {}
    for sd0 in (200.0, 1000.0):
        for dt in STEPS:
            st = sc.SnowState(sd=sd0)
            p = sc.SnowParams()
            t_total = 700.0 if sd0 > 500 else 150.0
            res = sc.run(st, p, sc.fixed_steps(t_total, dt),
                         lambda a, b: {"ta": 5.0, "precip_mm": 0.0})
            gone = next((r["t_end"] for r in res if r["sd"] <= 0.0), math.nan)
            melt = sum(r["melt"] for r in res)
            rel = sum(r["release"] for r in res)
            # intended delay: travel time of each slug, weighted by water
            # (computed from the SD after melt, as SHETRAN does)
            intended = sum(r["slug_in"] * sc.travel_time_h(r["sd"])
                           for r in res) / max(melt, 1e-12)
            delay = centroid(res, "release") - centroid(res, "melt")
            stranded = res[-1]["transit"]
            rows.append({
                "sd0_mm": sd0,
                "dt_h": dt,
                "pack_gone_h": gone,
                "melt_mm": melt,
                "released_mm": rel,
                "stranded_mm": stranded,
                "intended_delay_h": intended,
                "actual_delay_h": delay,
                "delay_error_h": delay - intended,
                "max_slugs": max(r["n_slugs"] for r in res) + 1,
                "max_transit_mm": max(r["transit"] for r in res),
            })
            series[(sd0, dt)] = res
    write_csv("p1_release_timing.csv", rows)
    return rows, series


# ----------------------------------------------------------------------------
# P2: slug count at the 400 limit; steady rain on snow, no melt (TA = +1)
# ----------------------------------------------------------------------------
def slugs_steady(sd_mm: float, dt: float) -> int:
    """Highest NSMC reached (incl. the new slug) for constant steps."""

    st = sc.SnowState(sd=sd_mm)
    p = sc.SnowParams()
    t = sc.travel_time_h(sd_mm)
    n = int(math.ceil(1.5 * t / dt)) + 5
    mx = 0
    for k in range(n):
        n_before = len(st.smelt)
        sc.element_step(st, p, dt, (k + 1) * dt, 1.0, 0.1)
        mx = max(mx, n_before + 1)
    return mx


def p2_slug_limit():
    rows = []
    for sd in (250, 500, 1000, 2000, 3000, 5000):
        t = sc.travel_time_h(sd)
        # largest step that overflows: bisection on dt
        lo, hi = 1e-5, 1.0
        for _ in range(40):
            mid = math.sqrt(lo * hi)
            if slugs_steady(sd, mid) > sc.MAX_SLUGS:
                lo = mid
            else:
                hi = mid
        dt_crit = lo
        row = {
            "sd_mm": sd,
            "travel_h": t,
            "dt_crit_h": dt_crit,
            "dt_crit_s": dt_crit * 3600,
        }
        for pmax in (0.2, 0.5, 1.0):
            row[f"rain_crit_mmh_pmax{pmax}"] = pmax / dt_crit
        rows.append(row)
    write_csv("p2_slug_limit.csv", rows)
    return rows


def p2b_oc_cut():
    """Max slugs after one ÷100 cut from the 0.5 h snow cap, step then grows
    by (1+PALFA) per step; melt in every step."""

    rows = []
    for palfa in (0.05, 0.15, 0.25):
        for ncut in (1, 3, 10):
            dts = []
            dt = 0.5
            for _ in range(ncut):
                dt = max(0.0003, dt * (1 + palfa) / 100.0)
                dts.append(dt)
            while dt < 0.5:
                dt = min(0.5, dt * (1 + palfa))
                dts.append(dt)
            dts += [0.5] * 100
            for sd in (500, 1000, 2000, 3000, 5000):
                st = sc.SnowState(sd=sd)
                p = sc.SnowParams()
                t = 0.0
                mx = 0
                for d in dts:
                    n_before = len(st.smelt)
                    t += d
                    sc.element_step(st, p, d, t, 1.0, 0.1)
                    mx = max(mx, n_before + 1)
                rows.append({
                    "palfa": palfa,
                    "consecutive_cuts": ncut,
                    "sd_mm": sd,
                    "max_slugs": mx,
                    "overflow": mx > sc.MAX_SLUGS
                })
    write_csv("p2b_oc_cut.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P3: real step sequences of the example models (no snow in them)
# ----------------------------------------------------------------------------
def _step_ends(model: str) -> np.ndarray:
    d = os.path.join(EXAMPLES, model, "compute")
    fn = [f for f in os.listdir(d) if "everytimestep" in f][0]
    t = []
    with open(os.path.join(d, fn)) as f:
        for r in list(csv.reader(f))[2:]:
            if len(r) > 1:
                t.append(float(r[1]))
    return np.array(t)


def p3_real_steps():
    models = [
        "38014-100m-SurfaceErrors", "foston100m", "dunsop", "Cobres",
        "Slapton", "reservoir-ZQmodule-example",
        "Aire_at_Kildwick_Bridge-simple",
        "Aire_at_Kildwick_Bridge-AllOptions-withdates"
    ]
    rows = []
    for m in models:
        try:
            te = _step_ends(m)
        except (FileNotFoundError, IndexError):
            continue
        dt = np.diff(np.concatenate([[0.0], te]))
        row = {
            "model": m,
            "n_steps": len(te),
            "sim_h": float(te[-1]),
            "min_dt_h": float(dt.min()),
            "p01_dt_h": float(np.quantile(dt, 0.01)),
            "median_dt_h": float(np.median(dt)),
        }
        # most steps in any window of the travel time (= slugs in transit
        # if melt or rain-on-snow happened in every step)
        for sd in (250, 500, 1000, 2000, 3000):
            T = sc.travel_time_h(sd)
            j = np.searchsorted(te, te + T, side="left")
            row[f"max_steps_in_travel_{sd}mm"] = int((j - np.arange(
                len(te))).max())
        rows.append(row)
    write_csv("p3_real_step_sequences.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P4: energy-budget method, step dependence (diurnal forcing)
# ----------------------------------------------------------------------------
def eb_forcing(t0, t1):
    """Diurnal forcing evaluated at the step end (as SHETRAN's full-met mode
    uses the record that covers the step end)."""

    t = t1
    h = t % 24.0
    ta = -1.0 + 5.0 * math.sin(2 * math.pi * (h - 9.0) / 24.0)
    rn = max(0.0, 350.0 * math.sin(math.pi * (h - 6.0) / 12.0)) - 40.0
    return {"ta": ta, "precip_mm": 0.0, "u": 3.0, "rn": rn, "vpd": 2.0}


def hourly(f):
    """Turns a continuous forcing into hourly records (value of the record
    that covers the step end, end-inclusive)."""

    def g(t0, t1):
        k = math.ceil(t1 - 1e-9)
        return f(k - 1.0, float(k))

    return g


def p4_energy_budget():
    rows = []
    series = {}
    for sd0, rhos in ((1000.0, 0.3), (300.0, 0.3), (150.0, 0.3)):
        for dt in STEPS:
            st = sc.SnowState(sd=sd0, ts=-1.0)
            p = sc.SnowParams(msm=2, rhos=rhos)
            res = sc.run(st, p, sc.fixed_steps(240.0, dt), hourly(eb_forcing))
            melt = sum(r["melt"] for r in res)
            gone = next((r["t_end"] for r in res if r["sd"] <= 0.0), math.nan)
            ts = np.array([r["ts"] for r in res])
            def melt_until(tt):
                return sum(r["melt"] for r in res if r["t_end"] <= tt + 1e-9)

            rows.append({
                "sd0_mm": sd0,
                "rhos": rhos,
                "dt_h": dt,
                "melt_mm_24h": melt_until(24.0),
                "melt_mm_48h": melt_until(48.0),
                "melt_mm_10d": melt,
                "pack_gone_h": gone,
                "min_ts_C": float(ts.min()),
                "n_ts_at_-50": int((ts <= -50.0).sum()),
            })
            series[(sd0, dt)] = res
    write_csv("p4_energy_budget.csv", rows)
    return rows, series


# ----------------------------------------------------------------------------
# P5: degree-day melt with hourly temperature records, TA sampled at the
# step end (full-met mode) vs exact hourly integration
# ----------------------------------------------------------------------------
def p5_ta_sampling():
    rows = []
    ddf = 2.0e-4
    days = 30
    nrec = 24 * days
    for mean in (0.0, 2.0, 4.0):
        for dt in (0.5, 1.0, 2.0):
            tot_err, day_rms = [], []
            for seed in range(20):
                rng = np.random.default_rng(seed)
                noise = np.zeros(nrec + 48)
                for k in range(1, len(noise)):
                    noise[k] = 0.9 * noise[k - 1] + rng.normal(0.0, 0.7)
                kk = np.arange(len(noise))
                ta = (mean + 5.0 * np.sin(2 * np.pi * (kk + 0.5 - 9.0) / 24.0) +
                      1.5 * np.sin(4 * np.pi * (kk + 0.5 - 3.0) / 24.0) + noise)
                rate = ddf * np.maximum(ta - 2.0, 0.0) * 3600.0  # mm/h per record
                exact_day = rate[:nrec].reshape(days, 24).sum(axis=1)
                for phase in np.arange(0.0, dt, 0.25):
                    melt_day = np.zeros(days + 1)
                    t = phase
                    while t < nrec - 1e-9:
                        te = t + dt
                        k = int(math.ceil(te - 1e-9)) - 1
                        # spread the step's melt over the days it covers
                        m = rate[k] * dt
                        d0 = int(t // 24)
                        melt_day[min(d0, days)] += m
                        t = te
                    tot_err.append(melt_day[:days].sum() / exact_day.sum() - 1)
                    ok = exact_day > 1.0
                    day_rms.append(float(np.sqrt(np.mean(
                        (melt_day[:days][ok] / exact_day[ok] - 1) ** 2))) if ok.any() else math.nan)
            rows.append({
                "ta_mean_C": mean,
                "dt_h": dt,
                "total_rel_error_mean": float(np.mean(tot_err)),
                "total_rel_error_absmax": float(np.max(np.abs(tot_err))),
                "daily_rel_error_rms": float(np.nanmean(day_rms)),
            })
    write_csv("p5_ta_sampling.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P6: slugs stranded when the pack disappears while TA > 0
# ----------------------------------------------------------------------------
def p6_stranded():
    rows = []
    for sd0 in (50.0, 200.0):
        for rain in (0.0, 5.0):
            for ta in (5.0, 10.0):
                for dt in (0.02, 0.05, 0.1, 0.5):
                    st = sc.SnowState(sd=sd0)
                    p = sc.SnowParams()
                    res = sc.run(st, p, sc.fixed_steps(200.0, dt),
                                 lambda a, b: {"ta": ta,
                                               "precip_mm": rain * (b - a)})
                    gone = next((r["t_end"] for r in res if r["sd"] <= 0.0),
                                math.nan)
                    rows.append({
                        "sd0_mm": sd0,
                        "rain_mmh": rain,
                        "ta_C": ta,
                        "dt_h": dt,
                        "pack_gone_h": gone,
                        "stranded_mm": res[-1]["transit"],
                        "stranded_slugs": res[-1]["n_slugs"],
                    })
    write_csv("p6_stranded.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P7: proposed delay-line routing vs current slugs (degree day, +5 degC)
# ----------------------------------------------------------------------------
def p7_delay_line():
    rows = []
    for sd0 in (200.0, 1000.0):
        t_total = 700.0 if sd0 > 500 else 150.0
        for dt in STEPS:
            forcing = (lambda a, b: {"ta": 5.0, "precip_mm": 0.0})
            st = sc.SnowState(sd=sd0)
            cur = sc.run(st, sc.SnowParams(), sc.fixed_steps(t_total, dt),
                         forcing)
            new = sc.run_delayline(sd0, sc.SnowParams(),
                                   sc.fixed_steps(t_total, dt), forcing)
            rows.append({
                "sd0_mm": sd0,
                "dt_h": dt,
                "delay_slugs_h": centroid(cur, "release") - centroid(cur, "melt"),
                "delay_delayline_h": centroid(new, "release") - centroid(new, "melt"),
                "released_delayline_mm": sum(r["release"] for r in new),
                "max_transit_slugs_mm": max(r["transit"] for r in cur),
                "max_transit_delayline_mm": max(r["transit"] for r in new),
                "max_slugs": max(r["n_slugs"] for r in cur) + 1,
            })
    write_csv("p7_delay_line.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P8: slug removal order. SHETRAN removes the first NCC slugs; the port
# filters. Count the steps where they would differ in all scenarios above.
# ----------------------------------------------------------------------------
def p8_fifo():
    rows = []

    def count(res):
        return sum(1 for r in res if r.get("fifo_violation"))

    # P1 and P7: degree day, +5 degC, constant steps
    for sd0 in (200.0, 1000.0):
        t_total = 700.0 if sd0 > 500 else 150.0
        for dt in STEPS:
            res = sc.run(sc.SnowState(sd=sd0), sc.SnowParams(),
                         sc.fixed_steps(t_total, dt),
                         lambda a, b: {"ta": 5.0, "precip_mm": 0.0})
            rows.append({"scenario": "P1 degree day +5 C", "sd0_mm": sd0,
                         "dt_h": dt, "steps": len(res),
                         "fifo_violations": count(res)})
    # P4: energy budget, diurnal forcing
    for sd0 in (1000.0, 300.0, 150.0):
        for dt in STEPS:
            res = sc.run(sc.SnowState(sd=sd0, ts=-1.0),
                         sc.SnowParams(msm=2, rhos=0.3),
                         sc.fixed_steps(240.0, dt), hourly(eb_forcing))
            rows.append({"scenario": "P4 energy budget", "sd0_mm": sd0,
                         "dt_h": dt, "steps": len(res),
                         "fifo_violations": count(res)})
    # P6: melt-out with and without rain
    for sd0 in (50.0, 200.0):
        for rain in (0.0, 5.0):
            for ta in (5.0, 10.0):
                for dt in (0.02, 0.05, 0.1, 0.5):
                    res = sc.run(sc.SnowState(sd=sd0), sc.SnowParams(),
                                 sc.fixed_steps(200.0, dt),
                                 lambda a, b, ta=ta, rain=rain: {
                                     "ta": ta, "precip_mm": rain * (b - a)})
                    rows.append({"scenario": f"P6 melt-out, rain {rain:g} mm/h, {ta:g} C",
                                 "sd0_mm": sd0, "dt_h": dt,
                                 "steps": len(res),
                                 "fifo_violations": count(res)})
    write_csv("p8_fifo.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# P9: energy budget at low wind speed. The unstable stability correction
# (1 - 10 Ri) grows like 1/U^2, and TS is updated explicitly.
# ----------------------------------------------------------------------------
def p9_low_wind():
    p = sc.SnowParams(msm=2, rhos=0.3)
    k = (0.4 / math.log((p.zus - p.zds) / p.zos))**2
    flux = []
    for u in (0.0, 0.01, 0.1, 0.25, 0.5, 1.0, 2.0, 3.0, 5.0):
        row = {"u_ms": u}
        for lab, ta, ts in (("unstable_ta-6_ts-1", -6.0, -1.0),
                            ("stable_ta+4_ts-1", 4.0, -1.0),
                            ("neutral_ta-1_ts-1", -1.0, -1.0)):
            with np.errstate(divide="ignore", invalid="ignore"):
                dn = np.float64(k) * u
                rich = (np.float64(9.81) * (p.zus - p.zds) * (ta - ts) /
                        ((ta + 273.0) * np.float64(u) * u))
                dn = dn / (1.0 + 10.0 * rich) if ta > ts else dn * (1.0 - 10.0 * rich)
                row[f"hfc_wm2_{lab}"] = float(sc.RHOA * sc.CPA * dn * (ta - ts))
        flux.append(row)
    write_csv("p9a_stability_flux.csv", flux)

    rows = []
    for u in (3.0, 1.0, 0.5, 0.25):
        def forc(t0, t1, u=u):
            d = eb_forcing(t0, t1)
            d["u"] = u
            return d

        for sd0 in (1000.0, 300.0):
            for dt in (0.01, 0.1, 0.5, 1.0, 2.0):
                res = sc.run(sc.SnowState(sd=sd0, ts=-1.0),
                             sc.SnowParams(msm=2, rhos=0.3),
                             sc.fixed_steps(240.0, dt), hourly(forc))
                rows.append({
                    "u_ms": u,
                    "sd0_mm": sd0,
                    "dt_h": dt,
                    "melt_mm_24h": sum(r["melt"] for r in res
                                       if r["t_end"] <= 24.0 + 1e-9),
                    "melt_mm_10d": sum(r["melt"] for r in res),
                    "min_ts_C": min(r["ts"] for r in res),
                })
    # relative to the 0.01 h run of the same case
    ref = {(r["u_ms"], r["sd0_mm"]): r for r in rows if r["dt_h"] == 0.01}
    for r in rows:
        b = ref[(r["u_ms"], r["sd0_mm"])]
        r["melt_24h_vs_0.01h"] = r["melt_mm_24h"] / b["melt_mm_24h"] - 1.0
        r["melt_10d_vs_0.01h"] = r["melt_mm_10d"] / b["melt_mm_10d"] - 1.0
    write_csv("p9b_low_wind_steps.csv", rows)
    return flux, rows


# ----------------------------------------------------------------------------
# P10: energy-budget evaporation/sublimation with the vapour-pressure units
# corrected (and with a Magnus ESAT); 10 days of the P4 forcing.
# ----------------------------------------------------------------------------
def p10_sublimation():
    rows = []
    for lab, po_hpa, esat in (("SHETRAN (hPa/Pa mixed)", False, "poly"),
                              ("units fixed", True, "poly"),
                              ("units fixed, Magnus ESAT", True, "magnus")):
        for vpd in (0.5, 2.0):
            def forc(t0, t1, vpd=vpd):
                d = eb_forcing(t0, t1)
                d["vpd"] = vpd
                return d

            for sd0 in (1000.0, 300.0):
                res = sc.run(sc.SnowState(sd=sd0, ts=-1.0),
                             sc.SnowParams(msm=2, rhos=0.3, po_hpa=po_hpa,
                                           esat=esat),
                             sc.fixed_steps(240.0, 0.1), hourly(forc))
                ev = np.array([r["evap"] for r in res])
                rows.append({
                    "variant": lab,
                    "vpd_hpa": vpd,
                    "sd0_mm": sd0,
                    "evap_mm_10d": float(ev.sum()),
                    "evap_mm_per_day": float(ev.sum() / 10.0),
                    "condensation_mm_10d": float(-ev[ev < 0].sum()),
                    "melt_mm_10d": sum(r["melt"] for r in res),
                    "swe_end_mm": res[-1]["swe"],
                    "min_ts_C": min(r["ts"] for r in res),
                })
    write_csv("p10_sublimation.csv", rows)
    return rows


# ----------------------------------------------------------------------------
# figures
# ----------------------------------------------------------------------------
def fig_release(series):
    plt = plotstyle.plt
    plotstyle.setup()
    fig, ax = plt.subplots(figsize=(6.4, 3.4))
    sd0 = 1000.0
    for i, dt in enumerate((0.05, 0.5, 2.0)):
        res = series[(sd0, dt)]
        t = np.array([r["t_end"] for r in res])
        cr = np.cumsum([r["release"] for r in res])
        ax.step(t, cr, where="post", color=plotstyle.SERIES[i],
                label=f"step {dt:g} h")
    res = series[(sd0, 0.05)]
    t = np.array([r["t_end"] for r in res])
    cm = np.cumsum([r["melt"] for r in res])
    ax.plot(t, cm, color=plotstyle.INK2, lw=1.0, ls="--", label="melt")
    ax.set_xlim(0, 30)
    ax.set_ylim(0, 45)
    ax.set_xlabel("time (h)")
    ax.set_ylabel("cumulative water (mm)")
    ax.set_title("Meltwater released by the slug store, 1000 mm pack at +5 °C")
    ax.legend(loc="upper left")
    fig.tight_layout()
    os.makedirs(FIG, exist_ok=True)
    fig.savefig(os.path.join(FIG, "port_release_timing.png"))
    plt.close(fig)


def main():
    r1, s1 = p1_release_timing()
    r2 = p2_slug_limit()
    r2b = p2b_oc_cut()
    r3 = p3_real_steps()
    r4, s4 = p4_energy_budget()
    r5 = p5_ta_sampling()
    r6 = p6_stranded()
    r7 = p7_delay_line()
    r8 = p8_fifo()
    r9a, r9b = p9_low_wind()
    r10 = p10_sublimation()
    fig_release(s1)
    for name, rows in (("P1", r1), ("P2", r2), ("P2b", r2b), ("P3", r3),
                       ("P4", r4), ("P5", r5), ("P6", r6),
                       ("P7", r7), ("P8", r8), ("P9a", r9a), ("P9b", r9b),
                       ("P10", r10)):
        print(f"\n== {name}")
        keys = list(rows[0])
        print(" | ".join(keys))
        for r in rows:
            print(" | ".join(
                f"{r[k]:.4g}" if isinstance(r[k], float) else str(r[k])
                for k in keys))


if __name__ == "__main__":
    main()
