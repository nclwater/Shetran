"""
Analyses the SHETRAN runs made by shetran_runs.py.

Reads `snow_diag.csv`, the mass balance (rundata entry 43), the every-step
and regular discharge outputs (entries 44 and 41) and `run_info.json` of
each run in RUNROOT. Writes CSV tables to ../results/shetran/ and figures
to ../results/figures/.

    python analyse_runs.py

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import json
import math
import os

import numpy as np
import pandas as pd

import plotstyle
import shetran_runs as sr
import snowcol as sc

HERE = os.path.dirname(os.path.abspath(__file__))
OUT = os.path.join(HERE, "..", "results", "shetran")
FIG = os.path.join(HERE, "..", "results", "figures")
RUNROOT = sr.RUNROOT


# ----------------------------------------------------------------------------
# readers
# ----------------------------------------------------------------------------
def rdir(name):
    return os.path.join(RUNROOT, name)


def info(name) -> dict:
    fn = os.path.join(rdir(name), "run_info.json")
    return json.load(open(fn)) if os.path.isfile(fn) else {}


def diag(name) -> tuple[pd.DataFrame, float]:
    fn = os.path.join(rdir(name), "snow_diag.csv")
    with open(fn) as f:
        area = float(f.readline().split("=")[1])
    df = pd.read_csv(fn, comment="#", skipinitialspace=True)
    df["t_end_h"] = df["t_start_h"] + df["dt_h"]
    return df, area


def massbal(name) -> pd.DataFrame:
    fn = os.path.join(rdir(name), sr.get_entry(rdir(name), 43))
    df = pd.read_csv(fn, skiprows=1, skipinitialspace=True)
    df.columns = [c.strip() for c in df.columns]
    return df


def q_regular(name) -> pd.DataFrame:
    fn = os.path.join(rdir(name), sr.get_entry(rdir(name), 41))
    df = pd.read_csv(fn, skiprows=1)
    df.columns = [c.strip() for c in df.columns]
    return df


def step_ends(name) -> np.ndarray:
    fn = os.path.join(rdir(name), sr.get_entry(rdir(name), 44))
    df = pd.read_csv(fn, skiprows=1)
    return df.iloc[:, 1].to_numpy(dtype=float)


def save(df: pd.DataFrame, fname: str) -> None:
    os.makedirs(OUT, exist_ok=True)
    df.to_csv(os.path.join(OUT, fname), index=False, float_format="%.6g")


def nse(sim, ref):
    sim, ref = np.asarray(sim), np.asarray(ref)
    return 1.0 - np.sum((sim - ref)**2) / np.sum((ref - ref.mean())**2)


# ----------------------------------------------------------------------------
# A: Aire, real catchment
# ----------------------------------------------------------------------------
AIRE_TMAX = 2.0
SNOW_WINDOW = (0.0, 1500.0)  # h, all snow in 1980 lies within the first ~1350 h


def aire():
    variants = [
        "aire-cap-off", "aire-cap-1.0", "aire-cap-0.5", "aire-cap-0.25",
        "aire-cap-0.1", "aire-cap-0.5-elem"
    ]
    ref_name = "aire-cap-0.1"
    qref = q_regular(ref_name)
    col = qref.columns[2]
    t = qref["Time(hours)"].to_numpy(float)
    win = (t >= SNOW_WINDOW[0]) & (t < SNOW_WINDOW[1])
    rows = []
    for v in variants:
        if not info(v):
            continue
        d, area = diag(v)
        mm = 1000.0 / area  # m3 -> mm over the land area
        capped = d["cap_binding"] == 1
        active = (d["n_melt"] > 0) | (d["n_newslug"] > 0)
        cap_v = d["tsnow_h"].where(d["tsnow_h"] < AIRE_TMAX).min()
        uncapped_active = active & (d["dt_h"] > (cap_v if not math.isnan(cap_v)
                                                 else AIRE_TMAX) + 1e-9)
        q = q_regular(v)
        mb = massbal(v)
        rows.append({
            "run": v,
            # only these were re-run one at a time; the others ran in parallel
            "runtime_s_sequential": info(v).get("runtime_s") if v in (
                "aire-cap-off", "aire-cap-0.5", "aire-cap-0.5-elem",
                "aire-cap-0.1") else math.nan,
            "n_steps": len(d),
            "steps_cap_binding": int(capped.sum()),
            "capped_steps_without_melt_or_slug": int((capped & ~active).sum()),
            "steps_with_melt_or_slug": int(active.sum()),
            "active_steps_longer_than_cap": int(uncapped_active.sum()),
            "melt_in_those_mm": float(d.loc[uncapped_active, "melt_m3"].sum() * mm),
            "total_melt_mm": float(d["melt_m3"].sum() * mm),
            "max_swe_mm": float(d["swe_m3"].max() * mm),
            "max_transit_mm": float(d["transit_m3"].max() * mm),
            "max_slugs": int(d["max_nslug"].max()),
            "max_stranded_mm": float(d["stranded_m3"].max() * mm),
            "discharge_total_mm": float(mb["Cumulative_Discharge"].iloc[-1]),
            "q_peak_snowwindow_m3s": float(q.loc[win, col].max()),
            "nse_snowwindow_vs_cap0.1": float(nse(q.loc[win, col], qref.loc[win, col])),
            "max_abs_dq_snowwindow_m3s": float(np.max(np.abs(q.loc[win, col].to_numpy() - qref.loc[win, col].to_numpy()))),
        })
    df = pd.DataFrame(rows)
    save(df, "aire_cap_variants.csv")
    print(df.to_string())

    # snow storage / capped steps figure
    plt = plotstyle.plt
    plotstyle.setup()
    fig, axes = plt.subplots(2, 1, figsize=(6.4, 4.6), sharex=True,
                             gridspec_kw={"height_ratios": [1, 1.2]})
    d, area = diag("aire-cap-0.5")
    mm = 1000.0 / area
    ax = axes[0]
    ax.plot(d["t_end_h"] / 24, d["swe_m3"] * mm, color=plotstyle.SERIES[0])
    ax.set_ylabel("snow (mm w.e.)")
    ax.set_title("Aire 1980: catchment-mean snow and step length")
    ax = axes[1]
    d0, _ = diag("aire-cap-off")
    ax.plot(d0["t_end_h"] / 24, d0["dt_h"], color=plotstyle.SERIES[1],
            lw=0.8, label="no cap")
    ax.plot(d["t_end_h"] / 24, d["dt_h"], color=plotstyle.SERIES[0], lw=0.8,
            label="cap 0.5 h (current)")
    ax.set_ylabel("step (h)")
    ax.set_xlabel("day of 1980")
    ax.set_xlim(0, 60)
    ax.legend(loc="lower left", bbox_to_anchor=(0.0, 1.0), ncol=2)
    fig.tight_layout()
    os.makedirs(FIG, exist_ok=True)
    fig.savefig(os.path.join(FIG, "aire_snow_and_steps.png"))
    plt.close(fig)

    # discharge difference to the finest cap in the snow window
    fig, ax = plt.subplots(figsize=(6.4, 3.0))
    tq = qref["Time(hours)"].to_numpy(float) / 24
    for i, (v, lab) in enumerate((("aire-cap-off", "no cap"),
                                  ("aire-cap-0.5", "cap 0.5 h (current)"))):
        q = q_regular(v)
        ax.plot(tq, q[col].to_numpy() - qref[col].to_numpy(),
                color=plotstyle.SERIES[i], lw=0.9, label=lab)
    ax.set_xlim(0, 60)
    ax.set_xlabel("day of 1980")
    ax.set_ylabel("ΔQ vs cap 0.1 h (m³/s)")
    ax.set_title("Aire 1980: outlet discharge difference to the 0.1 h cap run")
    ax.text(0.99, 0.03, "peak discharge in this period: 49 m³/s",
            transform=ax.transAxes, ha="right", fontsize=8,
            color=plotstyle.INK2)
    ax.legend(loc="upper right")
    fig.tight_layout()
    fig.savefig(os.path.join(FIG, "aire_discharge_difference.png"))
    plt.close(fig)


def aire_ta_and_nosnow():
    rows = []
    for v in ("aire-cap-0.5", "aire-noTA", "aire-nosnow"):
        if not info(v):
            continue
        mb = massbal(v)
        last = mb.iloc[-1]
        row = {
            "run": v,
            "n_steps": len(step_ends(v)),
            "precip_mm": last["Cumulative_Precipitation"],
            "discharge_mm": last["Cumulative_Discharge"],
            "evap_total_mm": last["Cumulative_Canopy_Evaporation"] +
            last["Cumulative_Soil_Evaporation"] + last["Cumulative_Transpiration"],
            "snow_storage_end_mm": last["Snow_Storage"],
            "snow_storage_max_mm": mb["Snow_Storage"].max(),
        }
        rows.append(row)
    df = pd.DataFrame(rows)
    save(df, "aire_no_temperature.csv")
    print(df.to_string())


def aire_massbalance():
    """Mass-balance residual vs. water in transit in the slug store."""

    rows = []
    for v in ("aire-cap-0.5", "aire-cap-off", "aire-nosnow"):
        if not info(v):
            continue
        mb = massbal(v)
        s = (mb["Canopy_Storage"] + mb["Snow_Storage"] +
             mb["Subsurface_Storage"] + mb["Land_Surface_Storage"] +
             mb["Channel_Storage"])
        ds = s - s.iloc[0]
        res_plus = (mb["Cumulative_Precipitation"] -
                    mb["Cumulative_Canopy_Evaporation"] -
                    mb["Cumulative_Soil_Evaporation"] -
                    mb["Cumulative_Transpiration"] -
                    mb["Cumulative_Discharge"] +
                    mb["Cumulative_Aquifer_Flow"] - ds)
        res_minus = res_plus - 2 * mb["Cumulative_Aquifer_Flow"]
        rows.append({
            "run": v,
            "residual_aq_plus_absmax": float(res_plus.abs().max()),
            "residual_aq_minus_absmax": float(res_minus.abs().max()),
        })
    df = pd.DataFrame(rows)
    save(df, "aire_massbalance_residual.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# B: 1-D column, validation of the port and step dependence
# ----------------------------------------------------------------------------
def column():
    rows = []
    for sd in (200, 1000):
        for tag in ("t0.02", "cap0.1", "cap0.5", "capoff-t1", "capoff-t2"):
            v = f"col{sd}-{tag}"
            if not info(v) or not os.path.isfile(os.path.join(rdir(v), "snow_diag.csv")):
                continue
            d, area = diag(v)
            mm = 1000.0 / area
            # port driven by the same steps
            st = sc.SnowState(sd=float(sd))
            p = sc.SnowParams()
            res = sc.run(st, p, list(d["dt_h"]),
                         lambda a, b: {"ta": 5.0, "precip_mm": 0.0})
            rel_port = np.array([r["release"] for r in res])
            swe_port = np.array([r["swe"] for r in res])
            rel_she = d["release_m3"].to_numpy() * mm
            swe_she = d["swe_m3"].to_numpy() * mm
            melt = d["melt_m3"].to_numpy() * mm
            tm = (d["t_start_h"] + 0.5 * d["dt_h"]).to_numpy()
            delay = (np.sum(rel_she * tm) / rel_she.sum() -
                     np.sum(melt * tm) / melt.sum())
            gone = d.loc[d["swe_m3"] <= 0, "t_end_h"]
            rows.append({
                "run": v,
                "n_steps": len(d),
                "median_dt_h": float(d["dt_h"].median()),
                "melt_mm": float(melt.sum()),
                "released_mm": float(rel_she.sum()),
                "delay_h": float(delay),
                "pack_gone_h": float(gone.iloc[0]) if len(gone) else math.nan,
                "max_slugs": int(d["max_nslug"].max()),
                "max_transit_mm": float(d["transit_m3"].max() * mm),
                "port_max_abs_diff_release_mm": float(np.max(np.abs(rel_port - rel_she))),
                "port_max_abs_diff_swe_mm": float(np.max(np.abs(swe_port - swe_she))),
            })
    df = pd.DataFrame(rows)
    save(df, "column_step_dependence.csv")
    print(df.to_string())


def column_massbalance():
    """Mass-balance residual of the 1-D runs with and without the water in
    the slug store (which BALANC(14) does not count)."""

    rows = []
    for v in ("col200-t0.02", "col200-cap0.5", "col200-capoff-t2",
              "col1000-cap0.5", "col1000-capoff-t2"):
        if not info(v):
            continue
        mb = massbal(v)
        d, area = diag(v)
        mm = 1000.0 / area
        s = (mb["Canopy_Storage"] + mb["Snow_Storage"] +
             mb["Subsurface_Storage"] + mb["Land_Surface_Storage"] +
             mb["Channel_Storage"])
        flux = (mb["Cumulative_Precipitation"] -
                mb["Cumulative_Canopy_Evaporation"] -
                mb["Cumulative_Soil_Evaporation"] -
                mb["Cumulative_Transpiration"] -
                mb["Cumulative_Discharge"] + mb["Cumulative_Aquifer_Flow"])
        t = mb["Time(Hours)"].to_numpy()
        tr = np.interp(t, d["t_end_h"], d["transit_m3"] * mm)
        res = (flux - (s - s.iloc[0])).to_numpy()
        res2 = res - (tr - tr[0])
        k = int(np.argmax(mb["Snow_Storage"].to_numpy() <= 0.0))
        rows.append({
            "run": v,
            "max_transit_at_mb_rows_mm": float(tr.max()),
            "residual_jump_when_pack_gone_mm": float(res[k] - res[k - 1]) if k > 0 else math.nan,
            "transit_before_pack_gone_mm": float(tr[k - 1]) if k > 0 else math.nan,
            "max_abs_residual_mm": float(np.abs(res).max()),
            "max_abs_residual_incl_transit_mm": float(np.abs(res2).max()),
        })
    df = pd.DataFrame(rows)
    save(df, "column_massbalance.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# C: nitrate overwrite of TA, BMETAL vs full-met
# ----------------------------------------------------------------------------
def nitrate():
    rows = []
    for mode in ("bmetal", "fullmet-{}-dt1", "fullmet-{}-dt24"):
        for mn in ("nomn", "mn"):
            v = mode.format(mn) if "{}" in mode else f"{mode}-{mn}"
            if not info(v):
                continue
            d, area = diag(v)
            mm = 1000.0 / area
            mb = massbal(v)
            rows.append({
                "run": v,
                "exit_code": info(v)["exit_code"],
                "n_steps": len(d),
                "steps_capped_0.5": int((np.abs(d["dt_h"] - 0.5) < 1e-6).sum()),
                "melt_mm": float(d["melt_m3"].sum() * mm),
                "released_mm": float(d["release_m3"].sum() * mm),
                "swe_start_mm": float(mb["Snow_Storage"].iloc[0]),
                "swe_end_mm": float(mb["Snow_Storage"].iloc[-1]),
                "discharge_mm": float(mb["Cumulative_Discharge"].iloc[-1]),
            })
    df = pd.DataFrame(rows)
    save(df, "nitrate_ta_overwrite.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# D: rain on deep snow with PMAX-limited steps
# ----------------------------------------------------------------------------
def rainonsnow():
    rows = []
    for v in ("rainonsnow-sd2000", "rainonsnow-sd3000"):
        if not info(v):
            continue
        d, _ = diag(v)
        log = open(os.path.join(rdir(v), "shetran_stdout.log"),
                   errors="replace").read()
        rain = d[d["t_start_h"] >= 24.0]
        rows.append({
            "run": v,
            "exit_code": info(v)["exit_code"],
            "slug_message": "NO OF MELTWATER SLUGS" in log,
            "last_step_end_h": float(d["t_end_h"].iloc[-1]),
            "median_dt_in_rain_h": float(rain[rain["t_start_h"] < 42.0]["dt_h"].median()),
            "max_slugs": int(d["max_nslug"].max()),
        })
    df = pd.DataFrame(rows)
    save(df, "rain_on_snow_slug_limit.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# E: energy-budget thin-pack limiter
# ----------------------------------------------------------------------------
def energy_budget():
    rows = []
    for sd in (150, 1000):
        for tag in ("t0.02", "cap0.1", "cap0.5", "capoff-t1"):
            v = f"eb{sd}-{tag}"
            if not info(v):
                continue
            cap = {"t0.02": 0.5, "cap0.1": 0.1, "cap0.5": 0.5,
                   "capoff-t1": 1.0}[tag]
            d, area = diag(v)
            mm = 1000.0 / area
            melt = d["melt_m3"].to_numpy() * mm
            te = d["t_end_h"].to_numpy()
            gone = d.loc[d["swe_m3"] <= 0, "t_end_h"]
            rows.append({
                "run": v,
                "exit_code": info(v)["exit_code"],
                "n_steps": len(d),
                "melt_first_24h_mm": float(melt[te <= 24 + 1e-9].sum()),
                "melt_first_48h_mm": float(melt[te <= 48 + 1e-9].sum()),
                "melt_total_mm": float(melt.sum()),
                "pack_gone_h": float(gone.iloc[0]) if len(gone) else math.nan,
                "melt_steps_longer_than_cap": int(((d["dt_h"] > cap + 1e-9) & (melt > 0)).sum()),
                "melt_in_those_mm": float(melt[(d["dt_h"] > cap + 1e-9).to_numpy() & (melt > 0)].sum()),
            })
    df = pd.DataFrame(rows)
    save(df, "energy_budget_thin_pack.csv")
    print(df.to_string())

    plt = plotstyle.plt
    plotstyle.setup()
    fig, ax = plt.subplots(figsize=(6.4, 3.2))
    for i, (tag, lab) in enumerate((("t0.02", "TMAX 0.02 h"),
                                    ("cap0.1", "cap 0.1 h"),
                                    ("cap0.5", "cap 0.5 h (current)"))):
        d, area = diag(f"eb150-{tag}")
        mm = 1000.0 / area
        ax.plot(d["t_end_h"], np.cumsum(d["melt_m3"]) * mm,
                color=plotstyle.SERIES[i], label=lab, drawstyle="steps-post")
    ax.set_xlim(0, 48)
    ax.set_xlabel("time (h)")
    ax.set_ylabel("cumulative melt (mm water)")
    ax.set_title("SHETRAN energy budget, 150 mm pack: melt depends on the step")
    ax.axvspan(16, 20, color=plotstyle.GRID, lw=0)
    ax.text(18, 2, "evening:\nRN < 0, TA > 0", ha="center", fontsize=8,
            color=plotstyle.INK2)
    ax.legend(loc="upper left")
    fig.tight_layout()
    fig.savefig(os.path.join(FIG, "eb_thin_pack.png"))
    plt.close(fig)


# ----------------------------------------------------------------------------
# F: state left over when SMET skips ET (issue 11)
# ----------------------------------------------------------------------------
def _residual(mb: pd.DataFrame) -> pd.Series:
    s = (mb["Canopy_Storage"] + mb["Snow_Storage"] +
         mb["Subsurface_Storage"] + mb["Land_Surface_Storage"] +
         mb["Channel_Storage"])
    flux = (mb["Cumulative_Precipitation"] -
            mb["Cumulative_Canopy_Evaporation"] -
            mb["Cumulative_Soil_Evaporation"] -
            mb["Cumulative_Transpiration"] -
            mb["Cumulative_Discharge"] + mb["Cumulative_Aquifer_Flow"])
    return flux - (s - s.iloc[0])


def stale_state():
    rows = []
    for v in ("col-stale-eruz", "col-stale-eruz-fix", "col-stale-eruz-nosnow",
              "col-stale-pnet", "col-stale-pnet-fix", "col-stale-pnet-nosnow",
              "aire-cap-0.5", "aire-fix-stale", "aire-nosnow"):
        if not info(v):
            continue
        mb = massbal(v)
        last = mb.iloc[-1]
        res = _residual(mb)
        row = {
            "run": v,
            "precip_mm": last["Cumulative_Precipitation"],
            "transpiration_mm": last["Cumulative_Transpiration"],
            "evap_total_mm": last["Cumulative_Canopy_Evaporation"] +
            last["Cumulative_Soil_Evaporation"] + last["Cumulative_Transpiration"],
            "discharge_mm": last["Cumulative_Discharge"],
            "aquifer_flow_mm": last["Cumulative_Aquifer_Flow"],
            "subsurface_change_mm": last["Subsurface_Storage"] - mb["Subsurface_Storage"].iloc[0],
            "residual_end_mm": float(res.iloc[-1]),
            "residual_absmax_mm": float(res.abs().max()),
            "stale_pnet_mm": math.nan,
            "stale_eruz_mm": math.nan,
            "steps_with_stale_eruz": math.nan,
        }
        fn = os.path.join(rdir(v), "snow_diag.csv")
        if os.path.isfile(fn):
            d, area = diag(v)
            if "stale_pnet_m3" in d:
                mm = 1000.0 / area
                row["stale_pnet_mm"] = float(d["stale_pnet_m3"].sum() * mm)
                row["stale_eruz_mm"] = float(d["stale_eruz_m3"].sum() * mm)
                row["steps_with_stale_eruz"] = int((d["stale_eruz_m3"] > 0).sum())
        rows.append(row)
    df = pd.DataFrame(rows)
    # Aire: discharge with the fix against the current code
    if info("aire-fix-stale") and info("aire-cap-0.5"):
        q0 = q_regular("aire-cap-0.5")
        q1 = q_regular("aire-fix-stale")
        col = q0.columns[2]
        df["nse_discharge_vs_aire-cap-0.5"] = math.nan
        df.loc[df["run"] == "aire-fix-stale", "nse_discharge_vs_aire-cap-0.5"] = \
            float(nse(q1[col], q0[col]))
        df["max_abs_dq_m3s"] = math.nan
        df.loc[df["run"] == "aire-fix-stale", "max_abs_dq_m3s"] = \
            float(np.max(np.abs(q1[col].to_numpy() - q0[col].to_numpy())))
    save(df, "stale_smet_state.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# G: energy budget without wind input (issue 12)
# ----------------------------------------------------------------------------
def eb_wind():
    rows = []
    for v in ("eb-calm", "eb-bmetal-warm", "eb-bmetal-cold"):
        if not info(v):
            continue
        d, area = diag(v)
        mm = 1000.0 / area
        te = d["t_start_h"] + d["dt_h"]
        bad = d["n_nan_sd"] > 0
        mb = massbal(v)
        log = open(os.path.join(rdir(v), "shetran_stdout.log"),
                   errors="replace").read()
        rows.append({
            "run": v,
            "exit_code": info(v)["exit_code"],
            "normal_completion_message": "Normal completion" in log,
            "n_steps": len(d),
            "first_nan_step_end_h": float(te[bad].iloc[0]) if bad.any() else math.nan,
            "melt_mm": float(d["melt_m3"].sum() * mm),
            "released_mm": float(d["release_m3"].sum() * mm),
            "precip_mm": float(mb["Cumulative_Precipitation"].iloc[-1]),
            "swe_mb_start_mm": float(mb["Snow_Storage"].iloc[0]),
            "swe_mb_end_mm": float(mb["Snow_Storage"].iloc[-1]),
        })
    # catchment: the Aire with energy-budget snow in BMETAL mode
    if info("aire-eb-bmetal") and info("aire-cap-0.5"):
        d, area = diag("aire-eb-bmetal")
        mm = 1000.0 / area
        te = d["t_start_h"] + d["dt_h"]
        bad = d["n_nan_sd"] > 0
        mb = massbal("aire-eb-bmetal")
        mb0 = massbal("aire-cap-0.5")
        res = _residual(mb)
        log = open(os.path.join(rdir("aire-eb-bmetal"), "shetran_stdout.log"),
                   errors="replace").read()
        q0, q1 = q_regular("aire-cap-0.5"), q_regular("aire-eb-bmetal")
        col = q0.columns[2]
        n = min(len(q0), len(q1))
        rows.append({
            "run": "aire-eb-bmetal",
            "exit_code": info("aire-eb-bmetal")["exit_code"],
            "normal_completion_message": "Normal completion" in log,
            "n_steps": len(d),
            "first_nan_step_end_h": float(te[bad].iloc[0]) if bad.any() else math.nan,
            "max_nan_elements": int(d["n_nan_sd"].max()),
            "melt_mm": float(d["melt_m3"].sum() * mm),
            "released_mm": float(d["release_m3"].sum() * mm),
            "precip_mm": float(mb["Cumulative_Precipitation"].iloc[-1]),
            "swe_mb_start_mm": float(mb["Snow_Storage"].iloc[0]),
            "swe_mb_end_mm": float(mb["Snow_Storage"].iloc[-1]),
            "discharge_mm": float(mb["Cumulative_Discharge"].iloc[-1]),
            "discharge_degree_day_mm": float(mb0["Cumulative_Discharge"].iloc[-1]),
            "et_mm": float(mb["Cumulative_Canopy_Evaporation"].iloc[-1] +
                           mb["Cumulative_Soil_Evaporation"].iloc[-1] +
                           mb["Cumulative_Transpiration"].iloc[-1]),
            "residual_end_mm": float(res.iloc[-1]),
            "nse_q_vs_degree_day": float(nse(q1[col].to_numpy()[:n],
                                             q0[col].to_numpy()[:n])),
        })
    df = pd.DataFrame(rows)
    save(df, "eb_wind.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# H: hotstart with water in transit (issue 13)
# ----------------------------------------------------------------------------
def hotstart_transit():
    rows = []
    for tag, w, r in (("slugs", "hot-write-slugs", "hot-read-slugs"),
                      ("slugs, fix", "hot-write-slugs", "hot-read-slugs-fix"),
                      ("noslugs", "hot-write-noslugs", "hot-read-noslugs")):
        if not (info(w) and info(r)):
            continue
        hot = open(os.path.join(rdir(w), "hot.txt")).read()
        # NSMC of the dump that the restart reads (first dump at >= 48 h)
        recs = hot.split("time=")[1:]
        nsmc = math.nan
        t_dump = math.nan
        for rec in recs:
            t = float(rec.split()[0])
            if t >= 48.0:
                t_dump = t
                nsmc = int(rec.split("NSMC=")[1].split()[0])
                break
        log = open(os.path.join(rdir(r), "shetran_stdout.log"),
                   errors="replace").read()
        rows.append({
            "case": tag,
            "write_exit_code": info(w)["exit_code"],
            "dump_time_h": t_dump,
            "nsmc_in_dump": nsmc,
            "read_exit_code": info(r)["exit_code"],
            "sigsegv": "SIGSEGV" in log,
            "crash_in_frinit": "frinit" in log.lower(),
            "normal_completion_message": "Normal completion" in log,
        })
    df = pd.DataFrame(rows)
    save(df, "hotstart_transit.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# I: snow evaporation in the SHETRAN energy-budget runs (issue 14)
# ----------------------------------------------------------------------------
def eb_vapour():
    rows = []
    for v in ("eb150-t0.02", "eb150-cap0.5", "eb1000-t0.02", "eb1000-cap0.5"):
        if not info(v):
            continue
        d, area = diag(v)
        if "subl_m3" not in d:
            continue
        mm = 1000.0 / area
        days = float((d["t_start_h"] + d["dt_h"]).iloc[-1]) / 24.0
        rows.append({
            "run": v,
            "days": days,
            "snow_evap_mm": float(d["subl_m3"].sum() * mm),
            "snow_evap_mm_per_day": float(d["subl_m3"].sum() * mm / days),
            "melt_mm": float(d["melt_m3"].sum() * mm),
        })
    df = pd.DataFrame(rows)
    save(df, "eb_vapour.csv")
    print(df.to_string())


# ----------------------------------------------------------------------------
# J: impact of issues 11-14 in the example catchments
# ----------------------------------------------------------------------------
STALE_SETS = [
    # (catchment, current, fix, no snow)
    ("Aire", "aire-cap-0.5", "aire-fix-stale", "aire-nosnow"),
    ("Aire -2 degC", "aire-ta-2", "aire-ta-2-fix", "aire-ta-2-nosnow"),
    ("Aire -4 degC", "aire-ta-4", "aire-ta-4-fix", "aire-ta-4-nosnow"),
    ("Slapton -6 degC", "slap-dd", "slap-dd-fix", "slap-dd-nosnow"),
]


def _mb_summary(v: str) -> dict:
    mb = massbal(v)
    last = mb.iloc[-1]
    res = _residual(mb)
    return {
        "precip_mm": last["Cumulative_Precipitation"],
        "et_mm": last["Cumulative_Canopy_Evaporation"] +
        last["Cumulative_Soil_Evaporation"] + last["Cumulative_Transpiration"],
        "transpiration_mm": last["Cumulative_Transpiration"],
        "discharge_mm": last["Cumulative_Discharge"],
        "snow_max_mm": float(mb["Snow_Storage"].max()),
        "residual_end_mm": float(res.iloc[-1]),
        "residual_absmax_mm": float(res.abs().max()),
    }


def stale_catchments():
    rows = []
    for name, cur, fix, nos in STALE_SETS:
        if not (info(cur) and info(fix) and info(nos)):
            continue
        d, area = diag(cur)
        mm = 1000.0 / area
        q0, q1 = q_regular(cur), q_regular(fix)
        col = q0.columns[2]
        n = min(len(q0), len(q1))
        a0, a1 = q0[col].to_numpy()[:n], q1[col].to_numpy()[:n]
        s_cur, s_fix, s_nos = _mb_summary(cur), _mb_summary(fix), _mb_summary(nos)
        rows.append({
            "catchment": name,
            "steps": len(d),
            "steps_with_stale_eruz": int((d["stale_eruz_m3"] > 0).sum()),
            "stale_eruz_mm": float(d["stale_eruz_m3"].sum() * mm),
            "stale_pnet_mm": float(d["stale_pnet_m3"].sum() * mm),
            "melt_mm": float(d["melt_m3"].sum() * mm),
            "precip_mm": s_cur["precip_mm"],
            "snow_max_mm": s_cur["snow_max_mm"],
            "et_current_mm": s_cur["et_mm"],
            "et_fix_mm": s_fix["et_mm"],
            "et_nosnow_mm": s_nos["et_mm"],
            "discharge_current_mm": s_cur["discharge_mm"],
            "discharge_fix_mm": s_fix["discharge_mm"],
            "discharge_nosnow_mm": s_nos["discharge_mm"],
            "residual_end_current_mm": s_cur["residual_end_mm"],
            "residual_end_fix_mm": s_fix["residual_end_mm"],
            "residual_end_nosnow_mm": s_nos["residual_end_mm"],
            "nse_q_fix_vs_current": float(nse(a1, a0)),
            "max_abs_dq_m3s": float(np.max(np.abs(a1 - a0))),
            "peak_q_m3s": float(np.max(a0)),
        })
    df = pd.DataFrame(rows)
    save(df, "stale_smet_catchments.csv")
    print(df.T.to_string())


def _hot_records(fn: str) -> list[dict]:
    out = []
    for line in open(fn).read().splitlines():
        if "time=" not in line:
            continue
        t = float(line.split("time=")[1].split()[0])
        nsmc = [int(x) for x in line.split("NSMC=")[1].split("SMELT=")[0].split()]
        sd = [float(x) for x in line.split("SD=")[1].split("TS=")[0].split()]
        out.append({"t_dump_h": t, "elements_with_snow": int(sum(x > 0 for x in sd)),
                    "elements_with_slugs": int(sum(x > 0 for x in nsmc)),
                    "slugs": int(sum(nsmc))})
    return out


def hotstart_catchment():
    if not info("aire-hot-write"):
        return
    recs = pd.DataFrame(_hot_records(os.path.join(rdir("aire-hot-write"), "hot.txt")))
    recs["restart_would_crash"] = recs["slugs"] > 0
    save(recs, "hotstart_aire_dumps.csv")
    snow = recs[recs["elements_with_snow"] > 0]
    print(recs.to_string())
    print(f"dumps {len(recs)}, with snow {len(snow)}, with slugs "
          f"{int(recs['restart_would_crash'].sum())}")
    rows = []
    qw = q_regular("aire-hot-write")
    col = qw.columns[2]
    tcol = qw.columns[1]
    for t, tag, w in ((72, "", "aire-hot-write"), (72, "-fix", "aire-hot-write"),
                      (288, "", "aire-hot-write"), (288, "-fix", "aire-hot-write"),
                      (288, "-nosnow", "aire-hot-write-nosnow")):
        if True:
            v = f"aire-hot-read{t}{tag}"
            if not info(w):
                continue
            qw = q_regular(w)
            if not info(v):
                continue
            log = open(os.path.join(rdir(v), "shetran_stdout.log"),
                       errors="replace").read()
            row = {"run": v, "restart_h": t, "exit_code": info(v)["exit_code"],
                   "sigsegv": "SIGSEGV" in log,
                   "normal_completion_message": "Normal completion" in log,
                   "max_abs_dq_vs_continuous_m3s": math.nan}
            rw = pd.DataFrame(_hot_records(os.path.join(rdir(w), "hot.txt")))
            dump = rw[rw["t_dump_h"] >= t].iloc[0]
            row["slugs_in_dump"] = int(dump["slugs"])
            # the read passes through every earlier record of the file
            row["slugs_in_records_read"] = int(
                rw.loc[rw["t_dump_h"] <= dump["t_dump_h"], "slugs"].sum())
            if info(v)["exit_code"] == 0:
                qr = q_regular(v)
                m = pd.merge(qw[[tcol, col]], qr[[tcol, col]], on=tcol,
                             suffixes=("_c", "_r"))
                m = m[m[tcol] > t]
                if len(m):
                    dq = np.abs(m[f"{col}_c"] - m[f"{col}_r"])
                    row["max_abs_dq_vs_continuous_m3s"] = float(np.max(dq))
                    row["nse_vs_continuous"] = float(
                        nse(m[f"{col}_r"], m[f"{col}_c"]))
                    row["peak_q_continuous_m3s"] = float(m[f"{col}_c"].max())
            rows.append(row)
    df = pd.DataFrame(rows)
    save(df, "hotstart_aire_restarts.csv")
    print(df.to_string())


SLAP_EB_RUNS = ["slap-eb", "slap-eb-t0.05", "slap-eb-capoff", "slap-eb-umin",
                "slap-eb-umin-t0.05", "slap-eb-vap1", "slap-eb-vap2",
                "slap-eb-calm", "slap-eb-calm-umin"]


def slapton_eb():
    rows = []
    for v in SLAP_EB_RUNS:
        if not info(v):
            continue
        d, area = diag(v)
        mm = 1000.0 / area
        te = d["t_start_h"] + d["dt_h"]
        bad = d["n_nan_sd"] > 0
        mb = massbal(v)
        res = _residual(mb)
        melt24 = float(d.loc[te <= 240.0, "melt_m3"].sum() * mm)
        rows.append({
            "run": v,
            "exit_code": info(v)["exit_code"],
            "steps": len(d),
            "steps_capped": int(d["cap_binding"].sum()),
            "first_nan_h": float(te[bad].iloc[0]) if bad.any() else math.nan,
            "melt_10d_mm": melt24,
            "melt_mm": float(d["melt_m3"].sum() * mm),
            "released_mm": float(d["release_m3"].sum() * mm),
            "snow_evap_mm": float(d["subl_m3"].sum() * mm),
            "swe_end_mm": float(d["swe_m3"].iloc[-1] * mm),
            "discharge_mm": float(mb["Cumulative_Discharge"].iloc[-1]),
            "residual_end_mm": float(res.iloc[-1]),
        })
    df = pd.DataFrame(rows)
    if len(df):
        for ref in ("slap-eb", "slap-eb-t0.05"):
            r = df.loc[df["run"] == ref]
            if len(r):
                df[f"melt_vs_{ref}"] = df["melt_mm"] / float(r["melt_mm"].iloc[0]) - 1
    # wind of the (unmodified) Slapton MED file
    lines = open(os.path.join(sr.EXAMPLES, "Slapton", "model",
                              "input_slap_med.txt")).read().splitlines()
    u = np.array([float(lines[i][36:48]) for i in range(1, len(lines) - 1, 5)])
    wind = pd.DataFrame([{
        "records": len(u), "u_min": u.min(), "u_median": float(np.median(u)),
        "n_u_eq_0": int((u == 0).sum()), "n_u_lt_0.5": int((u < 0.5).sum()),
        "n_u_lt_1": int((u < 1).sum()), "n_u_lt_2": int((u < 2).sum())}])
    save(df, "slapton_energy_budget.csv")
    save(wind, "slapton_wind.csv")
    print(df.to_string())
    print(wind.to_string())


def main():
    for f in (aire, aire_ta_and_nosnow, aire_massbalance, column,
              column_massbalance, nitrate,
              rainonsnow, energy_budget, stale_state, eb_wind,
              hotstart_transit, eb_vapour, stale_catchments,
              hotstart_catchment, slapton_eb):
        print(f"\n===== {f.__name__}")
        try:
            f()
        except FileNotFoundError as e:
            print(f"  missing output: {e}")


if __name__ == "__main__":
    main()
