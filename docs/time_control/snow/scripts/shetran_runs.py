"""
Builds and runs the SHETRAN model variants used in the snow/timestep analysis.

Every variant is a copy of an example model from `examples/<base>/model`,
changed by a list of edits. The runs use the experimental build described in
`snowexp.patch`. With no environment variables set it behaves exactly like
the normal build, but it also writes `snow_diag.csv` (one line per step)
and reads:

* `SHETRAN_SNOWCAP_H`: snow cap in hours (default 0.5; <= 0 switches it off);
* `SHETRAN_SNOWCAP_MODE`: 0 = current catchment-wide test (default),
  1 = an element must have snow AND its own met station must be above 0 degC.
* `SHETRAN_SNOWFIX_STALE`: 1 = when `SMET` skips ET, set `PNET`, `DRAIN`
  and the root extraction `ERUZ` of the element to zero instead of keeping
  the values of earlier calls (analysis.md, issue 11).

* `SHETRAN_SNOWFIX_UMIN`: wind floor (m/s) used in the energy budget's
  exchange coefficient and Richardson number (0 = off; issue 12).
* `SHETRAN_SNOWFIX_VAPOUR`: 1 = air pressure in hPa like `ESAT` (units fix);
  2 = also the Magnus formula (over water) for `ESAT` (issue 14).
* `SHETRAN_SNOWFIX_HOT`: 1 = allocate the slug arrays before the hotstart
  file is read (issue 13).

`snow_diag.csv` also has the stale `PNETTO` and `ERUZ` volumes, snow
evaporation `ESM` and the number of elements with a NaN snow depth.

Usage:
    python shetran_runs.py --exe /tmp/snowexp/build/bin/shetran [-j 4] [names...]
    python shetran_runs.py --list

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import argparse
import concurrent.futures as cf
import json
import os
import re
import shutil
import subprocess
import time

REPO = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..",
                                    "..", ".."))
EXAMPLES = os.path.join(REPO, "examples")
RUNROOT = os.environ.get("SNOWEXP_RUNROOT", "/tmp/snowexp/runs")


# ----------------------------------------------------------------------------
# file edit helpers
# ----------------------------------------------------------------------------
def _rundata(d: str) -> str:
    return [os.path.join(d, f) for f in os.listdir(d)
            if f.startswith("rundata_")][0]


def get_entry(d: str, num: int) -> str:
    lines = open(_rundata(d)).read().splitlines()
    for i, line in enumerate(lines):
        if re.match(rf"^\s*{num}\s*:", line):
            return lines[i + 1].strip()
    raise KeyError(num)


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


def _edit_after(fn: str, header: str, func) -> None:
    lines = open(fn).read().splitlines()
    for i, line in enumerate(lines):
        if line.startswith(header):
            lines[i + 1] = func(lines[i + 1])
            break
    else:
        raise KeyError(header)
    open(fn, "w").write("\n".join(lines) + "\n")


def _fields7(line: str, n: int) -> list[str]:
    line = line.ljust(7 * n)
    return [line[7 * k:7 * k + 7] for k in range(n)]


def fr20(pmax=None, palfa=None, tmax=None, bsoft=None):

    def edit(d):
        fn = os.path.join(d, get_entry(d, 10))

        def f(line):
            v = _fields7(line, 5)
            if pmax is not None:
                v[0] = f"{pmax:7.4f}" if pmax < 100 else f"{pmax:7.1f}"
            if palfa is not None:
                v[1] = f"{palfa:7.4f}"
            if tmax is not None:
                v[3] = f"{tmax:7.4f}"
            if bsoft is not None:
                v[4] = "      T" if bsoft else "      F"
            return "".join(v)

        _edit_after(fn, ":FR20", f)

    return edit


def end_time(y, m, dd, h=0, mi=0):

    def edit(d):
        fn = os.path.join(d, get_entry(d, 10))
        _edit_after(fn, ":FR6", lambda _: f"{y:7d}{m:7d}{dd:7d}{h:7d}{mi:7d}")

    return edit


def hotstart(read: bool, write: bool, t_read: float, interval: float,
             fname: str = "hot.txt", copy_from: str | None = None):
    """FR26 hotstart flags and rundata entry 28. copy_from: run whose hot
    file is copied in (it must have run first, see `after` in reg)."""

    def edit(d):
        fn = os.path.join(d, get_entry(d, 10))
        _edit_after(fn, ":FR26", lambda _: f"{'T' if read else 'F':>7}"
                    f"{'T' if write else 'F':>7}{t_read:7.2f}{interval:7.2f}")
        set_entry(d, 28, fname)
        if copy_from:
            shutil.copy(os.path.join(RUNROOT, copy_from, fname),
                        os.path.join(d, fname))

    return edit


def snow_depth(mm: float):

    def edit(d):
        fn = os.path.join(d, get_entry(d, 15))
        _edit_after(fn, "SM07", lambda _: f"{mm:7.1f}")

    return edit


def series(entry: int, fname: str, header: str, values: list[float]):
    """Writes a one-station BMETAL series (header + one value per line)."""

    def edit(d):
        with open(os.path.join(d, fname), "w") as f:
            f.write(header + "\n")
            for v in values:
                f.write(f"{v:.6f}\n")
        set_entry(d, entry, fname)

    return edit


def blank_entry(*entries: int):

    def edit(d):
        for e in entries:
            set_entry(d, e, "")

    return edit


def dtmet(med=None, prd=None, epd=None):

    def edit(d):
        fn = os.path.join(d, get_entry(d, 13))

        def f(line):
            v = line.split()
            if med is not None:
                v[0] = f"{med:.1f}"
            if prd is not None:
                v[1] = f"{prd:.1f}"
            if epd is not None:
                v[2] = f"{epd:.1f}"
            return "".join(f"{x:>7}" for x in v)

        _edit_after(fn, ":ET3", f)

    return edit


def full_met(n_records: int, dt: float, rain_mmh, ta, pe_mmh, u=2.0,
             rn=0.0, vpd=3.0):
    """Switches the model to full-met mode (BMETAL=.FALSE.) with a MED file.
    rain_mmh/ta/pe_mmh (and optionally rn, u, vpd) are callables of the
    record index."""
    rn_f = rn if callable(rn) else (lambda k: rn)
    u_f = u if callable(u) else (lambda k: u)
    vpd_f = vpd if callable(vpd) else (lambda k: vpd)

    def edit(d):
        fn_etd = os.path.join(d, get_entry(d, 13))

        def flags(line):
            v = _fields7(line, 4)
            v[2] = "      F"
            return "".join(v).rstrip()

        _edit_after(fn_etd, ":ET1", flags)
        dtmet(med=dt)(d)
        fn = "input_med.txt"
        with open(os.path.join(d, fn), "w") as f:
            f.write("MED file written by shetran_runs.py\n")
            for k in range(n_records):
                f.write(f"{1:6d}{1:6d}{rain_mmh(k):12.6f}{rn_f(k):12.6f}"
                        f"{u_f(k):12.6f}{1000.0:12.6f}\n")
                f.write(f"{'':12}{ta(k):12.6f}{1.0:12.6f}{vpd_f(k):12.6f}"
                        f"{0:12d}\n")
                f.write(f"{'':12}{pe_mmh(k):12.6f}\n")
        set_entry(d, 19, fn)
        blank_entry(20, 21, 45, 46)(d)

    return edit


def snow_eb(sd_mm: float, rhos: float, zos=0.001, zds=0.0, zus=2.0):
    """Energy-budget snow input (MSM = 2) with a uniform pack."""

    def edit(d):
        fn = os.path.join(d, get_entry(d, 15))
        with open(fn, "w") as f:
            f.write("SM01: snow print control\n      T\n")
            f.write("SM03: ddf, rhos, tsin, nsd, msm\n")
            f.write(f"{2.0e-4:7.1E}{rhos:7.4f}{-1.0:7.2f}{0:7d}{2:7d}\n")
            f.write("SM05: zos, zds, zus\n")
            f.write(f"{zos:7.5f}{zds:7.5f}{zus:7.5f}\n")
            f.write("SM06: imet\n")
            f.write(f"{1:7d}\n")
            f.write("SM07: uniform depth (mm of snow)\n")
            f.write(f"{sd_mm:7.1f}\n")

    return edit


def snow_input(sd_mm: float, rhos: float, msm: int, ddf=2.0e-4, entry_fn=None,
               zos=0.001, zds=0.0, zus=2.0, n_met=1):
    """Snow input file for a model without one (sets rundata entry 15 to
    `entry_fn` if given) and switches the snow component on (FR24 SM = T)."""

    def edit(d):
        if entry_fn:
            set_entry(d, 15, entry_fn)
        fn = os.path.join(d, get_entry(d, 15))
        with open(fn, "w") as f:
            f.write("SM01: snow print control\n      T\n")
            f.write("SM03: ddf, rhos, tsin, nsd, msm\n")
            f.write(f"{ddf:7.1E}{rhos:7.4f}{-1.0:7.2f}{0:7d}{msm:7d}\n")
            if msm == 2:
                f.write("SM05: zos, zds, zus\n")
                f.write(f"{zos:7.5f}{zds:7.5f}{zus:7.5f}\n")
                f.write("SM06: imet (one per met station, 10 per line)\n")
                for k in range(0, n_met, 10):
                    f.write(f"{1:7d}" * min(10, n_met - k) + "\n")
            f.write("SM07: uniform depth (mm of snow)\n")
            f.write(f"{sd_mm:7.1f}\n")
        _edit_after(os.path.join(d, get_entry(d, 10)), ":FR24",
                    lambda line: "      T" + line[7:])

    return edit


def med_ta_shift(dta: float, n_met: int = 1, n_rain: int = 3):
    """Shifts the air temperature of every record of an existing MED file
    (format 9060: separate met and rain lines) by dta degC."""

    def edit(d):
        fn = os.path.join(d, get_entry(d, 19))
        lines = open(fn).read().splitlines()
        i = 1
        while i + 1 < len(lines):
            for m in range(n_met):
                j = i + 2 * m + 1
                ta = float(lines[j][12:24]) + dta
                lines[j] = lines[j][:12] + f"{ta:12.6f}" + lines[j][24:]
            i += 2 * n_met + n_rain
        open(fn, "w").write("\n".join(lines) + "\n")

    return edit


def csv_ta_shift(entries=(45, 46), dta: float = 0.0):
    """Shifts all values of the TAH/TAL CSV files (first column = date)."""

    def edit(d):
        for e in entries:
            fn = os.path.join(d, get_entry(d, e))
            lines = open(fn).read().splitlines()
            out = [lines[0]]
            for line in lines[1:]:
                v = line.split(",")
                out.append(",".join([v[0]] + [
                    f"{float(x) + dta:g}" if x.strip() else x for x in v[1:]
                ]))
            open(fn, "w").write("\n".join(out) + "\n")

    return edit


def med_wind_min(u_calm: float = 0.0, below: float = 1.0):
    """Sets the wind speed of all MED records below `below` m/s to `u_calm`
    (format 9060; one met station, three rain stations)."""

    def edit(d):
        fn = os.path.join(d, get_entry(d, 19))
        lines = open(fn).read().splitlines()
        for i in range(1, len(lines), 5):
            u = float(lines[i][36:48])
            if u < below:
                lines[i] = lines[i][:36] + f"{u_calm:12.6f}" + lines[i][48:]
        open(fn, "w").write("\n".join(lines) + "\n")

    return edit


def eb_record(k: int) -> dict:
    """Diurnal forcing of MED record k (covers hours k..k+1); identical to
    exp_port.eb_forcing evaluated at the record end."""

    import math
    h = (k + 1) % 24.0
    ta = -1.0 + 5.0 * math.sin(2 * math.pi * (h - 9.0) / 24.0)
    rn = max(0.0, 350.0 * math.sin(math.pi * (h - 6.0) / 12.0)) - 40.0
    return {"ta": ta, "rn": rn}


# ----------------------------------------------------------------------------
# experiment registry
# ----------------------------------------------------------------------------
def _const(v):
    return lambda k: v


H744 = 744  # 1990-01-01 .. 1990-02-01
SLAP_DAYS = 400

RUNS: dict[str, dict] = {}


def reg(name, base, edits, env=None, note="", after=None):
    RUNS[name] = {"base": base, "edits": edits, "env": env or {},
                  "note": note, "after": after}


# --- R0: validation of the experimental build (same as the example) -------
reg("val-ta-warm", "timestep-snow-ta-warm", [],
    note="experimental build, defaults; must equal the release build")

# --- R1: Aire, real catchment and real temperatures -----------------------
AIRE = "Aire_at_Kildwick_Bridge-AllOptions-withdates"
for cap in ("off", "1.0", "0.5", "0.25", "0.1"):
    reg(f"aire-cap-{cap}", AIRE, [],
        env={"SHETRAN_SNOWCAP_H": "0" if cap == "off" else cap},
        note=f"snow cap {cap} h, catchment-wide test")
reg("aire-cap-0.5-elem", AIRE, [],
    env={"SHETRAN_SNOWCAP_H": "0.5", "SHETRAN_SNOWCAP_MODE": "1"},
    note="snow cap 0.5 h, per-element test")
reg("aire-noTA", AIRE, [blank_entry(45, 46)],
    note="observation 12: no TAH/TAL files")
reg("aire-nosnow", AIRE, [],
    note="snow component off (FR24 SM = F)")

# --- R2: 1-D column, 200 mm and 1000 mm of snow at +5 degC, no rain, no PE --
DRY = [
    series(20, "input_rain.txt", "no rain", [0.0] * SLAP_DAYS),
    series(21, "input_PE.txt", "no PE", [0.0] * SLAP_DAYS),
]
for sd in (200, 1000):
    for tag, env, tmax in (("cap0.5", {}, 1.0), ("capoff-t1", {
            "SHETRAN_SNOWCAP_H": "0"
    }, 1.0), ("capoff-t2", {
            "SHETRAN_SNOWCAP_H": "0"
    }, 2.0), ("cap0.1", {
            "SHETRAN_SNOWCAP_H": "0.1"
    }, 1.0), ("t0.02", {}, 0.02)):
        if tag == "t0.02" and sd == 1000:
            continue  # would overflow the slug store (observation 16)
        reg(f"col{sd}-{tag}", "timestep-snow-ta-warm",
            DRY + [snow_depth(sd), fr20(tmax=tmax)] +
            ([end_time(1990, 1, 11)] if tag == "t0.02" else []),
            env=env, note=f"{sd} mm snow, +5 degC, dry, {tag}")

# --- R3: nitrate TA overwrite in full-met mode -------------------------------
for mn, base in (("mn", "timestep-snow-ta-cold-nitrate"),
                 ("nomn", "timestep-snow-ta-cold")):
    for dt in (1, 24):
        n = int(H744 / dt) + 48
        reg(f"fullmet-{mn}-dt{dt}", base, [
            full_met(n, float(dt), _const(2.0 / 24.0), _const(-7.5),
                     _const(1.0 / 24.0))
        ], note=f"full-met mode, MED every {dt} h, TA -7.5 degC, {mn}")
    # BMETAL reference with the same base (already an example; rerun for diag)
    reg(f"bmetal-{mn}", base, [], note=f"BMETAL mode, TA -7.5 degC, {mn}")

# --- R4: slug limit under rain on snow with PMAX-limited steps ---------------
HOURLY = 24 * 32
for sd in (2000, 3000):
    rain = [0.0] * 24 + [10.0] * 18 + [0.0] * (HOURLY - 42)
    reg(f"rainonsnow-sd{sd}", "timestep-snow-ta-warm", [
        snow_depth(sd),
        fr20(pmax=0.2, tmax=1.0),
        series(20, "input_rain.txt", "hourly rain (mm per hour)", rain),
        dtmet(prd=1.0),
        series(45, "input_slap_tmax.txt", "tmax", [2.0] * SLAP_DAYS),
        series(46, "input_slap_tmin.txt", "tmin", [0.0] * SLAP_DAYS),
        end_time(1990, 1, 4),
    ], note=f"{sd} mm snow, TA +1 degC (no melt), 18 h of 10 mm/h rain, "
       "PMAX 0.2 mm")


# --- R5: energy-budget thin-pack limiter (SMmod.f90:406-408) ----------------
EB_MET = full_met(24 * 40, 1.0, _const(0.0), lambda k: eb_record(k)["ta"],
                  _const(0.0), u=3.0, rn=lambda k: eb_record(k)["rn"],
                  vpd=2.0)
for sd in (150, 1000):
    for tag, env, tmax in (("cap0.5", {}, 1.0), ("cap0.1", {
            "SHETRAN_SNOWCAP_H": "0.1"
    }, 1.0), ("capoff-t1", {
            "SHETRAN_SNOWCAP_H": "0"
    }, 1.0), ("t0.02", {}, 0.02)):
        reg(f"eb{sd}-{tag}", "timestep-snow-ta-warm",
            [EB_MET, snow_eb(sd, 0.3), fr20(tmax=tmax), end_time(1990, 1, 6)],
            env=env, note=f"energy budget, {sd} mm pack (rhos 0.3), diurnal "
            f"full-met forcing, {tag}")


# --- R6: state left over when SMET skips ET (analysis.md, issue 11) ---------
reg("aire-fix-stale", AIRE, [], env={"SHETRAN_SNOWFIX_STALE": "1"},
    note="issue 11 fix: zero PNET/DRAIN/ERUZ in the SMET path")
# a) root extraction: 5 warm dry days with transpiration, then 25 cold dry
#    days without snow (ET is skipped at TA <= 0 when the snow component is on)
ERUZ_EDITS = [
    snow_depth(0.0),
    series(20, "input_rain.txt", "no rain", [0.0] * SLAP_DAYS),
    series(21, "input_PE.txt", "PE 3 mm/day", [3.0] * SLAP_DAYS),
    series(45, "input_slap_tmax.txt", "tmax", [10.0] * 5 + [0.0] * (SLAP_DAYS - 5)),
    series(46, "input_slap_tmin.txt", "tmin", [0.0] * 5 + [-10.0] * (SLAP_DAYS - 5)),
    end_time(1990, 1, 31),
]
for tag, env in (("", {}), ("-fix", {"SHETRAN_SNOWFIX_STALE": "1"})):
    reg(f"col-stale-eruz{tag}", "timestep-snow-ta-warm", ERUZ_EDITS, env=env,
        note="no snow; 5 days +5 degC then 25 days -5 degC, dry, PE 3 mm/day")
reg("col-stale-eruz-nosnow", "timestep-snow-ta-warm", ERUZ_EDITS,
    note="as col-stale-eruz, snow component off (FR24 SM = F)")
# b) net rain: 24 h of rain at +5 degC, then dry at -5 degC; full-met hourly
#    records, steps of exactly 1 h (no soft start, no PMAX cut), so that no
#    step mixes the rain with the cold record and no pack forms
PNET_MET = full_met(24 * 12, 1.0, lambda k: 1.0 if k < 24 else 0.0,
                    lambda k: 5.0 if k < 24 else -5.0, _const(0.0))
PNET_EDITS = [snow_depth(0.0), PNET_MET, fr20(pmax=99999.0, tmax=1.0,
                                              bsoft=False),
              end_time(1990, 1, 11)]
for tag, env in (("", {}), ("-fix", {"SHETRAN_SNOWFIX_STALE": "1"})):
    reg(f"col-stale-pnet{tag}", "timestep-snow-ta-warm", PNET_EDITS, env=env,
        note="no snow; 24 h of 1 mm/h rain at +5 degC, then dry at -5 degC, "
        "1 h steps aligned to the records")
reg("col-stale-pnet-nosnow", "timestep-snow-ta-warm", PNET_EDITS,
    note="as col-stale-pnet, snow component off (FR24 SM = F)")

# --- R7: energy budget without wind (analysis.md, issue 12) -----------------
CALM_MET = full_met(24 * 40, 1.0, _const(0.0), lambda k: eb_record(k)["ta"],
                    _const(0.0), u=lambda k: 0.0 if k % 24 == 2 else 3.0,
                    rn=lambda k: eb_record(k)["rn"], vpd=2.0)
reg("eb-calm", "timestep-snow-ta-warm",
    [CALM_MET, snow_eb(1000, 0.3), end_time(1990, 1, 6)],
    note="as eb1000-cap0.5, but U = 0 in the record 02-03 h of each day")
for tag, base in (("warm", "timestep-snow-ta-warm"),
                  ("cold", "timestep-snow-ta-cold")):
    reg(f"eb-bmetal-{tag}", base, [snow_eb(200, 0.3)],
        note=f"energy budget in BMETAL mode (no RN/U/VPD input), {tag} base")

# --- R8: hotstart with water in transit (analysis.md, issue 13) -------------
for tag, sd, base in (("slugs", 1000, "timestep-snow-ta-warm"),
                      ("noslugs", 200, "timestep-snow-ta-cold")):
    edits = ([snow_depth(sd), end_time(1990, 1, 5)] +
             (DRY if tag == "slugs" else []))
    reg(f"hot-write-{tag}", base, edits + [hotstart(False, True, 0.0, 24.0)],
        note=f"writes hotstart dumps every 24 h ({tag} in transit)")
    reg(f"hot-read-{tag}", base,
        edits + [hotstart(True, False, 48.0, 0.0,
                          copy_from=f"hot-write-{tag}")],
        after=f"hot-write-{tag}",
        note=f"restarts from the 48 h dump of hot-write-{tag}")
reg("hot-read-slugs-fix", "timestep-snow-ta-warm",
    [snow_depth(1000), end_time(1990, 1, 5)] + DRY +
    [hotstart(True, False, 48.0, 0.0, copy_from="hot-write-slugs")],
    env={"SHETRAN_SNOWFIX_HOT": "1"}, after="hot-write-slugs",
    note="as hot-read-slugs, slug arrays allocated before the read")


# --- R9: issue 11 in catchments: Aire with colder temperatures --------------
for dta in (-2, -4):
    for tag, env in (("", {}), ("-fix", {"SHETRAN_SNOWFIX_STALE": "1"})):
        reg(f"aire-ta{dta}{tag}", AIRE, [csv_ta_shift(dta=dta)], env=env,
            note=f"Aire, TAH/TAL {dta} degC" +
            (", issue 11 fix" if tag else ""))
    reg(f"aire-ta{dta}-nosnow", AIRE, [csv_ta_shift(dta=dta)],
        note=f"Aire, TAH/TAL {dta} degC, snow component off")

# --- R10: issue 13 in a catchment: Aire hotstart during the snow periods ----
AIRE_HOT = [end_time(1980, 2, 10)]
reg("aire-hot-write", AIRE, AIRE_HOT + [hotstart(False, True, 0.0, 24.0)],
    note="Aire to day 40, hotstart dump every 24 h")
for t in (72, 288):
    for tag, env in (("", {}), ("-fix", {"SHETRAN_SNOWFIX_HOT": "1"})):
        reg(f"aire-hot-read{t}{tag}", AIRE,
            AIRE_HOT + [hotstart(True, False, float(t), 0.0,
                                 copy_from="aire-hot-write")],
            env=env, after="aire-hot-write",
            note=f"Aire restart from the {t} h dump" +
            (", slug arrays allocated early" if tag else ""))

reg("aire-hot-write-nosnow", AIRE,
    AIRE_HOT + [hotstart(False, True, 0.0, 24.0)],
    note="as aire-hot-write, snow component off (restart reference)")
reg("aire-hot-read288-nosnow", AIRE,
    AIRE_HOT + [hotstart(True, False, 288.0, 0.0,
                         copy_from="aire-hot-write-nosnow")],
    after="aire-hot-write-nosnow",
    note="restart from the 288 h dump, snow component off")

reg("aire-eb-bmetal", AIRE, [snow_input(0.0, 0.65, 2, n_met=29)],
    note="Aire with energy-budget snow (MSM = 2) in BMETAL mode (issue 12)")

# --- R11: issues 12 and 14 on real hourly forcing: Slapton, energy budget ---
#     (the only example with measured wind, radiation and humidity; Nov-Dec,
#     air temperature lowered by 8 degC, 500 mm pack at density 0.3)
SLAP = "Slapton"
SLAP_EB = [med_ta_shift(-8.0),
           snow_input(500.0, 0.3, 2, entry_fn="input_slap_smd.txt")]
for tag, env, extra in (
        ("", {}, []),
        ("-t0.05", {}, [fr20(tmax=0.05)]),
        ("-capoff", {"SHETRAN_SNOWCAP_H": "0"}, []),
        ("-umin", {"SHETRAN_SNOWFIX_UMIN": "0.5"}, []),
        ("-umin-t0.05", {"SHETRAN_SNOWFIX_UMIN": "0.5"}, [fr20(tmax=0.05)]),
        ("-vap1", {"SHETRAN_SNOWFIX_VAPOUR": "1"}, []),
        ("-vap2", {"SHETRAN_SNOWFIX_VAPOUR": "2"}, []),
        ("-calm", {}, ["calm"]),
        ("-calm-umin", {"SHETRAN_SNOWFIX_UMIN": "0.5"}, ["calm"]),
):
    edits = list(SLAP_EB)
    if "calm" in extra:
        extra = [e for e in extra if e != "calm"] + [med_wind_min()]
    reg(f"slap-eb{tag}", SLAP, edits + extra, env=env,
        note="Slapton, energy-budget snow, TA -8 degC" + (f", {tag[1:]}"
                                                         if tag else ""))

# --- R12: issue 11 on real hourly forcing: Slapton, degree-day snow ---------
SLAP_DD = [med_ta_shift(-6.0),
           snow_input(0.0, 0.3, 1, entry_fn="input_slap_smd.txt")]
for tag, env in (("", {}), ("-fix", {"SHETRAN_SNOWFIX_STALE": "1"})):
    reg(f"slap-dd{tag}", SLAP, SLAP_DD, env=env,
        note="Slapton, degree-day snow, no initial pack, TA -6 degC" +
        (", issue 11 fix" if tag else ""))
reg("slap-dd-nosnow", SLAP, [med_ta_shift(-6.0)],
    note="Slapton, TA -6 degC, snow component off")


# ----------------------------------------------------------------------------
# running
# ----------------------------------------------------------------------------
def prepare(name: str) -> str:
    spec = RUNS[name]
    d = os.path.join(RUNROOT, name)
    if os.path.isdir(d):
        shutil.rmtree(d)
    shutil.copytree(os.path.join(EXAMPLES, spec["base"], "model"), d)
    for e in spec["edits"]:
        e(d)
    if name == "aire-nosnow" or name.endswith("-nosnow"):
        fn = os.path.join(d, get_entry(d, 10))
        _edit_after(fn, ":FR24",
                    lambda line: "      F" + line[7:])
    return d


def run(name: str, exe: str) -> dict:
    d = prepare(name)
    env = dict(os.environ)
    for k in ("SHETRAN_SNOWCAP_H", "SHETRAN_SNOWCAP_MODE",
              "SHETRAN_SNOWFIX_STALE", "SHETRAN_SNOWFIX_UMIN",
              "SHETRAN_SNOWFIX_VAPOUR", "SHETRAN_SNOWFIX_HOT"):
        env.pop(k, None)
    env.update(RUNS[name]["env"])
    t0 = time.time()
    with open(os.path.join(d, "shetran_stdout.log"), "wb") as log:
        p = subprocess.run([exe, "-f", _rundata(d)], cwd=d, env=env,
                           stdout=log, stderr=subprocess.STDOUT)
    info = {
        "name": name,
        "exit_code": p.returncode,
        "runtime_s": round(time.time() - t0, 2),
        "env": RUNS[name]["env"],
        "base": RUNS[name]["base"],
        "note": RUNS[name]["note"],
        "exe": exe,
    }
    json.dump(info, open(os.path.join(d, "run_info.json"), "w"), indent=1)
    return info


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("names", nargs="*")
    ap.add_argument("--exe", default="/tmp/snowexp/build/bin/shetran")
    ap.add_argument("-j", type=int, default=4)
    ap.add_argument("--list", action="store_true")
    ap.add_argument("--prepare-only", action="store_true")
    a = ap.parse_args()
    if a.list:
        for k, v in RUNS.items():
            print(f"{k:28s} {v['note']}")
        return
    names = a.names or list(RUNS)
    for n in names:
        if n not in RUNS:
            raise SystemExit(f"unknown run {n}")
    if a.prepare_only:
        for n in names:
            print(prepare(n))
        return
    os.makedirs(RUNROOT, exist_ok=True)
    # runs that need another run's output (hotstart files) go in a second wave
    waves = [[n for n in names if not RUNS[n]["after"]],
             [n for n in names if RUNS[n]["after"]]]
    for wave in waves:
        with cf.ThreadPoolExecutor(a.j) as ex:
            for info in ex.map(lambda n: run(n, a.exe), wave):
                print(f"{info['name']:28s} exit {info['exit_code']:4d} "
                      f"{info['runtime_s']:8.1f} s")


if __name__ == "__main__":
    main()
