"""
Single-element Python port of the SHETRAN snow routine.

Port of `SM` and the parts of `SMIN`/`SMET` that decide whether `SM` is
called (`src/snow/SMmod.f90`). It is used to vary the step length freely,
which a real SHETRAN run does not allow because the step is global.

Simplifications compared with SHETRAN:

* no vegetation: the snow depth is assumed to be at or above the vegetation
  height, so `SMET` passes the full precipitation to `SM` (no interception);
* forcing (TA, precipitation, U, RN, VPD) is given per step by the caller;
* the 400-slug limit is reported (`overflow`), not enforced, so the run can
  continue and the maximum count can be measured.
* released slugs are removed by filtering. SHETRAN removes the first `NCC`
  slugs instead, which is the same only while slugs are released in the
  order they were created (`fifo_violation` reports any step where that is
  not so; analysis.md, issue 10).

Everything else follows the Fortran line by line, including the order of
operations, the slug release test `TIMEUZ >= TMELT` at the step end, and the
fact that `SM` is not called when there is no snow and `TA > 0`.

(C) 2026, Sven Berendsen
"""

from __future__ import annotations

import math
from dataclasses import dataclass, field

MAX_SLUGS = 400  # max_no_snowmelt_slugs, src/core/sglobal.f90:138

# constants from SMmod.f90:82-89
RHOA = 1.29
RHOW = 1000.0
CPA = 1003.0
CPW = 4187.0
CPI = 2093.0
LWI = 334000.0
LVW = 2500000.0
HFG = 2.0


def travel_time_h(sd_mm: float) -> float:
    """Slug travel time through a pack of depth sd_mm (SMmod.f90:483)."""

    d = sd_mm / 1000.0
    return (0.7448 * d + 1.429) * d


def esat_poly(t: float) -> float:
    """Saturation vapour pressure (hPa) of SMmod.f90:383-390."""

    tr = t / 5.0 - 3.0
    return 17.044 + tr * (5.487 + tr * (0.776 + tr * (0.1063 + tr * 0.003)))


def esat_magnus(t: float) -> float:
    """Magnus formula over water (hPa), for comparison only."""

    return 6.112 * math.exp(17.62 * t / (243.12 + t))


@dataclass
class SnowParams:
    ddf: float = 2.0e-4  # mm snow / s / degC
    rhos: float = 0.65  # specific gravity of snow
    msm: int = 1  # 1 degree day, 2 energy budget
    zos: float = 0.001  # m
    zds: float = 0.0  # m
    zus: float = 2.0  # m
    zgrund: float = 100.0  # m, only used for air pressure in EB
    # options that are NOT SHETRAN behaviour (defaults = SHETRAN):
    po_hpa: bool = False  # True: air pressure in hPa, like ESAT (fixes Q/QA)
    esat: str = "poly"  # "poly": SHETRAN polynomial; "magnus": Magnus formula


@dataclass
class SnowState:
    sd: float  # snow depth, mm snow
    ts: float = 0.0  # snow temperature, degC
    tmelt: list[float] = field(default_factory=list)  # release times, h
    smelt: list[float] = field(default_factory=list)  # slug water, mm


@dataclass
class StepResult:
    called_sm: bool = False
    melt_we: float = 0.0  # melt this step, mm water
    slug_in: float = 0.0  # water put into the slug store, mm
    release: float = 0.0  # water released from the store, mm
    direct: float = 0.0  # precipitation reaching the ground without SM, mm
    evap_we: float = 0.0  # snow evaporation, mm water
    n_slugs: int = 0  # slugs in transit after the step
    overflow: bool = False  # NSMC > 400 at some point in this step
    fifo_violation: bool = False  # a released slug was not among the oldest


def sm_step(st: SnowState, p: SnowParams, dt_h: float, t_end: float,
            ta: float, pnsnow: float, u: float = 3.0, rn: float = 0.0,
            vpd: float = 0.0) -> StepResult:
    """One call of SM for one element. pnsnow is the water input in mm."""

    r = StepResult(called_sm=True)
    dtuz = dt_h * 3600.0
    rhos = p.rhos

    sf = pnsnow / rhos
    usm = 0.0
    if ta <= 0.0:
        st.sd += sf

    if p.msm == 1:
        usm = p.ddf * (ta - 2.0) * dtuz
        if ta < 2.0:
            usm = 0.0
        e = 0.0
    else:
        effdep = 0.0
        dn = ((0.4 / math.log((p.zus - p.zds) / p.zos))**2) * u
        rich = 9.81 * (p.zus - effdep / 1000.0 - p.zds) * (ta - st.ts) / (
            (ta + 273.0) * u * u)
        if ta > st.ts:
            dn = dn / (1.0 + 10.0 * rich)
        else:
            dn = dn * (1.0 - 10.0 * rich)
        hfc = RHOA * CPA * dn * (ta - st.ts) * dtuz
        hfr = CPW * ta
        if ta <= 0.0:
            hfr = CPI * (ta - st.ts)
        hfr = RHOW * sf * rhos * hfr / 1000.0
        fes = esat_magnus if p.esat == "magnus" else esat_poly
        esat = fes(st.ts)
        po = 1012.0 * (1.0 - 0.0065 * p.zgrund / 288.0) * 100.0
        if p.po_hpa:
            po /= 100.0
        q = (0.62197 * esat) / ((po / 1.0045) - (0.37803 * esat))
        esata = fes(ta)
        ea = esata - vpd
        qa = (0.62197 * ea) / ((po / 1.0045) - (0.37803 * ea))
        e = RHOA * dn * (q - qa)
        hfe = (LVW + LWI - CPI * st.ts) * e * dtuz
        hft = hfc + hfr - hfe + (HFG + rn) * dtuz
        if st.sd <= 100.0 and hft < 0.0:
            hft = (ta - st.ts) * (CPI * rhos * st.sd)
        ts2 = hft / (CPI * rhos * st.sd) + st.ts
        if ts2 < -50.0:
            ts2 = -50.0
        if ts2 < 0.0:
            usm = 0.0
        else:
            hft = hft - ((-st.ts) * CPI * rhos * st.sd)
            ts2 = 0.0
            usm = hft / (LWI * rhos)
        st.ts = ts2

    if e < 0.0 and st.ts == 0.0:
        e = 0.0
    if usm < 0.0:
        usm = 0.0
    esm = e * dtuz / rhos
    tsm = usm + esm
    if tsm > st.sd:
        if esm > st.sd:
            esm = st.sd
            usm = 0.0
        else:
            usm = st.sd - esm
        st.sd = 0.0
    else:
        st.sd -= tsm
    r.melt_we = usm * rhos
    r.evap_we = esm * rhos

    # new slug
    if ta <= 0.0:
        smelt = usm * rhos
    else:
        smelt = (usm + sf) * rhos
    if len(st.smelt) + 1 > MAX_SLUGS:
        r.overflow = True
    if smelt > 0.0:
        st.smelt.append(smelt)
        st.tmelt.append(travel_time_h(st.sd) + t_end)
        r.slug_in = smelt

    # release all slugs whose time has come (TIMEUZ = step end)
    keep_t, keep_s = [], []
    released = []
    for k, (tm, sm) in enumerate(zip(st.tmelt, st.smelt)):
        if t_end >= tm:
            r.release += sm
            released.append(k)
        else:
            keep_t.append(tm)
            keep_s.append(sm)
    # SHETRAN removes the FIRST len(released) slugs (SMmod.f90:505-518). That
    # equals the filter above only if the released slugs are the oldest ones.
    r.fifo_violation = released != list(range(len(released)))
    st.tmelt, st.smelt = keep_t, keep_s
    r.n_slugs = len(st.smelt)
    return r


def element_step(st: SnowState, p: SnowParams, dt_h: float, t_end: float,
                 ta: float, precip_mm: float, **kw) -> StepResult:
    """SMIN/SMET decision for an element without vegetation, then SM."""

    if st.sd > 0.0 or ta <= 0.0:
        # SMET: SM only if there is precipitation or a snowpack
        if precip_mm > 0.0 or st.sd > 0.0:
            return sm_step(st, p, dt_h, t_end, ta, precip_mm, **kw)
        r = StepResult(n_slugs=len(st.smelt))
        return r
    # no snow and TA > 0: NSMT = 1, ET runs, the second SMIN does nothing.
    # Slugs still in the store are NOT released (stranded).
    return StepResult(direct=precip_mm, n_slugs=len(st.smelt))


def run(st: SnowState, p: SnowParams, steps: list[float], forcing,
        t0: float = 0.0) -> list[dict]:
    """Runs a sequence of steps. forcing(t_start, t_end) returns a dict with
    keys ta, precip_mm (depth over the step), and optionally u, rn, vpd."""

    out = []
    t = t0
    for dt in steps:
        f = forcing(t, t + dt)
        kw = {k: f[k] for k in ("u", "rn", "vpd") if k in f}
        r = element_step(st, p, dt, t + dt, f["ta"], f["precip_mm"], **kw)
        out.append({
            "t_start": t,
            "dt": dt,
            "t_end": t + dt,
            "ta": f["ta"],
            "sd": st.sd,
            "swe": st.sd * p.rhos,
            "ts": st.ts,
            "melt": r.melt_we,
            "slug_in": r.slug_in,
            "release": r.release,
            "direct": r.direct,
            "transit": sum(st.smelt),
            "n_slugs": r.n_slugs,
            "overflow": r.overflow,
            "fifo_violation": r.fifo_violation,
            "called_sm": r.called_sm,
            "evap": r.evap_we,
        })
        t += dt
    return out


def fixed_steps(t_total: float, dt: float) -> list[float]:
    n = int(round(t_total / dt))
    return [dt] * n


# ----------------------------------------------------------------------------
# Proposed routing (prototype, NOT SHETRAN behaviour): a fixed-size delay line
# ----------------------------------------------------------------------------
class DelayLine:
    """Water due for release, on a fixed grid of release-time bins.

    The melt of a step [t0, t1] with travel time T is spread evenly over the
    arrival window [t0 + T, t1 + T] and added to the bins it overlaps. A step
    releases the water in all bins before its end, plus the matching fraction
    of the bin containing its end. Memory is fixed (nb bins). Arrivals beyond
    the window are put in the last bin. Mass is conserved exactly.
    """

    def __init__(self, dtau: float = 0.1, nb: int = 400):
        self.dtau = dtau
        self.nb = nb
        self.w = {}  # absolute bin index -> water (mm); dict for clarity
        self.t_rel = 0.0  # time up to which water has been released

    def total(self) -> float:
        return sum(self.w.values())

    def add(self, water: float, a0: float, a1: float) -> None:
        if water <= 0.0:
            return
        horizon = self.t_rel + self.nb * self.dtau
        a0, a1 = min(a0, horizon), min(a1, horizon)
        if a1 <= a0:
            k = int(math.floor(a0 / self.dtau - 1e-12))
            self.w[k] = self.w.get(k, 0.0) + water
            return
        k = int(math.floor(a0 / self.dtau))
        while k * self.dtau < a1:
            lo = max(a0, k * self.dtau)
            hi = min(a1, (k + 1) * self.dtau)
            if hi > lo:
                self.w[k] = self.w.get(k, 0.0) + water * (hi - lo) / (a1 - a0)
            k += 1

    def release(self, t1: float) -> float:
        out = 0.0
        kend = int(math.floor(t1 / self.dtau))
        for k in sorted(self.w):
            if k < kend:
                out += self.w.pop(k)
            elif k == kend:
                # fraction of the bin not yet released by earlier steps
                b0 = k * self.dtau
                done = max(0.0, (self.t_rel - b0) / self.dtau)
                frac_now = (t1 - b0) / self.dtau
                if frac_now > done and done < 1.0:
                    f = (frac_now - done) / (1.0 - done)
                    take = self.w[k] * f
                    self.w[k] -= take
                    out += take
        self.t_rel = t1
        return out

    def release_all(self) -> float:
        out = self.total()
        self.w.clear()
        return out


def run_delayline(sd0: float, p: SnowParams, steps: list[float], forcing,
                  dtau: float = 0.1) -> list[dict]:
    """Degree-day snow with the delay line instead of slugs. Melt as in SM;
    all water still in the line is released once the pack is gone."""

    st = SnowState(sd=sd0)
    dl = DelayLine(dtau=dtau)
    out = []
    t = 0.0
    for dt in steps:
        f = forcing(t, t + dt)
        ta, pr = f["ta"], f["precip_mm"]
        melt = 0.0
        water_in = 0.0
        if st.sd > 0.0 or (ta <= 0.0 and pr > 0.0):
            sf = pr / p.rhos
            if ta <= 0.0:
                st.sd += sf
            usm = max(0.0, p.ddf * (ta - 2.0) * dt * 3600.0) if p.msm == 1 else 0.0
            usm = min(usm, st.sd)
            st.sd -= usm
            melt = usm * p.rhos
            water_in = melt + (pr if ta > 0.0 else 0.0)
            T = travel_time_h(st.sd)
            dl.add(water_in, t + T, t + dt + T)
        rel = dl.release(t + dt)
        if st.sd <= 0.0:
            rel += dl.release_all()
        out.append({"t_start": t, "t_end": t + dt, "melt": melt,
                    "release": rel, "transit": dl.total(), "sd": st.sd})
        t += dt
    return out
