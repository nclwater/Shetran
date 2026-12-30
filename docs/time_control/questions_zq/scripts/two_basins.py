"""Two basins with one connection: does the flow pass equal levels without a jump, and does it reverse correctly?

Linearised implicit step like OCSIM, then the corrections in the planned order:
1. one_way: a negative discharge is set to 0, both levels are corrected by the same volume.
2. as OCFIX: uphill flow at the end of the step is cut, so that the giving side ends DZMIN above the other.
The inflow (peak 30 m3/s) changes the side every 12 h.

usage: python two_basins.py   (needs numpy)
"""
import numpy as np

DZMIN = 0.001  # m, as in OCmod2
AREA = 2.0e4  # m2, each basin
CREST = 100.0  # m


def table(level):
    """Discharge [m3/s] and slope for equal rows."""
    h = max(level - CREST, 0.0)
    return 62.5 * h**1.5, 93.75 * h**0.5


def connection(zs, zt, mode, width):
    """Discharge from source to target, slopes for both levels."""
    if zt > zs:
        if mode == "one_way":
            return 0.0, 0.0, 0.0
        q, d_up, d_down = connection(zt, zs, mode, width)
        factor = 0.3 if mode == "asymmetric" else 1.0
        return -factor * q, -factor * d_down, -factor * d_up
    q, slope = table(zs)
    if zs - zt < width:
        w = (zs - zt) / width
        return w * q, w * slope + q / width, -q / width
    return q, slope, 0.0


def run(mode, width, dt, correct_one_way, hours=96):
    zs, zt, flow = 101.0, 100.5, []
    backwards = drift = 0.0
    for i in range(int(hours * 3600 / dt)):
        wave = 30.0 * np.sin(2 * np.pi * i * dt / 86400)
        q, ds, dt_ = connection(zs, zt, mode, width)
        out_s, out_t = 8 * max(zs - CREST, 0) ** 1.5, 8 * max(zt - CREST, 0) ** 1.5
        gs, gt = 12 * max(zs - CREST, 0) ** 0.5, 12 * max(zt - CREST, 0) ** 0.5
        change = np.linalg.solve([[AREA / dt + ds + gs, dt_], [-ds, AREA / dt - dt_ + gt]],
                                 [max(wave, 0) - q - out_s, max(-wave, 0) + q - out_t])
        q += ds * change[0] + dt_ * change[1]
        before = zs + zt
        zs, zt = zs + change[0], zt + change[1]
        total = zs + zt
        if mode == "one_way" and q < 0:
            backwards += -q * dt
            if correct_one_way:
                zs, zt, q = zs + q * dt / AREA, zt - q * dt / AREA, 0.0
        if q * (zs - zt) < 0:
            uphill = min(abs(q), (DZMIN + abs(zs - zt)) / (2 * dt / AREA)) * np.sign(q)
            zs, zt, q = zs + uphill * dt / AREA, zt - uphill * dt / AREA, q - uphill
        drift = max(drift, abs(zs + zt - total))
        flow.append(q)
    return np.array(flow), backwards, drift


def hourly(flow, dt):
    return flow.reshape(-1, int(3600 / dt)).mean(1)


if __name__ == "__main__":
    print("mode        step[s] width[m]   smallest..largest Q   1-NSE against 0.05 m   backwards [m3]  lost volume [m]")
    for mode in ("symmetric", "asymmetric", "one_way"):
        for dt in (3600.0, 900.0, 112.5):
            reference = hourly(run(mode, 0.05, dt, True)[0], dt)
            for width in (0.0, 0.001, 0.002, 0.005, 0.01):
                q, backwards, drift = run(mode, width, dt, True)
                e = ((hourly(q, dt) - reference) ** 2).sum() / ((reference - reference.mean()) ** 2).sum()
                print(f"{mode:11s} {dt:6.1f}  {width:6.3f}   {q.min():7.1f}..{q.max():5.1f}        {e:8.1e}"
                      f"               {run(mode, width, dt, False)[1]:8.0f}         {drift:.0e}")
