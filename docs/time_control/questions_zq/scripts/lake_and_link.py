#!/usr/bin/env python3
"""Why the discharge applied for a table is larger than the table gives at the final level.

A lake, the link at its outlet and a table, each step computed as in the solver: one linearised implicit step, then the
cut of uphill flow as in OCFIX. Constant inflow. Compares the slopes "tangent" (present code) and "secant" (proposed)
for the flow Q = C * sqrt(dz) from lake to link.

Usage: python lake_and_link.py
"""

import numpy as np

DZMIN = 1.0e-3  # m, as in OCmod2: OCFIX leaves the levels this far apart
STEP = 1800.0  # s
N_STEPS = 400

#        name          lake m2  link m2  slope of the table m2/s  inflow m3/s
CASES = (("Crummock", 2.5e5, 20000.0, 72.0, 4.20), ("Loweswater", 2.5e5, 3718.0, 40.0, 0.34))


def flow(dz, conveyance, use_secant):
    """Discharge from lake to link and its slope."""
    size = abs(dz)
    if use_secant and size < 4 * DZMIN:
        slope = conveyance / np.sqrt(max(size, 1.0e-6))
        return slope * dz, slope
    return np.sign(dz) * conveyance * np.sqrt(size), 0.5 * conveyance / np.sqrt(max(size, DZMIN))


def run(area_lake, area_link, table_slope, inflow, conveyance, use_secant):
    """Return the number of cuts, and the means of: difference before the cut [m], applied and table discharge."""
    link = inflow / table_slope  # level above the crest
    lake = link + DZMIN
    n_cuts = 0
    log = []
    for _ in range(N_STEPS):
        q, slope = flow(lake - link, conveyance, use_secant)
        out = table_slope * max(link, 0.0)
        out_slope = table_slope if link > 0 else 0.0
        matrix = [[area_lake / STEP + slope, -slope], [-slope, area_link / STEP + slope + out_slope]]
        d_lake, d_link = np.linalg.solve(matrix, [inflow - q, q - out])
        q += slope * (d_lake - d_link)
        applied = out + out_slope * d_link
        lake, link = lake + d_lake, link + d_link
        before_cut = lake - link
        if q * before_cut < 0:  # uphill: reduce the flow until the levels are DZMIN apart
            n_cuts += 1
            less = np.sign(q) * min(abs(q), (DZMIN + abs(before_cut)) / (STEP / area_lake + STEP / area_link))
            lake += less * STEP / area_lake
            link -= less * STEP / area_link
        log.append((before_cut, applied, table_slope * max(link, 0.0)))
    return n_cuts, *np.mean(log[N_STEPS // 2 :], axis=0)


def main():
    print("lake        C [m^2.5/s]  exact dz [mm]  slope    steps cut  dz before cut [mm]  applied - table")
    for name, area_lake, area_link, table_slope, inflow in CASES:
        limit = 2 * inflow / np.sqrt(DZMIN)  # above this C, a step from DZMIN overshoots
        for factor in (0.9, 1.2, 5.0, 100.0):
            c = factor * limit
            for use_secant in (False, True):
                cuts, dz, applied, table = run(area_lake, area_link, table_slope, inflow, c, use_secant)
                print(f"{name:11s} {c:11.0f} {1e3 * (inflow / c) ** 2:14.5f}  {'secant ' if use_secant else 'tangent'}"
                      f" {cuts:5d}/{N_STEPS} {1e3 * dz:15.4f} {100 * (applied / table - 1):18.1f} %")


if __name__ == "__main__":
    main()
