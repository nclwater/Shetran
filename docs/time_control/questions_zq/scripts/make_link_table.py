#!/usr/bin/env python3
"""Makes the ZQ table that replaces the channel flow between two links of an existing model.

SHETRAN computes this flow as Q = K * A * h^(2/3) * sqrt(dz / L), with the depth h, the area A and the Strickler
coefficient K of the upper link, and the difference dz of the two water levels. If the lower link is steep enough, dz is
nearly the difference of the two beds. Q then depends only on the level of the upper link and can be written as a table.
This does not hold for a flat channel with backwater: there Q falls with a higher lower level.

Only for links with a rectangular cross-section (two points of the same width).

Usage: python make_link_table.py <ocd file> <upper link> <lower link> <distance m> <highest depth m> <table file>
Example: python make_link_table.py input_Aire_at_Kildwick_Bridge_ocd.txt 18 14 1000 1.5 link18_to_link14.txt
"""

import sys

import numpy as np

SMALLEST_DEPTH = 0.01  # m
N_COLUMNS = 50


def read_link(path, link):
    """Return bed level, Strickler coefficient and width of a link from item OC35."""
    with open(path) as file:
        lines = file.read().splitlines()
    first = next(i for i, line in enumerate(lines) if line.startswith(":OC35")) + 1
    for i in range(first, len(lines) - 1):
        fields = lines[i].split()
        if len(fields) == 5 and fields[0] == str(link):
            width, _, width_top, _ = map(float, lines[i + 1].split())
            if width != width_top or fields[4] != "2":
                sys.exit(f"link {link}: the cross-section is not rectangular")
            return float(fields[1]), float(fields[3]), width
    sys.exit(f"link {link}: not found in OC35")


def main():
    if len(sys.argv) != 7:
        sys.exit(__doc__)
    path, upper, lower, distance, highest, out = sys.argv[1:]
    bed, strickler, width = read_link(path, upper)
    bed_lower = read_link(path, lower)[0]
    if bed_lower >= bed:
        sys.exit("the bed of the lower link is not below that of the upper link")
    depth = np.concatenate([[0.0], np.geomspace(SMALLEST_DEPTH, float(highest), N_COLUMNS - 1)]).round(4)
    slope = (bed - bed_lower) / float(distance)
    discharge = strickler * width * depth ** (5 / 3) * np.sqrt(slope)
    # The table starts at the higher one of the two beds. The level of the lower link has no influence: equal rows.
    rows = (bed, bed + float(highest))
    with open(out, "w") as file:
        file.write(f"# Channel flow from link {upper} to link {lower}, from Strickler's formula\n")
        file.write(f"# K = {strickler:g}, width = {width:g} m, slope = {slope:.6f}\n")
        file.write(f"{len(rows)} {len(depth)}\n")
        file.write(" " * 10 + "".join(f"{bed + h:11.4f}" for h in depth) + "\n")
        for row in rows:
            file.write(f"{row:10.4f}" + "".join(f"{q:11.5f}" for q in discharge) + "\n")


if __name__ == "__main__":
    main()
