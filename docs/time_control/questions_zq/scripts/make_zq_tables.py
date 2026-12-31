"""Convert the ZQ file of examples/reservoir-ZQmodule-example into the 2D tables of zq_tables/.

Each discharge column of the old file becomes one table with the fewest source levels within the tolerance.
Loweswater and Buttermere also get a table for the closed outlet (zeros).
The format is described in zq_file_formats.md.
The old file was removed in step 4.2. Get it from the history first:
    git show 96e4fbc:examples/reservoir-ZQmodule-example/model/input_cockeratscalehill-500m_customZQs.txt

usage: python make_zq_tables.py   (needs numpy)
"""
import pathlib

import numpy as np

HERE = pathlib.Path(__file__).resolve().parent
OUT = HERE.parent / "zq_tables"
OLD = (HERE.parents[3] / "examples/reservoir-ZQmodule-example/model"
       / "input_cockeratscalehill-500m_customZQs.txt")

TOLERANCE_ABS = 0.001  # m3/s, the resolution of the old file
TOLERANCE_REL = 0.005

LOW_LEVEL, FISH_PASS, CREST = 96.92, 98.35, 98.52  # Crummock [m]
CRUMMOCK_TARGETS = [96.00, LOW_LEVEL]  # higher one of the two beds (link 37), level from which the target would reach the low outlet

COMMON = ["Columns: water level on the side the water comes from [m]. Rows: water level on the other side [m].",
          "Cells: discharge [m3/s]. All rows are equal: the other side has no influence, as in the old file."]


def read_old(path):
    """Return a list of (thresholds, data) with one entry per table."""
    lines = path.read_text().splitlines()
    tables, pos = [], 2
    for _ in range(int(lines[1])):
        n = int(lines[pos + 9])
        thresholds = [float(t.split(">")[1]) for t in lines[pos + 11].split()[1:]]
        data = np.array([[float(v) for v in s.split()] for s in lines[pos + 12:pos + 12 + n]])
        tables.append((thresholds, data))
        pos += 12 + n
    return tables


def reduce_points(z, q):
    """Fewest points whose straight connections stay within the tolerance (greedy)."""
    band = np.maximum(TOLERANCE_ABS, TOLERANCE_REL * q) + 1e-12
    keep = [0]
    while keep[-1] < len(z) - 1:
        i = best = keep[-1]
        for j in range(i + 1, len(z)):
            line = np.interp(z[i:j + 1], [z[i], z[j]], [q[i], q[j]])
            if np.all(np.abs(line - q[i:j + 1]) <= band[i:j + 1]):
                best = j
            elif j > best + 400:
                break
        keep.append(best)
    return z[keep]


def write_table(name, comments, sources, targets, q):
    """All rows are equal: the target level has no influence."""
    assert len(sources) >= 2 and len(targets) >= 2, name
    q = np.round(q, 3) + 0.0
    assert q[0] == 0 and np.all(np.diff(q) >= 0) and np.all(np.diff(sources) > 0), name
    with open(OUT / name, "w", encoding="ascii", newline="\n") as f:
        f.writelines(f"# {c}\n" for c in comments)
        f.write(f"{len(targets)} {len(sources)}\n")
        f.write(" " * 8 + "".join(f"{v:9.3f}" for v in sources) + "\n")
        for level in targets:
            f.write(f"{level:8.3f}" + "".join(f"{v:9.3f}" for v in q) + "\n")


def convert(name, title, z, q, start, targets, nodes=()):
    """One discharge column of the old file. `start`: highest level without discharge."""
    above = z >= start - 1e-9
    assert np.all(q[z <= start + 1e-9] == 0), f"{name}: discharge below {start}"
    sources = np.unique(np.r_[reduce_points(z[above], q[above]), nodes].round(3))
    values = np.interp(sources, z, q)
    write_table(name, [title, *COMMON], sources, targets, values)
    error = np.abs(np.interp(z, sources, values.round(3)) - q)
    print(f"{name:26s} {len(z):5d} rows -> {len(targets)} x {len(sources)}; largest error {error.max():.3f} m3/s = "
          f"{(error / np.maximum(q, 1e-9))[q > 0.2].max():.2%} (above 0.2 m3/s)")
    return sources


def main():
    tables = read_old(OLD)
    OUT.mkdir(exist_ok=True)

    thresholds, data = tables[0]
    for k, threshold in enumerate(thresholds, start=1):
        convert(f"crummock_from_{threshold:.2f}.txt", f"Crummock, old table 1, column ZQ>{threshold:.2f}",
                data[:, 0], data[:, k], LOW_LEVEL, CRUMMOCK_TARGETS, [FISH_PASS, CREST])

    # bed: the higher one of the two links, here always the source
    for name, number, crest, bed in (("loweswater", 2, 120.90, 119.40), ("buttermere", 3, 104.50, 103.00)):
        title = f"{name.capitalize()}, old table {number}"
        z, q = tables[number - 1][1].T
        sources = convert(f"{name}_open.txt", f"{title}, its only column: outlet open", z, q, crest, [bed, crest])
        write_table(f"{name}_closed.txt", [f"{title}: outlet closed (NEW, not in the old file)", *COMMON],
                    sources[[0, -1]], [bed, crest], np.zeros(2))


if __name__ == "__main__":
    main()
