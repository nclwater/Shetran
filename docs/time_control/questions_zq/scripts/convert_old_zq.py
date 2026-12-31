"""Converts an old ZQ file (entry 51 of the rundata file) into a connection file and table files.

Used once, for the examples. Their old files are in the history, up to commit 96e4fbc. It stops at a discharge that falls with the level, and leaves the decision to the user.

usage: python convert_old_zq.py <old file> <new folder> <start hour of the simulation> <link>=<target>:<higher one of the two beds> ...
       python convert_old_zq.py input_customZQs.txt new 0 37=39:96.00 38=36:119.40 10=9:103.00
"""
import pathlib
import sys


def check_time(operation_hour, start_hour):
    """The old code changes the column when (hours since the start + H) reaches a multiple of 24, so H is not a time of the day."""
    return f"{(start_hour + 24 - operation_hour) % 24:02d}:00"


def read_old(file):
    """Yields link, operation hour, thresholds, levels and one list of discharges per threshold."""
    lines, pos = file.read_text().splitlines(), 2
    for _ in range(int(lines[1])):
        link, hour, n_rows = (int(lines[pos + i]) for i in (3, 7, 9))
        thresholds = [float(word.split(">")[1]) for word in lines[pos + 11].split()[1:]]
        rows = [[float(word) for word in line.split()] for line in lines[pos + 12:pos + 12 + n_rows]]
        pos += 12 + n_rows
        levels, *columns = map(list, zip(*rows))
        yield link, hour, thresholds, levels, columns


def write_table(file, link, threshold, rows, levels, discharges):
    with file.open("w") as f:
        f.write(f"# Link {link}, old column ZQ>{threshold:.2f}\n{len(rows)} {len(levels)}\n         ")
        f.write(" ".join(f"{z:8.3f}" for z in levels) + "\n")
        for row in rows:
            f.write(f"{row:8.3f} " + " ".join(f"{q:8.3f}" for q in discharges) + "\n")


def cut_start(levels, discharges, bed):
    """The table starts with the last level without discharge. If this is below the higher bed, it starts at the bed instead."""
    n_dry = next((i for i, q in enumerate(discharges) if q > 0), len(levels))
    if n_dry == 0:
        sys.exit("a table starts with a discharge above 0")
    if levels[-1] <= bed:
        sys.exit(f"a table ends at {levels[-1]} m, not above the higher bed at {bed} m")
    first = min(n_dry - 1, len(levels) - 2)
    if levels[first] >= bed:
        return levels[first:], discharges[first:]
    if n_dry < len(levels):
        print(f"discharge began at {levels[first]} m, below the higher bed: changed to {bed} m. This changes the results")
    kept = [(z, q) for z, q in zip(levels, discharges) if z > bed]
    return [bed] + [z for z, _ in kept], [0.0] + [q for _, q in kept]


def main():
    old, folder, start_hour = pathlib.Path(sys.argv[1]), pathlib.Path(sys.argv[2]), int(sys.argv[3])
    targets = {int(a.split("=")[0]): a.split("=")[1].split(":") for a in sys.argv[4:]}
    (folder / "zq_tables").mkdir(parents=True, exist_ok=True)
    text, n_errors = "", 0
    for link, hour, thresholds, levels, columns in read_old(old):
        target, bed = int(targets[link][0]), float(targets[link][1])
        states = []  # neighbouring columns with the same discharges are one state
        for threshold, column in zip(thresholds, columns):
            for z, a, b in zip(levels[1:], column, column[1:]):
                if b < a:
                    print(f"link {link}, column ZQ>{threshold:.2f}: the discharge falls from {a} to {b} m3/s at {z} m")
                    n_errors += 1
            if not states or column != states[-1][1]:
                states.append((threshold, column))
        names = []
        for threshold, column in states:
            names.append(f"zq_tables/link{link}_from_{threshold:.2f}.txt")
            write_table(folder / names[-1], link, threshold, [bed, bed + 1.0], *cut_start(levels, column, bed))
        text += f"- name: Link {link}\n  source: {link}\n  target: {target}\n  mode: symmetric\n  replace_existing: true\n"
        if len(states) == 1:
            text += f"  table: {names[0]}\n"
            continue
        text += (f"  type: controlled\n  check:\n    element: {link}\n    quantity: water_level\n"
                 f"    daily_at: {check_time(hour, start_hour)}             # old operation hour {hour}, start of the run at {start_hour}:00\n"
                 "  full_travel_s: 60             # ASSUMED: the old code has no travel time\n"
                 "  opening_order: increasing     # ASSUMED: only the axis between the tables\n  states:\n")
        for i, ((threshold, _), name) in enumerate(zip(states, names)):
            back = f"      value_return: {threshold}      # as the old code: the same level in both directions\n" if i else ""
            text += f"    - opening: {i / (len(states) - 1):.4f}\n      value: {threshold}\n{back}      table: {name}\n"
    if n_errors:
        sys.exit(f"{n_errors} errors: these tables need a decision, nothing was written to the connection file")
    (folder / "zq_connections.yaml").write_text(text)


if __name__ == "__main__":
    main()
