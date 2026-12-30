"""Writes the variants of `data/zq_sample.yaml` that test_zq_input.f90 reads: valid ones, and `x_*.yaml` with errors.

Run it after a change of the sample: python test/zq_input/make_fixtures.py
"""

from pathlib import Path

DATA = Path(__file__).resolve().parent / "data"
SAMPLE = (DATA / "zq_sample.yaml").read_text(encoding="utf-8")


def write(name: str, text: str) -> None:
    """Write a variant; one without any change is a mistake in this script."""
    assert text != SAMPLE, name
    (DATA / f"{name}.yaml").write_bytes(text.encode("utf-8"))


def replaced(old: str, new: str, count: int = 1) -> str:
    """Return the sample with a replaced text."""
    assert old in SAMPLE, old
    return SAMPLE.replace(old, new, count)


# valid
START = SAMPLE[: SAMPLE.index("\n- name: Buttermere") + 1]
WEIR = "- name: Buttermere\n  source: 10\n  target: 9\n  replace_existing: true\n"
OPEN = "table: zq_tables/buttermere_open.txt\n"
write("one_way", replaced("mode: symmetric", "mode: one_way", 9))
write("uncontrolled", START + WEIR + "  mode: symmetric\n  " + OPEN)
write("asymmetric", START + WEIR + f"  mode: asymmetric\n  forward:\n    {OPEN}  reverse:\n    {OPEN}")
write("crlf", SAMPLE.replace("\n", "\r\n"))
first, last = SAMPLE.index("  states:"), SAMPLE.index("\n# Loweswater")
write("flat_list", SAMPLE[:first] + SAMPLE[first:last].replace("\n    ", "\n  ") + SAMPLE[last:])
write("backslash", replaced("zq_tables/", "zq_tables\\", 9))

# with errors
write("x_repeat_top", replaced("  target: 36", "  target: 36\n  target: 35"))
write("x_repeat_sub", replaced("    quantity: water_level       #", "    element: 38\n    quantity: water_level       #"))
write("x_repeat_state", replaced("      value: 98.56", "      value: 98.56\n      value: 98.60"))
write("x_repeat_crlf", replaced("  target: 36", "  target: 36\n  target: 35").replace("\n", "\r\n"))
write("x_missing", replaced("  target: 36\n", ""))
write("x_unknown", replaced("mode: symmetric", "mdoe: symmetric"))
write("x_both_times", replaced("    daily_at: 12:00             # alt", "    interval_s: 3600\n    daily_at: 12:00             # alt"))
write("x_no_time", replaced("    daily_at: 12:00             # from the old file\n", ""))
write("x_uncontrolled", replaced("  type: controlled\n", ""))
write("x_asym_flat", replaced("mode: symmetric", "mode: asymmetric"))
write("x_comma", replaced("value: 98.56", "value: 98,56"))
write("x_source", replaced("source: 38", "source: 3x8"))
write("x_empty", replaced("full_travel_s: 1800           # ASSUMED, from opening 0 to 1, so", "full_travel_s:                # so"))
write("x_quote", replaced("12:00             # from", '"12:00"           # from'))
write("x_tab", replaced("  source: 38", "\tsource: 38"))
write("x_order", replaced("opening_order: decreasing", "opening_order: increasing"))
write("x_dict", "Crummock:\n  source: 37\n")
write("x_state_empty", "".join(line for line in SAMPLE.splitlines(keepends=True) if "value: 98.56 " not in line))
write(
    "x_many",
    replaced("  target: 36\n", "")
    .replace("value: 98.56", "value: 98,56")
    .replace("  target: 9", "  target: 9\n  traget: 8")
    .replace("full_travel_s: 1800", "full_travel_s: 10", 1),
)
