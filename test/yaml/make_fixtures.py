#!/usr/bin/env python3
"""Writes the trees which PyYAML reads from the files of the YAML test, for comparison with `mod_yaml`.

Usage: python make_fixtures.py [<file.yaml> ...]
Without arguments: the files in `data/` and the sample of the ZQ connections, each into `data/<name>.tree`.
With arguments: to the screen. Needs PyYAML; the test itself does not need Python.

Each line is one node: two blanks per level, the kind (N no value, S text, D block, L list), the name of the field,
and the text of a scalar. BaseLoader keeps all numbers and times as texts.
"""

import sys
from pathlib import Path

import yaml

HERE = Path(__file__).parent


def dump(node, key="", level=0):
    head = "  " * level
    label = f" {key}" if key else ""
    if isinstance(node, dict):
        yield f"{head}D{label}"
        for name, child in node.items():
            yield from dump(child, name, level + 1)
    elif isinstance(node, list):
        yield f"{head}L{label}"
        for child in node:
            yield from dump(child, "", level + 1)
    elif node == "":
        yield f"{head}N{label}"
    else:
        yield f"{head}S{label} = {node}"


def tree(path):
    with open(path, encoding="utf-8") as file:
        return "\n".join(dump(yaml.load(file, Loader=yaml.BaseLoader))) + "\n"


if __name__ == "__main__":
    if sys.argv[1:]:
        for name in sys.argv[1:]:
            sys.stdout.write(tree(name))
    else:
        for path in [*sorted(HERE.glob("data/*.yaml")), HERE.parent / "zq_input/data/zq_sample.yaml"]:
            (HERE / "data" / f"{path.stem}.tree").write_text(tree(path), encoding="utf-8")
