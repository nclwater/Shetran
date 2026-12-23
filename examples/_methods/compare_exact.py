#
# Exact comparison of the results files: tells "identical" from "within
# tolerance", which the regular comparison in compare.py cannot do.
#

# General Imports
import itertools
import os

# Package Imports
import h5py
import numpy as np
from tqdm import tqdm
from typing import Any

# Local Imports
from . import metrics as metrics

# A line that follows one of these lines (compared without surrounding blanks)
# differs between runs of the same build and is ignored. Currently this is only
# the run directory in the PRI file.
_HEADINGS_OF_IGNORED_LINES = (b"SHETRAN file folder =", )

# Number of differing lines listed in the delta file of a text file.
_MAX_LINES_IN_DELTA = 200

# Datasets are read in blocks along the first axis, of about this many values.
_MAX_VALUES_PER_BLOCK = 50_000_000


def _read_lines(fn: str) -> list[bytes]:
    """Lines of a file as bytes, with run-dependent lines blanked out."""

    with open(fn, "rb") as f:
        lines = f.read().split(b"\n")

    for i in range(1, len(lines)):
        if lines[i - 1].strip() in _HEADINGS_OF_IGNORED_LINES:
            lines[i] = b"<ignored>"
    return lines


def _compare_textfile(fn_should: str, fn_is: str, fn_delta: str) -> dict:
    """Byte-by-byte comparison, except for the run-dependent lines."""

    lines_should = _read_lines(fn_should)
    lines_is = _read_lines(fn_is)
    if lines_should == lines_is:
        return {"files_different": False}

    pairs = itertools.zip_longest(lines_should, lines_is)
    different = [(i, a, b) for i, (a, b) in enumerate(pairs, start=1)
                 if a != b]

    # list the first differences; a line that exists in only one file is None
    os.makedirs(os.path.dirname(fn_delta), exist_ok=True)
    with open(fn_delta, "w", encoding="utf-8") as f:
        f.write(f"{len(different)} differing lines, "
                f"{len(lines_should)} lines expected, {len(lines_is)} found\n")
        for i, a, b in different[:_MAX_LINES_IN_DELTA]:
            f.write(f"line {i}\n  should: {a!r}\n  is:     {b!r}\n")

    return {
        "files_different": True,
        "first_different_line": different[0][0],
        "num_different_lines": len(different),
    }


def _collect_datasets(f: h5py.File) -> dict[str, h5py.Dataset]:
    """All datasets of a file by their full path."""

    datasets = {}

    def _add(name: str, obj) -> None:
        if isinstance(obj, h5py.Dataset):
            datasets[f"/{name}"] = obj

    f.visititems(_add)
    return datasets


def _iterate_blocks(ds: h5py.Dataset):
    """Index expressions that cover the dataset in blocks of limited size."""

    if ds.ndim == 0 or ds.size <= _MAX_VALUES_PER_BLOCK:
        yield ()
        return

    values_per_row = ds.size // ds.shape[0]
    n_rows = max(1, _MAX_VALUES_PER_BLOCK // values_per_row)
    for start in range(0, ds.shape[0], n_rows):
        yield slice(start, start + n_rows)


def _compare_datasets(ds_should: h5py.Dataset, ds_is: h5py.Dataset,
                      path: str) -> dict:
    """
    Compares type, shape and every value. NaN equals NaN. For numeric data the
    largest absolute difference of the finite values is reported.
    """

    row = {
        "data_item": path,
        "data_differs": False,
        "same_row_count": ds_should.shape[:1] == ds_is.shape[:1],
        **metrics.empty_metrics(),
    }

    if ds_should.shape != ds_is.shape or ds_should.dtype != ds_is.dtype:
        row["data_differs"] = True
        return row

    is_float = np.issubdtype(ds_should.dtype, np.floating)
    is_numeric = np.issubdtype(ds_should.dtype, np.number)
    max_difference = 0.0
    for block in _iterate_blocks(ds_should):
        values_should = np.asarray(ds_should[block])
        values_is = np.asarray(ds_is[block])
        if np.array_equal(values_should, values_is, equal_nan=is_float):
            continue

        row["data_differs"] = True
        if is_numeric:
            with np.errstate(invalid="ignore"):
                delta = np.abs(
                    values_is.astype(np.float64) -
                    values_should.astype(np.float64))
            delta = delta[np.isfinite(delta)]
            if delta.size > 0:
                max_difference = max(max_difference, float(delta.max()))

    if row["data_differs"] and is_numeric:
        row["abs_max_difference"] = max_difference
    return row


def _compare_hdf5(fn_should: str, fn_is: str) -> dict:
    """Compares all datasets; one that exists in only one file differs."""

    with h5py.File(fn_should, "r") as f_should, h5py.File(fn_is, "r") as f_is:
        datasets_should = _collect_datasets(f_should)
        datasets_is = _collect_datasets(f_is)

        rows = []
        for path in sorted(datasets_should.keys() | datasets_is.keys()):
            if path in datasets_should and path in datasets_is:
                rows.append(
                    _compare_datasets(datasets_should[path],
                                      datasets_is[path], path))
            else:
                rows.append({
                    "data_item": path,
                    "data_differs": True,
                    "same_row_count": False,
                    **metrics.empty_metrics(),
                })

    return {
        "files_different": any(row["data_differs"] for row in rows),
        "hdf5_dataset_metrics": rows,
    }


def compare_results_exact(dir_should: str, dir_is: str,
                          dir_diff: str) -> dict:
    """
    Compares every file in `dir_should` with the one in `dir_is`: HDF5 files
    dataset by dataset, all others byte by byte. There is no size limit. The
    result has the same structure as that of `compare.compare_results`.
    """

    files_should = sorted(f for f in os.listdir(dir_should)
                          if os.path.isfile(os.path.join(dir_should, f)))

    res: dict[str, dict[str, Any]] = {}
    pbar = tqdm(files_should)
    for file in pbar:
        pbar.set_description(f"Comparing {file}")
        fn_should = os.path.join(dir_should, file)
        fn_is = os.path.join(dir_is, file)

        if not os.path.isfile(fn_is):
            res[file] = {"status": "missing", "files_different": True}
        elif file.endswith((".hdf5", ".h5")):
            res[file] = {
                "file_type": "hdf5",
                **_compare_hdf5(fn_should, fn_is)
            }
        else:
            res[file] = {
                "file_type":
                "text",
                **_compare_textfile(fn_should, fn_is,
                                    os.path.join(dir_diff, f"delta_{file}")),
            }

    return res
