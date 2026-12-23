#
# Checks the output files for consistency between different runs.
#
# (C) 2026, Sven Berendsen
#
# TODO Read file-type & name from the config file instead of hardcoding it here.
# TODO Write bespoke comparison functions for the non-standard text files.
# TODO Check up to which file sizes a content comparison is feasible, and implement a more efficient comparison for larger files (e.g. using hashing or chunked reading).
#

# General Imports
import argparse
import os
import re

# Package Imports
import pandas as pd

# Local Imports
from _methods import compare as compare
from _methods import compare_exact as compare_exact
from _methods import compute as compute
from _methods import metrics as metrics
from _methods import settings as settings
from _methods import util as util


_USE_DEFAULT_OVERVIEW_WITH_COMPILER = "__use_default_overview_with_compiler__"


def _normalise_compiler_name(compiler: str) -> str:

    compiler_name = os.path.basename(compiler.strip()).lower()
    compiler_name = os.path.splitext(compiler_name)[0]

    if compiler_name.startswith("gfortran"):
        compiler_name = "gfortran"

    compiler_name = re.sub(r"[^A-Za-z0-9_-]+", "_", compiler_name)
    return compiler_name or "unknown_compiler"


def _get_compiler_from_cmake_cache(fn_shetran: str) -> str:

    fn_shetran_abs = os.path.abspath(os.path.expanduser(fn_shetran))
    search_dir = os.path.dirname(fn_shetran_abs)

    while True:
        fn_cmake_cache = os.path.join(search_dir, "CMakeCache.txt")
        if os.path.isfile(fn_cmake_cache):
            with open(fn_cmake_cache, encoding="utf-8") as f:
                for line in f:
                    if line.startswith("CMAKE_Fortran_COMPILER:"):
                        compiler = line.partition("=")[2].strip()
                        return _normalise_compiler_name(compiler)
            break

        next_search_dir = os.path.dirname(search_dir)
        if next_search_dir == search_dir:
            break
        search_dir = next_search_dir

    return "unknown_compiler"


def _with_csv_extension(filename: str) -> str:

    if os.path.splitext(filename)[1]:
        return filename
    return f"{filename}.csv"


def _with_filename_suffix(filename: str, suffix: str) -> str:

    stem, ext = os.path.splitext(filename)
    return f"{stem}_{suffix}{ext}"


def _get_overview_filename(overview_filename: str | None,
                           fn_shetran: str) -> str:

    if overview_filename is None:
        return settings.fn_overall_analysis

    if overview_filename == _USE_DEFAULT_OVERVIEW_WITH_COMPILER:
        compiler = _get_compiler_from_cmake_cache(fn_shetran)
        return _with_filename_suffix(settings.fn_overall_analysis, compiler)

    return _with_csv_extension(overview_filename)


def _get_all_models() -> list[str]:

    # Keep order stable while deduplicating list entries.
    return list(
        dict.fromkeys(settings.list_short_runtime +
                      settings.list_medium_runtime +
                      settings.list_long_running))


def _build_comparison_results_rows(res_files: dict) -> list[dict]:
    rows = []
    for filename, file_res in res_files.items():
        file_type = file_res.get("file_type")
        status = file_res.get("status")
        files_different = file_res.get("files_different")
        if status == "missing":
            files_different = True
        same_row_count = file_res.get("same_row_count")

        if file_type == "table":
            item_metrics = [{
                "data_item": col_res.get("col_name"),
                "same_row_count": same_row_count,
                **col_res,
            } for col_res in file_res.get("table_column_metrics", [])]
        elif file_type == "hdf5":
            item_metrics = file_res.get("hdf5_dataset_metrics", [])
        else:
            item_metrics = []

        if not item_metrics:
            item_metrics = [{"data_item": "", "same_row_count": same_row_count}]

        for item_res in item_metrics:
            rows.append({
                "file": filename,
                "data_item": item_res.get("data_item", ""),
                "file_type": file_type,
                "data_differs": item_res.get("data_differs", files_different),
                "same_row_count": item_res.get("same_row_count"),
                **{key: item_res.get(key, pd.NA) for key in metrics.METRIC_KEYS},
            })

    return rows


def do_comparison(
    dir_main: str,
    fn_shetran: str,
    run_simulation: bool = True,
    run_comparison: bool = True,
    exact: bool = False,
) -> dict:

    print(f"\nRunning comparison with main directory: {dir_main}")

    # set directory names
    dir_model = os.path.join(dir_main, settings.dir_inputs)
    dir_sim = os.path.join(dir_main, settings.dir_compute)
    dir_should = os.path.join(dir_main, settings.dir_results_should)
    dir_diff = os.path.join(dir_main, settings.dir_delta)

    # prep
    expected_exit_code = settings.get_expected_exit_code(
        os.path.basename(os.path.normpath(dir_main)))
    res_model = {"expected_exit_code": expected_exit_code}

    # run the model
    if run_simulation:
        # check that the model files are present in the inputs directory

        # run the model
        try:
            res_model.update(
                compute.run_model(fn_shetran,
                                  dir_model,
                                  dir_sim,
                                  dir_diff,
                                  expected_exit_code=expected_exit_code))
        except compute.UnexpectedExitCodeError as e:
            print(f"  SHETRAN failed with exit code {e.returncode} "
                  f"(expected {expected_exit_code}).")
            res_model["sim_duration"] = e.sim_duration
            res_model["exit_code"] = e.returncode

            # the outputs of a failed run aren't worth comparing
            if run_comparison:
                print("  Skipping comparison as the simulation failed.")
            return res_model

    if run_comparison:
        # compare the results with the known good ones
        if exact:
            util.remove_non_empty_dir(dir_diff)
            res_files = compare_exact.compare_results_exact(
                dir_should, dir_sim, dir_diff)
        else:
            res_files = compare.compare_results(dir_should, dir_sim, dir_diff)

        differing_files = sorted([
            filename for filename, file_res in res_files.items()
            if file_res.get("files_different", False)
            and file_res.get("status") != "too large"
        ])
        too_large_files = sorted([
            filename for filename, file_res in res_files.items()
            if file_res.get("status") == "too large"
        ])
        missing_files = sorted([
            filename for filename, file_res in res_files.items()
            if file_res.get("status") == "missing"
        ])
        new_files = sorted([
            f for f in os.listdir(dir_sim)
            if f.startswith("output_") and f not in res_files
        ])

        if differing_files:
            print(f"  Files with differences: {differing_files}")
        if missing_files:
            print(f"  Expected files not produced: {missing_files}")
        if new_files:
            print(f"  Output files not in expected results: {new_files}")
        if too_large_files:
            print(f"  Files too large to compare: {too_large_files}")

        differing_files_str = ";".join(differing_files)
        too_large_files_str = ";".join(too_large_files)

        # aggregate the results in a row-based format for easier filtering and
        # post-processing (one row per file/column for table files).
        comparison_rows = _build_comparison_results_rows(res_files)
        df = pd.DataFrame(comparison_rows)
        df.to_csv(os.path.join(dir_main, "comparison_results.csv"),
                  index=False)

        # extract whether there were differences in any of the files
        res_model["any_differences"] = (bool(df["data_differs"].any())
                                        or bool(new_files))

        # get maximum percentage metrics from table columns that actually differ
        table_rows = df[(df["file_type"] == "table")
                        & (df["data_item"] != "")
                        & (df["data_differs"] == True)]

        if not table_rows.empty and table_rows["perc_max_difference"].notna(
        ).any():
            idx_max = table_rows["perc_max_difference"].idxmax()
            res_model["max_perc_diff_any"] = table_rows.loc[
                idx_max, "perc_max_difference"]
            res_model["max_perc_diff_col"] = table_rows.loc[idx_max,
                                                            "data_item"]
        else:
            res_model["max_perc_diff_any"] = None
            res_model["max_perc_diff_col"] = None

        if not table_rows.empty and table_rows["perc_mean_difference"].notna(
        ).any():
            idx_mean_max = table_rows["perc_mean_difference"].idxmax()
            res_model["max_perc_diff_mean_any"] = table_rows.loc[
                idx_mean_max, "perc_mean_difference"]
            res_model["max_perc_diff_mean_col"] = table_rows.loc[idx_mean_max,
                                                                 "data_item"]
        else:
            res_model["max_perc_diff_mean_any"] = None
            res_model["max_perc_diff_mean_col"] = None

        # No sum-abs percentage metric is exported anymore in the per-column output.
        res_model["max_perc_diff_sum_abs_any"] = None
        res_model["max_perc_diff_sum_abs_col"] = None

        # add the file-information columns to the overview metrics
        res_model["num_files_with_different_contents"] = len(differing_files)
        res_model["num_files_too_large_to_compare"] = len(too_large_files)
        res_model["files_with_different_contents"] = differing_files_str
        res_model["files_too_large_to_compare"] = too_large_files_str
        res_model["files_not_in_expected"] = ";".join(new_files)

    return res_model


def main() -> None:

    parser = argparse.ArgumentParser(description=(
        "Run SHETRAN examples and/or compare their outputs against expected results."
    ))
    parser.add_argument(
        "--skip-simulation",
        dest="run_simulation",
        action="store_false",
        default=True,
        help="Do not run SHETRAN before comparing files.",
    )
    parser.add_argument(
        "--skip-comparison",
        dest="run_comparison",
        action="store_false",
        default=True,
        help="Do not compare outputs; only run SHETRAN.",
    )
    parser.add_argument(
        "--exact",
        action="store_true",
        help=("Compare text files byte by byte and HDF5 datasets value by "
              "value, without tolerances and size limits. Only the run "
              "directory in the PRI file is ignored."),
    )
    parser.add_argument(
        "--shetran-exe",
        dest="fn_shetran",
        default=settings.default_shetran_exe,
        help=("Path to the SHETRAN executable. "
              "If omitted, uses the value from fn_shetran in this script."),
    )
    parser.add_argument(
        "-o",
        "--overview-file",
        "--comparison-overview-file",
        dest="overview_filename",
        nargs="?",
        const=_USE_DEFAULT_OVERVIEW_WITH_COMPILER,
        default=None,
        help=(
            "Filename for the overall comparison CSV. If given without a "
            "filename, appends the detected compiler name to the default "
            "filename. If the filename has no extension, .csv is appended."),
    )
    parser.add_argument(
        "-m",
        "--model",
        action="append",
        default=[],
        help=(
            "Model name to run and compare. Can be repeated; overrides --list "
            "when used."),
    )
    parser.add_argument(
        "-s",
        "--skip-model",
        action="append",
        default=[],
        help=(
            "Model name to remove from the selected run. Can be repeated."),
    )
    parser.add_argument(
        "-l",
        "--list",
        default="short",
        choices=["all", "long", "medium", "short"],
        help="Predefined model list to run and compare (default: short).",
    )
    args = parser.parse_args()

    if args.model:
        subdirs = args.model
    elif args.list == "all":
        subdirs = _get_all_models()
    elif args.list == "long":
        subdirs = (settings.list_long_running + settings.list_medium_runtime +
                   settings.list_short_runtime)
    elif args.list == "medium":
        subdirs = settings.list_medium_runtime + settings.list_short_runtime
    else:
        subdirs = settings.list_short_runtime

    # remove skipped models, then deduplicate and sort model names
    subdirs = sorted(set(subdirs) - set(args.skip_model))

    # overall check
    util.check_model_names_vs_directory()

    # check the directory contents as necessary
    if args.run_simulation:
        util.check_model_files(subdirs)

    if args.run_comparison:
        util.check_comparison_files(subdirs)

    # loop through the subdirectories and run the comparison for each
    overview = {}
    for dir_main in subdirs:
        overview[dir_main] = do_comparison(
            dir_main,
            args.fn_shetran,
            run_simulation=args.run_simulation,
            run_comparison=args.run_comparison,
            exact=args.exact,
        )

    if overview:
        df_overview = pd.DataFrame.from_dict(overview, orient="index")
        fn_overview = _get_overview_filename(args.overview_filename,
                                             args.fn_shetran)
        df_overview.to_csv(fn_overview)

    # summary
    n_models = len(subdirs)
    print("\nSummary:")
    if args.run_simulation:
        n_success = sum(
            res.get("exit_code") == res.get("expected_exit_code")
            for res in overview.values())
        print(f"  Finished as expected (exit code matches): "
              f"{n_success} of {n_models}")
        unexpected = sorted(
            name for name, res in overview.items()
            if res.get("exit_code") != res.get("expected_exit_code"))
        if unexpected:
            print(f"  Unexpected exit code: {unexpected}")
    if args.run_comparison:
        res_comparison = [
            res["any_differences"] for res in overview.values()
            if "any_differences" in res
        ]
        n_compared = len(res_comparison)
        n_same = sum(not res for res in res_comparison)
        print(f"  No differences to expected results:  "
              f"{n_same} of {n_compared} compared")
        if n_compared < n_models:
            print(f"  Not compared (failed run): {n_models - n_compared}")
        if args.exact and n_same < n_compared:
            different = [
                name for name, res in overview.items()
                if res.get("any_differences")
            ]
            print(f"  Not identical: {different}")


if __name__ == "__main__":
    main()
