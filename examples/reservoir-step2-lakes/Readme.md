# Reservoir example, step 2: lakes

The model of `reservoir-step1-standard` with lakes. Compared with step 1:

- The ground elevations of the lake squares are those of the lake beds (`FR37` in the frame file).
- River links within the lakes are removed, and the bed elevations of the remaining ones changed
  (`FR35a` and `FR35c` in the frame file, `OC35` in the overland/channel file).

There are no control structures and no abstractions; these follow in `reservoir-ZQmodule-example`.

- `model/`: the input files. `_hollow` in a name means with lake beds.
- `prepare_files/`: the two `_changes` files show the edits to the files of step 1: `x` marks links to be removed, `y` links to be
  added. They only document the change and cannot be run.
  `sh500_lake_forSHE-Res-Prepare.txt` is a lake map for a planned preparation program.
  All other maps are the same as in step 1.

Source: `SHETRAN-Res-documentationV1.zip` (30 June 2020) from the
[SHETRAN website](https://research.ncl.ac.uk/shetran/Documentation.htm), directory `Step2 Lakes`.
Line endings were changed, and the output files of the zip left out.

**Changed from the original:** the rundata file named a ZQ table file in unit 51
(`input_cockeratscalehill-500m_customZQs.txt`) that is not in the directory, so the run stopped with an error.
This entry was removed, as the guide says that this step has no reservoir structures.
