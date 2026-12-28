# Reservoir example, step 1: standard model

Upper Cocker catchment (500 m grid) with the lakes filled up to their water level.
This is an ordinary SHETRAN model without lakes, reservoirs, control structures or abstractions.
It is the starting point for the two models that follow:

| Step | Directory | Contents |
|:--|:--|:--|
| 1 Standard | `reservoir-step1-standard` | this model |
| 2 Lakes | `reservoir-step2-lakes` | lake beds and changed river network |
| 3 Reservoirs | `reservoir-ZQmodule-example` | outflow by elevation-discharge (ZQ) tables, and an abstraction |

- `model/`: the input files.
- `prepare_files/`: the library file `cockeratscalehill-500m.xml` and the maps from which SHETRAN-Prepare made them.
  `sh500_demmenf_tidy.txt` and `sh500_demminf_tidy.txt` are the filled mean and minimum elevations,
  `sh500_demmen_tidy.txt` and `sh500_demmin_tidy.txt` those with the lake beds.

Source: `SHETRAN-Res-documentationV1.zip` (30 June 2020) from the
[SHETRAN website](https://research.ncl.ac.uk/shetran/Documentation.htm), directory `Step1 Standard`.
Only line endings were changed. The output files of the zip were left out.
