# Question 12: Groups of the example models (`-l`)

> *"Reorder the -l option in the example run controls: shift the ZQ example to only run for the new "complete" option, leaving "all" as all the "real"
> models sans it. Additionally there should be groups like "snow" which contain all the models where snow is active and "checks" for all single-issue
> runs."*

## Answer

* **Yes, small and without risk for the results.** Only Python and documentation are affected: one table in `_methods/settings.py`, one shared
  function, four scripts, the README.
* **Replace the three lists by one table** with one line per model. Now every model stands in three lists and is commented out in two of them: 64
  models in about 210 lines.
* **`-l` can be given several times**, and the groups are added up: `-l all -l checks`.
* **One decision:** with your wording, `all` contains 14 models, without the 49 single-issue models. The default `short` does contain them. So `all`
  is not a superset of `short` any more, see "To decide".

## Now

| Script | `-l` | Default |
|:-------|:-----|:--------|
| `setup_results_check.py`, `check_results_consistency.py`, `update_should_results.py` | Cumulative: `medium` contains `short`, `long` contains both | `short` |
| `cleanup.py` | **Not** cumulative: `medium` is only the three medium models | `all` |

The selection is written out four times. `long` is empty, so `long` and `all` are the same.

## Proposed groups

| Group | Contents | Models |
|:------|:---------|---:|
| `complete` | Everything | 64 |
| `all` | All real models without `reservoir-ZQmodule-example` | 14 |
| `checks` | Single-issue models: `change-*` and `timestep-*` | 49 |
| `snow` | Snow switched on in the frame file (first switch of FR25) | 28 |
| `short` | Models below 10 minutes, real and checks, as now | 61 |
| `medium` | `short` + `38014-100m-SurfaceErrors`, `foston100m` | 63 |
| `long` | `medium` + long models without the ZQ example. Empty now, so the same as `medium` | 63 |

* **The ZQ example gets the class `complete`** instead of a runtime. It then runs only with `-l complete` or `-m reservoir-ZQmodule-example`.
* **What is lost without it:** the original (ZQ) tables with 1 mm between the rows, and the abstraction. The lookup itself is still tested by
  `change-zq-derivative`, `change-zq-interpolation`, `change-zq-above-table` and `timestep-hotstart-sluice`, which are short versions of it. So use
  `complete` before a merge and after changes in `ZQmod.f90` or `OCmod*.f90`.

**Snow.** From the frame files, not from the names:

| Models | Number |
|:-------|---:|
| `timestep-snow-*` | 18 |
| `timestep-hotstart-initial-*` | 3 |
| `change-boundary-early-record`, `change-cm-freundlich`, `change-cm-freundlich-nan`, `change-cm-history`, `change-sy-boundary`, `change-sy-boundary-zero` | 6 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` (the only real model with snow) | 1 |

The switch says that the snow module runs, not that snow falls. Whether a pack forms in all 28 models was not checked.

**More groups of the same kind** cost one word per model: `sediment` (8 models), `contaminants` (33, including nitrate), `hotstart`. Recommended only
when somebody needs them.

## Implementation

```python
# _methods/settings.py: one line per model
#   runtime: short (< 10 min), medium (10 min to 1 h), long (> 1 h), complete (only with `-l complete`)
models = {
    "Cobres":                       Model("short"),
    "foston100m":                   Model("medium"),
    "reservoir-ZQmodule-example":   Model("complete"),
    "change-cm-history":            Model("short", {"checks", "snow"}),
    "timestep-snow-ta-cold":        Model("short", {"checks", "snow"}),
    ...
}
```

| Step | Content |
|:-----|:--------|
| 1 | Table in `settings.py`. Reasons for expected exit codes stay in `expected_exit_codes` |
| 2 | `util.select_models(groups, names, skip)`: the only place with the rules. `util.add_model_arguments(parser, default)`: `-m`, `-s` and `-l` for all four scripts. `cleanup.py` gets the same meaning of `-l` as the others |
| 3 | Check at the start, as an extension of `check_model_names_vs_directory`: every directory is in the table; `checks` fits the name; `snow` fits the switch in the frame file. Wrong entries are reported as an error, not only as a warning |
| 4 | README (`-l` in four places, "Model Selection Lists", "are in the `short` list"), `COMPILING.md:586` (mentions `dano100m`, which does not exist here), help texts |

**Checks:** `short` selects the same 61 models as before. `complete` is the same as `all` before. The union of `all`, `checks` and the ZQ example is
`complete`. No model is started for this.

`check_hotstart.py`, `check_changes_findings.py` and `check_timestep_findings.py` have their own lists and are not affected.

`cleanup.py` has the default `all`. It must become `complete`, otherwise the results of the checks stay behind without a message.

## To decide

1. **Does `all` contain the checks?**
   * **A (your wording, recommended):** no, only the 14 real models. Clear names, but the default `short` tests more models than `all`. For a full
     test: `-l complete`, or `-l all -l checks` without the ZQ example.
   * **B:** yes, `all` is `complete` without the ZQ example (63 models), and a new group `real` has the 14 models.
2. **Are `dunsop-hot1`, `dunsop-hot2`, `Cobres1D` and `38014-100m-SurfaceErrors` real models?** Proposed: yes. The first two test the hotstart only,
   but have no `timestep-` name and are the size of a real model.
3. Runtime classes: `foston100m` and `38014-100m-SurfaceErrors` took about 7 to 8 minutes here with many runs in parallel, so they are close to
   the limit of `short`. Leave them in `medium`?
