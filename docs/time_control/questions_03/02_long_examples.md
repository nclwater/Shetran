# Question 2: Re-activate the long examples

> *Re-activate the old "long" model examples (may need to shift files), adjust the testing scripts to include them.*

## Answer

* **There is only one: `dano100m`.** It was removed from the repository in April 2026 (commit `b06e313`) and is still named in `settings.py` and `COMPILING.md`. The last version is in commit `8b668e9`, already in the
  present structure (`model/`).
* **It runs without any change of the input**, to the end: 21719 steps, **1 h 51 min** here with other runs at the same time. "Suspected >10h" in `settings.py` is out of date.
* **It is worth having:** it has 14586 land cells, the most of all models, and runs for a full year. It also has the largest balance error relative to the discharge: **123 mm of created water**, with 365 mm of discharge.
* **The two `Cobres-ExtraOutput*` models were removed in the same commit.** They were not long, and `Aire…AllOptions` covers both outputs. Not needed.
* **The scripts need one line,** because the class `long` still exists. The model groups of [question 12 of the first series](../questions_01/12_example_groups.md) would be the better solution and are still open.

## The model

| | |
|:--|:--|
| Grid | 185 × 182 cells of 100 m; 14586 land cells |
| Period | 2013-01-01 to 2014-01-01 |
| Weather | 3 stations for rain |
| Time step (FR20) | `PMAX` 0.5 mm, `PALFA` 0.002, `TMAX` 0.5 h, soft start |
| Components | Water only |
| Size | Input 0.7 MB, output 64 MB (HDF5 57 MB). `output_should/` is not in the repository, so the limits of GitHub do not matter |

## Results with the new proposals

This model was not used to find any default, so it is an independent test. Proposal: mixed form, error control with factor 1, start at `TMAX`/32, channel evaporation, gate step.

| One year | Now | Proposal |
|:---------|---:|---:|
| Steps + repeats | 21719 + 13 | 18649 + 144 |
| CPU time | 6651 s | 4658 s ¹ |
| **Water created by the solver** | **+123 mm** | **−0.1 mm** |
| Discharge | 364.9 mm | 356.3 mm (−2.4 %) |
| Highest hourly discharge | 72.2 m³/s | 72.5 m³/s |
| **Transpiration** | **824 mm** | **715 mm (−13 %)** |
| Warning 1027, 1028 (confluences) | 1805, 281 | 3237, **2276** |

¹ The load of the machine was different, so this is only a direction.

* **The created water goes to the plants:** the ground dries from 577 to 140 mm, and the present equation supplies water that is not there. The hydrograph hardly shows it (1−NSE 1.4·10⁻³ between the two).
* **To check when the error control is implemented:** nearly all additional warnings 1028 ("bad iteration failure") come from one confluence (link 546) during the recession from day 50 to 130. The discharge does not show an effect.
  But if 1028 rejects the step, as proposed in the [first series](../questions_01/02_iteration_limits.md), this model would need many short steps.
* There is no reference with fine steps for this model (8 times the steps, so 10 hours or more).

## What does it offer that the others do not?

| | `dano100m` | Nearest other example |
|:--|:--|:--|
| **Size** | 14586 land cells, rows of up to 157 elements | `foston100m`: 2.5 times smaller, rows of 112 |
| **Long drying** | 845 of 864 mm of rain in the first 4 months, then 8 months with almost none. Soil at −100 to −165 m at the end | None. `Cobres` (Portugal) is dry too, but runs for two wet months only |
| **Channels fall dry completely** | No discharge after about 4 months | None for so long |
| **No groundwater** | 1 to 2 m of soil on tight ground | The other large models have an aquifer |
| Components, file formats | Water only, weather as CSV | **Nothing new** |

* **So it is mainly a test for the dry end:** limits of transpiration, soil tables near the wilting point, empty channels, very small flows. It has already found three things that no other example shows: the 123 mm of created
  water, transpiration of 824 instead of 715 mm, and the confluence without solution (link 546).
* **It does not cover:** sediment, contaminants, banks, snow, aquifers, several soils (it has one).

## Why is it so slow?

1. **The surface water solver takes 80 % of the time** (soil: 18 %). In `foston100m`, it is 34 %. The solver treats each row of the grid as one full block, so its cost grows with the **cube** of the row length:

   | | Longest row | Sum of cubes | Time per step |
   |:--|---:|---:|---:|
   | `dano100m` | 157 | 1.7·10⁸ | 0.3 s |
   | `foston100m` | 112 | 4.2·10⁷ | 0.11 s |
   | `dunsop` | 69 | 8.6·10⁶ | – |
   | `Slapton` | 19 | 8.8·10⁴ | – |

2. **`TMAX` is 0.5 h**, so a year needs at least 17520 steps, even when nothing happens. Only about 4200 of the 21719 steps come from rain and the soft start.
3. **For two thirds of the year it solves for water that is not there.** From May on, all land and channels are dry, but the full matrix is still set up and solved in every step.

| What would help | Expected |
|:--|:--|
| `TMAX` = 2 h with the error control | **Tested:** 6839 instead of 18793 steps, about 30 instead of 78 min (different load of the machine). Discharge +1.7 %, 1−NSE 1.5·10⁻³, transpiration 705 instead of 715 mm |
| Skip the surface water solution while there is no water, rain or exchange anywhere | Up to about 45 % of the run time here. Estimated, not tested. Little in humid models |
| A solver that uses the many zeros in the blocks | The largest gain for all large models, but a task of its own |

## Plan

| Step | Content |
|:-----|:--------|
| 1 | `git checkout 8b668e9 -- examples/dano100m`. `input_Dano100_log.txt` is the log of the set-up tool with local paths; SHETRAN does not read it. Keep or delete |
| 2 | `Readme.md` in the form of the other examples. Origin of the data: not recorded, please add |
| 3 | `settings.py`: `"dano100m"` in `list_long_running`, without the comment |
| 4 | `cleanup.py`: `-l long` and `-l medium` clean only their own list, all other scripts use them cumulatively. Make it the same |
| 5 | `COMPILING.md:586`: the default is `short`, so `foston100m` and others are skipped too, and no script has to be changed for `-l long` |
| 6 | `setup_results_check.py -m dano100m` once, with the code before the next change of results |

Steps 3 to 5 disappear if the model groups are done first. Then `dano100m` is one line with the class `long`.

**When to run it:** before a merge request and after changes of the solvers, not in every test.

## To decide

1. Model groups (`complete`, `all`, `checks`, `snow`) together with this? Recommended: **yes**, no influence on results. The open question is still: does `all` contain the checks? Recommended: no.
2. Shorten the model to one or two months as well, for the class `short`? Recommended: **no**, `foston100m` does this already.

## How it was tested

Run from a copy of commit `8b668e9` with the unmodified code (`69761c8`) and with the prototype, gfortran Release. Not tested: ifx, and the changes of the scripts, because nothing in `examples/` was touched.
