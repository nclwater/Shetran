# Error control, long examples, balance and contaminants

Third series, after [`questions_01`](../questions_01/README.md) and [`questions_02`](../questions_02/README.md). State of the code: `dev_timestep_quality`, `69761c8`.
**Analysis and proposals only: nothing in `src/` or `examples/` was changed.**

| # | Question | Short answer |
|:--|:---------|:-------------|
| [1](01_error_control.md) | Time step by error target | **Ready.** Separate targets for channels, land and soil, one overall factor and one for each. 21 % fewer steps at the same accuracy, 39 to 44 % in the large reservoir models. Run time: −5 % on average, −30 to −35 % in the reservoir models. Needs document 10 first |
| [2](02_long_examples.md) | Long examples | Only one exists, `dano100m`. It runs unchanged in under 2 h. It is the only dry climate and the largest grid. Slow because of the surface water solver |
| [3](03_low_start.md) | Short first step instead of soft start | **Yes, with the error control:** start at `TMAX`/32. Without it, no |
| [4](04_soil_temperature.md) | Soil temperature from weather data | Yes, about 80 lines. Nitrate +1.4 % in the mean, −3.5 to +4.8 % per month |
| [5](05_water_balance.md) | Water balance at the end | Yes, with all transfers inside the model. Two corrections at the start are needed. The same for sediment and contaminants |
| [6](06_gate_step.md) | Step when a gate moves | **A quarter** of `full_travel_s`. One constant. Halves the error of the level |
| [7](07_pgo_build.md) | PGO build | **Not worth it:** 2 % with gfortran, 1 % with ifx. `ReleaseNative` with ifx crashes because of a compiler error; `-O2` corrects it, but does not make it faster than `Release` |
| [8](08_link_contaminants.md) | Contaminants do not move between links | **Confirmed, and there is a second defect behind it.** Outlet concentration 209 instead of 1.6 in `Aire…AllOptions`. 5 lines. **Urgent** |
| [9](09_bed_layers.md) | Bed layers | Not done yet. Corrections tested again, 20 lines |
| [10](10_mixed_form.md) | *(Basis for 1 and 5)* Mixed form of the soil water equation | Definition, effects, and the old form as an option (simple). Closes the balance, all real models run. Changes the results of all models and costs about 15 % run time |
| [11](11_other_defects.md) | Anything else? | NaN ends with "Normal completion"; evaporation from channels (limit: 0.1 mm of water stays) |
| [12](12_fine_sediment.md) | Fine sediment too high in models with banks | **Cause proven:** run-on infiltrates one step late. A better coupling reduces +29 % to −2 %. The low peak is only a start-up effect |

## Recommended order

| Step | Content | Results change? |
|:-----|:--------|:--|
| **0** | **Contaminants: links, bed exchange, bed layers, flow direction, check for NaN** (8, 9, 11). Own release | **Strongly, models with sediment and contaminants.** Others: contaminants slightly (1−NSE about 10⁻⁶ in `Slapton`) |
| 1 | `dano100m` and model groups (2). `ReleaseNative` for ifx with `-O2` (7) | No |
| 2 | Water balance (5), gate step (6) | Only ZQ models with moving gates |
| 3 | Mixed form with all safeguards, evaporation from channels (10, 11) | Yes, all models. Mostly below 1 %; `foston100m` −8 % discharge, `dano100m` −13 % transpiration |
| 4 | Error control with short first step (1, 3) | Yes, all models, within the error of today |
| 5 | Run-on at the banks (12), if possible together with 4 | Yes, models with banks |
| 6 | Soil temperature (4). Independent, any time | Nitrate models with weather data |

One set of new baselines after 0, and one after 3 and 4 together, if you do not need them separately.

## Decisions needed

1. **Contaminants: a release of its own, now**, with a note that older results with sediment and contaminants should not be used (8)?
2. **Mixed form: may the results of all models change** (10)? 1 and 5 depend on it.
3. **Error control: default for all models**, and `PMAX` of old files ignored (1)?
4. Factor 1: accuracy of now with fewer steps (1)?
5. Settings as an optional record `FR21a` in the frame file, or as a YAML file (1)?
6. Soil temperature: use the weather data whenever they exist, or only on request (4)?
7. Sediment and contaminants in the balance now, or later (5)?
8. Fatal error for unusable bed depths (9)?
9. Does the group `all` contain the single-issue models (2)?
10. Old soil water equation as an option for one release (10)?
11. Run-on at the banks: simple version together with the error control (12)?

Recommended: yes for 1, 2, 3, 4, 8, 10 and 11; the record for 5; whenever they exist for 6; now for 7; no for 9.

## Findings beyond the questions

* **`dano100m` creates 123 mm of water** in one year, a third of its discharge of 365 mm. Most of it goes to the plants. This is the strongest case for the mixed form so far (2).
* **ifx `ReleaseNative` crashes** in `Slapton` and `change-cm-history`, because of an error of the compiler, proven with a small test program (7).
* **The obvious correction of the channel evaporation dries out small channels** and costs 50 % more steps in `38014-100m-SurfaceErrors`. If 0.1 mm of water stays in the channel, it costs nothing and misses 0.02 mm of evaporation (11).
* **Fine sediment is up to 29 % too high** in models with banks, because run-on infiltrates one step late. Proven (12).
* **One confluence in `dano100m` often finds no solution** (warning 1028), with the error control more often than today. To be looked at before 1028 rejects a step (2).
* **The water content is 0 before the first step**, although the program calculates the right value and discards it. Effect very small, 1 to 2 lines (5).

## How it was tested

* **Prototype:** a copy of the source outside the repository, with a switch for each variant. With all switches off, it gives the output of the repository version (4 models).
* **Models:** the 12 real models, and for single questions the models named there. Error: 1−NSE of discharge against 1/8 or 1/16 of the step.
* **gfortran Release on Linux** for everything. ifx only in document 7. **Windows was not tested.**
* **Run times** come from a machine with several runs at the same time. Therefore the documents count steps.
