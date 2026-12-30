# Question 19: Small level differences in lakes

> *Why does `OCFIX` lower the outlet link of a lake, and how can this be corrected completely?*

Found while checking the plan for the [ZQ tables](../work_plan02_zq/README.md). **Decided: the full correction, for all models**, as [step 0.4](../work_plan02_zq/0.04_lake_levels.md) of this plan. Not implemented yet. State of the code: `6b2de3a`.

## Answer

* Where water is deep and the levels are almost equal, the solver **overshoots in every step** and lifts the lower element above the higher one. `OCFIX` corrects this afterwards and leaves the two exactly `DZMIN` = 1 mm apart.
* Without a table, this hardly matters: the change of the discharge is not larger than the normal error of the step.
* With a table, it does: the outflow is computed for the level *before* the correction. In `reservoir-ZQmodule-example`, 5, **39** and 3 % more flows out than the table gives for the final level.
* **Correction:** use the secant instead of the tangent for small differences, in two routines. About 30 lines.

## Cause

The flow between two elements is Q = C·√Δz. C is very large in a lake, so the exact Δz is only about 10⁻⁶ m.

1. The solver replaces the root by its tangent at the start of the step. From Δz = 1 mm, one step ends at

   > Δz<sub>end</sub> = 1 mm · (2·Q/Q<sub>1mm</sub> − 1), with Q<sub>1mm</sub> = C·√(1 mm)

2. This is negative as soon as Q is below half of Q<sub>1mm</sub>, i.e. for every exact Δz below 0.25 mm. The water would then flow uphill.
3. `OCFIX` takes this flow back and sets the two levels `DZMIN` apart. So the next step starts at 1 mm again, and the same happens in **every** step.
4. Several cells in series add up, to 2 to 6 mm in the example.

`OCFIX` is not wrong. It repairs a solution that the linearisation has spoiled.

[`lake_and_link.py`](../questions_zq/scripts/lake_and_link.py) shows it with one lake cell, one link and one table: uphill flow in 400 of 400 steps with the tangent, in none with the secant.

## Correction

If Δz < 4·`DZMIN`, with Δz as the formula of the routine uses it:

> S = C / √max(Δz, 10⁻⁶ m), Q = S·Δz, ∂Q/∂z<sub>high</sub> = S, ∂Q/∂z<sub>low</sub> = −S

* **Q is unchanged** for Δz ≥ 10⁻⁶ m, only the slopes change. The flow at the end of the step is S·Δz<sub>end</sub>, so it always has the direction of its levels.
* The derivative of C is left out on purpose. With it, this property is lost.
* At 4·`DZMIN`, Q is continuous, and the slope jumps by a factor of 2. No effect of this jump was found.

| Routine | Formula | Change |
|:--|:--|:--|
| `OCQGRD` | Resistance between two cells | **Yes** |
| `OCQBNK` | Drowned weir over the bank | **Yes** |
| `OCQBNK` | Resistance, bank lower than the ground | No: no effect in the ZQ example |
| `OCQLNK` | Channel between two links | No: no gain, see below |
| `OCQMLN` | Junctions | No: not examined, has its own iteration |
| `OCFIX` | | No |

One private function in `OCmod2` for both places.

## Is it sufficient at the links with tables?

No. Sample of the ZQ tables, without the first two years, applied discharge above that of the table at the final level:

| Secant at | Crummock | Loweswater | Buttermere |
|:--|--:|--:|--:|
| Nowhere | 5.1 % | 39.4 % | 2.8 % |
| **Only at the links with tables** | 4.3 % | 23.4 % | 2.5 % |
| … and 1, 2, 3 rings of cells around them | 3.6, 2.9, 2.0 % | | |
| All banks | 4.3 % | 23.4 % | 2.5 % |
| All faces between cells | 2.65 % | 0.43 % | 1.5 % |
| **Both, everywhere** | **0.02 %** | **0.31 %** | **0.03 %** |

The difference builds up over **all** cells of the lake, so the lake needs the correction, not only its outlet. A lake is not marked as such in the input, so "everywhere" is the simplest rule. It is also right in other places: the defect has nothing to do with the tables.

## Effect on the other models

62 models without tables, gfortran: **42 identical, 20 change**.

| Model | Largest change of the discharge at the outlet [m³/s] | 1−NSE against 1/8 of the step, now → corrected |
|:--|--:|:--|
| `reservoir-step1-standard` | 1.4 | 2.31 → **2.19**·10⁻⁴ |
| `reservoir-step2-lakes` | 3.8 | 3.02 → **2.87**·10⁻⁴ |
| `foston100m` | 0.003 (0.07 in one step) | – |
| `timestep-hotstart-ocflag-continuous`, `…-restart` | 0.003 (0.07 in one step) | 2.25 → 2.27·10⁻⁵ |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 0.003 | Same |
| `Cobres`, `change-vs-spring-…` | 0.001 | Same |
| `dunsop`, `dunsop-hot1`, `dunsop-hot2` | 0.001 | Same |
| `38014-100m-SurfaceErrors` | 0.002 | – |
| `Slapton`, `Slapton-3D-1year-nitrate`, 5 × `change-…` | 0.00001 | Same |

* **Sediment and contaminants** change by at most 0.007 and 0.06 in the units of their files (`…-AllOptions-withdates`), and by less in `Cobres` and `Slapton`.
* The number of steps changes by less than 0.2 %.
* **With short steps, old and corrected code agree:** 1−NSE 4·10⁻⁷ and 4·10⁻⁶ in the two reservoir models. So both converge to the same solution, and the differences above are errors of the step.
* The two reservoir models have many cells with deep water, so single hours differ by up to 1.4 and 3.8 m³/s. The error of the step has
  the same size or is larger there: up to 1.3 and 6.4 m³/s against 1/8 of the step.
* **The secant for the channels too** (`OCQLNK` and the second formula of `OCQBNK`) makes the lakes slightly worse (3.09 instead of 2.87·10⁻⁴) and nothing better. So it is left out.

## Alternatives

| | Why not |
|:--|:--|
| Shorter steps | With `TMAX`/8 still 4.9, 38 and 2.7 % |
| Smaller `DZMIN` | It is the threshold of `OCFIX` and of the smoothing of the slope at the same time. Not tested |
| Read the table again after `OCFIX` | Moves the level of the small link by some centimetres (estimate) |
| Iterate the step (Newton) | The tangent of the root is the problem in every iteration, too (not tested). See also [question 8](../questions_01/08_overland_channel_solution.md) of the first series |

## For the implementation

* New `output_should/` for the 20 models, each after a check of the behaviour.
* Restarts: no new state, so nothing to do for the hotstart file.
* The switch in the prototype: `SECANT=5` (`~/.cache/shetran_questions_zq/proto6`, patch for `OCmod2.f90`).
* Not tested: ifx for the models without tables, Windows.
