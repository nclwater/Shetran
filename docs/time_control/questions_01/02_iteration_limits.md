# Question 2: Iteration limit of the soil column

> *Soil column iteration limit: why and how can it happen? Lower time step for that as well. Any other instances?*

> **Corrected by [question 11](11_column_flip_flop.md).** The analysis of the cycles below is right, but **the recommendation to interpolate η is
> withdrawn**: it removes the cycles, but the water balance gets worse in most models, and with fine steps the results converge to a slightly wrong
> solution. The mixed form (item 2 of the recommendation) is the solution, together with safeguards of the iteration. Column failures are also accepted
> more often than stated here: because the limit of 100 is even, a cycle looks like convergence.

## Answer

* **Why:** in the examples, the iteration almost always jumps for ever between two neighbouring rows of the soil table. The storage coefficient is
  read from the table **as a step function**, while water content and conductivity are interpolated. No number of iterations can solve this.
* **How often:** much more often than the log shows. In `foston100m`, 92 % of all computed steps have at least one column that uses all 100
  iterations. The message 1036 only appears if this happens in the last global iteration.
* **Shorter step:** simple to add, but it treats the symptom. It adds 11 repeats to the 1463 of `reservoir-ZQmodule-example` and changes nothing in
  the other models tested. It must not apply to every column failure, because then the run stops.
* ~~**Better:**~~ *(withdrawn, see above)* interpolate the storage coefficient like the other values. In a test (one line), the column failures
  disappear in six of nine models and fall by 91 % or more in the others.
* **Other instances:** seven more iterations have a limit. None of them repeats the step, and two do not even reach a log file. See the end of this
  document.

## How the iteration works

`VSSIM` solves all columns one after the other (global iteration, 2 to 10 times, tolerance 10⁻⁴ m). In each, `VSCOLM` solves one column with up to 100
iterations to the same tolerance.

| Event | Now |
|:------|:----|
| Column reaches 100 iterations, global iteration 1 to 9 | **Nothing is reported.** The last value is used, and the next global iteration tries again |
| Column reaches 100 iterations, global iteration 10 | Message 1036. The step is accepted if the change between the global iterations is within the tolerance |
| Global iteration does not converge | 1039, the step is repeated with half the length |

So 1036 alone means: this column still jumps, but by less than the tolerance between two global iterations. That is why the step is accepted, see
[record 5.6](../implementation_record/5.06_vss_trigger.md).

## Why it does not converge

`VSFUNC` (`VSmod.f90:2340–2356`) reads the soil table (100 or 500 rows) at the pressure head ψ:

| Value | How |
|:------|:----|
| Water content θ, conductivity K and the derivatives | Interpolated between the rows |
| **Storage coefficient η = dθ/dψ + storage** | `CETA = VSPETA(JHI)`: value of the drier row, **no interpolation** |

If the solution lies at the border of two rows, the iteration has no fixed point: with the η of the one row the solution is in the other row, and back
again. This is visible in the log of all columns at the limit (last four iterations):

```text
reservoir-ZQmodule-example, 49 h, element 226, cell 11
psi  -0.416699  -0.416905  -0.416699  -0.416905     row  58  59  58  59
```

| Model | Columns at the limit | Two alternating values | of these with a change of the row | Median of the jump [m] |
|:------|---:|---:|---:|---:|
| `reservoir-ZQmodule-example` | 295734 | 93 % | 90 % | 0.0022 |
| `38014-100m-SurfaceErrors` | 56874 | 100 % | 100 % | 0.0003 |
| `foston100m` | 51723 | 100 % | 100 % | 0.0006 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 13750 | 99 % | 98 % | 0.0004 |
| `dunsop` | 12936 | 100 % | 100 % | 0.0008 |
| `Cobres` | 3364 | 100 % | 100 % | 0.0005 |
| `Slapton` | 3100 | 100 % | 98 % | 0.0006 |

It happens in dry soil and **also below the water table**: at ψ = 0.25 and 0.5 m, η of the table jumps from the value near saturation to the storage
of saturated soil. The top boundary (rain limited or soil limited) changed in none of these cases.

**Two related points in the same code** make convergence slower. They are not the cause of the cycles:

* `VSPDKR` (dK/dψ) and `VSPDET` (dη/dψ) are 0 for van Genuchten soils (`VSmod.f90:4872`, `:4880`; the formulas are commented out), and K is later
  replaced by another curve (loop `DSATG`) without a new derivative. The iteration is therefore not a true Newton iteration.
* The storage term uses η·Δψ and not the change of θ. Its error depends on the step, and it is part of the residual of the water balance. The usual
  remedy is the mixed form (Celia et al. 1990, cited from memory).

## Test 1: repeat the step

| Variant | `reservoir-ZQmodule-example` | `Cobres`, `Slapton`, `dunsop`, `Aire…simple`, `Aire…AllOptions` |
|:--------|:-----|:-----|
| As now | 172099 steps + 1463 repeats, 8 × 1036, 1−NSE 0.0027 | – |
| Repeat if 1036 occurs (last global iteration) | 172149 + 1474, 0 × 1036, 1−NSE 0.0026 | Results as now |
| Repeat at any column failure | – | `Cobres`, `Slapton`, `Aire…simple` and `change-cm-history` **stop** with 1073: the cycle also exists with the shortest step. `dunsop` ends, but takes about 20 times as long |

A shorter step does not remove a cycle between two rows. It only makes the jump smaller, because the storage term becomes dominant.

## Test 2: interpolate η

`CETA = (VSPETA(JHI) − VSPETA(JLO))·p + VSPETA(JLO)`, all else unchanged:

| Model | Columns at the limit | Steps + repeats | Repeats because of 1039 |
|:------|:--|:--|:--|
| `Cobres` | 3364 → 0 | 2152 + 0 → same | – |
| `Slapton` | 3100 → 0 | 807 + 1 → 805 + 0 | 1 → 0 |
| `Aire_at_Kildwick_Bridge-simple` | 2391 → 0 | 9370 + 0 → same | – |
| `dunsop` | 12936 → 0 | 1702 + 0 → same | – |
| `change-cm-history` | 1947 → 1 | 537 + 2 → 537 + 0 | 2 → 0 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 13750 → 4 | 19304 + 8 → 19282 + 0 | 8 → 0 |
| `reservoir-ZQmodule-example` | 294243 → 27050 | 172099 + 1463 → 161696 + 242 | 1463 → 242 |
| `foston100m` | 51723 → 0 | 1962 + 40 → 1884 + 29 | 10 → 0 |
| `38014-100m-SurfaceErrors` | 56874 → 0 | 10368 + 97 → 10337 + 92 | – |

**The results become independent of the tolerance and converge with the step.** This is the more important effect. `Aire_at_Kildwick_Bridge-simple`,
1−NSE between two runs:

| Comparison | η as now | η interpolated |
|:-----------|---:|---:|
| Tolerance 10⁻⁴ m against 10⁻⁶ m, step 1/8 | 4·10⁻⁵ | 8·10⁻¹⁰ |
| Step 1/4 against 1/8 | 4·10⁻⁵ | 2·10⁻⁶ |
| **Step 1/8 against 1/16** | **8·10⁻⁴** | **1·10⁻⁶** |

With η as now, the solution for this model gets *worse* below a certain step. The runs with fine steps are therefore no safe reference. This affects a
statement in the [merge request](../proposed_MR_fac2.md): the NSE of 0.99931 for this model against 1/10 of the step is mostly an error of the
*reference*. Against a sound reference it is 0.99991.

**The results change.** The two versions of η describe a slightly different soil, also with very fine steps. The largest difference of the finely
resolved runs is in `dunsop`: 1.0 % of the discharge volume, 1−NSE 0.0013. In `Cobres`, `Slapton` and `Aire_at_Kildwick_Bridge-simple`, 1−NSE is at
most 0.0003.

## Other instances

| Where | Limit | If it is reached | Before the step is accepted? |
|:------|:------|:-----------------|:--|
| `OCFIX`, overland and channel correction | 100 passes | 1060, step is repeated | Yes, solved |
| **`OCNODE`, water level at a confluence** | 200 | Warnings 1027 and 1028, **step is accepted** | Yes |
| **`SNL3`, contaminants in links** | 100 | Text "FATAL CONVERGENCE ERROR" **on the screen only**, run continues | No |
| **`SLVCLM`, contaminants in columns** | Always 10 with non-linear sorption | **No check of the convergence at all** | No |
| MN: ammonium, humus, nitrogen pools, uptake | 20 | Warnings 3015 to 3018 | No |

None of the last four was reached in the 15 examples checked, as far as it is reported (`SLVCLM` reports nothing).

"No" in the last column: sediment, contaminants and nitrate are calculated after the step is accepted (`run_sim.f90`). A failure there cannot repeat
the step without a change of the order, and their state would have to be saved and restored as well.

## Recommendation

1. *(Withdrawn, see question 11: use the mixed form.)* **Interpolate η.** One line, removes the cause. Results change slightly in all models, and the
   baselines need to be renewed. Decide together with item 2, so that the results change once.
2. In the same step, check the mixed form (θ instead of η·Δψ) and the missing derivatives. This is a separate piece of work with its own validation.
3. *(Only together with question 11, then for each unfinished column.)* **Report 1036 as a failure** (`time_report_failure`, last global iteration
   only). Then an accepted step has no unfinished column. It is one line, and the cost is negligible.
4. **`OCNODE` 1028** ("bad failure"): report as a failure as well. It is before the acceptance, so this is one line. Leave 1027 as a warning.
5. **`SNL3`**: use `RAISE_ERROR` instead of `PRINT`. **`SLVCLM`**: test the last change and warn. Repeats for these components are not worth the
   effort as long as no model needs them.
6. Count the silent column failures and show them in the summary of [question 1](01_step_log_levels.md).

## To decide

1. ~~May the results of all models change for item 1?~~ Replaced by the decision in question 11.
2. Items 3 and 4 now, independent of item 1?
