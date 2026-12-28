# Question 7: Is `MNmod` intended to run at a 24 h time step only?

> *Is MNmod intended to be run at 24h time step only?*

## Answer

**No.** The nitrate component is intended to run with the time step of SHETRAN, "which is usually 1 h or less". It does so in the code. Nothing needs
to change for the time control.

## Evidence

**Publication** (Birkinshaw and Ewen 2000, *J. Hydrol.* 230, 1–17, in [`docs/publications`](../../publications/)), section 3.1 on the verification of
the equations:

> "The simulations were run for one year with a timestep of one day (when the NITS equations are solved within SHETRAN they are solved using the same
> timestep as SHETRAN, which is usually 1 h or less) […]"

and in the introduction: the concentrations "are updated, along with water flow and nitrate transport, every timestep".

The one-day step belongs to a test of the equations alone, without SHETRAN. This is probably where the idea of a 24 h step comes from.

**Code** (`src/nitrate/MNmod.f90`)

| Item | Finding |
|:-----|:--------|
| Call | In every step from `CMSIM`, with the current step `DTUZ` in s. Only the first call does nothing but initialise |
| Rates | Per second, multiplied by the step. No constant assumes a day |
| `HRPRNT = 24` (line 3839) | Interval of the nitrate **budget print**, not of the calculation |
| Canopy uptake table | Times are in days, but the table is evaluated at the time of the step |
| 24 h step | Not possible at all: `TMAX` above 2 h stops the run (1070) |

## Does the result depend on the step?

Hardly, for MN itself. From the existing [MN analysis, issue 11](../mn/analysis.md) with `Slapton-1D-1year-nitrate` and `TMAX` from 0.1 to 2 h:

| Quantity | Change |
|:---------|:-------|
| Totals of all processes (mineralisation, nitrification, uptake, …) | < 0.1 %, immobilisation < 0.8 % |
| Maxima of the profiles | < 0.1 % |
| **Mean nitrate at 1 m depth** | **+17 % at 2 h.** This comes from the transport in the contaminant component, not from MN |

The reactions are slow against the step: with the largest rate of the example (3·10⁻⁶ 1/s), `k·Δt` is 0.02 at 2 h. At 24 h it would be 0.26. The
equations would still be stable, but the splitting between reaction and transport would be coarse.

These runs were made before the steps changed to factors of two. They were not repeated for this document, because neither `MNmod` nor the largest
step changed in that respect.

## Points to keep in mind

* **MN runs after the step is accepted.** Its iterations (at most 20) report non-convergence only as warnings 3015 to 3018, and the step is not
  repeated. No example has such a warning. See [question 2](02_iteration_limits.md).
* **The transport is the sensitive part.** If nitrate matters in a study, `TMAX` should be chosen for the contaminant transport (0.5 to 1 h rather
  than 2 h).
* The [MN analysis](../mn/analysis.md) lists other, more important issues of the component, such as the constant soil temperature.

## Recommendation

No change to the time control. One sentence in the user manual would help: "The nitrate component uses the time step of the simulation; budgets are
printed every 24 h."
