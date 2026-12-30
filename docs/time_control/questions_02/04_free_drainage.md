# Question 4: Free drainage

> *"Free drainage has no effect": how would it be supposed to be in the current model? Prepare for one warning when it is present in a current model. Make
> a proposal for adding it.*

## Answer

* **The warning is implemented** (1082, once per run). Type 8 now behaves like "no flow".
* **Intended:** water leaves the base of the column by gravity alone, because the water table is far below. The pressure does not change with depth
  there, so the hydraulic gradient is 1.
* **Two lines** in `VSLOWR` (`VSmod.f90:3042`, where a comment of 1997 already asks for it), and a switch. A prototype runs.

## Equation

> q = −K<sub>z</sub> · K<sub>r</sub>(ψ), dq/dψ = −K<sub>z</sub> · dK<sub>r</sub>/dψ, with ψ, K<sub>z</sub> and K<sub>r</sub> of the lowest cell

This is what other models do:

| Model | Free drainage |
|:------|:--------------|
| SWAP | Option 7: unit gradient, flow = K of the lowest compartment. Option 8: outflow only when the base is saturated (lysimeter) [1, 2] |
| HYDRUS-1D | Free drainage = gradient of 1, flow = −K(h) at the base [3] |

## Prototype

`change-vs-boundary-no-effect`, 240 h, K<sub>z</sub> = 0.05 m/d at the base:

| [mm] | Now | Free drainage |
|:-----|---:|---:|
| Drainage | 0 | 387 (at most possible: 500) |
| Ground, 1061 at the start | 1193 | 821 |
| Water on the surface at the end | 5.9 | 0 |
| Created by the storage term | −0.4 | +7.4 |

## Critical view

* **Only for a deep water table.** With a shallow one, the outflow is far too high and does not depend on the level. Then use type 7 (head).
* **It empties the aquifer.** SHETRAN has lateral flow; a column with free drainage takes water from its neighbours as well. In a catchment with base
  flow, it removes the base flow.
* **It depends directly on K<sub>r</sub>.** With S<sub>e</sub>² ([question 2](02_relative_conductivity.md)), a dry soil drains far too long.
* **The balance error grows** with fast drainage (last row). It needs the mixed form ([question 13](13_foston_balance.md)).

## Plan

| Step | Content |
|:-----|:--------|
| 1 | The two lines, with the correct slope of K<sub>r</sub> |
| 2 | Switch: optional record `:VS11a`, shared with [question 3](03_head_gradient.md). Without it: warning and no flow, as now |
| 3 | Output: already in `Cumulative_Aquifer_Flow` (negative = outflow) |
| 4 | Warning if the lowest cell is saturated for a long time: the condition does not fit |
| 5 | Contaminants leave with the water (`CM5` = T). Nitrate: check |
| 6 | Example `change-vs-free-drainage`: constant rain below K until steady; then drainage = rain, and ψ from K·K<sub>r</sub> = rain. Exact solution |

## To decide

Default for old models that contain type 8: stay without flow and warn (recommended), or activate it? Activating changes results without a change of
the input.

## Sources

1. [SWAP documentation, bottom boundary](https://edepot.wur.nl/186985) · 2. [SWAP 4 manual](https://swap.wur.nl/Documents/Kroes_etal_2017_SWAP_version_4_ESG_Report_2780.pdf) ·
3. [HYDRUS-1D exercise, CTU Prague](https://storm.fsv.cvut.cz/data/files/p%C5%99edm%C4%9Bty/ESP/143ESP-prac04-h1dintro.pdf)
