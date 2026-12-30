# Question 3: Lateral head gradient

> *"Head gradient data have no effect": Prepare for a warning when any such data is given. How hard and complex would it be to actually have that active?
> Propose a plan (compare to other models) which fits the current compute method.*

## Answer

* **The warning is implemented:** 1082, once per run, with the number of categories and elements. Before, a line was printed to the console in every
  iteration (2898 in the example).
* **Easy to activate:** about 25 lines in `VSBC` and three more arguments. Reading, time series, categories and layers are there. A prototype runs.
* **Of limited use.** For most cases the existing prescribed head (type 4) is the better boundary. Recommended: activate it, because the input
  exists, but describe when not to use it.

## How it fits the current method

Flow per side face, positive into the element, for each cell of the selected layers:

> Q = K · K<sub>r</sub>(ψ) · A · i,  dQ/dψ = K · dK<sub>r</sub>/dψ · A · i

i is the value in the `LGB` file. Q does not depend on the head in the cell, except through K<sub>r</sub>. It goes into the matrix like type 3 (prescribed
flow) and has a weaker derivative than type 4, so it adds no new difficulty for the iteration.

**Check of the prototype:** `change-vs-boundary-no-effect` with a gradient of 0.01, 240 h: 0.0257 mm. By hand, with the whole column saturated: 0.030 mm.
The rest is the unsaturated part.

## Other models

| Model | Boundary | Comment |
|:------|:---------|:--------|
| HYDRUS (2D/3D) [1] | Prescribed gradient at sides and base | The same as proposed here |
| MODFLOW | General head: flow = conductance × (head outside − head inside) | Corresponds to type 4 here |
| Any flow model | Given gradient × K = prescribed flow (Neumann) | The same equation, computed by the user |

No description of a lateral gradient boundary was found for ParFlow, CATHY or HydroGeoSphere.

## Critical view

* **It never stops.** The gradient does not react to the water level. A column with outflow drains until K<sub>r</sub> stops it; a column with inflow
  fills until water stands on the ground. Type 4 regulates itself.
* **It is small in small models, large in aquifers.** 0.01 mm above, but with K = 62.5 m/d, 20 m thickness and cells of 100 m, a gradient of 0.01 takes
  125 mm per day.
* **Unsaturated cells:** a horizontal gradient of the water table says nothing about them. Because of K<sub>r</sub> their part is small for steep curves, but
  not with the current K<sub>r</sub> ([question 2](02_relative_conductivity.md)). Recommended: use saturated cells only, unless layers are selected (`VS16`).

## Plan

| Step | Content |
|:-----|:--------|
| 1 | `VSBC`: pass `CLG`, `ICLGN`, `ICLGL`; the equation above. The sign goes into the manual: positive = inflow |
| 2 | Read a title line in `LGB`. All other boundary files have one, here it stops with error 24 (also in version 4) |
| 3 | Switch: optional record `:VS11a` with 1 = active. **Without it the warning stays**, so old models do not change |
| 4 | Balance: inflow over the sides ([question 16](16_water_balance.md)). Now it appears nowhere |
| 5 | Contaminants: concentration of the inflow. Check only; type 3 and 4 have the same question |
| 6 | Example: turn `change-vs-boundary-no-effect` into two, with and without the switch. Check against the hand calculation |

## To decide

Activate it, or remove the type from the manual and point to type 4? If no model uses it, removing is less work and safer.

## Sources

1. [HYDRUS, model description](https://www.ars.usda.gov/pacific-west-area/riverside-ca/agricultural-water-efficiency-and-salinity-research-unit/docs/model/hydrus-1d-model),
   [review of the HYDRUS boundary conditions](https://ars.usda.gov/arsuserfiles/20360500/pdf_pubs/P2119.pdf)
