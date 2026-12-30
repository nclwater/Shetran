# Water directly from the lake, and connections with a table

> *"What would the impact be to take the water directly from the 'lake' if it exists? How feasible is it to remove the standard link effect between the
> origin and target? How feasible is it to have a 'table-like' link between two elements using a lookup table with a 'zero' floor depending on water level
> in source and target?"*

State of the code: `438a460`. All variants ran in a prototype outside the repository. **`src/` is unchanged.**

## Answer

* **Water directly from the lake: almost no impact on the lake outflow once the lake is full.** Lake and source link then have the same level (1 mm apart on average, at most
  5 mm). The impact comes from other water in the source link: a tributary there is no longer held back by the lake, and the highest peak at the outlet rises
  from 77 to 83 to 86 m³/s.
* **It is needed for one purpose:** outflow *below* the bank level, e.g. a bottom outlet. Now the lake cannot drain below its bank over the surface.
* **Removing the link between lake and target: feasible for the water flow**, a prototype runs. The link itself must stay, because other water flows into it.
  Sediment, contaminants and the balance per element do not know such a connection and need extra work.
* **Connection of two elements with a table of both levels and a zero floor: feasible**, also tested. It is easy if both elements are in the same or
  neighbouring grid rows. Further apart, it does not fit the matrix and must be a transfer with a delay of one step.

## Variants

| Variant | Level for the lookup | Water from | Flow lake → source link | Flow source link → target |
|:--|:--|:--|:--|:--|
| **A** Now | Source link | Source link | Weir over the bank | Table |
| **B** As A, with the slope of the table | Source link | Source link | Weir over the bank | Table |
| **C** Level of the lake | **Lake** | Source link | Weir over the bank | Table |
| **D** Table at the lake | **Lake** | **Lake** | **Table** | Normal channel flow |
| **E** Direct connection | **Lake** | **Lake** | **Closed** | Normal channel flow, plus the **table from lake to target** |
| **F** As E, with both levels | **Lake and target** | **Lake** | **Closed** | As E, less flow if the target is high |

B to F use interpolation and the real slope of the table, so compare them with **B**, not with A. (C has no slope, because the lake is not one of the two elements of that face.)

## Impact

`reservoir-ZQmodule-example`, without the first two years, in which the lakes fill:

| | A | B | C | D | E | F |
|:--|--:|--:|--:|--:|--:|--:|
| Mean level of Crummock [m] | 98.632 | 98.655 | 98.659 | 98.655 | 98.655 | 98.655 |
| Highest level of Buttermere [m] | 106.29 | 106.37 | 106.37 | 106.10 | 105.99 | 106.17 |
| Mean flow through the table, Buttermere [m³/s] | 2.54 | 2.54 | 2.54 | **2.03** | **2.03** | **2.03** |
| Largest flow to the target, Buttermere [m³/s] | 57.0 | 50.1 | 50.0 | 61.8 | 62.6 | 54.2 |
| Highest discharge at the outlet [m³/s] | 80.8 | 76.8 | 76.8 | 83.5 | 85.9 | 80.0 |
| Discharge at the outlet, 1−NSE against B | 0.0073 | – | 0.0004 | 0.0023 | 0.0036 | 0.0020 |
| Total discharge, all years [mm] | 14406.3 | 14405.2 | 14404.4 | 14406.5 | 14407.2 | 14407.2 |
| Steps, all years | 172099 | 172667 | 172196 | 172743 | 172458 | 172869 |

* **The wrong slope (A against B) matters more than the source of the water** (C to F against B).
* **Tributaries decide.** Link 10 at Buttermere also receives link 12. Now this water is held back together with the lake and can flow into it. In D to F, 0.51 of 2.54 m³/s
  (20 %) pass the table. This is right only if the stream really joins *below* the dam. The new format assumes that links at the source link
  are there [on purpose](zq_file_formats.md#other-links-at-the-source-and-target).
* **While the lakes fill**, the differences are large. In `change-zq-derivative` (20 days), the discharge is 0.41 mm with B, 0.26 mm with C and 0.72 mm with D to F.
  In C, the source link must first fill the lake; in D to F, it drains freely.
* **The water balance is the same** in all variants (within 0.4 mm of 19670 mm rain), so the new connections lose no water.

## Removing the normal flow between lake and target

| Part of the path | Can it be removed? |
|:--|:--|
| Channel equation at the face of the table | Already replaced by the table |
| Weir between lake and source link | Yes: replaced (D) or closed (E, F). A few lines in `OCQDQ` |
| The source link itself | **Not in general.** It receives runoff from the hillside, water from the ground, and tributaries. In E and F it stays as a normal small channel |

**What a direct connection (E, F) still needs.** All components use the flow through the *four faces* of an element (`QOC`). A direct connection has no face:

| Component | Consequence | Work |
|:--|:--|:--|
| Water levels | None, works in the prototype | – |
| Correction of the flow (`OCFIX`) | Does not limit the connection if the source is empty | Own limit, see below |
| Balance per element (`rest.f90:312`) | Would report a false error at both elements | Small |
| Output | The flow is in no output | Small |
| Sediment, contaminants | The water arrives without its load, and the load stays in the lake | **Large**. Until then: fatal error if used together |

**Variant D has none of these problems**, because it uses an existing face. It is about 15 lines, but the lake cell must be next to the link.

## Table connection between two elements

$$Q = \max\bigl(0,\; f(Z_{source}, Z_{target})\bigr), \qquad Q = 0 \text{ if } Z_{source} \le Z_{floor} \text{ or } Z_{target} \ge Z_{source}$$

**Feasibility by position**

| Position of the two elements | Method | Assessment |
|:--|:--|:--|
| Neighbours with a common face | As the table now, with both slopes | Easy, all components work |
| Same or neighbouring grid row | Two more coefficients per element in the matrix | Works (E, F), about 100 lines in the prototype. No extra run time in the matrix. Column distance does not matter |
| Further apart | Flow computed from the levels at the start of the step, like the water of springs (`VS13c`) | Feasible, but needs a limit of the volume per step. May oscillate if the elements are small |

The limit is the solver: it eliminates row by row and knows only the row before and after. All three lakes of the example fulfil the second case.

**Target level.** F reduces the flow with the Villemonte formula for drowned weirs, instead of a real table with two levels. It acts only at Buttermere, where the
target rises to 105.4 m, above the start of the outflow at 104.5 m: the largest flow falls from 62.6 to 54.2 m³/s.

**The zero floor needs three rules:**

1. **Before the solution:** Q and both slopes are 0 below the floor, or if the target is not lower. So the flow never reverses, unlike now.
2. **After the solution:** the slope terms can still make Q negative, or larger than the available water. Limit Q to between 0 and the volume above the floor divided by the step,
   and correct both levels by the same volume. *Not in the prototype; it was not needed in the example.*
3. **Near equal levels:** the flow must go to 0 smoothly. A table that ends abruptly makes the flow jump between steps.

**Input (first idea, now replaced by [`zq_file_formats.md`](zq_file_formats.md)).** The named source and target remove the uncertainty about the direction:

| Item | Content |
|:--|:--|
| Source, target | Two element numbers, grid cell or link |
| Floor | Water level of the source [m]; no flow below it |
| Rows | Water level of the source [m] |
| Columns | Water level of the target [m]; one column = no influence of the target |
| Cells | Discharge [m³/s], interpolated in both directions |
| Operating states | One such table per state, with a threshold as now |

The present format uses the columns for the operating state, so this needs a new format or a label. Existing files stay valid.

## Recommendation

1. **First correct the slope and interpolate (B).** Largest effect, smallest change, needed for all other variants.
2. **Do not move the source to the lake in general.** It changes little, and with a tributary it can be wrong.
3. **If outflow below the bank level is needed**, add the connection between two elements as an *option*, with the zero floor. Start with neighbours and neighbouring rows, water flow only.
   D is then the special case of two neighbours.

**To decide:** is outflow below the bank level needed? And do the tributaries at the outlets join above or below the dam?

## How it was tested

* Prototype `~/.cache/shetran_questions_zq/proto2`, gfortran, Release. `ZQMODE` = 0 to 4 and `ZQINTERP` = 1 select the variant: A = 0 without interpolation, B = 0, C = 1, D = 2,
  E = 3, F = 4. A gives the baseline discharge in both models.
* The lake cell is found as the neighbour of the source link with a ground level below its bed.
* Not tested: outflow below the bank level, small reservoirs, elements further apart, a real table with two levels, sediment, contaminants, ifx.
