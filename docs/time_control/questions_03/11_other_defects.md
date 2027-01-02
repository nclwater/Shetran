# Other major or urgent defects

> *Any other major and / or urgent things to fix?*

## Answer

* **Urgent: only the contaminants with sediment** ([document 8](08_link_contaminants.md)). Results are wrong by a factor of 100, and nothing warns the user.
* **Major: the mixed form** ([document 10](10_mixed_form.md)) **and the run-on at the banks** (item 3). The second limits the accuracy of fine sediment, contaminants and, with them, of the error control.
* **Small but silent:** NaN with "Normal completion" (item 1). Five lines.

## List

| # | Defect | Effect | Size | Priority |
|:--|:-------|:-------|:-----|:--|
| 1 | **NaN is not noticed.** Freundlich exponent below 1: `C**(GN−2)` with a slightly negative C. Run ends with "Normal completion" (example `change-cm-freundlich-nan`). The same with wrong [bed layers](09_bed_layers.md) | No usable result, no message | Check for finite values 5 lines, lower limit of C for adsorption about 5 | **High** |
| 2 | **Evaporation from channels is too small**, because a length is missing (`run_sim.f90:373`) | Up to 1.8 mm per year | 1 line, but see below | High, with document 10 |
| 3 | **Run-on infiltrates one step late** ([question 10 of the first series](../questions_01/10_run_on_infiltration.md)) | Models with banks and large cells: infiltration 11 to 30 % too small, fine sediment up to 29 % too high ([document 12](12_fine_sediment.md)) | 100 to 200 lines, still needs development | **High**, after document 10 |
| 4 | **Direction of a flow that starts** (`COLM`, `CMmod.f90:947`, `:1062`, `:1115`) | Small: 1−NSE of 1.5·10⁻⁶ in `Slapton`. Causes the differences between the compilers there | 3 lines | With document 8 |
| 5 | **Water content is 0 before the first step.** `VSMB` uses it to correct the flows of bank columns | Contaminants in the first step | 1 to 2 lines, see below | With document 10 |
| 6 | **Prescribed outflow has no limit** ([question 15 of the second series](../questions_02/15_over_extraction.md)) | 110 to 247 mm of created water in two test columns | 20 to 30 lines | Medium |
| 7 | **Wrong or missing derivatives** for prescribed head at the side, springs and wells (`VSBC`, `VSSPR`, `VSWELL`) | More iterations, maybe no solution. Matters more with the mixed form, which rejects such steps | 20 lines and three test models | Medium, with document 10 |
| 8 | **No channel evaporation without measured values** ([question 14 of the second series](../questions_02/14_channel_evaporation.md)) | 0.1 % of the discharge in `Slapton` | About 40 lines | Low |
| 9 | **Inflow through the outlet counts as outflow** (`FRMB`, `FRmod.f90:1766`) | Only with backwater at the outlet | 1 line | With document 5 |

## Item 2: evaporation from channels

> *What are the other impacts of that limit? How would it change the results beyond "a thin film of water"? Maybe set it to "only if it would dry out the channel".*

**Your idea is right: the limit should only act when the channel is nearly empty. The best form of it is a film of 0.1 mm that stays. This replaces the earlier proposal (half of the stored water per step).**

**What the half-store limit does:**

* **When the channel is full: nothing.** It acts only if the stored water is less than twice the demand of the step, so below about 1 mm of water. In `38014…`, this is 3.8 % of all links and steps; in `Aire…simple`, 0.01 %.
* **When it is nearly empty: evaporation is delayed, not lost.** What stays evaporates in the next steps or flows on. The sum over the run is the same (47.48 mm).
* **Its weak point: the result depends on the step length.** Half of the water per step means that short steps empty a channel faster than long ones. This is an error without a physical reason.
* **No effect on the rest:** discharge 475.31 to 475.35 mm and transpiration within 0.1 % for all variants in the table, except the film of 1 mm (discharge +0.2 mm).
* **Solutes:** they stay behind when water evaporates. With half the store, their concentration can double in each step, without an end. With a film, it is limited. Reasoned, not tested.

**Variants**, `38014-100m-SurfaceErrors`. "Realised": evaporation from channels, relative to what demand and stored water allow. The film itself counts as available water in every step, so its value is rather too low.

| Variant | Steps + repeats | Evaporation, whole model [mm] | Realised | 1−NSE |
|:--|:--|---:|---:|---:|
| Now (length missing) | 10459 + 108 | 46.08 | – | 4.9·10⁻⁵ |
| No limit except the stored water | 15124 + 827 | 47.48 | 100 % | 3.3·10⁻⁵ |
| Half of the stored water (earlier proposal) | 11804 + 291 | 47.48 | 99.7 % | 3.4·10⁻⁵ |
| Your idea, literally: full evaporation; half of the store only if the channel would fall dry | 12713 + 436 | 47.48 | 99.8 % | 3.4·10⁻⁵ |
| **Full evaporation, but 0.1 mm stays** | **10485 + 112** | **47.46** | **99.2 %** | **3.4·10⁻⁵** |
| Full evaporation, but 1 mm stays | 10373 + 97 | 47.24 | 96 % | 3.4·10⁻⁵ |
| Smooth transition | 13255 + 507 | 47.44 | – | 3.4·10⁻⁵ |

* **Why not the literal version?** If the demand is just below the stored water, the channel still becomes almost empty in one step. The flow equations then need short steps.
* **The film costs no additional steps** and does not depend on the step length. It misses 0.02 mm of the 1.40 mm that the correction adds.
* In `Aire…simple`, all variants give the same result.
* **Other models:** film and half-store limit give the same number of steps (±1) and the same discharge (1−NSE below 10⁻⁹) in `foston100m`, `dunsop`, `Cobres` and `reservoir-step1-standard`.
* **With the error control** (`38014…`): 9563 steps with the film, 10689 with the half-store limit, same accuracy.
* **Channels that are dry for months** (`dano100m`, `TMAX` 2 h): 3.52 mm of evaporation from channels with the film, 3.42 mm with the half-store limit. Same number of steps.

```fortran
! water above the film that can evaporate in this step [m/s]
available = MAX(0, ARXL(IEL)*CLENTH(IEL)/cellarea(IEL) - 1.0E-4)/DTUZ
ESWA(IEL) = MIN(EPOT(IEL), available)
```

**Does it also correct item 8? No.** This line uses the measured potential evaporation. Without measured values it is 0, so channels still do not evaporate. That needs the calculation for open water from
[question 14 of the second series](../questions_02/14_channel_evaporation.md). It changes the same line, so both can be done together.

## Item 3: run-on at the banks

The cause of the fine sediment error is now proven, and a better coupling corrects most of it. See [document 12](12_fine_sediment.md).

## Item 5: water content before the first step

No estimate is needed, the value is known. See [document 5](05_water_balance.md#water-content-before-the-first-step).

## Recommended order

See the [overview](README.md#recommended-order).
