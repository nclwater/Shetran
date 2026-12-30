# Question 10: Uptake of contaminants by plants

> *"Uptake of contaminants by plants does not take place: the switch ISPLT and the efficiency 𝜁 are never set […]": does this mean "it doesn't exist in
> the input files?". On what would that depend, plant type, locality or similar? Please make a proposal where it should be set and how.*

## Answer

* **Yes, it does not exist in the input files.** `ISPLT` is never assigned, so the routine is never called. Its parameters are constants in the source
  (`INPL`, `FRmod.f90:5840`) for three plant types and one contaminant, marked "TEMPORARY".
* **It depends on the plant type and the contaminant**, not on the place. The place comes in through the map of the vegetation.
* **ζ is used although the uptake is off.** It is 0, so in the normal transport *all* water taken by roots comes from the dead space
  (`CMmod.f90:1708`). The effect is small (0.02 % in `Slapton`).
* **Proposal:** a new block at the end of the contaminant file. Before it can be switched on, four defects must be corrected.

## Which parameter depends on what

| Parameter | Meaning | Depends on | Now |
|:----------|:--------|:-----------|:----|
| ζ (`XXI`) | Part of the mobile water that roots can use, 0 to 1 | Plant type | 0 |
| `PKMAX` | Uptake rate | Plant type × contaminant | 1.5 or 3·10⁻⁸ |
| `PMASS`, `PF2MAX` | Largest plant mass, largest leaf area | Plant type | Constants for 3 types |
| δ₁ to δ₄ | Distribution in the plant, return to the soil | Plant type | Block data |
| Root density, rooted cells, leaf area | – | Plant type | Already in the ET file |

## Impact

Prototype with the constants of the source, change of the concentration at the outlet:

| | `Slapton`, mean | highest | `change-cm-history`, mean |
|:--|---:|---:|---:|
| ζ = 1, no uptake | +0.02 % | +0.03 % | 0.00 % |
| Uptake, ζ = 0 | −0.40 % | −0.38 % | −0.02 % |
| Uptake, ζ = 1 | −0.56 % | −0.55 % | −0.04 % |

Small, because both runs are in winter (30 and 12 days). Single soil cells change strongly. So the uptake can only be judged with a run over a summer.

## Defects to correct first

1. **`PDZF3` has the wrong order of its indices**: declared (element, plant, cell), used as (element, cell, plant). It writes outside the array
   (`plant_cc.f90:104`).
2. **One rooted cell too many**: the loop starts at `NCETOP − NRD` (`CMmod.f90:2895`).
3. **Division by 0** if the concentration (`TDUM`) or `PF2MAX` is 0.
4. **Only 3 plant types and 1 contaminant** have values. All others are 0 and lead to 3.

## Proposal

```
:CM70  uptake by plants: F = off (default), T = on
      T
:CM71  plant type; zeta, largest mass (kg/m2), largest leaf area index, delta 1 to 4
1  0.5  2.0  2.0  0.5  0.5  0.5  0.5
:CM72  plant type; uptake rate for each contaminant
1  1.5E-8  0.0
```

| Step | Content | Results change? |
|:-----|:--------|:--|
| 1 | Correct the four defects | No (not active) |
| 2 | Read the block. Missing block = off and ζ = 0, as now. Every plant type must be given | No |
| 3 | Checks: 0 ≤ ζ ≤ 1, masses > 0, δ between 0 and 1 | – |
| 4 | Balance of the contaminant in the plants in the output | – |
| 5 | Example `change-cm-plant-uptake`: one column, one summer. Soil + plants + outflow = input | – |

The numbers above only show the format. **Real values must come from literature** for each contaminant; the constants in the source are not documented.

## To decide

Does anybody need this? The nitrate component has its own uptake and works. If not: remove `INPL`, `PLPREP`, `PLCOLM` and `PLANT` and set ζ = 0 explicitly.
That is honest and less work.
