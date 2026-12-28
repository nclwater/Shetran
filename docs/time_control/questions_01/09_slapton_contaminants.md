# Follow-up to question 6: Cause of the contaminant difference in `Slapton`

> *"please analyse the cause of the slaptop contaminants"*

## Answer

* **Cause found: the sign of zero.** `COLM` (`CMmod.f90`) chooses the direction of a flow with `half - SIGN(half, Q)`. For a flow of exactly zero, the
  result depends on whether the zero is stored as `+0.0` or `-0.0`. gfortran respects the sign of a zero, ifx ignores it by default (`-assume
  nominus0`).
* **Proven:** with a comparison (`Q < zero`) instead of `SIGN`, gfortran and ifx gave identical results in all ten contaminant and nitrate models
  tested, if both use the same maths functions.
* **Behind it is a small defect of the model, with both compilers.** In the step in which a surface flow *starts*, the water that leaves a cell
  carries the concentration of the neighbour instead of its own.
* **Effect:** compiler difference at most 6·10⁻⁵ (relative) at the outlet of `Slapton`. The defect itself: 0.3 % at the outlet, up to 1 % in single
  cells.
* **Recommendation:** fix it in the code, three lines. Do not use the compiler flag instead.

## What happens

The transport between two cells uses the concentration of the cell where the water comes from. `COLM` does this with a switch:

```fortran
CBSWC = half - SIGN(half, QQQSW(J))   ! 0: inflow, concentration of the neighbour   1: outflow, own concentration
```

`QQQSW` is the flow at the **start** of the step, positive into the cell. If no water has flowed yet, it is zero:

| Stored value | gfortran | ifx, default |
|:-------------|:---------|:-------------|
| `+0.0` | 0, neighbour | 0, neighbour |
| `-0.0` | **1, own** | 0, neighbour |

`-0.0` is common: `COLMW` sets the flow of faces 1 and 2 to `-QOC`, and the negative of `0.0` is `-0.0`. A small test program confirmed the behaviour
of both compilers. `-fp-model=strict` does not change it, `-assume minus0` does.

A zero flow alone does no harm. But the choice also applies to the **new** flow of the same step (`QQQSW1`), and this is no longer zero when a flow
starts:

| New flow | Correct | With "neighbour" |
|:---------|:--------|:-----------------|
| Inflow | Concentration of the neighbour | Correct |
| Outflow | Own concentration | **Wrong**: the cell loses contaminant at the concentration of the neighbour. The neighbour itself uses the right value, so the balance of the two cells does not close |

ifx is always wrong at the start of an outflow. gfortran is right in the few cases where the zero happens to be negative.

## How often, and how large

Counted in `COLM` over the whole run, per cell face, step and contaminant:

| | `Slapton` | `change-cm-history` |
|:--|---:|---:|
| Starts of a surface flow | 3602 | 3318 |
| of these with the wrong concentration, gfortran / ifx | 1806 / 1874 | 1960 / 1960 |
| Contaminant flux affected, share of all surface flux | 0.005 % | 0.013 % |
| Same problem in subsurface flow or at the base of the column | none | none |

The 68 cases in the first column are the whole difference between the compilers. In `change-cm-history` there is none, so this model was always
identical.

Largest change if the switch uses the direction of the new flow (variant B below), against the current code with gfortran:

| Model | Outlet | Cells |
|:------|:-------|:------|
| `Slapton` | 0.0026 at 0.77 (0.3 %) | 0.15 of 13 |
| `Aire_at_Kildwick_Bridge-AllOptions-withdates` | 0.9 at 443 (0.2 %) | 0.004 of 11 |
| `Slapton-3D-1year-nitrate` | 0.00008 at 0.83 (0.01 %) | 0.04 of 13 |
| `change-cm-history`, `change-cm-freundlich` | 0.00005 at 18 | 0.00001 of 6 |
| `Slapton-1D-1year-nitrate`, two `change-mn-…` and two `timestep-snow-…-nitrate` models | 0 | 0 |

"Cells" is the relative concentration in the HDF5 output, change and largest value.

## What was tested

All runs with the same maths functions for both compilers (see [question 6](06_compiler_differences.md)).

| Variant | gfortran against ifx, ten models | Physically |
|:--------|:------------|:-----------|
| Now | 3 of 10 differ: `Slapton`, `Slapton-3D-1year-nitrate`, `Aire…AllOptions` | Wrong at the start of an outflow |
| ifx with `-assume minus0`, code unchanged (3 models) | Identical | Still wrong, now in the same way |
| A. `Q < zero` | Identical | Wrong at the start of every outflow, like ifx now |
| **B. `Q < zero`, and for `Q = 0` the direction of the new flow** | **Identical** | **Correct** |

Ruled out on the way: values that are not set, and an index out of its range in the link code (`LINKSM`, `LINKW`), which was the suspicion in question
6.

## Recommendation

1. **Variant B** in the three places: `CMmod.f90:947` (subsurface), `:1062` (surface) and `:1115` (base of the column). For example a small pure
   function:

    ```fortran IF (q_old < zero .OR. (.NOT. q_old > zero .AND. q_new < zero)) THEN  ! outflow ```

    It changes the contaminant results slightly, see the table above. The reference results of these models must then be renewed.
2. **Not `-assume minus0`**: it hides the difference and leaves the error.
3. A real reversal of the direction within a step has the same weakness: the old direction applies to the new flow. It was only found in subsurface
   flow and is negligible there (4·10⁻⁸ and 4·10⁻⁵ of the flux in the two models above). No action.
4. Other uses of `SIGN` with a real value (`OCmod2.f90`, `SYmod.f90`, `VSmod.f90`) cause no difference in the models tested. A check of the case zero
   is sensible when one of them is changed.
