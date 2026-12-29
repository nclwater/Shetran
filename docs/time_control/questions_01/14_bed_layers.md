# Question 14: Depth of the layers in the stream bed (DBS, DBDI)

> *"The program subtracts DBS from the depth of the deep bed layer twice. … CM17 now says that DBDI should be greater than 2·DBS, and why."*

## Answer

* **Confirmed.** The second subtraction is wrong. With `DBDI = 2·DBS` and no loose sediment, all concentrations are NaN and the run still ends with
  "Normal completion".
* **`DBDI > 2·DBS` is not sufficient.** With loose sediment on the bed, the same area becomes negative much earlier. With DBDI = 0.5, DBS = 0.1 and
  0.35 m of loose sediment, the outlet concentration is wrong by up to 37 %.
* **Removing the second subtraction is not sufficient either.** The formula also forgets that loose sediment is a part of the bed. Correct is: parent
  material = whole bed − loose sediment.
* **There is a second, independent defect in the same place.** The bed can be one soil cell too thin. It was listed as "uncertain" in
  [`code_check.md`](../../typst_conversion/code_check.md) and is now confirmed: up to 3 % in the concentration.
* **Usual inputs are nearly safe.** With DBDI = 0.5, DBS = 0.1 and little loose sediment, the error is 0.2 % if the K<sub>d</sub> of the sizes differ,
  and zero if they are equal. All examples in the repository have equal K<sub>d</sub> or none, so none of them shows the error.
* **Recommendation:** correct both (about 10 lines), and check the input at the start.

## What the code does

Below a link, the contaminant module has two layers: the surface layer (thickness DBS) and the deep layer (from DBS down to DBDI). It needs the size
fractions of each layer, a mean of the loose sediment (fractions `FBETA`) and the parent soil (`SOSDFN`):

```text
fraction = (ARL · loose + ARP · parent) / (ARL + ARP)        ARL, ARP: areas of loose sediment and parent material
```

| Place | Code | Meaning |
|:------|:-----|:--------|
| `FRmod.f90:4720` | `ACPBSG = DBS·W/Z2²` | Area of the surface layer |
| `:4721` | `ACPBI = (area of the bed) − ACPBSG` | Area of the deep layer at the start. **DBS is subtracted here** |
| `:4809` | `ARP = (ACPBI − ACPBSG)·Z2²` | DBS is subtracted **again** |
| `CMmod.f90:2350` | `ACPBD1 = ACPBI + ARBDEP/Z2²` | Deep layer now. `ARBDEP` is the change of the loose sediment |
| `:2171` | `ARP = (ACPBD1 − ACPBS)·Z2²` | DBS is subtracted **again**, in every step |

With W the width and DLS the thickness of the loose sediment (DLS₀ at the start):

| | ARP | Zero or negative if |
|:--|:----|:--------------------|
| Now | W·(DBDI − 2·DBS + DLS − DLS₀) | DBDI ≤ 2·DBS, or later through erosion |
| Without the second subtraction | W·(DBDI − DBS + DLS − DLS₀) | Erosion of more than DBDI − DBS |
| **Correct** | **W·(DBDI − DLS₀)** | Loose sediment deeper than the whole bed |

In the correct form, the amount of parent material is constant. This is what one expects: deposition and erosion only change the loose sediment.

## Test 1: `Slapton`, DBS = 0.1

| DBDI | Now | Without the second subtraction | Correct ARP |
|---:|:----|:----|:----|
| 0.5, 0.3, 0.15 | Normal | Normal | Normal |
| **0.2** | **NaN from the first output on, exit code 0** | Normal | Normal |

At 0.15, ARP is negative. This has no effect, because there is no loose sediment: the parent fractions are divided by themselves.

## Test 2: K<sub>d</sub> different for each size

`change-cm-history` with K<sub>d</sub> from 200 (finest) to 1 (coarsest) and 0.03 m of loose sediment. Largest deviation of the concentration at the
outlet from the version with both corrections:

| DBDI | Now | Without the second subtraction | Steps and links with negative ARP, now |
|---:|---:|---:|---:|
| 0.5 | 0.23 % | 0.07 % | 0 |
| 0.3 | 0.58 % | 0.14 % | 0 |
| 0.2 | 3.4 % | 3.3 % ¹ | 99 % |
| 0.15 | 3.8 % | 0.4 % | 96 % |
| 0.12 | 1.5 % | Output is `****` | 98 % |

In % of the largest concentration. At low concentrations, the relative error is larger: at DBDI = 0.15, up to 143 %. ¹ Mostly the second defect, see
below.

The same with **0.35 m** of loose sediment:

| DBDI | Now | Without the second subtraction | Correct ARP |
|---:|:----|:----|:----|
| **0.5** | **37 % off**, ARP negative in 10 % of the cases | 53 % off | Reference |
| 0.3, 0.2, 0.15 | Meaningless (negative means, `****`, up to 10⁹) | Meaningless | **Also meaningless** |

In the last row, the loose sediment is deeper than the bed. Then the area of the deep layer itself, W·(DBDI − DBS) + `ARBDEP`, can become zero or
negative, and the code divides by it (`CMmod.f90:2369`). No formula for ARP can help here, only a check. All these runs end with "Normal completion".

## The second defect: the lower end of the bed

`INCM` looks for the soil cells that belong to the bed, down to DBDI. If the last cell only belongs partly, a fraction is needed. The fraction for the
overlap between two columns is calculated (`FOLDUM`, `FRmod.f90:4667`), but **never used**. Instead, the code takes the fraction of the cell itself
(`FNDUM`, lines 4673–4683).

| Model | DBDI [m] | Bed in the code [m] | Links affected | Effect on the outlet |
|:------|---:|---:|:--|:--|
| `change-cm-history`, different K<sub>d</sub> | 0.2 | **0.1** | 107 of 107 | up to 3.1 % |
| `Slapton` | 0.3 | **0.15** | 16 of 27 | Not evaluated |
| All examples as they are | 0.5 | 0.5 | None | None |

In the tests it happens if the lower end of the bed lies exactly on a cell boundary, which is common, because users choose round numbers for both.
With `FOLDUM`, the area is right in all links of all tests.

## Recommendation

| # | Change | Where |
|:--|:-------|:------|
| 1 | Use `FOLDUM` instead of `FNDUM` for `FNOLBD` and for the comparison of the two banks (`DUM1`, `DUM2`). `FNCEBD` keeps `FNDUM` | `FRmod.f90:4673–4685` |
| 2 | `ARP` = (deep layer + surface layer)·Z2² − ARL, not below 0 | `FRmod.f90:4809`, `CMmod.f90:2171` |
| 3 | Fatal error at the start if DBS ≤ 0, DBDI ≤ DBS, or DBDI − DBS ≤ initial loose sediment in a link | `INCM`, after line 4721. `CMRD` checks nothing today |
| 4 | Fatal error while running if the area of the deep layer is ≤ 0 (strong erosion), with the link number and a hint to DBDI | `CMmod.f90:2350` |
| 5 | Fatal error if a concentration is not a finite number. This would have shown the problem at once, whatever the cause | End of the contaminant step |

* **Results:** items 1 and 2 change results only in models with different K<sub>d</sub> per size or with an affected bed depth. All examples in the
  repository stay the same, except possibly in the last digits.
* **New example:** `change-cm-bed-layers`, from `change-cm-history` with DBDI = 0.2 and different K<sub>d</sub>. It covers items 1 and 2. A second one
  with DBDI = 0.1 for item 3 (expected exit code 1).
* This is independent of the time step and can be done at any time.

**Until then**, CM17 in the manual should say: DBDI greater than 2·DBS **plus the thickness of the initial loose sediment**. This is now in the user
guide.

## To decide

1. Items 1 to 5 as one small change? Recommended.
2. Item 3: fatal error (recommended) or a warning? Existing models with DBDI ≤ DBS + loose sediment would stop, but their results are meaningless.

## How it was tested

* Prototype outside the repository with a switch for each correction, gfortran Release. Area of the bed written for each link and compared with
  W·DBDI.
* "Correct" is the version with items 1 and 2; for 0.35 m of loose sediment, item 2 alone. There is no independent solution to compare with.
* Not tested: ifx, bed layers with radioactive decay, models with strong erosion of the bed.
