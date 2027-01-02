# Question 9: Bed layers (DBS, DBDI)

> *questions_01/14_bed_layers.md if it isn't already done.*

## Answer

* **Not done yet.** All lines named in [question 14 of the first series](../questions_01/14_bed_layers.md) are unchanged. They are now `FRmod.f90:4684–4696`, `:4820` and `CMmod.f90:2171`.
* **The corrections work**, also together with those of [document 8](08_link_contaminants.md). They were tested again, because the old numbers contained its defects.
* **The silent failure is confirmed:** DBDI = 2·DBS gives NaN at the outlet, with "Normal completion" and exit code 0.

## Test

`change-cm-history`, K<sub>d</sub> from 200 (finest) to 1 (coarsest), DBS = 0.1 m, 0.03 m of loose sediment. Both corrections of document 8 are active. Deviation of the concentration at the outlet from the
run with DBDI = 0.5 m:

| DBDI [m] | Bed layers as now | Bed layers corrected |
|---:|:--|:--|
| 0.5 | < 0.0001 | Reference |
| 0.3 | 0.0002 | 0.0002 |
| **0.2** | **NaN** | 0.0005 |
| **0.15** | **0.32 of 2.2 (14 %)** | 0.0008 |
| **0.12** | Meaningless, −2·10⁹ | Meaningless, −8·10¹⁰ |

* **The thickness of the bed has nearly no effect here**, as it should be for a run of 12 days. Only the corrected version shows this.
* **DBDI = 0.12 m** leaves 0.02 m for the deep layer, less than the loose sediment of 0.03 m. No formula helps, only the check at the start.
* Without different K<sub>d</sub> values (all examples in the repository), the correction changes nothing.

## Plan

As in the first series, one change of about 20 lines:

| # | Content |
|:--|:--------|
| 1 | `FOLDUM` instead of `FNDUM` for the lower end of the bed |
| 2 | Parent material = whole bed − loose sediment, not below 0 |
| 3 | Fatal error at the start: DBS ≤ 0, DBDI ≤ DBS, or DBDI − DBS ≤ initial loose sediment in a link |
| 4 | Fatal error while running if erosion removes the deep layer |
| 5 | Fatal error if a concentration is not finite |
| 6 | Examples `change-cm-bed-layers` (DBDI = 0.2, different K<sub>d</sub>) and `change-cm-bed-thin` (DBDI = 0.12, exit code 1) |

## To decide

Fatal error for unusable depths (3)? Recommended: **yes**, results of such models are meaningless.
