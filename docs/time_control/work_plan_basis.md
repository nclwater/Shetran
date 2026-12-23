# Work plan basis: time step refactor, checks, fixes, hotstart, factor-of-two steps

Scope and decisions. The work itself is described in
[`work_plan01/`](work_plan01/README.md), one file per commit.

Source state: `49beddd` (`dev_snow`). "Obs. *n*" = section 9 of
[`overview_current.md`](overview_current.md). F*n* =
[`snow/proposal.md`](snow/proposal.md), N*n* =
[`mn/proposal.md`](mn/proposal.md).

## 1. Scope

Refactor the time step control, then make fixes that change results. Plain
errors and silent failures are included. Changes of physics, of model concepts
or of the approach go to a later work package (section 5). Modules are only
rewritten where it is necessary (section 6).

The findings of `docs/code_analysis/` are in scope where they concern the input
series, input that is ignored or misread without a message, or the history of the
contaminants. Decision 9 lists them.

## 2. Order and branches

| Step | Content | Branch | Results |
|:-----|:--------|:-------|:--------|
| 0 | Documents, comparison tool, baselines | `time_step_refactor` (from `dev_snow`) | – |
| 1 | Checks and warnings | same | Identical for valid input |
| 2 | Time step refactor | same | Identical |
| 3 | Reader for input series, fixes | same | Change where a defect was hit |
| 4 | Hotstart | same | Continuous runs identical |
| A | Final check, `proposed_MR.md` | same | – |
| 5 | Factor-of-two steps, repeated steps | `time_step_fac2` (from A) | All change |
| B | Final check, `proposed_MR_fac2.md` | same | – |

`dev_rename` conflicts with every step. Merge it only after B, or drop it.

## 3. Decisions

| # | Topic | Decision |
|:--|:------|:---------|
| 1 | Rain and potential evapotranspiration (PE) between records | Depends on `BMETDATES` (fourth flag of ET1). In both cases a record is a depth, spread evenly over its interval (`DTMET2`, `DTMET3`).<br>**True** (files with dates): the interval starts at the time stamp. In a gap after it, **rain is zero** and **PE is interpolated linearly** between the records on both sides, with one warning per file. If the next stamp comes earlier, the whole depth falls before it.<br>**False** (no dates): the records follow each other without gaps, and **PE is constant** in each interval, as today |
| 2 | Dated temperature | The last value holds until the next stamp |
| 3 | Meaning of the time stamp | As today: start of the interval in met files, end of it in boundary series |
| 4 | End of a series | Fatal if the run needs more data. Data are needed up to the end of the run, not up to the end of the last step, which overshoots until step 5. A gap is not an end. Times are compared with a tolerance (decision 14) |
| 5 | End of a vegetation table | Fatal at input |
| 6 | End of the MN canopy table | Warning, last value holds. Runs of several years with a one-year table work today |
| 7 | Reader for input series | Built once in step 3; steps 4 and 5 use it |
| 8 | Snow meltwater delay line (F7) | Out of scope, because it changes the approach. The store keeps its 400 slugs, and a full store stops the run with a clear error |
| 9 | Findings of `docs/code_analysis/` | **In scope:** rest 1.4 (unreadable `MED` record), 1.5 (dates ignored), 1.6 (blank last line) and 1.7 (vegetation tables in full-met mode); SYmod 1.1 (sediment boundary, decision 12); CMmod 1.3 (`COLMSM`, and the identical defect in `LINKSM`); level outside the sluice (ZQ) table ([`factor_of_two_refactor.md`](factor_of_two_refactor.md), section 8). Findings that are the same as an Obs., F or N item go with that item. All others: later work package (section 5) |
| 10 | Step cut after error 1060 | ÷100, as for 1024/1030 |
| 11 | Energy budget with calm wind | Stops with an error once the snow pack is NaN, until the wind floor is decided |
| 12 | Sediment boundary with a non-zero flux | Fatal until it is implemented |
| 13 | Several nitrate additions in one step | All are applied in the step that contains them. Each is distributed over the cells with its own depth and fractions, and the rates are added. The C:N ratio per element is the one that keeps the added nitrogen (3.10) |
| 14 | Comparison of input times | Tolerance of 0.01 h, the value `TMSTEP` uses today. Regular dated records end at the next stamp, so rounding never adds up (1.1, 3.3) |
| 15 | Missing value in a met record (`,,`) | Fatal, if the run needs the record (3.2) |
| 16 | Nitrate additions before the start | Skipped, with one warning per file. The initial carbon and nitrogen in the input already contain them; today they are all applied within the first steps (3.10) |

**Why PE is interpolated in gaps.** Zero PE would stop all evapotranspiration in a gap.
Interpolation is closer to the data than holding the last value: with gaps of 1 to
10 days placed everywhere in the daily PE series of the examples, its error is 10 to
45 % smaller (RMSE; only series that vary from day to day). In `change-met-date-gap`
(two days missing):

| [mm] | Original data | PE linear | PE held | PE zero | Today |
|:-----|---:|---:|---:|---:|---:|
| Transpiration | 42.878 | 42.818 | 42.598 | 42.273 | 41.568 |
| Soil evaporation | 17.872 | 17.081 | 16.410 | 13.344 | 18.547 |
| Aquifer flow | −112.757 | −113.574 | −114.528 | −117.938 | −119.542 |

## 4. Where every item goes

| Item | Commit | | Item | Commit |
|:-----|:-------|:-|:-----|:-------|
| Obs. 1, 2, 4, 5, 7, 9, 14, 15 | 2.2–2.6 | | F1 | 1.5, 3.2 |
| Obs. 3, 8 | 5.5, 5.6 | | F2 = N6 | 3.1 |
| Obs. 10 | 3.2 | | F3, F4, F9 | 3.8, 3.9, 3.7 |
| Obs. 11 | 4.3 | | F6, F13 | 1.6, 1.5 |
| Obs. 12 | 1.5, 3.2 | | F10 | 1.5, 1.6; rest later |
| Obs. 13 | 3.1 | | F11 | 4.3 |
| Obs. 16 | 1.6 (message only) | | N1–N4 | 3.10, 3.13, 3.11, 3.12 |
| Obs. 6, 17 | Later | | N5, N13 | 1.7, 4.7 |
| rest 1.4 | 1.1, 3.2 | | CMmod 1.3 | 3.14 |
| rest 1.5, 1.6 | 3.3, 3.4 | | SYmod 1.1 | 1.5 |
| rest 1.7 | 3.6 | | Level outside the ZQ table | 1.3 |
| End of series and tables | 1.1, 1.2 | | Fixed array sizes, soil curves | 1.4 |

N4 (3.12) cannot occur today, because nitrate with more than one contaminant already
stops (3032). The commit is clean-up.

## 5. Later work package

* **Snow:** delay line and release of slugs (F5, F7), replacement of the 0.5 h
  cap (F8, obs. 6), wind floor and stability bounds (F10), vapour flux (F12),
  ET on snow-free ground below 0 °C (snow decision D7).
* **Nitrate:** real temperature (N8–N10), plant growth, deposition (N11, N12),
  cyclic canopy table (N2), clean-up (N7, N14), nitrate together with other
  contaminants (N4, forbidden by `MNERR0` today).
* **Contaminants:** plant uptake of the contaminant component never runs, because
  `ISPLT` is not set anywhere (CMmod 1.7).
* **Subsurface:** storage term `CETA`.
* **`docs/code_analysis/`:** NaN with a Freundlich exponent below 1, `FCPSW1`
  index (CMmod 1.14), soil evaporation without roots (ETmod C2), ZQ derivative
  and interpolation, sort key (FRmod 1.10).

**Known limit until F7 is done:** many short steps on a deep snow pack fill the
slug store (a 3 m pack in 18 h of heavy rain). `factor_of_two_refactor.md` therefore
puts F7 first. This plan does step 5 without F7 (decision 8), which is its main risk:
more short steps mean more slugs, and a run with snow that works today may stop with
1078. Precautions:

* Since 3.9, the PRI file gives the highest number of slugs per element. The values
  at the end of A are the reference.
* Commits 5.2, 5.5, 5.6 and 5.7 compare with it. They stop for a decision if a model
  newly stops with 1078, or newly needs more than 300 of the 400 slugs.
* If that happens, the choice is between doing F7 before step 5 goes on, and a larger
  store as an interim solution. Steps 0 to 4 (A) do not depend on it.
* The examples have few deep packs. `proposed_MR_fac2.md` names the limit.

## 6. Is a module refactor necessary?

Only for reading the input series.

| Module | Need |
|:-------|:-----|
| `rest` | `METIN` and the file checks in `TMSTEP`: yes. The same read is written out for every file with and without dates, and steps 1, 3, 4 and 5 all change it. Rest of the module: no |
| `mod_time_control`, `mod_time_series`, `mod_state_store`, `mod_hotstart` | New, small, testable without the model |
| `mod_error` | Time control and clock move out; nothing else |
| `utilsmod` | `FINPUT`, `HINPUT`, `TERPO1` only |
| All others | No, local changes |
