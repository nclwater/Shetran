# Exact hotstart: a restarted run equals the continuous run

Proposal for the hotstart step ("update the hotstart file", step 4) of
[`work_plan_basis.md`](work_plan_basis.md). It builds on
[`refactor_analysis.md`](refactor_analysis.md) and covers F11 of
[`snow/proposal.md`](snow/proposal.md) and N5/N13 of
[`mn/proposal.md`](mn/proposal.md). "Obs. *n*" refers to section 9 of
[`overview_current.md`](overview_current.md).

Source state: `49beddd` (branch `dev_snow`). Nothing in `src/` or `examples/`
was changed. The numbers come from the unmodified release build and from a
prototype in a separate copy of the source (gfortran 16.2.1); section 9 lists
what the tests cover and what they do not.

## Conclusion up front

* **It is feasible.** With the prototype, a restarted run ends in a state that
  is bit-identical to the continuous run, and all its result lines occur in the
  continuous output. This holds for 25 example models with all components, and
  also when an overland/channel (OC) step reduction is pending.
* **The time step is a small part of the problem.** The hot file holds only the
  water and snow state. Sediment, contaminant and nitrate stores, water balance
  totals and output schedules restart from their initial values, without a
  message. In `Slapton`, the outlet concentration is 34 % too low three hours
  after a restart.
* **Not everything is a matter of missing data.** Three errors come from input
  files that are read from their start again: extra rain (obs. 10), extra
  boundary inflow, and a crash with vegetation tables. The last two are new
  findings.
* **Part of the current content is redundant.** `QOC`, `QSA`, `DQ0ST`, `DQIST`
  and `DQIST2` are computed anew in each step.
* **Proposal.** Each module lists its state once. The same list writes and
  reads the hot file, and later saves and restores the state for repeated steps
  (factor-of-two plan, part 2). Input files are positioned from the simulation
  time, not from stored counters. The file stays text, with named fields and a
  format version. Old files can still be read, with warnings.
* **Continuous runs do not change,** except for inputs with records before the
  start date, which are read wrongly today.

## 1. Decisions

| # | Topic | Decision |
|:--|:------|:---------|
| H1 | Meaning of 1:1 | Bit-identical state and identical result lines, for the same executable, compiler and input. A tolerance would hide missing variables: one omission in the tests showed up only as 10⁻¹⁴ (section 9). *Assumed* |
| H2 | File format | Text, as now (your decision) |
| H3 | Use as the initial state of another simulation (`docs/Hotstart.md`) | Stays possible (your decision), as two explicit modes: at the start of the run, or at a given date (section 4.7) |
| H4 | Existing hot files | Can still be read, with warnings (your decision; section 4.3) |
| H5 | Components | All now, in separate commits (your decision) |
| H6 | Interim | From step 1 of the work plan until its commit, a component stops the restart with an error (your decision). This extends N5 to sediment and contaminants |
| H7 | Output of a restarted run | New files that contain only the time after the restart, with continued totals (your decision). The mode decides this; a flag in the code overrides it (section 4.8) |
| H8 | When to write | At multiples of `BHOTST` and at the end of the run. `BHOTST` = 0: only at the end (today: every step). No dump after the first step (your decision); a flag in the code brings it back (section 4.5) |

## 2. What goes wrong today

The dump is written in `run_sim.f90:358-388` and read in `FRmod.f90:1353-1405`.
The table shows runs of the unmodified executable, except where noted.

| # | Problem | Effect | Source |
|:--|:--------|:-------|:-------|
| 1 | Pending OC reduction not stored (obs. 11) | `foston100m`: next step 1.0 h instead of 0.01 h | `run_sim.f90:375` |
| 2 | Soft start switched off for good, `NSTEP` restarts at 0 | Different steps after a dump within the first 102 steps | `rest.f90:1104` |
| 3 | Met file read from the start; first step gets the rain since the start of the record (obs. 10) | `Cobres1D`: 7.7 mm instead of 1.05 mm. Aire without snow, 100 h: stops with error 1025 | `rest.f90:1352-1367` |
| 4 | **New.** Flux series (`WLD`, `LFB`, `BFB`, `OFB`) read from the start: the whole volume since the start of the simulation is added to the first step | Aire, base inflow, 100 h: 238 217 m³ too much, exactly the inflow of the first 100 h; ψ off by up to 0.16 m at the end. Shown with the prototype by leaving out the repositioning | `utilsmod.f90:147` |
| 5 | **New.** Vegetation tables with uneven time intervals: the search jumps by the length of the *first* interval and leaves the table | Segmentation fault (breakpoints 0, 30, 999 d; restart at 100 d) | `utilsmod.f90:689` |
| 6 | Snow with water in transit: arrays not allocated when read (F11) | Segmentation fault (Aire, 100 h) | `SMmod.f90:711` |
| 7 | Contaminant state not stored | `Slapton`, 300 h: relative concentration 0.67 instead of 1.01 at 303 h, still 1.4 % off at the end (480 h) | – |
| 8 | Nitrate state not stored; past fertiliser events applied again | `Slapton-1D` nitrate, 1000 h: 77 of 135 lines of `mn-extraN` wrong, no message | `MNmod.f90:4826` |
| 9 | Sediment stores not stored | `Cobres`, 100 h: only 7 lines of the sediment output differ, because the restart time is dry | – |
| 10 | Totals and output schedules restart at 0 | Mass balance totals wrong; one extra row per step until the schedule has caught up (42 rows in `Slapton-1D`) | `FRmod.f90:2935` |
| 11 | First visualisation frame labelled *t* = 0 but holds the restart state | Wrong time axis in the HDF5 result | `run_sim.f90:221`, `:262` |
| 12 | No check of version, dimensions, components or start date. If no record is late enough, the last one is used | Wrong or random results | `FRmod.f90:1374-1378` |
| 13 | The dump is written before the last output of the step | Matters once the totals are stored: those of this step would be missing | `run_sim.f90:358` |
| 14 | **New, not limited to hotstarts.** Flux series with records before the start date are averaged wrongly in the first step, because the reader assumes that the first record begins at the start | Aire, 5 days, one earlier record with a different value: −56 mm in the first step; discharge 28.6 mm instead of 40.1 mm. No example has such a file | `utilsmod.f90:147` |

Small differences also remain without any of these causes, because `VSKR`,
`VSTHE`, `ARXL` and `ISORT` are missing. `docs/Hotstart.md` describes them as
"very similar" but "not identical".

## 3. What belongs to the state

A variable belongs to the state if a later step reads it before computing it
again. The prototype first stored everything (226 items in the nitrate models).
Leaving out one variable at a time then showed which ones matter. Finally, only
the list below was stored, and the restarts were still exact.

| Component | Stored today | To be added |
|:----------|:-------------|:------------|
| Clock | `UZNOW`, `UZNEXT` | `NSTEP`, pending reduction, soft start flag |
| ET | `CSTORE` | `PNETTO`, `EEVAP`, `ERUZ` (old values used under snow, until F9); `QVSWEL`; `CSTCAP`, `PLAI`, `CLAI`, `VHT`; `TA` |
| Snow | `SD`, `TS`, `NSMC`, `SMELT`, `TMELT` | – (F7 replaces the last three by the delay line) |
| VSS | `VSPSI` | `VSKR`, `VSTHE` |
| OC | Water level | `ARXL`; `zcol` (active column of a sluice table); element order `ISORT` |
| SY | – | `DLS`, `FBETA`, `FDEL`, `DWATOL`, `ARXLOL`, `ARBDEP`, `DCBED`, `DCBSED`, `DDBSED`, step counter |
| CM | – | `CCCC`, `SSSS`; all values of the previous step (`CCCCO`, `SSSSO`, `VSTHEO`, `QQO`, `QIO`, `DSWO`, …); `RSW`, `THBED`; plant stores `BCPAA`, `BCPBB`, `GMCBBO`, `DELFOU`, `PFTWO` |
| MN | – | Pools `chum1`, `clit1`, `cman1`, `namm1`, `nlit1`, `nman1`, `imdiff`; soil temperature `TEMPR`; C:N ratios of the additions; plant state `MASSB`, `CROPTM`, `GMCPBB`, `ISCROP`, `PFONE`, `NPL`; totals and counters of `MNOUT` |
| Balance and output | – | `STORW`, `WBERR`, `BALANC`, `TIMB`, balance dates; averages in `FROUTPUT`; next output times, including the visualisation |

Notes:

* **No longer stored:** `QOC`, `QSA`, `DQ0ST`, `DQIST`, `DQIST2`.
* **Plant cover in MN and CM** (`PFONE`, `NPL`) is taken from `PLAI` once, when
  the component starts (`MNmod.f90:4211`). A restart would take it at the
  restart time and get a different plant uptake.
* **Not everything has a test that depends on it.** Four groups are on the list
  only because of the code: `QVSWEL` (irrigation from wells), `zcol`, the CM
  plant stores, and `TEMPR` (MN uses a fixed air temperature today).
* **Not stored on purpose:** message counters. They restart, which affects only
  the 1000-message limits and the counts in the PRI file.

## 4. Design

### 4.1 One list per module

```fortran
!> Write or read the VSS state, depending on the action of the store.
SUBROUTINE vss_state(store)
   CLASS(state_store), INTENT(INOUT) :: store !! Hotstart file, open for writing or reading.

   CALL store%item('vss/psi', VSPSI(:, 1:total_no_elements))
   CALL store%item('vss/theta', VSTHE(:, 1:total_no_elements))
   CALL store%item('vss/relative_conductivity', VSKR(:, 1:total_no_elements))
END SUBROUTINE vss_state
```

* **One list for both directions.** Writing and reading cannot get out of step.
* **The list stays in the module that owns the variables.** Most of them are
  private, and those of `mod_time_control` are `PROTECTED`.
* **New module `mod_state_store`** with the type `state_store` and the generic
  `item` (integer, logical, real; scalar to rank 3). It checks name, type and
  shape. It uses only `mod_parameters` and `mod_error`, so it can be unit-tested
  alone.
* **New module `mod_hotstart`** with the dump header, the checks (4.6), the
  reader for old files and the order of the calls.
* **Reuse for repeated steps.** Two more actions, "save to memory" and "restore
  from memory", turn the lists for clock, ET, snow, VSS and OC into the
  `*_save_state`/`*_restore_state` routines of the factor-of-two plan. They are
  added there, not here.

Some state is held in `SAVE`d local variables and has to become module
variables first: `FROUTPUT` (6), `MNOUT`, `MNRED2`, `MNTEMP`, `COLMSM`, and
`PEIN`/`TAHIGH`/`TALOW` in `METIN` (obs. 12).

### 4.2 File format

```text
 time=   5.0477000000000000E+002  1.0000000000000000E+000  45 version= 2
item run/start_date integer 5
 1980 1 1 0 0
item vss/psi real 45 1250
 1.2816000000000001E-001 3*2.5000000000000000E-001 1200*0.0 ...
...
end_dump
```

* **Dump header.** The first four fields are those of today's file: `time=`,
  time, step, number of layers. The fifth is `version=` instead of `cstore=`,
  which tells the two formats apart. Dumps can still be cut out and copied with
  an editor or `awk`, and one file may hold both formats.
* **Run data.** Start date, dimensions, components and time settings are items
  in each dump, so that each dump can be used on its own.
* **Exact values.** Numbers are written as `ES24.16E3` (17 significant digits),
  not list-directed. How many digits list-directed output gives depends on the
  compiler.
* **Repeated values** are written as `n*value`, which list-directed input
  understands. This keeps the file small: many fields are mostly constant.
* **Finding an item.** On opening, the positions of the items in the chosen dump
  are collected (formatted stream access). The order in the file does not
  matter, and a missing item can be detected.
* **`end_dump`** marks a complete dump. A dump without it, for example after a
  crash, is ignored; the earlier dumps remain valid.

Measured with the prototype, proposed list:

| Model | Size per dump | Today | Time per dump |
|:------|--------------:|------:|--------------:|
| `Cobres` | 0.4 MB | – | 0.04 s |
| `dunsop` | 2.1 MB | 2.8 MB | 0.10 s |
| Aire, all options | 4.4 MB | – | 0.22 s |
| `Slapton` | 7.6 MB | – | 0.33 s |
| `Slapton-3D` nitrate | 7.7 MB | – | 0.58 s |
| `foston100m` | 10.9 MB | 9.1 MB | 0.50 s |

If a run reads and writes the same file, later dumps are removed at the first
write, as today.

### 4.3 Sequence of a restart, old and incomplete files

1. Do the normal initialisation of all components, including the snow arrays.
2. Find the first dump at or after `BHOTTI` and run the checks.
3. Initialise SY, CM and MN if they had already started at the dump. Today this
   happens in their first step: first `SYMAIN` call, `INCM`, `MNINITIALISE`. The
   MN call has to become a routine of its own.
4. Read the state; it overwrites the initial values.
5. Move all input files forward to the simulation time (4.4).
6. Write the first visualisation frame with the correct time, then continue
   with the main loop. The soft start continues if it was still active.

**One rule for everything that is missing:** what the file does not contain
keeps its value from the normal initialisation, and a warning (1081) names it.
This covers old files, files of an earlier version, and components that were not
part of the first run.

**Old files** (today's format) go through the present `READ` statement, moved to
`mod_hotstart`. `QOC`, `QSA`, `DQ0ST`, `DQIST` and `DQIST2` are read and ignored.

| Content | With an old file | Warning |
|:--------|:-----------------|:--------|
| Water, snow, time, step | From the file | – |
| Time step | No pending reduction, no soft start, as today | One for the file: not an exact continuation |
| *K*, θ, channel cross-section | From the normal initialisation, as today | Same |
| Totals | Start at zero, as today | Yes |
| SY, CM, MN | Start from their input files, as today | One per component |
| Input files, output schedules | Positioned from the time (4.4), so problems 3–6 and the extra output rows do not occur | – |

The discharge is close even then: with the content of an old file and
correctly positioned inputs, it differed after the first output interval
from the continuous run by at most 0.006 % on average (6 models). Aire
with base inflow, which stops today, runs.

**Versions.** The version increases when the list changes (snow F7,
factor-of-two steps). Files of an earlier version follow the rule above. Files
of a later version are rejected. F7 has to convert the slugs of older files into
its delay line, or release their water in the first step.

### 4.4 Input files are positioned from the time

No counters or read-ahead values are stored. Each reader skips to the first
record that ends at or after the simulation time, which is where the
continuous run is as well.

| Input | Change |
|:------|:-------|
| Rain, PE, temperature, full-met records | Skip **before** the rain limit of the first step, not after it (fixes obs. 10) |
| Flux series | Skip the records and set `INLAST` and `INTIME`. Done at every start, not only after a hotstart (fixes problems 4 and 14) |
| Head series | Same call. They are correct today, because each record is only interpolated |
| Vegetation tables | Search the interval step by step in `TERPO1` (fixes problem 5). This also corrects continuous runs that pass more than one uneven interval in a step |
| Fertiliser events | Skip events before the start of the run or the restart time. This is unique only after N1: today an event is applied up to one step early |

This keeps the hot file independent of the readers, which the factor-of-two
plan replaces by buffers.

### 4.5 Where the dump is written

At the very end of the loop, after all output and before the test for the end
of the run. With repeated steps, only accepted steps get there. With
factor-of-two steps, the dump times are reached exactly if `BHOTST` is a
multiple of `TMAX`.

A dump at the end of each run makes it possible to extend a finished
simulation. It also makes testing simple: the final dumps of the continuous and
the restarted run must be identical.

A restarted run writes at the same times as the continuous run. Today it writes
after its first step and counts `BHOTST` from there.

**No dump after the first step.** Today every run that writes a hot file has one.
It is dropped, but can be switched back on with a named constant in
`mod_hotstart` (needs a new build):

```fortran
LOGICAL, PARAMETER :: DUMP_AFTER_FIRST_STEP = .FALSE. !! `.TRUE.` also writes a dump after the first step of a run.
```

| For the dump | Against |
|:-------------|:--------|
| Shows at once that writing works, and how large a dump is | The file is opened at the start anyway, so a wrong path shows without a dump. Disk space is the only gain |
| A complete file after one step, as a template for editing an initial state | A very short run gives the same, through the dump at its end |
| Allows a restart if the run stops before the first `BHOTST` | Saves one step of computing time, so practically nothing |
| Same as today; scripts that pick the second dump keep working | One more dump per file (up to 11 MB, 0.6 s) |
| | **Easy to pick by mistake:** with `BHOTTI` = 0, or empty, the first dump at or after 0 is this one. A spin-up state would silently be replaced by nearly the initial state |
| | In a restarted run it is a dump that the continuous run does not have |

With `.TRUE.`:

* The dump is additional. The other dump times do not change.
* It is not written in mode 0, so that a restarted run still writes the same
  dumps as the continuous run.
* `BHOTTI` = 0 selects it, as today. With `.FALSE.`, `BHOTTI` = 0 selects the
  first regular dump.

### 4.6 Checks

| Condition | Reaction |
|:----------|:---------|
| No complete dump at or after `BHOTTI` (today: the last one is used) | Fatal, 1080 |
| Not a hot file, or a later version | Fatal, 1080 |
| Restart time not before the end of the run | Fatal, 1080 |
| Different grid, number of elements, links, layers, soils, vegetation types, sediment sizes or contaminants; different start date (mode 0) | Fatal, 1080 |
| Old file: a name (`cstore=`, `HRF=`, …) is not where it is expected, so the dimensions differ | Fatal, 1080 |
| Time in the header changed by hand, mode 0 | Fatal, 1080: use mode 2 (4.7) |
| Mode 2: no date, or a date outside the run | Fatal, 1080 |
| Mode 1, met files without dates, start date different from the first run | Warning, 1081: the files are read from their first record |
| Old file, earlier version, missing item, component on in only one of the two runs | Warning, 1081 |
| Different `TMAX`, `PALFA`, `PMAX`, soft start, output interval, or start of SY/CM | Warning, 1081 |
| Hotstart with SY, CM or MN before their commit (H6) | Fatal, 1082, interim |

1080–1082 are unused in the code and in the other plans. Changed parameter
values (soils, vegetation, calibration) are not detected. This is allowed, but
the result is then a different simulation; `docs/Hotstart.md` should say so.

### 4.7 Three modes

**Why editing the time no longer works.** Today's file holds only stores (water,
snow) and one time, so the time can be changed freely. An exact continuation
also needs values that belong to one moment of one run: next output times,
totals, step number, values of the previous step. If only the time is changed
from 504 h to 1 h, these still say 504 h. The mass balance, for example, would
then print nothing until 528 h and include the totals of the first run. The
uses therefore do not exclude each other, but they need different parts of the
same file.

The `:FR26` line gets a mode and, for mode 2, a date (year, month, day, hour,
minute, as in `:FR4`). Existing lines have neither and give mode 0.

| Mode | Purpose | Reads | The run starts | Totals (4.8) |
|:-----|:--------|:------|:---------------|:-------------|
| 0 (default) | Continue a run exactly | Everything | At the time of the dump | Continued |
| 1 | Initial state at the start of a run | Canopy storage, snow, water levels, ψ | At `:FR4` | From zero |
| 2 | Initial state at a given date within the input data | As mode 1 | At the date on the `:FR26` line | From zero |

`BHOTTI` selects the dump in all modes. In modes 1 and 2 its time is then
ignored, so no editing is needed. Output schedules start at the new time, and
the soft start is used if it is set.

**Which mode for a new date?**

| Input | How it is positioned | Mode 1 with a new `:FR4` | Mode 2 |
|:------|:---------------------|:-------------------------|:-------|
| Met files with dates; boundary series; fertiliser events | By date | Correct | Correct |
| Met files without dates | By number of records from `:FR4` | **Starts at the first record**: correct only if the file begins at the new date | Correct |
| Vegetation tables, visualisation plan | Days or hours since `:FR4` | Start again at 0 | Continue at the right place |

* **With dates everywhere,** both ways give the same simulation. In the
  prototype (Aire with sediment and contaminants, state of 100 h placed at
  11 January, 10 days), they agreed to about 10⁻¹¹ after the first step. Afterwards the
  rounding of the different clocks grew: evaporation 8·10⁻⁵ and ψ at most 0.01 m
  apart at the end.
* **Without dates,** only mode 2 is right, because `:FR4` must remain the date of
  the first record. It corresponds to today's editing of the time.
* **Little extra work.** Modes 1 and 2 share everything except the start of the
  clock. The files are positioned by the routines of 4.4.
* **Water in transit in the snow** (`TMELT`) has absolute times. They are shifted
  by the difference between the new time and the time of the dump. With today's
  editing this water leaves the pack much too late, or at once.
* **ψ is set before `VSIN`,** so that θ and *K* match it from the first step.
  Today *K* belongs to the original initial ψ.
* **SY, CM and MN** start from their input files in modes 1 and 2, as today, with
  a warning. Their stores are in the file, so using them (e.g. for a nitrate
  spin-up) can be added later.
* **Old files** can be used in all modes. With an edited time they also keep
  working in mode 0, because they contain nothing else that depends on it,
  except water in transit in the snow.

### 4.8 Totals of a restarted run

The mode decides: mode 0 continues the totals, modes 1 and 2 start them at zero.
A named constant in `mod_hotstart` can override this for all modes:

```fortran
INTEGER(KIND=I_P), PARAMETER :: TOTALS_BY_MODE = 0   !! Mode 0 continues the totals, modes 1 and 2 start at zero.
INTEGER(KIND=I_P), PARAMETER :: TOTALS_CONTINUE = 1  !! Always continue the totals of the file.
INTEGER(KIND=I_P), PARAMETER :: TOTALS_FROM_ZERO = 2 !! Always start at zero.
INTEGER(KIND=I_P), PARAMETER :: TOTALS_AFTER_HOTSTART = TOTALS_BY_MODE
```

* **When the override helps.** Input without dates is sometimes split into one
  file per period, and each run then has its own `:FR4`. Such a run needs mode 1,
  but may still have to continue the totals: `TOTALS_CONTINUE`.
* **Affected:** the cumulative water balance (`BALANC(7:12)`, `BALANC(19)`),
  `WBERR` and the 15 totals of `MNOUT`. If they start from zero, they are reset
  after reading.
* **Not affected:** storages, output schedules, and in mode 0 the averages of an
  output interval that was only partly finished at the dump.
* The file always contains the totals, so it does not depend on the flag.
* The test in section 8 needs continued totals in mode 0.

## 5. Consequences for the other plans

| Plan | Change |
|:-----|:-------|
| `refactor_analysis.md`, `time_restore(time, step)` | Becomes the state list of `mod_time_control`. The pending divisor stays private. The soft start is **not** switched off in mode 0 |
| `factor_of_two_refactor.md`, part 1 | The hot file additionally needs block position, block end and level. A restart then continues *within* its block, so the planned shorter first block is only needed in mode 2 |
| `factor_of_two_refactor.md`, part 2 | The pending divisor disappears; waiting time and last computed values are added. This closes the gap named in its section 3.7 |
| `factor_of_two_refactor.md`, numbering | It calls itself step 4 and the hotstart step 5. `work_plan_basis.md` has them the other way round |
| Snow F11 | Included here (4.3, item 1). F7 changes the snow list and the version, and converts older files |
| MN N13 | Included here, extended by `PFONE` and `NPL` |

**Order.** Keep the hotstart before the factor-of-two steps. That needs one
more format version, but the state lists and the restart test are then
available for the repeated steps.

**Needed first**, from step 3 of the work plan: F9, N1, N6 (= F2) and obs. 12.
Without N1, fertiliser events cannot be positioned exactly. Without the others,
old values and the 10 °C of the nitrate component have to be stored as well; the
prototype does this, and it works.

## 6. Work steps

One commit each. *Identical* is defined as in `refactor_analysis.md`, section 4,
and applies to all continuous runs. *Exact* means: restarted runs pass the test
in section 8.

| # | Commit | Gate |
|:--|:-------|:-----|
| 0 | In step 1 of the work plan: interim check 1082 for SY, CM and MN; fatal error if no record is late enough | Identical. `timestep-snow-hotstart-transit` has contaminants on and would stop; switch them off there |
| 1 | `TERPO1`: search step by step | Identical |
| 2 | Local `SAVE` variables become module variables; dump moves to the end of the loop; MN initialisation becomes a routine | Identical, except the hot file |
| 3 | `mod_state_store` with unit tests: all types and shapes, exact values, repeated values, wrong shape, missing item, incomplete dump | Unit tests; not used yet |
| 4 | Clock, ET, snow, VSS, OC: new file, sequence and checks; position the input files at every start; old files through `mod_hotstart` with warnings; dump times with the flag for the first step | Exact in state for models without SY, CM and MN. The committed old hot files run and warn |
| 5 | Water balance with the flag for the totals, output schedules, visualisation | Exact, including the text output. With `TOTALS_FROM_ZERO`: totals differ by a constant only |
| 6 | Sediment | Exact with SY; interim check removed for SY |
| 7 | Contaminants | Exact with CM |
| 8 | Nitrate | Exact with MN; code 1082 removed |
| 9 | Modes 1 and 2 | Water and snow at the start equal the file. On a model with dated input, mode 2 and mode 1 with a new `:FR4` agree to rounding after the first step |
| 10 | `docs/Hotstart.md`, user manual (`:FR26`), examples, `CHANGELOG.md` | – |

## 7. Effect on results

| Runs | Effect |
|:-----|:-------|
| Continuous | None in the examples. Step 1 changes a run if one step passes more than one uneven vegetation interval. Step 4 changes a run if a flux series has records before the start date (problem 14) or fertiliser events lie before it |
| Restarted, new file | Change, as intended: equal to the continuous run |
| Restarted, old file | Change slightly: rain and boundary inflow of the first step are correct. Not exact; warnings |

## 8. Verification and examples

New script `examples/check_hotstart.py`, for a model and a list of restart
times:

1. Run the model with dumps.
2. Restart it at each time.
3. Compare the final dumps, bit by bit.
4. Compare the text output of the restarted run with the end of the continuous
   output, byte by byte. The files with headers and counters (`pri`, `tim`,
   `cpr`, `spr`, `mn`) are excluded.

The script runs the pairs itself, so no new hot files have to be committed. Restart
times should include the soft start, a rain event, a pending reduction, and
for nitrate a time after the first fertiliser event.

| Example | Change |
|:--------|:-------|
| `dunsop-hot2`, `timestep-hotstart-ocflag-restart`, `timestep-snow-hotstart-transit` | Keep their old hot files as tests for old files: they run, warn, and are close to the continuous run |
| `dunsop-hot1`, `timestep-hotstart-ocflag-continuous`, `timestep-snow-hotstart-write` | Write the new file; exact restarts through `check_hotstart.py` |
| `timestep-hotstart-rain-restart` | Old file; the first step now gets the correct rain. Invert the check in `check_timestep_findings.py` |
| `timestep-hotstart-rain-restart-fatal` | Runs instead of stopping with 1025 |
| Readmes of `dunsop-hot1`, `timestep-hotstart-rain-continuous`, `timestep-hotstart-ocflag-continuous` and the three `-restart` models | They describe the dump after the first step and copy the *second* dump with `awk`; it is now the first. The committed old files can only be written again with an old executable, which the Readmes should say |
| New: small spin-up pair with dated input | Modes 1 and 2 |
| New: flux series with a record before the start date | Problem 14 |
| New: uneven vegetation table | Problem 5 |
| New: small model with an irrigation well, and one with a sluice that switches columns | Also needed by the factor-of-two plan |

New `output_should` directories for the changed examples need your go-ahead
(`AGENTS.md`).

## 9. What was tested

**Exact restarts** (final state bit-identical, no result line that is not in the
continuous output):

| Test | Models |
|:-----|:-------|
| Everything stored, one to three restart times each | `Cobres1D`, `Cobres`, `Slapton`, `Slapton-1D` and `-3D` nitrate, both Aire models, `dunsop`, `reservoir-ZQmodule-example`, `38014-100m-SurfaceErrors`, 4 `change-*` and 11 `timestep-snow-*` models |
| Pending reduction: dump at 255.78 h, step cut ÷100 | `timestep-hotstart-ocflag-continuous`. Without the flag, 43 state variables differ |
| Uneven vegetation table, dump at 2400 h | Variant of `Slapton-1D` nitrate |
| Only the proposed list stored (plus the input positions, see below) | 17 models, including all components, and the vegetation variant |
| Second restart from a restarted run | `Slapton-1D` nitrate, Aire (all options), `reservoir-ZQmodule-example` |
| Text file as in 4.2 with the proposed list only (numbers, repeats, search by name) | 7 models: `Cobres`, `Slapton`, `Slapton-3D` nitrate, Aire (all options), `dunsop`, `timestep-snow-nitrate-fullmet`, `timestep-hotstart-ocflag-continuous` |

* **Exceptions without effect:** working arrays of MN that are not on the list
  (e.g. `isimtf`, `calit`, `chum`). They hold old or uninitialised values; all
  stored variables and the output are identical.
* **One model cannot be exact today:** in `change-sy-boundary`, two *continuous*
  runs already differ with a different fill pattern of the memory, because
  `QSEDB` is never assigned.
* **A complete list needs a strict test.** The first reduced list lacked three CM
  variables (`QIO`, `RSZWLO`, `ZONEO`). The only sign was a difference of 10⁻¹⁴
  in the concentrations of `change-cm-history`.

**State at another date.** See 4.7: mode 2 against mode 1 with a new `:FR4`.

**Old files.** Mean deviation of the discharge from the continuous run, after the
first output interval:

| Model, restart | Unmodified executable | Old content, inputs positioned |
|:---------------|:----------------------|:-------------------------------|
| `Cobres`, 100 h / 300 h | 4·10⁻⁷ / 1·10⁻⁵ | 4·10⁻⁷ / 1·10⁻⁵ |
| `dunsop`, 24 h | 4·10⁻⁵ | 4·10⁻⁵ |
| `Slapton`, 100 h | 0 | 0 |
| `reservoir-ZQmodule-example`, 100 h | 1·10⁻⁴ | 0 |
| Aire simple, 100 h (7 daily values) | 0 | 0 |
| Aire with base inflow, 100 h | Stops, error 1025 | 6·10⁻⁵ |

0 means identical in the printed digits. The old content was taken from the
prototype's own file; the reader for the old format itself was not written.

**Not tested:**

* ifx (not installed here), and restarts with a file from another compiler;
* positioning flux series, head series and fertiliser events from the simulation
  time alone (4.4). The prototype used the stored time of the last record read;
  by the code, both give the same record. For the met files this was tested;
* the visualisation file and its schedule (code reading only);
* the `:FR26` input, the checks in 4.6, the flags for the totals and for the first
  dump, and the shift of `TMELT`. Modes 1 and 2 were only imitated with the
  prototype, for one model without snow;
* irrigation wells, sluices that switch columns, `LFB`, `LHB`, `LGB`, `OFB`,
  `OHB` series;
* the full `foston100m` run (time limit); only its first 258 h.

## 10. Risks

| Risk | Mitigation |
|:-----|:-----------|
| A state variable added later is not stored | `check_hotstart.py` as a regular test for one model per component |
| An untested input type is not positioned correctly | The two new examples; extend them by a boundary series of each kind |
| A crash during a dump leaves it incomplete | `end_dump` marker; the earlier dumps remain valid |
| Old files are used without noticing the missing state | Warnings in the PRI file and on the console, one per missing part |
| Uninitialised variables make a restart look wrong | Run the continuous model twice first; the known cases are bugs of their own (`QSEDB`) |
| Users edit the time in a new file, as documented today | Fatal error that points to mode 2; update `docs/Hotstart.md` |
| Result files of the first part are overwritten when a restart runs in the same folder, as today | State it in `docs/Hotstart.md`; use a second folder |

## 11. Alternatives not chosen

* **HDF5 file.** Tested with 6 models, also exact, 0.25 s per dump at most. Not
  editable without tools, and a crash while writing can make the whole file
  unreadable.
* **Add only the reduction flag and F11 to today's file.** Small, but problems
  2–5 and 7–13 remain, and the file still cannot be checked.
* **Dump all module variables.** Simple and exact in the prototype, but 3 to
  6 times larger, and it ties the file to the internal structure of the code.
* **Store file positions or read-ahead records.** Breaks with every change of
  the readers, and the position of a list-directed record is not portable.
* **Append to the existing output files.** See H7. A script that joins the text
  files of consecutive runs would do the same with less risk.
