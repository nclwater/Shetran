# When the snow defects entered the code

This file dates each issue in [`analysis.md`](analysis.md) using the git
history.

## Method

* The history starts with commit `3f71f57` (2019-11-28, "Initial commit").
  This is SHETRAN 4.4.5 (banner in `sv4/code/sglobal.f90`; tag `v4.4.5` is
  on `8c65980` the next day). "Before git" means the logic is already in that
  first commit.
* For each issue, the logic in the first commit (`sv4/code/rest.f90`,
  `SMmod.f90`, `FRmod.f90`, `ETmod.f90`, `VSmod.f90`) was compared with the
  current source. If it was missing or different, the commit that
  introduced it was found with `git log -S`/`-G` and by checking each
  release tag.
* "Version" is the first release tag that contains the commit.
* This is code reading only. No old version was built or run.
* Dates from the in-code history comments are given as context. They are not
  part of the git record.

## Summary

| # | Issue | Introduced | Commit | Version |
|:--|:------|:-----------|:-------|:--------|
| 1 | No temperature files in `BMETAL` mode: `TA` = 0 °C | In git | `937175f` (2026-03-19) | V4.5.3 |
| 2 | Nitrate sets `TA` to 10 °C | Entered git with the nitrate component; the code is from 2001 | `937175f` (2026-03-19) | V4.5.3 |
| 3 | Energy-budget thin-pack limiter adds heat per step | Before git | – | – |
| 4 | Fixed slug store, run stops when it is full | Before git (limit 50). Raised to 200, then to 400 | `8810235`, `f0c1068` | V4.5.1, V4.5.3 |
| 5 | Slug routing delay replaced by the step | Before git | – | – |
| 6 | Water in transit missing from the mass balance | Before git | – | – |
| 7 | Snow cap catchment-wide, fixed at 0.5 h | Before git | – | – |
| 8 | Snow cap tests the previous step's `TA` | Before git | – | – |
| 9 | Full-met mode uses the step-end `TA` | Before git | – | – |
| 10 | Stranded slugs; released slugs removed by position | Before git | – | – |
| 11 | `SMET` path leaves `PNET`, `DRAIN` and `ERUZ` from earlier calls | Before git | – | – |
| 12 | Energy budget divides by `U²`; no wind, radiation or humidity in `BMETAL` mode | Before git | – | – |
| 13 | Hotstart reads the slug arrays before they are allocated | Before git | – | – |
| 14 | Energy-budget vapour flux: hPa/Pa units, `ESAT` fit negative below −7 °C, snow evaporation not in the balance | Before git | – | – |
| – | `TA` = 10 °C after the end of the MED file | Before git | – | – |

Only issue 1 was introduced in git. Issue 2 is old code that reached the
repository in V4.5.3. The limit in issue 4 was raised twice; the defect
itself is older.

## Details

### Issue 1: no temperature files in `BMETAL` mode

**Introduced in `937175f` (V4.5.3, 2026-03-19, "Added dates and new
examples").**

Before this commit, the TAH/TAL read was written with `GOTO`s:

```fortran
 286    if (ista) then
         READ (TAH, *, END = 385) (tahigh (I), I = 1, NM)
         goto 386
         endif
  385    do i=1,nm
           tahigh(i) = 10.0
         enddo
```

Without TAH/TAL files (`ISTA` false), control fell through to label 385. So
every new PE record set `TAHIGH` = `TALOW` = 10 °C, and `TA` was 10 °C. The
commit rewrote this as `if (ista) then … if (ios<0) tahigh(1:nm) = 10.0 …
endif`. That keeps the 10 °C fallback at the end of the file but drops it
when there is no file at all. `TAHIGH`/`TALOW` are then never set and stay at
0, so `TA` = 0 °C.

So V4.5.3 changed the symptom:

* **Up to V4.5.2:** `TA` = 10 °C for the whole run. No snow can build up, and
  an initial pack melts at 10 °C. The snow component is in effect switched
  off. This is also silent, but it does far less harm.
* **From V4.5.3:** `TA` = 0 °C. All precipitation stays as snow and ET stops
  (Aire: discharge −52 %).

The parts that make the defect possible are older than git:

* nothing checks that snow has a temperature source;
* `TAHIGH`/`TALOW` are locals without `SAVE`;
* TAH/TAL themselves came in 2015 (CHANGELOG entry `130215`, "Add spatially
  distributed temperature").

### Issue 2: nitrate overwrites `TA`

**Entered git in `937175f` (V4.5.3, 2026-03-19).** It came in with
`MNmod.f90` and the `CALL MNCONT` in `CMmod.f90`. Neither exists in any
earlier commit. The CHANGELOG entry `071025` (7 Oct 2025) reads "Add nitrate
component - new version called 4.5.3".

The overwrite itself is older code. In V4.5.3 it reads:

```fortran
    ! temp code	(sb 1/3/01)
    do i = 1,nv
	    ta(i) = 10.0
    enddo
```

So it was written in 2001, outside git, as a temporary measure.

Commit `e0aef0b` (V4.7.2, 2026-08-22) added a second copy in `MNINITIALISE`
(`MNmod.f90:663`) when it moved the allocation there. The only extra effect
is that the first `TMSTEP` already sees 10 °C.

### Issue 4: the slug store

**The fixed store with a hard stop is older than git.** In the first commit
the limit is `max_no_snowmelt_slugs = 50`, and an overflow ends with a plain
`STOP`.

The limit was raised twice:

| Commit | Date | Change | First release |
|:-------|:-----|:-------|:--------------|
| `8810235` | 2022-07-01 | 50 → 200 (`src/parameters/sglobal.f90`) | V4.5.1 |
| `1d98472` | 2022-09-23 | 50 → 200 in the `Linux/` copy | V4.5.2 |
| `f0c1068` | 2023-06-28 | 200 → 400 | V4.5.3 |
| `118309c` | 2023-08-17 | 200 → 400 in the `Linux/` copy | V4.5.3 |

The critical step is `T`/limit, where `T` is the slug travel time. For a 1 m
pack it was 157 s with 50 slugs, 39 s with 200, and is 20 s with 400. So
up to V4.5.0 a run stopped much more easily than the measurements in
`analysis.md` suggest.

### Issues 3, 5–14 and the side observations: before git

In each case the logic in the first commit `3f71f57` is the same as now.
Later commits only reformatted it: removing the `GOTO`s (`632f254`), replacing `STOP` with an
error exit, and renaming or moving files. The in-code
history comments give these origins:

| Issue | In-code origin |
|:------|:---------------|
| 3, thin-pack limiter | "Fix incorporated to stop excessive energy fluxes in/out of thin snowpacks. SPA, 05/11/92." |
| 5, 10, slug routing and `SMIN` | No dated comment. The `SMIN` notes are from 1992 ("addition by spa, 17/11/92") |
| 6, mass balance | No dated comment. `FRMB` header: "SHETRAN/FR/FRMB/4.1" |
| 7, 8, snow cap | `TMSTEP` history: "GP 960717 4.0 Constrain UZNEXT.le.TSNOW" (SHETRAN 4.0, 1996). The cap has been evaluated before `METIN` since then |
| 9, full-met `TA` | `METIN`: "GP 29/9/92" on the `IF (IFLAG.EQ.2) RETURN` |
| 10, removal by position | No dated comment. The first commit shifts the store by `NCC` (`DO 13 … KKK = KL + NCC`), as now |
| 11, `SMET` path | No dated comment. The first commit's `SMET` tail zeroes `ERZ`…`PE` and `S(1:NRD)` but not `PNET`, `DRAIN` or `ERUZ`, and `ETIN` skips `ET` with `IF (NSMT.EQ.0.AND.(BEXSM)) GOTO 10`. The VSS sink already uses `ERUZ` |
| 12, `U²` in the Richardson number | "EFFDEP … removed from calculation of DN … SPA, 05/11/92". `U` is read only from the MED file in the first commit too |
| 13, hotstart read | No dated comment. In the first commit `FRINIT` already reads `SMELT`/`TMELT`, and `initialise_smmod` is already called only from `SMIN`. The defect probably came with the change from fixed-size to allocatable arrays, which predates git |
| 14, vapour-pressure units, `ESAT` polynomial | No dated comment. Same code in the first commit |
| `TA` = 10 °C at the end of the MED file | No dated comment. Same code in the first commit |
