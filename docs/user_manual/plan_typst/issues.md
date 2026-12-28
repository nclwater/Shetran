# Text issues in the manual

Found while planning; the list is not complete. Add to it during step 3, and act on it in step 6.
Tick an item when it is corrected in the Typst source.

## Fix (clear-cut)

- [x] 1.1 and captions 3.1, 3.2: `shegrpah.h5` → `shegraph.h5`.
- [x] 1.2: the example uses `--wait-on-error`; the program takes `-wait-on-error` (`src/Shetran.f90:23`).
- [x] 1.2: "progam directory" → "program directory".
- [x] 1.6: `visulisation_plan.txt` → `visualisation_plan.txt`.
- [x] 2.2, FR21: format `(4F7.0,0L7)` → `(4F7.0,L7)`, and `BSOFT` is missing from the item list
      (`src/frame/FRmod.f90:5453`).
- [x] Figure 2.1: the vertical spacings are labelled `DXIN`; FR11 calls them `DYIN`. Correct when redrawing.
- [x] 2.2, FR7b: closing bracket missing after "see line FR25".
- [x] 2.2, FR21 note: "the enable the system" → "to enable the system".
- [x] 2.2, FR50: `(NVC,J,IY)` → `(NVC(J,IY)`. FR53: stray full stop before "Simulated".
- [x] 2.8, SY21: closing bracket missing.
- [x] 2.8, SY12: `FRCRIT` → `FPCRIT`, as in the notes and `SYmod.f90`.
- [x] 2.8 notes: stray `)` before ρ in RHOSO; "largesr", "appropriatness", "initilization", "representating".
- [x] 2.11, Table 2.2: bottom head boundary `NVSBG` → `NVSBH` (`VSmod.f90:183`).
- [x] 2.12.1, MN14: format `I` → `F`; the value is read as a real number (`MNmod.f90:4506`).
- [x] 3.1: "see section 2.12" for the visualisation plan → section 2.13.
- [x] 3.2: "three parent directories", but four are listed.
- [x] Appendix A: "defintions", "identifer", "subscipt".
- [x] 2.3, ET14: "specified on record ET" → `ET8`, where CSTCAP is read.
- [x] 2.4, OC21, OC27: "polynominal" → "polynomial".
- [x] 2.5.1, VS03: "from from the VS". VS04: item list `NSZMAX` → `VSZMAX`. VS05: "Sprecific".
      VS08: "defintions". VS16b: "fir each".
- [x] 2.5.1, VS12a note: "the water from the spring" → "from the well".
- [x] 2.5.1, VS13a: the item list `IEL,NVSWLC,IWT` is copied from VS12a; the description has `NVSSPT`.
- [x] 2.7, BK10: closing bracket missing in the format.
- [x] 2.9: `NINIT` → `NINT`, the Fortran function named in the same sentences.
- [x] 2.11: "six types of boundary data files", but Table 2.2 lists eight.
- [x] 2.12.1, MN13, MN14: units without superscripts.
- [x] 2.13, Table 2.5: "when a variables with" (twice).
- [x] 3.1: "INITYP in VS03: in the vsd file": stray colon. 3.3: `soil_type` → `soil_typ`, as in Figure 2.3.
- [x] 3.4: "HDView", "looking a small set", "Further dataset".
- [x] Appendix A: "Analygous"; the item list of format FG names the array `IG`.
- [x] Appendix A, format FA, component c: "only if NCAT=0" → NCAT>0 (`ALALLF` in `mod_load_filedata.f90`).
- [x] 2.5.2: `ZVSPSL` "surface element" → "surface elevation" (`VSmod.f90:2526`, `AL_C.F90:154`).
- [x] Appendix B: "size group I" → i, as in the formula.

## Decide (user / Steve Birkinshaw)

- [x] Version: `CMakeLists.txt` raised to 4.7.5.0, as approved.
- [ ] Should the title page name authors, Newcastle University or a licence? The Word file does not.
- [x] The rundata table lists a weir file (`ZQD`) and 1.3 lists the ZQ reservoir module, but no section
      describes the file format. `docs/module_docs/ZQ module.md` could be the basis. Short description added in 2.14, marked "To be done".
- [x] 2.2, FR21: the manual says `PMAX` and `PALFA` are hardcoded and the file's values ignored. The code reads
      them (`FRmod.f90:5453`) and uses them in the timestep control (`rest.f90:1127`, `1340`); the lines that
      would overwrite them are commented out. Which is intended?
- [x] 2.2, FR22–FR23 are read only if `IAOUT` = 2 (`FRmod.f90`, after FR21). The manual does not say so.
- [x] 2.2, FR33: the item list has `IDLYR`, the description `IDUM`. FR47: the list has `NRAIN`, the
      description `NRAINC`.
- [x] 2.2, FR35: "limited to 72 elements in the x direction", while Table 1.1 gives 1000 and the
      code reads this array with `500I1` (`FRmod.f90:5593`). What is the real limit?
- [x] 2.8, SY32: porosity has format `I`; the code reads it into the real array `PBSED`
      (`SYmod.f90:4201`). Probably `F`.
- [x] 2.12.1, MN42 has no format; the code uses the same reader as MNFC32 (`ALALLF`). Probably `FC`.
- [x] 2.12.2, MNFC32, 41 and 42 have format `I`, but the code reads them with `ALALLF`. Probably `FC`.
- [x] 2.3: `BMETDATES` has no line code or format. Where exactly does it go in the file?
- [ ] 1.6.6: "Note: this needs updating" about the `helpmessages` folder. The repository has no such folder
      (`src/util/mod_error.f90:493`). Remove the sentence?
- [ ] 2.9, CM17: a known bug is described, and the text mixes `DBDI` and `DBI`. Is it still there?
- [ ] 3.1: links to HDFView differ between 1.1 and 3.1, and the second may be out of date.
- [x] 2.3, ET18: refers to `DDZ(I,L)` in "the UZ data file (line UZ21)", which no longer exists. VS08a?
- [ ] 2.9, CM51: the symbol `kd#1` looks like a lost special character.
- [ ] Two texts are red in the Word file, now black: `BMETDATES` with its description (2.3, ET2) and the unit
      "m/s" of the bottom flow boundary (Table 2.2). Marks for something unfinished, or just recent changes?

Ticked items above were settled by the code; see `code_check.md`, which also lists new questions.
