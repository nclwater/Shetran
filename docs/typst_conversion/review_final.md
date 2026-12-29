# Final review of the four manuals

Independent review of the text (`docs/manual_*`), the PDFs of 2026-12-29 01:14 and `code_check.md`, against the source of V4.7.5 on `manual_to_typst`. All evidence comes from reading and searching the source; the program was not run. Line numbers of the source are those of the files in `src/`. Paths of the manuals are shortened: `theory/03` is `docs/manual_theory/chapters/03-*.typ`, `user/02/06` is `docs/manual_user/chapters/02-input-formats/06-*.typ`, and so on.

Result: 110 items checked in task A (18 boxes, 75 "agrees" entries, 17 possible errors). 34 findings: 9 errors, 25 minor.

## Task A: items checked

### 1. Warning boxes (18)

| Box | Compared with | Verdict |
|:--|:--|:--|
| theory/03:131 soil evaporation, transpiration | `ETmod.f90:567-651` | points 1 and 2 confirmed; **point 3 wrong for MODE 2** (F2) |
| theory/04:84 conveyance | `OCmod2.f90:868-887, 1028-1062, 1213-1228, 1422` | confirmed |
| theory/05:136 relative conductivity | `VSmod.f90:4867, 4891-4895` | confirmed |
| theory/05:173 channel side | `VSmod.f90:4104-4134` | confirmed |
| theory/05:233 free drainage | `VSmod.f90:2894-2911` | confirmed |
| theory/06:96 melting above 2 °C | `SMmod.f90:346-347` | confirmed |
| theory/06:177 snow depth not subtracted | `SMmod.f90:320, 357, 360` | confirmed; the user guide contradicts it (F18) |
| theory/07:28 bank elements | `ETmod.f90:691-707`, `FRmod.f90:5058-5069`, `run_sim.f90:281-287`, `VSmod.f90:4389-4399` | **point 1 wrong** (F1); point 2 incomplete (F10) |
| theory/08:207 limit of R* | `SYmod.f90:1368-1398` | confirmed (0.03 · 400^0.1 = 0.0546) |
| theory/09:248 plants | `is_cc.f90:47`, `plant_cc.f90:106`, no assignment in `src/` | confirmed |
| theory/09:406 fixed φ and D | `CMmod.f90:1815-1830, 2657-2674`; user lines CM57, CM59, CM61 | confirmed; the manuals agree |
| theory/10:266 soil temperature 12 °C | `MNmod.f90:663, 839-841, 5054-5065` | confirmed, but incomplete (F11) |
| theory/11:52 ZQ tables | `ZQmod.f90:341-368`, `OCmod2.f90:1200` | confirmed |
| user/02/14:66 ZQ tables | the same | confirmed; agrees with theory/11. The setup guide does not (F9) |
| setup/03:83 conductivity | `VSmod.f90:4891-4895` | confirmed |
| setup/04:128 head gradient | `VSmod.f90:585-587` | confirmed |
| setup/04:144 free drainage | `VSmod.f90:2906-2909` | confirmed |
| developer/04:150 `snow_dep` | `visualisation_interface_left.f90:935-938` (returns SD, in mm), unit "m" in `visualisation_interface_centre.f90:136` | confirmed |

### 2. Entries marked "agrees" (75 of 86)

Each was compared term by term: signs, factors, units and conditions.

| Items | Compared with | Verdict |
|:--|:--|:--|
| Chapter 2: order of the modules; timestep | `run_sim.f90:264-404`; `rest.f90:1079-1388` | confirmed (2) |
| 3.1; 3.4; 3.6 | `ETmod.f90:424-447, 465-530`; `FRmod.f90:5234` | confirmed (3) |
| 4.8, 4.9; 4.10; 4.11; 4.13–4.16; 4.17–4.19 | `OCmod2.f90:1032-1062, 1213-1229, 1422, 833-902, 1555-1603` | confirmed (5) |
| 5.3; 5.7; 5.9–5.11; 5.12; 5.13; 5.14; 5.16; 5.17; 5.18 | `VSmod.f90:4769-4844, 4115-4134, 5075-5117, 5214-5231, 4999-5010, 2894-2904, 516-582` | confirmed (9) |
| 6.3, 6.4; 6.5; 6.6; 6.7; 6.8; 6.10, 6.11; 6.13, 6.14; 6.15, 6.16; 6.17 | `SMmod.f90:363-427, 483` | confirmed (9) |
| 8.1, 8.2; 8.3; 8.4–8.8; 8.9; 8.10; 8.13; 8.14; 8.15, 8.17, 8.18; 8.16; 8.19; 8.20; 8.21; 8.22–8.25; 8.26; 8.27–8.36; 8.39–8.41; 8.45–8.49 | `SYmod.f90:404-518, 615-627, 745-758, 962-969, 1185-1294, 1607, 2781-2799, 3766-3803, 3905-3966, 4476-4498, 4632` | confirmed (17) |
| 8.37, 8.38 | `SYmod.f90:999-1009, 2796-2798` | equations confirmed; **definition of d_c wrong** (F13); line number incomplete (F33) |
| 8.42, 8.43; 8.44 | `SYmod.f90:2805-2809, 3150-3223` | confirmed (2); line numbers wrong (F33) |
| 9.15, 9.16; 9.17–9.20; 9.24–9.27 | `CMmod.f90:816-1031, 2924-2972, 3144-3206` | confirmed (3) |
| 9.21 | `CMmod.f90:1589-1590` | confirmed; place in the table wrong (F33) |
| 10.1, 10.2; 10.3, 10.5; 10.4; 10.6; 10.7; 10.8, 10.9; 10.10, 10.11; 10.13; 10.14; 10.15; 10.16; 10.17; 10.18–10.21; 10.22, 10.23; 10.24; 10.27, 10.28; 10.31; 10.32 | `MNmod.f90:260-300, 420-424, 931-939, 1004-1014, 1081-1097, 1245-1261, 2484-2503, 3008-3009, 3113-3122, 3275-3279, 3555-3559, 3739-3787, 4235-4318` | confirmed (18) |
| 10.25, 10.26 | `MNmod.f90:260, 269` | **not the same definition of K** (F12) |
| 10.29, 10.30 | `CMmod.f90:870-875` | 10.29 confirmed; **10.30 wrong** (F3) |
| Hotstart file; command line; snow depth in line BK | `FRmod.f90:1359-1372, 4171`, `run_sim.f90:375-384`, `getdirqq.f90:144-306` | confirmed (3); wrong line named for the hotstart (F19) |

The entry "Magnification of the map" was also looked at, but is not counted above: the value 20 is right, but it is in `visualisation_hdf5.f90:489, 881`, not in `visualisation_map.f90` (F33).

### 3. List "Possible errors in the code" (17)

| Entry | Verdict |
|:--|:--|
| `VSmod.f90:4891-4895` k_r overwritten | real. Addition: for the types 1 and 2 the derivative is not old but never calculated; it is only set for type 3 (4814) |
| `VSmod.f90:2906` type 8, type 5 | real |
| `VSmod.f90:4115` | real |
| `ETmod.f90:651` factor 0.5 | real as a fact; whether it is intended is not known |
| `MNmod.f90:839-841` TA = 10 °C | real, with a wider effect (F11) |
| `MNmod.f90:4194` growth table | real: `CDI(NV, …)` in place of the current type |
| `MNmod.f90:278, 3739` without θ | real |
| Q10M, Q10N undefined | real: they are checked (1838-1839) even if not read. Whether this causes harm depends on the undefined value |
| `CMmod.f90:1815, 2657` | real |
| `CMmod.f90:2081` (marked uncertain) | **real, but the explanation is wrong.** CCPBK has the dimensions (bank, cell) (`link_cc.f90:62`, filled in 1911-1917 for the current contaminant). The second index must be the cell NCETOP, not a contaminant; compare 1941-1942. It only matters with non-linear adsorption (RSWC ≠ 0) |
| `CMmod.f90:2030` (marked uncertain) | **real slip, at present without effect.** SUMS should be used, as in 1982 and 2000. But `SYmod.f90:3199-3201` sets GINFD and GINFS to the same value, so SUMD = SUMS. Uncertain: 2031 subtracts PB from FDUM, although FRET was called with a porosity of ONE |
| ISPLT, XXI | real |
| `SYmod.f90:1393` R* ≤ 400 | real |
| `SYmod.f90:528, 4668` empty | real; BALSED is called from `run_sim.f90:345` |
| `OCmod.f90:135` TDC, TFC | real; the declaration is at 149, the module variables at 72-73. Nothing reads the values (F17) |
| `ZQmod.f90` | real |
| `snow_dep` | real |

Missing from the list:

- `ETmod.f90:691` ETCHK2 is never called, so a non-zero RDL is not reported.
- `visualisation_interface_centre.f90:335`: the y coordinate of `centroid` uses `GRID_DY(ix)`; it should be `iy`. Wrong for grids with unequal row heights, and outside the rows of the grid where the column number exceeds NY.
- The effect of TA on snowmelt (F11).

## Task B: findings

### Errors

**F1. Error. theory/07:29.** "The root density that this needs (RDL) must be zero, otherwise the program stops." This is not so. ETCHK2 (`ETmod.f90:691-707`) is never called; its name occurs only in its own definition. RDL is read and printed (`FRmod.f90:5058-5069`) and not used. The user guide (line ET8) says correctly that RDL has no effect, so the manuals contradict each other. *Correction:* "The root density for this (RDL, line ET8) is read but has no effect." Remove ETCHK2 from the source line. Correct the row on Q_E in `code_check.md` too.

**F2. Error. theory/03:134.** "The actual evapotranspiration equals the potential value where the soil water potential is zero or positive." True for MODE 1 (`ETmod.f90:571-572`) and MODE 3 (611-612), not for MODE 2: there r_c takes the last value of the table (584-585) and equation 3.5 is used (603). The note on line ET16 in the user guide has it right. *Correction:* add "(MODE 1 and 3). With MODE 2 the last canopy resistance of the table is used."

**F3. Error. theory/10:259 (equation 10.30).** The factor θ is missing on the left side. Equation 9.16, of which it is the nitrate form, equation 10.29 and the program (`CMmod.f90:870-875`) all have it. `code_check.md` knows this under "Doubts", but marks the equation "agrees", and the reader is told nothing. *Correction:* write ∂/∂t[(1 − φ) θ R* n] and mention the correction in the source box.

**F4. Error. setup/02:143.** "The number of different land uses … is specified in line FR26." FR26 is the title of the hotstart line. The number of vegetation types NV is in FR29. *Correction:* FR29.

**F5. Error. setup/04:182.** The uniform snow depth is "entered in line SM6". SM6 holds the roughness, displacement and anemometer height; the depth UNIFSD is in SM8 (`FRmod.f90:5834, 5862`). *Correction:* SM8.

**F6. Error. setup/04:182.** The snow depth that varies in space is entered "(m)". The program uses mm without conversion (`FRmod.f90:5874`), and the user guide says mm (SM11). A depth in metres would be 1000 times too small. *Correction:* mm.

**F7. Error. setup/04:19.** For the MED file the rainfall is given as "rainfall during the interval (mm)". The file needs a rate in mm/h: PINP is read (`rest.f90:877, 968`) and multiplied by the time (1334, 1367) without division by the interval; only the PRD file is divided (643). The user guide (ME2) says mm/hr. The two agree only for hourly data. *Correction:* "rainfall rate (mm/h)".

**F8. Error. setup/04:164.** "The method [degree-day] needs a meteorological data file (MED)." It also works with PRD and EPD files and the files of maximum and minimum temperature (units 45 and 46; `rest.f90:850`). Section 5.4.2 of the same guide and section 2.14.1 of the user guide describe exactly this. *Correction:* "needs the air temperature, either from a MED file or from the files of maximum and minimum temperature (User Guide, section 2.14.1)".

**F9. Error. setup/08:129.** "Each day at the operation hour the column … is activated." The column changes when 24 − H hours of the day of the simulation have passed (`ZQmod.f90:341-368`); both other manuals warn of this. The guide that people follow to set up the file does not. *Correction:* add the sentence, or refer to the box in the user guide, section 2.14.3. Also say at line 131 that the discharge is −999 m³/s above the last row.

### Minor

**F10. theory/07:30; also theory/03:14, theory/01:31 and the text of chapter 5.** Evaporation from a dry channel bed is named as part of the boundary condition. For links the evaporation is limited to the water present (`run_sim.f90:286-287`), so it is zero for a dry bed. *Correction:* "with net rainfall as the boundary condition; there is no evaporation from a dry bed".

**F11. theory/10:266.** The box is incomplete. TA is the shared variable of `AL_D` (`CMmod.f90:655, 691, 696`), so the nitrate component also overwrites the air temperature that the snowmelt uses. With PRD and EPD files TA is calculated again in every timestep (`rest.f90:850`), without consequence. With a MED file it is only read once per interval (865), so in the further timesteps of an interval the snowmelt would see 10 °C. Found by reading, not by a run. *Correction:* one more sentence in the box, and in the list of possible errors.

**F12. theory/10:240 and table 10.2.** The manual has R = 1 + K, the program 1 + K/θ (`MNmod.f90:260, 269`). The table gives K = 20 and 60 together with input line MN30. A user who enters these values gets a retardation larger by 1/θ. `code_check.md` knows the difference, the reader does not. *Correction:* a sentence below equation 10.26: "In the input (MN30) K is multiplied by the water content: K_input = θ K."

**F13. theory/08:518.** d_c is "of all non-fine sediment". The program uses the whole active layer including fine sediment (`SYmod.f90:615-627, 999-1008`), and table A.1 of the same manual says "all size groups". *Correction:* "thickness of the active layer, all size groups".

**F14. theory/08:395.** Bank erosion is calculated for "the one with the largest outflow". The program takes the largest flow in either direction (`SYmod.f90:4636-4646`), as section 8.2.2.2 says for the hillslopes. *Correction:* "the largest flow into or out of the link".

**F15. theory/10:135.** With the minus sign in equation 10.12 and that in 10.7 leaching would increase the nitrate. Known in `code_check.md`, not said in the manual. The equation is not in the program. *Correction:* drop the minus sign in 10.12, or add a remark.

**F16. theory/10:215.** The text says for e_v^T that the program uses the factor for decomposition. The same is true of e_d^T (`MNmod.f90:3744`), but not said. Likewise e_n^ψ is the same function as e_o^ψ (1168-1177). *Correction:* add both.

**F17. user/02/04:40-41 (OC3a).** TDC and TFC are described as working. They are read into local variables that nothing uses (`OCmod.f90:149, 163`). *Correction:* "read in but has no effect in the current version", as for other variables.

**F18. user/02/06:35 (SM6a).** The locations of the stations are "required to allow for the effect of snowpack depth on the sampling of windspeed". The program does not do this (`SMmod.f90:320`), and IMET is only read and printed (`FRmod.f90:5842-5848`). *Correction:* "Read in but has no effect in the current version."

**F19. setup/07:123.** The hotstart is switched on in "line FR26". The user guide calls this line FR27; FR26 is its title. The listing below shows the title `:FR26`. Chapter 8 of the setup guide solves this with "line FR39, after the title FR37". *Correction:* "line FR27, after the title FR26".

**F20. setup/02:40.** "The grid can have up to 1000 squares in each direction." The format of FR35 allows 500 in the x direction (`FRmod.f90:5593`), as the user guide notes there. *Correction:* "up to 500 squares in the x and 1000 in the y direction". Table 1.1 of the user guide should have the same remark for NXEE.

**F21. setup/03:301.** For categories of roughness the lines OC1a, OC16 and OC19 are named. The values of the categories are in OC4, and CDRS = 0 is needed in OC3a. *Correction:* add OC3a and OC4.

**F22. setup/04:170, 177.** "Aerodynamic resistance" of the snowpack in SM6. The value is the aerodynamic roughness ZO in metres (user guide SM6; `FRmod.f90:5834, 5896`). A user could enter s/m. *Correction:* "aerodynamic roughness (m)".

**F23. setup/03:134.** Section B.1 is said to have plant area indices up to 0.9 for forests and leaf area indices from 1 to 4. The table has 1.0 and up to 6.0. Known in `code_check.md`, not corrected. *Correction:* use the values of the table.

**F24. setup/03:173.** CK "from 1.4 to 1.9 · 10⁻⁵" and CB "from 3.7 to 5.1". Table B.1 has only 1.4 · 10⁻⁵ and 5.1 (and 0 for bare ground). *Correction:* as F23.

**F25. setup/03:159.** The storage of grassland (0.007 to 0.026) and bracken (0.036 to 0.090) has no unit. After "0.1 to 2.0 mm" the reader takes it as mm. `code_check.md` suspects inches; not verified here. *Correction:* give the unit, or say that the report does not.

**F26. setup/09:68.** The mass balance is in `output_CATCHMENT_mb.txt`. The user guide (3.2.5) and the examples have `output_…_mass_balance.csv`. *Correction:* the present name.

**F27. user/02/09:46 (CM17).** "DBDI must not equal 2\*DBI". DBI is explained nowhere, neither in the manual nor in the reading of these lines in the program (which has DBS and DBDI). Perhaps DBS is meant; the bug itself was not found. *Correction:* ask the author, or say "2\*DBS" once confirmed.

**F28. user/02/13:95 and figure 2.3.** The figure "has been copied from an echo file" but shows `snow_dep` in mm. The program registers m (`visualisation_interface_centre.f90:136`), and the developer guide explains that the file says m. *Correction:* a remark at the figure that the file gives m, which is wrong.

**F29. user/02/04:59 (OC7).** "at all elements in model line NY" should be "model line IY".

**F30. user/01:325-326.** "A complete listing … may be found in a subdirectory 'helpmessages' … Note: this needs updating". An editor's note was left in the text, and the repository has no such folder. *Correction:* delete both sentences.

**F31. Titles.** The manuals refer to the *Setup Guide*, *Theory Manual* and *User Guide*. The title pages say "Setting up a Catchment Model", "Equations and Algorithms" and "User Guide and Data Input Manual". A reader with the PDFs cannot see which file is meant. *Correction:* put the short name on the title pages.

**F32. Layout, user guide page 16.** The note "† Note that overland boundary conditions …" below table 2.1 touches the grey band of FR37, which covers the lower edge of its letters. *Correction:* a vertical space after the note.

**F33. `code_check.md`, places.** 8.38 is at `SYmod.f90:2796-2798`; 8.43 at 3188-3190; 8.44 at about 3150-3223; 9.21 in COLMW, `CMmod.f90:1589-1590`, not in COLMSM; the magnification in `visualisation_hdf5.f90:489, 881`; the local TDC and TFC at `OCmod.f90:149`.

**F34. Layout, theory manual.** Lists of symbols are split so that a single row stays behind: pages 55 (z) and 58 (a). On page 13 the entry "u (Equation 3.4)" is broken over three lines in the narrow symbol column. *Correction:* keep at least two rows together; move "(Equation 3.4)" into the right column.

## What was looked at and found in order

- No unresolved references or "??" in the text of the four PDFs. Every input line named in a manual exists in the user guide (compared by script). That a line exists does not mean it is the right one: see F4, F5 and F19.
- The table of the constants and variables in the developer guide agrees with `visualisation_interface_centre.f90:119-170` in name, unit, extra dimension and "implemented".
- No words doubled by mistake (script).

## Not checked

- The program was not run, and no input or output file of the examples was compared with the text.
- 10 of the "agrees" entries: 4.1; 5.1; 5.2; 5.4; 5.5; the other flows of chapter 7; 9.22 and 9.23, 9.28–9.30, the input lines as a whole, and the groups and codes of the HDF5 file.
- The input lines of the user guide were read, but only those named above were compared with the READ statements.
- The original reports and papers; literature values; the web links and videos; SHETRAN-Prepare and the GUI, which are not in the repository. The weir coefficients in setup/04:66 (6, 10 and 50 for 1, 50 and 100 km²) rise strangely, but were not compared with the report.
- The rendered pages were looked at as overviews of ten pages each, and only a few at a larger size. Small faults of layout can have been missed. The title pages carry the mark `d682b30-dirty`: they were built just before the commit 6f7e6df.

## Second look

Checked against the uncommitted corrections and the PDFs of 2026-12-29 01:23. By reading only; the program was not run. Nothing else was changed.

### Corrections of F1 to F34

All corrections agree with the source code, and none of them introduced a new error. F27 is still open. The pages concerned and both title pages were looked at; the lists of symbols that are kept together leave no large gaps in the theory manual. Two small remarks:

- theory/07:29: the source line of the box does not name `run_sim.f90` (lines 286-287), where the evaporation from the channel is limited to the water present.
- setup/08:130: "after the start of each day" means each day *of the simulation*, as the box in the User Guide says. It matters if a simulation does not start at midnight.

### New findings

**S1 (error). Spring water does not arrive anywhere.** `VSmod.f90:3870` stores the target element (NVSSPT) and `VSSPR` takes the discharge out of the cell (QVSSPR). Neither is used again, except for the restart and result files (`FRmod.f90:3258, 3573`; search through all of `src`). For wells the water is added (`ETmod.f90:825`, `run_sim.f90:289`); for springs there is no such statement. The water is lost, whatever the target. Places: setup/04:81, user/02/05:237 (note of VS13a: only for NVSSPT ≤ 0), theory/05:33 and 211 ("into a stream channel"). *Correction:* a warning box in theory 5.4.7 and setup 4.3.2, the note of VS13a, and an entry under the possible errors in `code_check.md`.

**S2 (error). setup/04:74.** "The number of wells is specified in line VS11". VS11 has the number of well *categories* (NVSWL); the number of wells is NW in line VS12 (`VSmod.f90:3828, 3841`). *Correction:* "The number of well categories is specified in line VS11 and the number of wells in line VS12"; line VS12a also contains the category.

**S3 (error). setup/03, section 3.4.** The Averjanov function is recommended, and the box says that other values of n "have no effect". Choosing it (IVSFLG = 4 in VS05) stops the program: "Unfinished code for soil properties type 4" (`VSmod.f90:4820-4822`). The User Guide says so. *Correction:* add to the box "The option for the Averjanov function (IVSFLG = 4) stops the program".

**S4 (minor). setup/02:168.** The distribution of soils and geology is not in VS08, which has only the numbers of categories and elements, but in VS08a to VS08d. *Correction:* "in lines VS08 to VS08d".

**S5 (minor). setup/02:105.** "The element numbers start with the river links, followed by the grid elements." With bank elements, the banks come between the two (User Guide 3.3, "Element numbers"). *Correction:* "followed by the banks, if there are any, and the grid elements".

**S6 (minor). setup/04:116.** "For each category the number of layers … in VS16a". VS16a and VS16b are needed only for categories that apply to selected layers; their number is in VS16. Without them the condition applies to all layers (`VSmod.f90:518-520, 563-565`). *Correction:* say so.

**S7 (minor). setup/02:40.** FR9 and FR11 contain the distances between the nodes, from which the program calculates the grid sizes. *Correction:* "The distances between the grid nodes".

**S8 (possible code error, for `code_check.md`). `VSmod.f90:578` (VSBC, lateral head).** The derivative has `+ KDUM*AOL`; from `Q = K (H − z − ψ) A/L` it must be `−`, as in VSSAI (4128) and VSLOWR (2904). The flow itself is right, so this should affect only the convergence.

**S9 (possible code error, uncertain). `CMmod.f90:1911, 2620`.** Water that rises through the channel bed gets the concentration of cell 1 of the bank column. If the column begins higher, that is the value at the lower boundary (1232-1236). Equation 9.30 only says c, so it is not clear what is meant.

### Entries of `code_check.md` checked now

| Entry | Result |
|:--|:--|
| 3.2, 3.3 | confirmed: γ, λ and c_p are constants (`ETmod.f90:88-91`); 3.3 is a definition |
| 3.7 | confirmed: not in the program |
| 4.1 | confirmed (`OCmod.f90:531-585`): storage, rain, evaporation, exchange with the ground, bank flows, four faces |
| 5.1, 5.2 | confirmed (`VSmod.f90:680-886, 2694-2808`) |
| 5.4 | sinks confirmed; what happens to the spring water is missing: S1 |
| 5.5 | confirmed for the three types of INITYP (`VSmod.f90:2517-2572`) |
| 7, other flows | confirmed: bed and side flows (`VSmod.f90:4599-4626`) |
| 9.1–9.14 | derivation; the terms were compared in the form of 9.15 to 9.30 |
| 9.22, 9.23 | confirmed (`CMmod.f90:1003-1018, 943-999`) |
| 9.28–9.30 | confirmed term by term (`CMmod.f90:2502-2626`), except S9. The sediment dispersion q_D and the dispersion along the channel are zero (2336, 2364), as section 9.5.1 says for dispersion |
| 10.12 | confirmed: not in the program |

The other entries of chapters 3, 7, 8, 9 and 10 were already checked in the first review.

### Input lines named in the setup manual

Every sentence was compared with the description of the line in the User Guide; the VS lines from VS03 on also with VSREAD. All fit except S2 and S4 to S7.

### Not checked

- S1, S3, S8 and S9 by a run.
- The FR, ET, OC, SM and SY lines against their READ statements, except where named; F27.
- The original publications, so also the two printing errors of chapter 10 and the definition of K_NH4 there.
- Developer guide pages, and pages of the other manuals without corrections, at normal size.
