# Check against the code

Reference: V4.7.5 on the branch `manual_to_typst`. Result: **agrees**, **differs** (with file and line), or **not found**.
"Box" means that the manual has a warning box. Doubts about the sources themselves are listed at the end.

## Theory manual

### Chapter 6, Snowmelt

| Item | Result | Evidence |
|:--|:--|:--|
| 6.1, 6.2 degree-day melt | **differs**, box | `SMmod.f90:346-347`: `USM = ddf*(TA - 2)*dtuz`, zero below 2 °C; report: 0 °C |

## Doubts and corrections in the sources

| Source | Place | Remark |
|:--|:--|:--|
| Water flow | 6.4.1 | Equation number 6.1 used twice; the second is now 6.2 |
| Water flow | 6.4.2 | "the temperature T, is not known" read as T_s, as in equations 6.5 and 6.6 |
| Water flow | 6.4.3 | Reference to "Eq. 7.13" read as 6.13 |
| Water flow | references | Anderson (1968): "431, 19-37" corrected to volume 4, number 1 |
| Water flow | 2.6 | A line with only "**** ." left out |
| Water flow | 3.2 | Equation 3.5: the image does not show clearly whether R_n or R_a; read as R_n as in 3.1. "anaerobis point" read as anaerobiosis point |
| Water flow | fig. 3.4 | Label "E_aE_t" shown as E_a |
| Water flow | 4.2 | "h,," and "Q;" read as h_o and Q_i; h_0 and h_o are the same quantity, now always h_o; "a is a weighting coefficient" read as α |
| Water flow | 4.3 | The text mentions figure 4.3 (d) and (e), which the report does not have; the text now refers to (a) to (c) only |
| Water flow | fig. 5.2 | Curves read off the printed figure |
| Water flow | 5.4.7 | Equation 5.13 is missing in the PDF ("Install Equation Editor"). Taken from `VSSPR` (`VSmod.f90`) and divided by the cell volume |
| Water flow | 5.4.9 | Equation 5.18: "Δh" read as ∇h |
| Water flow | 6.2.2 | Reference to section 3.3.1, which does not exist, read as 3.3 |
| Water flow | 7 | Reference to "Fig. 9.1" read as 7.1 |
| Sediment | 2.6.1 | "carrying capacity (see Section 2.4)" is in section 2.5; reference changed |
| Sediment | 3.8.2 c | Infiltration "(see Section 3.5)" is in section 3.6; reference changed |
| Sediment | 5 | Units in the list of symbols corrected: c_i and c_df "m m⁻¹" (volume ratios), D_gra "m" and m_i "m" (dimensionless), d'_c,i "-" (m), G_eff,i "-" (m³ s⁻¹) |
| Sediment | 3.6 | Text has FBETA_i, equation 42 FBETA_f; now always FBETA_f. FBICRIT is FBIC in the user manual, δ_0 is DCBEDO |
| Sediment | 6 | Ariathurai and Arulanandan (1978) appeared in the journal of the ASCE, not "Am. Soc. Agric. Engrs."; Wicks and Bathurst "in press" is now J. Hydrology 175 (1996); report number "PHW-141" is PNW-141 |
| Contaminants | 16.2.3 | Equations 5 and 7 and the text have a handwritten correction from sθ and K_dθ to s/θ and K_d/θ; the corrected form is used. It agrees with equation 17 |
| Contaminants | eq. 28 | The symbol for bank erosion in the integral looks like ν; read as the rate of erosion υ of the symbol list |
| Contaminants | 16.6 | Purnama and Bathurst (1991): "NSS/R233, 136 pp." here, NSS/R232 in the sediment report with the same title and number of pages; R232 used |
| Nitrate | eq. 7, 12 | Leaching has a minus sign in both equations, so that it would increase nitrate. Kept as printed; only needed when NITS is used alone |
| Nitrate | eq. 30 | θ is missing on the left side, compared with equation 29 and with equation 9.16 of the contaminant component. Kept as printed |
| Nitrate | tables 1, 3, 4 | Unit of time is given as day⁻¹; now day |
| Nitrate | 3.2 | Potential plant uptake "20/(1 + 19 e^(−0.12 t)) g N m⁻³ day⁻¹": only its derivative gives the 0.11 and 0.6 of the text, so the formula is the accumulated demand in g N m⁻³. Text written accordingly |
| Nitrate | 3.1 | Initial nitrate is 10 g N m⁻³ in the text, but figures 5b and 6b start at 8. Text value used |
| Nitrate | References | Vanclooster et al. (1995): fourth author is Feyen, not Christiaens (checked in library catalogues); Hutson is J. L., Molina J. A. E., Larson not Larsen; Nielsen and Svendsen in Hansen et al. (1990) |
| Plant uptake | formula document | Equation has F_t, table has F_r (fraction of roots); F_r used |
| Plant uptake | formula document | Density ρ is described as read from a file in kg m⁻². The code has the fixed values RHOPL = 500 and DELONE = 0.5 (`plant_cc.f90`), and L_max is fixed at 2 (`MNmod.f90`). Check in step 6 |
| Data Requirements | 2.1.3 | "A maximum of 72 elements in the x direction": check the array sizes of the present version |
| Data Requirements | several | Programs named as available (Saxton equation, fit of van Genuchten parameters, Blaney-Criddle, stage/discharge, `met2fullshe.f`, `met2she.f`, RAINSIM, SHEGRAPH) are not in this repository. SHEGRAPH and the PPD file: check whether they still exist |
| Data Requirements | 3.2.2 | Limit between silt and sand given as 0.05 mm of the British Standards Institution; figure in appendix A has 0.06 mm |
| Data Requirements | 3.6.3 | Says PLAI is 0.9 for forests and CLAI at most 4; the library in appendix B has 1.0 and 6.0 |
| Data Requirements | 3.7.3 | Values for grassland (0.007 to 0.026) and bracken (0.036 to 0.090) have no unit; probably inches |
| Data Requirements | 3.8.3 | Rutter k "1.4e-5 to 1.9e-5" and b "3.7 to 5.1": the library in appendix B has only 1.4e-5 and 5.1 |
| Data Requirements | 3.2.3, 3.4.3 | Refers to 2.2.7 and 2.2.8, which do not exist; 2.7 and 2.8 are meant |
| Data Requirements | 8 | Refers to "Section 10" and "Section 11" for the breakpoint format, which the report does not contain; now refers to the user manual |
| Data Requirements | 8.5 | Flow at the base: number 7 in VS17, the same as for the head, and the file BHB. Probably number 6 and file BFB. Check in the code |
| Data Requirements | 9.1.1 | Snow below 0 °C, melting above 0 °C: check against the code (see degree-day threshold of 2 °C) |
| Data Requirements | 3.10.1 | Potential and reference crop evaporation are called PE and E_rc; the ratio in the user manual is Ea/Ep |
| Data Requirements | App. A | Line between loam and clay loam classes is drawn at 19 % clay; the British classification has 18 %. Drawn as in the report |
| Data Requirements | App. B2 | Urban, 0.2 m: "03" is 0.3 (sum is then 1) |
| Data Requirements | App. C3 | Page "4.150" of Shuttleworth (1993) is 4.15; E_o and E_p both stand for potential evaporation, now E_p |
| Data Requirements | References | Names corrected: Klaassen, Tarboton, Mualem (title "macroscopic"), Beven, Russell, O'Donnell, Neyman-Scott, Campbell |
| Reservoir guide | User Guide 2, 3 | Elevations "in FR37" and links "in OC35/OC37, FR35": these are the title lines used in the files. The user manual calls the data lines FR39, OC36, FR35b and FR35d. Both now named |
| Reservoir guide | User Guide 5 | Text says the abstraction is at element 241, the example file has 247; 247 used |
| Reservoir guide | example of step 1 | `TIMES^9` for daily output: check with the visualisation plan of the example |
| Reservoir guide | "Used as the flow between the two channel links" | The text speaks of the lake level, the code uses the water level in the upstream link; check in step 6 |
| Standard Version | 1 to 4 | Program names (`sv4.4.5x64.exe`), folders ("standard version") and the link to the V4 User Guide are outdated; left out |
| Standard Version | 4 | "The window disappears", "press Enter to continue" and starting from the command prompt: check with the present program |
| Easy Setup | 4 | Soil category 3 has the aquifer soil 4 in the guide, soil 2 in the present library file. Present file used |
| Easy Setup | library file | SHETRAN-Prepare is not in this repository. Tags and defaults are taken from the comments of the example library file |
| Easy Setup | 5 | `start.exe` and "a few minutes": check whether `start.exe` is still distributed |
| Sediment and Snow | 5 | Lists the file with the maximum temperature twice; the second is the minimum |
| Sediment and Snow | 5 | "Average temperature from the mean of min and max": check in the code. Degree-day factor in mm s⁻¹ °C⁻¹: of water or of snow (see Data Requirements 9)? |
| Shetran Outputs | file names | `_mb.txt`, `_log.txt` and `.txt` for the discharges; the present example writes `_mass_balance.csv`, `info_NAME_SHETRAN_log.txt` and `.csv`. Column layout and date format have changed too (header line, ISO date); check all listings of section 3.2 |
| Shetran Outputs | 3 | Timestep of the discharge "FR52": title line in the file; the user manual calls the data line FR53 |
| HDF5 Outputs | 1 | "Each grid square 20 grid points, channels 4, gaps 2": check in `visualisation_map.f90` |
| HDF5 Outputs | Phreatic depth | "Values at the first time are all zero": check |
| Hotstart | file contents | Compare the list with the `WRITE` statement of the present code; order, titles and additional variables may have changed. "Similar but not identical": check, as the hotstart was corrected since |
| Good simulation | step 3 | `output_CATCHMENT_mb.txt`: now `_mass_balance.csv`, name set in the rundata file |
| GUI Userguide | FAQ | Signs: water positive to the north and east; sediment positive out of the grid square. Check for the HDF5 output |
| GUI Userguide | FAQ | "Flow from a grid square is from the west … into the grid square": wording corrected |
| GUI worked example | Part 2 | Mass balance file is called `outut\pej2-mb.txt`; means the file of project gg2 |
| GUI worked example | Figure 10.1 | The map of the upper Eden seems to come from a publication of the CHASM project ("Fig. 1"). The source is not named: ask Steve Birkinshaw whether it may be used |
| format_hdf5 | 5, 10 | "Time is the first stored axis", dimension 1. Read with h5py or HDFView the order is the reverse: row, column, element type, layer, extra, time (example `Aire_at_Kildwick_Bridge-AllOptions-withdates`). `element nos.` is then N by 2. Correct in developer, 4.3 |
| format_hdf5 | 3.1 | `centroid`: the FORD page mentions a wrong unit of `snow_dep` and wrong indexing of the y centroid; look at these |
| Nitrate Component | interface | Document says MNCONT is called from the start; now `MNINITIALISE` the first time. Written accordingly |
| Developer manual | FORD pages | Names of modules are those of the present branch. They change with the planned renaming (`docs/rename/`) |
| `ford_project.md` | header | Version 4.6.4; the program is 4.7.5. File not changed; mention at the hand over |
