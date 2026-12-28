# Coverage: where each part of each source went

Counts of equations, tables and figures are source / manual.

## Water flow equations (`water flow equations.pdf`)

| Section | Went to | Equations | Figures | Remark |
|:--|:--|:--|:--|:--|
| 1 Introduction | theory, chapter 1 | - | - | |
| 2 Frame | theory, chapter 2 | - | 4 / 4 | figures redrawn |
| 3 Evapotranspiration | theory, chapter 3 | 6 / 6 | 4 / 4 | figures redrawn |
| 4 Overland/channel | theory, chapter 4 | 19 / 19 | 3 / 3 | figures redrawn |
| 5 Subsurface | theory, chapter 5 | 18 / 18 | 2 / 2 | tables 5.1 and 5.2: 2 / 2; equation 5.13 is missing in the PDF, taken from the code |
| 6 Snowmelt | theory, chapter 6 | 17 / 17 | 2 / 2 | figures 6.1 and 6.2 redrawn |
| 7 Bank elements | theory, chapter 7 | - | 1 / 1 | figure redrawn |
| 8 References | `references.bib` | - | - | only those cited are printed |

## Sediment equations (`sediment equations.pdf`), own wording (D1)

| Section | Went to | Equations | Tables | Remark |
|:--|:--|:--|:--|:--|
| 1 Component | theory, 8.1 | - | - | |
| 2 Hillslopes | theory, 8.2 | 20 / 20 | 3 / 3 | |
| 3 Channels | theory, 8.3 | 29 / 29 | 3 / 2 | the two tables for Ackers-White are now one |
| 4 Parameters | theory, 8.4 | - | - / 1 | lists turned into a table |
| 5 Symbols | theory, appendix A.1 | - | 1 / 1 | all symbols; related ones share a row |
| 6 References | `references.bib` | - | - | Purnama and Bathurst (1991b) and Walling (1983) are not cited in the report and left out |

Comparison of word sequences with the OCR text of the report: no common sentence. Runs of 7 words and more are table values, names, titles of publications and short technical terms.

## Contaminant equations (`contaminant transport equations.pdf`), own wording (D1)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| 16.1 Introduction | theory, 9.1 | - | 1 / 1 | 1 / 0 | table 16.1 is now table 9.1, with the input lines added; figure 16.1 (column) left out, see figure 2.1. The state of version 3.4 (Boussinesq solution, computing times, plans for the future) is left out as outdated |
| 16.2 Physics | theory, 9.2 | 12 / 12 | - | - | |
| 16.3 Columns | theory, 9.3 | 15 / 15 | - | - | |
| 16.4 Channels | theory, 9.4 | 3 / 3 | - | - | |
| 16.5 Solution | theory, 9.5 | - | - | - | |
| 16.6 Verification, 16.7 Validation | theory, 9.6 | - | - | 5 / 0 | figures 16.2 to 16.6 (results of tests) left out (D1); the results are described |
| 16.8 Discussion, acknowledgements | - | - | - | - | nothing beyond the other sections |
| Symbol list | theory, appendix A.2 | - | 1 / 1 | - | |
| References | `references.bib` | - | - | - | Connorton (1985), Bathurst (1986), Refsgaard et al. (1992) and Jain et al. (1992) belong to parts left out |

Comparison of word sequences with the OCR text: no common sentence; the longest runs are lists of technical terms.

## Nitrate paper (`publications/birkinshaw-nitrateequations-journalhydrology.pdf`), own wording (D1)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| 1 Introduction | theory, 10.1 | - | - | 2 / 1 | figure 2 (nitrogen cycle) redrawn; figure 1 (SHETRAN) left out, see chapter 2. The review of other catchment models and the plans for upscaling are left out |
| 2 NITS | theory, 10.1, 10.2 | 26 / 26 | 2 / 1 | 2 / 1 | figure 3 redrawn; figure 4 (chart of the ModelMaker version) left out; tables 1 and 2 (symbols) are table A.3 |
| 3 SHETRAN | theory, 10.3 | 4 / 4 | - | - | |
| 3.1 Verification, 3.2 Validation | theory, 10.5, 10.6 | - | 2 / 1 | 5 / 0 | tables 3 and 4 are table 10.2, with the input lines added; figures 5 to 9 (results) left out (D1), described in the text |
| 4 Conclusions | - | - | - | - | nothing beyond the other sections |
| References | `references.bib` | - | - | - | only those cited |

Comparison of word sequences with the text of the paper: no common sentence; only titles, names and table values.

## Plant uptake of nitrogen (`formula_docs/Plant uptake of nitrogen (subroutine mnplant).md`)

| Section | Went to | Equations | Tables | Remark |
|:--|:--|:--|:--|:--|
| all | theory, 10.4 | 2 / 2 | 5 / 1 | the tables of variables are now lists of symbols. $L$, $T$ and $P$ are called $L_p$, $D_l$ and $P^*$, because the paper uses these letters for other quantities |

## Data Requirements (`from_webpage/complete/SHETRAN V4 Data Requirements.pdf`)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| Executive summary, "needs some work on it" | - | - | - | - | setup manual has its own summary |
| 1 Summary of data types | setup, 1.1 | - | 10 / 4 | - | rows kept, tables joined |
| 2 Spatial data | setup, 2 | - | - | - | link to the USGS page of 1999 left out (dead), data set named |
| 3 Physical properties | setup, 3 | 1 / 1 | - | - | equation without a number, as in the report |
| 4 Meteorological data | setup, 4.1 | - | - | - | |
| 5 Individual parameters | setup, 4.2 | - | - | - | |
| 6 Calibration/validation data | setup, 9.1 | - | - | - | |
| 7 Initial conditions | setup, 7.1 | - | - | - | |
| 8 Boundary data | setup, 4.3 | 1 / 1 | - / 1 | - | the three texts on lateral conditions differ only in number and file; now one text and a table |
| 9 Snowmelt | setup, 4.4 | - | - | - | |
| 10 References | `references.bib` | - | - | - | Shuttleworth (1979) is not cited in the report and left out |
| Appendix A | setup, appendix A | - | 1 / 1 | 1 / 1 | triangle redrawn |
| Appendix B | setup, appendix B | - | 5 / 3 | - | the three tables of ratios are one; table B2 turned by 90°. The build checks that the root densities add up to 1 |
| Appendix C | theory, 3.5 | 6 / 1 | - | - | C1 to C4 are equations 3.5, 3.2, 3.4 and 3.1, so only C5 is new; f(u) = a + bu is in the list of symbols |

All 62 input lines of the report are links.

## Reservoir guides (`general/SHETRAN-Res-documentationV1.zip`)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| User Guide, purpose, overview | setup, chapter Lakes and Reservoirs | - | 1 / 1 | - | announcements of planned improvements left out (state of 2020) |
| User Guide 1 to 3 | the same | - | - | 2 / 2 | maps of the two models taken over, with the credit for OpenStreetMap |
| User Guide 4, 5 | the same | - | - | 2 / 0 | screenshots of text files are now listings |
| Accompanying example files | the same, under each step | - | - | 4 / 0 | as above; figure 5 shows more of the file of figure 3. Names of old program versions left out |
| Technical Guide | theory, chapter 11 | - / 1 | - | 5 / 1 | figure 1 redrawn; figure 2 is the listing in the setup manual; figure 3 (flow chart) is the list in "Procedure", without the names of subroutines (FORD); figures 4 and 5 (tests) are one paragraph, as planned. "Discharge as a function of elevation" is now an equation |

The article announced as "submission pending" appeared in 2021 (Environmental Modelling and Software 138, 104980) and is cited.

## Standard Version, Easy Setup, Easy Setup – sediment and snow (`from_webpage/simple/`)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| Standard Version, introduction | setup, chapter Ways to Set up a Model | - | - | - | |
| Standard Version 1 to 4 | setup, chapter Setup of the Standard Input Files | - | - / 1 | 3 / 0 | screenshots of folders and text files are now a table and listings |
| Easy Setup 1 to 5 | setup, 5.1 to 5.3 | - | - / 2 | 8 / 0 | as above. File names are those of the present example. Names and versions of the old programs left out |
| Sediment and Snow 1 to 8 | setup, 5.4 | - | - / 1 | 8 / 0 | as above. The separate programs for sediment and snow are only mentioned; now one program with switches |
| Library files in `examples/Aire_*` | setup, 5.5 | - | - / 1 | - | all 53 tags of the library file with all options; checked by script |

## Outputs, HDF5 Outputs, Initial conditions (`from_webpage/simple/`), `Hotstart.md`

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| Shetran Outputs | user, 3.2 | - | - | 4 / 0 | screenshots of text files are listings or described. The list of text files in 3.1 is now in 3.2 (step 5) |
| Shetran HDF5 Outputs | user, 3.3 | - | - | 14 / 6 | left out: windows whose contents are in the text (file tree, second and third selection window, menu, spreadsheets, small map of numbers). Window titles with a personal folder cut off |
| Initial conditions | setup, 7.2 | - | - | - | |
| Hotstart.md | setup, 7.3 | - | - / 1 | - | the source code of the `WRITE` statement is now the table of the contents |

"NOT produced if the Linux version is being used" (HDF5 file) is left out: the present version writes it on Linux too.

## GUI documents (`from_webpage/gui_windows/`)

| Section | Went to | Equations | Tables | Figures | Remark |
|:--|:--|:--|:--|:--|:--|
| Userguide | setup, 10.1, 10.2, 10.5 | - | 3 / 2 | 1 / 0 | figure 1 (part of a DEM file) is a listing; rows shortened. The two tables of data are one |
| Create dem and mask | setup, 10.3 | - | - | - | |
| Worked example | setup, 10.4 | - | 2 / 1 | 27 / 27 | 24 figures and 3 icons in the text, in the order of the original |

## Producing a good hydrological simulation (`from_webpage/general/`)

All six steps are in setup, 9.2. No equations, tables or figures.

## `module_docs/`, `format_hdf5.md`

| Section | Went to | Equations | Tables | Remark |
|:--|:--|:--|:--|:--|
| Nitrate Component MNmod: interface, input/output, notes | developer, 2 | - | 5 / 2 | the three tables of arguments are left out, as the FORD pages of `mninitialise` and `mncont` have them; the table of `al*` routines is one sentence |
| ZQ module | developer, 3 | - / 1 | - / 2 | the document lists code changes line by line, which are in the source code. Taken over: how the parts work together, the derivative and the note on its stability |
| format_hdf5 1 to 11 | developer, 4 | - | 2 / 7 | all lists kept, some as tables; the catalogue of 8 constants and 44 variables compared with the code by script, no difference; titles added |

## V4 User Guide (`from_webpage/complete/SHETRAN V4 User Guide.pdf`)

Compared by word sequences (4 words) with the present user manual; every line with less than 35 % agreement was looked at.
The differences are column breaks, version numbers, array sizes and parts that the present manual has in a newer form
(FR21, ET2, visualisation plan, HDF5 groups). NXOCEE and the limit of 200 by 200 grid squares no longer exist.
Nothing has to be taken over.

## Changes when merging (step 5)

| Part | Change |
|:--|:--|
| User, appendix B (concentration of sediment) | moved to theory, 8.1, in new wording |
| User, 3.4 Catchment_Maps and Catchment_Spreadsheets | removed; section 3.3 describes the same steps, with a newer example. Its figure (element numbers) is replaced by that of the Slapton example |
| User, 3.1 | list of text files removed, as 3.2 describes each file; the files of the sediment component and of the water table are now there |
| User, 2.14 | reservoir file: all lines in a table, from the reservoir guide and the code. The marks "to be done" of the earlier conversion are removed; the other three files were checked against `rest.f90` and `FRmod.f90` |
| Setup, 3.11 and theory, 3.5 | definitions of the evaporation only in the theory manual, explanation of the resistances only in the setup guide |
| Setup, 3.4, 3.14, 4.1 | sentences that occurred twice shortened |
| Symbol lists of theory 8, 9, 10 | now appendix A |
