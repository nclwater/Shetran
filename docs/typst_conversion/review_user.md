# Review of the User Guide

Independent review of commit 0d72f2e. The files in `docs/typst_conversion/` were not read.
(One search over the repository listed the name of a file there; its content was not shown.)

## What was checked and how

- **Section 3.2** against "Shetran Outputs.pdf" (4 pages) and **section 3.3** against "Shetran HDF5 Outputs.pdf" (9 pages): the text was read line by line. All pages with figures or listings were viewed as images. The listings were compared with the screenshots number by number, and the six `hdfview-slapton-*.png` files with the figures in the source.
- **Old guide** "SHETRAN V4 User Guide.pdf" (V4.4.5, 91 pages): the text of all pages was read next to the Typst files. In addition, a script listed every group of words in the old guide that does not occur in the Typst files, and each hit was examined. About 20 pages with symbols, exponents, tables or figures were viewed as images (PDF pages 21, 36, 41, 43, 44, 54, 55, 57-61, 71, 80-87, 90).
- The two listings in section 2.13 (example plan; constants and variables) are identical to the old guide apart from spaces.
- Where the two guides contradict each other, the place in `src/` was looked up.

Page numbers of the old guide are PDF pages; the printed number is 5 lower. Paths are relative to `docs/manual_user/chapters/`; `02/` stands for `02-input-formats/`.

## Findings

| No. | Severity | Source page | Typst file:line | Finding |
|---|---|---|---|---|
| U1 | error | Old guide p. 71, Table 2.2 | `02/11-boundary-conditions.typ:26` | Unit of the overland/channel head boundary. Old guide: "metres above **ground**". Typst: "metres above **datum**". The source code supports the old guide. `OCmod.f90`, `OCABC`: `H = Z - ZG`, then for types 3 and 9 `FF = HNOW - H`, so the value from the file is set equal to the water depth. `HINPUT` reads and interpolates the value without any conversion. The other use of the value (`OCQBC`, where it is an elevation) is not reached for head boundaries, because their face number is 0 (`OCQDQMOD.F90`: `NFACE = NOCBCD(IBC,2)`). Correct to e.g. "metres above ground (grid elements) or above the channel bed (links)". With an elevation in the file, the water depth would be wrong by the ground elevation. Found by reading the code, not by a test run. |
| U2 | minor | Outputs p. 2 | `03-results.typ:45-53` and `57-66` | New file names are combined with the old contents. The source shows the listings for `..._everytimestep.txt` and `..._regulartimestep.txt`; Typst shows the same lines under the present names `.csv`. The present files (`examples/Aire_at_Kildwick_Bridge-simple/output_should/`) look different: two header lines, commas, dates like `1980-01-01 00:01:52`. The regular file now has three columns (date, time, discharge), for example `1980-01-02 00:00:00,24.000,1.04253`, and not one. Either show lines of the present files or say that the listing is from an older version. |
| U3 | minor | Outputs p. 1 and 3 | `03-results.typ:39` and `81` | The heading `output_Aire_at_Kildwick_Bridge_log.txt` keeps the old name, although the other files have their present names. The program now writes `info_<catchment>_SHETRAN_log.txt` (`FRmod.f90:1867`). The added sentence "The names of all output files are given in the rundata file" is not in the source and is wrong for this file: its name is fixed in the program. It is also wrong for `river_network_...txt`, which line 108 itself says is not written by SHETRAN. |
| U4 | minor | HDF5 p. 3 (text), p. 4 (screenshot) | `03-results.typ:133` | "select _CONSTANTS_ and _surf_elev_". This copies a slip in the source text. The dataset is called `surf_elv` in the screenshot on the next page, in `src/`, and in the guide's own table of constants (line 225). |
| U5 | minor | Old guide p. 23 (FR21) | `02/02-frame.typ:91-95` | Old note: "Parameters PMAX and PALFA are hardcoded; PMAX = 1.0, PALFA = 0.15. Values entered into the frd file are ignored." Typst describes both as normal input and says nothing about the change. Typst is right for the present program (`FRmod.f90`: the two assignments are commented out). But the values 1.0 mm and 0.15, which all old runs used, are lost, and nobody is warned that values in old data sets, which were ignored before, now take effect. Suggested note: "Up to version 4.4.5 the values were fixed at PMAX = 1.0 and PALFA = 0.15; values in older files now take effect." |
| U6 | remark | HDF5 p. 1 | `03-results.typ:115-117` | Dropped without a word: the HDF5 file "is NOT produced if the Linux version is being used". Probably obsolete, as the HDF5 output code has no such restriction. A run on Linux was not made. |
| U7 | remark | HDF5 p. 2, 4-8 | `03-results.typ:117-185` | Screenshots left out: HDFView with the four groups (p. 2); _Dataset Selection_ for the numbering, and the numbering of the whole catchment (p. 4); the _Image_ menu (p. 5); both _Dataset Selection_ windows for the map of the phreatic depth (p. 6); the two spreadsheets (p. 7, 8). The text describes all these steps, so no instruction is lost. |
| U8 | remark | HDF5 p. 1; Outputs p. 3 | `03-results.typ:24`, `96`, `115` | The download address given twice in the sources (https://www.hdfgroup.org/products/java/release/download.html) is not taken over, and section 3.3 gives none. Section 1.1 has a newer address, but section 3.1 still has the old http://www.hdfgroup.org/hdf-java-html/hdfview/. Use the address of section 1.1 in all places. |
| U9 | remark | Outputs p. 1 | `03-results.typ:39` | "nine output files are produced" is not taken over. No file is missing from the list. |
| U10 | remark | Old guide p. 63 (CM7) | `02/09-contaminants.typ:22` | The old note ends "... cell number at base of modelled region **(NLYRBT (IEL,1))**". The variable name is missing in Typst. The present code uses `NLYRBE(IEL)`, so leaving it out is defensible. |
| U11 | remark | Old guide p. 11, Table 1.2 | `01-introduction.typ:164` and `180` | Units 14 (PPD) and 30 (VED) have only "\*" as description. Old guide: "Output data\*", "Vegetation\*" (not currently used). The meaning of the two names is lost. |
| U12 | remark | Old guide p. 6 | `01-introduction.typ:14` | "There are some missing capabilities using the SHETRAN-prepare.exe" names none. The old guide named those of its set-up program (SHETRAN Windows: "Cannot run sediment", "Cannot run solute transport"). That program is obsolete, but the present sentence does not help a reader to decide. Which options SHETRAN-Prepare lacks today was not checked. |
| U13 | remark | Old guide p. 14, 74, 78 | `01-introduction.typ:265`, `02/13-output-specification.typ:118` against `:14` | The guide contradicts itself. Two places keep the old statement that the echo file is written to the catchment's _output_ sub-directory as `check_visualisation_plan.txt`; line 14 says that the name is set in the rundata file (unit 49). |
| U14 | remark | Old guide p. 78 | `02/13-output-specification.typ:114` | Slip in both guides: "row 17 of mask 8 is `==11p...111111===`". In the example plan this is row **13**; row 17 is `==11111111=======`. |

## The claim that the old guide holds nothing more

**The claim holds with one exception (U1) and one addition worth making (U5).**
No input line, parameter, table row, figure or example of the old guide is missing without a reason. U10 to U12 are small losses.

### In the old guide only, and obsolete

| Old guide page | Content | Why it is obsolete |
|---|---|---|
| 6 | Two versions, SHETRAN Windows and Standard; advice for new users | Replaced by SHETRAN-Prepare (but see U12) |
| 6 | Way to the command prompt on Windows XP | Old operating system |
| 9 | "If bigger sizes are needed then please contact the University"; NXEE times NYEE below 40000 | Sizes are now 1000 by 1000 |
| 10 | Table row NXOCEE = 500 | The parameter no longer exists in `src/` |
| 23 | PMAX and PALFA fixed in the program | See U5 |
| 26 | Grid limited to 72 elements in x-direction | Now 500 (`AREADI`, `OCLTL`) |
| 31 | RDL "greater than zero: the total of the root distribution function is reduced to (1-RDL)" | RDL is read but not used in the calculation |
| 47 | Line :VS13 "Number of spring elements", one dummy value | The program reads no such line; :VS12b is followed by :VS13a |
| 81 | Compression level 9 is the maximum and the default | Now level 6 (`visualisation_hdf5.f90:55`) |

### Contradictions

Except for the first row, the source code supports the present guide.

| Old guide page | Line | Old guide | Present guide | `src/` supports |
|---|---|---|---|---|
| 71 | Table 2.2, overland/channel head | metres above ground | metres above datum | **old guide (U1)** |
| 71 | Table 2.2, bottom flow | m3/s | m/s | present (`VSLOWR`) |
| 71 | Table 2.2, bottom head | NVSBG | NVSBH | present |
| 8 | Command line | rundata file without option | with `-f` | present (`getdirqq.f90`) |
| 11 | Hotstart file | unformatted | ASCII | present |
| 18 | Integer arrays with 10 or more categories | (20I4) | (\*) | present (`AREADI`) |
| 26 | FR33, fourth value | "the value 1 is used" | read but not used | present |
| 32 | ET14 | (2G7.3) | (\*) | present |
| 36 | OC6 | (I4) | (I7) | present (`AREADR`) |
| 37 | OC16, OC19 with categories | integers in I7 format | integer array | present |
| 37 | OC21 | grid arrays must still be read in if there are only channel boundaries | enter zeros and leave them out | present (`JEOCBC`) |
| 39 | OC33 | IDEF, NXDEF(IDEF) | NXDEF(IDEF) | present (one number is read) |
| 44 | VS05a, θ | volumetric moisture content | relative to saturation | present (`VSmod.f90:4798` multiplies by θsat) |
| 44 | VS06, VS07 | depths to the bottom of the cells | thickness of each cell | present (values are added up) |
| 48 | VS13a | IEL, NVSWLC, IWT | IEL, NVSSPT | present (two values are read) |
| 49-50 | VS17, VS18 | grid only | extra line for river links before each grid | present |
| 54 | BK array 10, snow depth | m | mm | not traced; SM8 and SM11 give mm in both guides |
| 58 | SY32 | I | F | present |
| 58 | SY41-SY43 | only if NLF > 0 | always | present |
| 64 | CM19 | at most 6 | at most 3 | present as far as NCONEE = 3 |
| 64-65 | Loop CM25-CM26 | NCON | NCONCM | present |
| 68 | ME3 | G12.3 | G12.6 | present (`rest.f90:1007`) |
| 74 | Title of the visualisation plan | quotes must be used | quotes are optional | present |
| 83 | Dimensions of lists | at most 5, with element type | at most 4 | not traced to the end |
| 90 | Appendix A, component c | only if NCAT = 0 | only if NCAT > 0 | present (`ALALLF`) |

## What was not checked

- Sections 2.12 (nitrate) and 2.14 (further input files), units 51 to 60, and other text that is in neither the old guide nor the two web documents. Its source, the Word version V4.7.5, was not among the files for this review. For the same reason it is not known whether U1 was already in that version.
- Statements that the present guide adds to the old one (for example the limits in VS05a, NELEM in VS08, the notes "has no effect in the current version") were checked in `src/` only where they contradict the old guide.
- The rows marked "not traced" above.
- About 70 pages of the old guide were compared as text only, not as images. Exponents and Greek letters on those pages were checked only where the extracted text shows them.
- The videos and other web links were not opened. No simulation was run and HDFView was not started.
