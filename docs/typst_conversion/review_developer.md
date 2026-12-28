# Review of the Developer Guide

Independent review of `docs/manual_developer` (commit `0d72f2e`) against its Markdown sources, the source code and an example output file.

## What was checked and how

- **Text.** `main.typ`, `summary.typ` and chapters 01 to 04 were read completely and compared section by section with `docs/module_docs/Nitrate Component MNmod.md` (chapter 02), `docs/module_docs/ZQ module.md` (chapter 03) and `docs/format_hdf5.md` (chapter 04).
- **Chapter 01** (new text): folders and modules in `src/`, `build.sh`, `build.bat`, `ford_project.md`, `COMPILING.md`, `BUGS.md`, `CHANGELOG.md`.
- **Statements about the code** in chapters 02 to 04: checked in `src/` (`MNmod`, `CMmod`, `FRmod`, `ZQmod`, `OCmod2`, `OCQDQMOD`, `AL_C`, `AL_D`, `is_cc`, `sglobal`, `utilsmod`, `mod_load_filedata`, `src/visualisation`).
- **FORD.** The pages were generated from the committed source into `/tmp`, once with and once without Graphviz, and the pages named in the manual were read. The arguments of the nitrate component were compared one by one (list below).
- **Tables 4.6 and 4.7.** All 52 entries were compared by script between the Typst text, the Markdown source and `outtype` in `visualisation_interface_centre.f90` (name, title, unit, extra, dependence, implemented). Source and code agree. The only differences in the Typst text are those in D16.
- **HDF5.** `output_Aire_at_Kildwick_Bridge_shegraph.h5` was opened with h5py: all groups, names, attributes, shapes and types.
- **Layout.** The PDF pages with tables were rendered and looked at. The PDF is stamped `22aa574-dirty`, so its text was compared with a fresh compilation of the committed files. They are the same, apart from the resolved references and the stamp.

## Findings

Severity: *error* = the text is wrong or sends the reader to the wrong place; *minor* = missing, imprecise or misleading; *remark* = suggestion.
"Also in source" means that the converter copied the statement correctly, but the statement itself is wrong.

| No. | Severity | Source section | Typst file:line | Finding |
|:----|:---------|:---------------|:----------------|:--------|
| D1 | error | format_hdf5 2.2, 10 | 04-hdf5.typ:42 and :215 | Typst: "The first dimension is the time and grows during the simulation" and "In the datasets `value` the time is the first dimension". In the file, as seen by h5py, h5dump and HDFView, the time is the **last** dimension: `1 net_rain/value` has the shape (29, 20, 734), maximum (29, 20, unlimited), and `names of dimensions` = row, column, time. The FORD page of `visualisation_hdf5` says the same: "time is the last displayed axis in tools such as `h5dump`, although it is the first dimension extended by this module". The time is first only through the Fortran interface of HDF5. The user guide also has it last (03-results.typ, "33 times (dimension 3)"). Also in source. |
| D2 | error | format_hdf5 5 | 04-hdf5.typ:79-92 | The table gives the order 1 `time`, 2 `extra`, 3 `layer`, 4 `el_typ`, 5 `column` or `el-lst`, 6 `row`. In the file the order is the reverse: row, column (or el-lst), el_typ, layer, extra, time. Examples: `r_span` is (29, 20, 9, 4) = row, column, el_typ, extra; `theta` is (29, 20, 10, 53) = row, column, layer, time. The attribute `names of dimensions` is written in this reversed order on purpose (`nmed = nmed(no_dimensions:1:-1)`). A program that uses the Fortran interface gets the order of the table, but then the attribute is in the opposite order. The text should say both. Also in source (there called "internal canonical dimension keys", which the Typst text shortened to "a fixed order"). |
| D3 | minor | format_hdf5 4 | 04-hdf5.typ:70 | Typst: "table of integers, 2 by the number of elements". For the same reason h5py shows the number of elements by 2, e.g. (107, 2). Also in source ("2 x N"). |
| D4 | error | format_hdf5 6 | 04-hdf5.typ:103-118 | The table says that `M` means "grid squares" and `L` "rivers". This is only true for `grid_as_grid`. For `grid_as_list` and `list_as_list` the code is always `M`, whatever the elements are (`alter_dynamic_type` in `visualisation_metadata.f90`). In the example file `4 ovr_flow`, `5 srf_dep` and all others with a list have scope `rivers` and code `M`. A program that uses the code to find the kind of element gets it wrong. Add: for lists the code is `M`; use `scope`. Also missing in source. |
| D5 | error | format_hdf5 8.2 | 04-hdf5.typ:172 | `snow_dep` has the unit "m". The attribute in the file says `m`, but the values are in **mm**: `SNOW_DEP` returns `SD` in mm without conversion, and the example file has values up to 24. The FORD pages of `visualisation_interface_centre` and `visualisation_interface_left` warn about this and name `docs/format_hdf5.md` as wrong. The manual should have a note. Also in source. |
| D6 | error | Nitrate, Input Arguments | 02-nitrate.typ:55 | Typst: pages `mninitialise`, `mncont`: "arguments with their descriptions, i.e. the complete interface with `CMmod`". Only the page of `mncont` has descriptions. The arguments of `MNINITIALISE` (MNmod.f90:619-629) have no `!!` comments, so its page lists only names and types. This concerns above all the six arguments that `MNCONT` does not have: `MND`, `MNPL`, `MNOUTPL`, `NCON`, `NVC`, `PLAI`. They are described elsewhere (list below). Either add the comments in the code or change the text. |
| D7 | error | (new text) | 02-nitrate.typ:57 | Typst: "procedure `mnplant`: plant uptake". The FORD page of `mnplant` has no description, only the arguments. The comment block on plant uptake stands in front of `MNPLANTINITIALISE` (MNmod.f90:4077-4165), so FORD shows it on the page `mnplantinitialise`. Move the block in the code or name the other page. |
| D8 | minor | Nitrate, Input Arguments | 02-nitrate.typ:55 | Three descriptions in the source do not agree with FORD, so the information of the source is not simply "there". (a) `DELONE`: source "Fraction of plant that is involved in the annual growth cycle", `mncont` and `mnplant` "Initial plant biomass/cover scaling by plant type"; `plant_cc` has the meaning of the source. The comments in `MNmod` look wrong. (b) `PLAI`: source "Plant leaf area index", `AL_C` "ground-cover proportion", `SYmod` "Potential/maximum leaf-area index". `MNPLANTINITIALISE` uses it as a proportion of cover. (c) `ZVSNOD`: source "Distances between cell nodes", FORD "node elevation". The code agrees with FORD, the source is wrong. |
| D9 | minor | ZQ, OCmod2 | 03-reservoir.typ:11-12, :30-38 | Typst: "a routine in `OCmod2` calls `get_ZQTable_value`". The routine is `OCQLNK`; it should be named. Its FORD page is the one with the derivative and the warning on stability, but it is missing in the table of FORD pages. Also, line 11 reads as if all faces were tested. The tables are only tested for faces between two links, and the link and face of either side may match. |
| D10 | minor | ZQ, AL_D L78, L91 | 03-reservoir.typ:16-26 | The shared variable `ZQTableRef` is missing in the table. The source lists it with the others. `OCQDQ` sets it to the number of the table, and `OCQLNK` uses it; without it the steps 3 and 4 are not connected. (It is described in `AL_D`. `ZQmod` has a private variable of the same name.) |
| D11 | minor | Nitrate, Notes 2 | 02-nitrate.typ:47 | The source lists three more routines: `error`, `hour_from_date` and `tridag`. The Typst text says "the routines for dates" without the name `hour_from_date` (only this one is used), and the error routine is missing completely. It is now `RAISE_ERROR` in `mod_error` (no longer `error` in `sglobal`), together with the `errstat_*` routines. |
| D12 | minor | Nitrate, introduction | 02-nitrate.typ:11 | Typst: "`CMmod` sets the initial nitrate concentrations". `CMRD` in `CMmod` only reads them. `INCM` in `FRmod` puts them into `CCCC` and `SSSS`. Also in source. |
| D13 | minor | Nitrate, Input / Output | 02-nitrate.typ:27 | Column "File of the Slapton example": `examples/Slapton` has no nitrate files, its rundata file ends at number 50. The files are in `examples/Slapton-1D-1year-nitrate` and `examples/Slapton-3D-1year-nitrate`. All eight names are right for these two. |
| D14 | minor | (new text) | 01-source-code.typ:60 | "Which errors are known? `BUGS.md`". `BUGS.md` contains only empty headings and a hint to the issues on GitHub. The known limitations are in the warnings on the FORD pages (as line 31 says). Name these and the GitHub issues. |
| D15 | minor | (new text) | 01-source-code.typ:34 and :56 | "Which routines call it? FORD". FORD shows this only as a graph ("Called by"), and only if Graphviz (`dot`) is installed, which `pip install ford` does not do. Without it FORD warns "Will not be able to generate graphs", and the section is missing (tested). Add Graphviz to the requirements. |
| D16 | minor | format_hdf5 8 | 04-hdf5.typ:147, :151, :173, :175-207 | The columns "Title" and "Unit" look like the attributes `title` and `units`, but some differ from the text in the file. Titles: no. −7 is `Spatial1` (Typst "Not used"), no. −3 has `gridsquare`, no. 31 `net sed. deposition`, no. 32 to 40 `Rel. conc. ...` (Typst "Relative concentration ..."). Units: `deg C` (Typst "°C"), `m3/s`, `m3/m3`, `kg/m2/s`, `m2` (Typst with superscripts). The source had the units as in the file. For somebody who compares texts in a program, say that the spelling is different or give the units as in the file. |
| D17 | minor | format_hdf5 1 | 04-hdf5.typ:6 | The source says that the path of the file is given (`hdf5filename`). The Typst text only calls it "the file `shegraph.h5`". The name is whatever stands under number 50 of the rundata file, e.g. `output_slap-shegraph.h5`. |
| D18 | minor | (new text) | main.typ:6 | The title page says "Source Code Guide". The other manuals refer to it as "Developer Guide" (`manual_common/links.typ:14`), and the PDF is `shetran_developer_guide.pdf`. One name should be used. |
| D19 | remark | format_hdf5 5 | 04-hdf5.typ:85 | "if the item has more than one extra dimension" should be "if the extra dimension has more than one entry" (source: "has more than one value"). There is never more than one extra dimension. |
| D20 | remark | (new text) | 01-source-code.typ:7-27 | The folder `src/resource` (template for the version information of the Windows program) is missing in the table. `Shetran` is a program, not a module. |
| D21 | remark | format_hdf5 3.1, 11 | 04-hdf5.typ:46, :142 | The image also has the attribute `PALETTE` (reference to `palette1`), which is missing in source and Typst. "SHETRAN reports an error" could be "stops with an error" (`ERROR STOP`). |
| D22 | remark | - | 04-hdf5.typ:212-218 | Not in the source, but useful for programs that read the file: grid squares outside the mask have the value −1 in the example file (e.g. `net_rain`), and `spatial1` contains 3.4e38 as well as −1. |
| D23 | remark | - | 04-hdf5.typ:163-170 | Layout: "mm/hour" is broken into "mm/" and "hour" in seven rows of table 4.7. The `#box` does not prevent this because the column is too narrow. |
| D24 | remark | - | outside the manual | If the Markdown sources are deleted, these references break: `CHANGELOG.md:248` (to `ZQ module.md`) and the FORD comment in `visualisation_interface_left.f90` (to `docs/format_hdf5.md`). `COMPILING.md:185` and `:204`, to which table 1.2 sends the reader, and `README.md:42` still name `docs/user_manual`, which no longer exists. |
| D25 | remark | - | outside the manual | The FORD page of `mncont` says that `MNMAIN` will "initialise/check/read inputs on the first pass" (MNmod.f90:746). This is out of date: `MNINITIALISE` does it, as the page of `mnmain` says. |

## Arguments of the nitrate component: source against FORD

The source describes 50 arguments. All of them are described somewhere in FORD, so nothing is lost completely.

- **45 on the page of `mncont`**: `MNFC`, `MNFN`, `MNPR`, `MNOUT1`, `MNOUT2`, `NCETOP`, `NEL`, `NLF`, `NS`, `NV`, `NX`, `NY`, `ICMBK`, `ICMREF`, `ICMXY`, `NCOLMB`, `NLYR`, `NRD`, `NLYRBT`, `NTSOIL`, `D0`, `TIH`, `RHOPL`, `Z2`, `DELONE`, `DXQQ`, `DYQQ`, `VSPOR`, `DELTAZ`, `RDF`, `ZVSNOD`, `BEXBK`, `LINKNS`, `DTUZ`, `UZNOW`, `CLAI`, `CCCC`, `PNETTO`, `SSSS`, `TA`, `VSPSI`, `VSTHE`, `VSTHEO`, `SSS1`, `SSS2`. The meaning agrees, except for `DELONE` and `ZVSNOD` (D8). The unit of `UZNOW` (hours) is only in `sglobal`.
- **5 not on that page** and without description on the page of `mninitialise` (D6): `MND` (described in `mnerr0`, `mnred1`, `AL_C`), `MNOUTPL` (`AL_C`), `NCON` (`mnerr0`, including the rule that it must be 1), `NVC` (`AL_C`), `PLAI` (`AL_C`, see D8).
- `MNPL` is also an argument, but the source does not list it. It is described in `AL_C`.

The ten `AL*` routines, `hour_from_date` and `tridag` all have a FORD page with a description.

## Code changes for the ZQ module: source against FORD

The new variables are described in `AL_D`. The new branch is described in `OCQLNK`, the test of link and face in `OCQDQ`, the call of `ReadZQTable` in `FRINIT`, and number 51 in `FROPEN`. The histories of `ZQmod`, `OCmod2`, `OCQDQMOD`, `AL_D` and `FRmod` mention the change of 2020. Nothing is missing. The debug output to unit 779 is commented out in the code.

## Checked and found right

- Chapter 01: options and folders of `build.sh` and `build.bat`, output folder, settings file, and all modules named in the table.
- Chapter 02: call sequence, the variable `ISMN`, numbers 53 to 60, one contaminant only, limits in `sglobal`, dynamic allocation of `VSTHE`, and the list of `AL*` routines (`ALALLI` is right, the source has `alali`).
- Chapter 03: calls of `FROPEN`, `FRINIT`, `ReadZQTable` and `OCQDQ`, type 12, and the derivative.
- Chapter 04: groups, naming of the subgroups, all attribute names, names of the element types and of the extra entries, and the number of element types for each code.
- All references to other manuals lead to the right chapter or section.

## Not checked

- `build.bat` was only read, not run. `build.sh` was not run either; FORD was called with the same arguments, but with another output folder.
- The web link to FORD and the installation with `pip` were not tried.
- The type codes `B`, `E`, `F`, `L` and `I`, items with sediment and layers together, and `left_right` do not occur in the example file. They were checked only in the code.
- The Fortran interface of HDF5 was not tried. The statement about its order of dimensions (D1, D2) comes from the code and its comments.
- The content of the FORD pages was checked only for the arguments and statements above, not for being right in general.
- The statement that the derivative works for Crummock cannot be checked from the code. It agrees with the source and with the comment in `OCQLNK`.
- Independence: a search for references to the source files also printed about ten lines from `docs/typst_conversion/` (`analysis.md`, `structure.md`, `steps.md`). The files were not opened. The findings do not use these lines.
