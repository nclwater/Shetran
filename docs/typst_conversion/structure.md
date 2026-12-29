# Structure of the manuals

Follows decisions D1 to D4. Each manual is one PDF.

```text
docs/
  manual_common/      template.typ, records.typ, boxes.typ, links.typ, drawing.typ, version.typ, references.bib
  manual_user/        reference: running SHETRAN, all input files, all output
  manual_setup/       guide: from data to a calibrated simulation
  manual_theory/      equations and algorithms
  manual_developer/   source code overview, FORD, HDF5 file structure
```

## manual_user — "User Guide and Data Input Manual"

| Chapter | Contents | Change |
|:--|:--|:--|
| 1 Introduction | as now | advice on setting up moves to the setup manual where it is said twice |
| 2 Data input file formats | as now | 2.14: reservoir file completed from the reservoir user guide |
| 3 Results | as now | merged with *Shetran Outputs* and *Shetran HDF5 Outputs* |
| A Data file formats | as now | |
| ~~B Mobile sediment concentration~~ | | moved to manual_theory, section 8.1 |

## manual_setup — "Setting up a Catchment Model"

| Chapter | Source |
|:--|:--|
| 1 Ways to set up a model | *Standard Version*, *Easy Setup*, Data Requirements 1 |
| 2 Spatial data: DEM, mask, rivers, land cover, soils, geology | Data Requirements 2 (the ArcView steps are in chapter 10) |
| 3 Physical properties | Data Requirements 3 |
| 4 Meteorological, boundary and other data | Data Requirements 4 to 9 except initial conditions |
| 5 Setup with SHETRAN-Prepare | *Easy Setup*, *Easy Setup – sediment and snow*; library files in `examples/Aire_*` |
| 6 Setup of the standard input files, with Cobres | *Standard Version* |
| 7 Initial conditions and hotstart | *Initial conditions*, `Hotstart.md`, Data Requirements 7 |
| 8 Lakes and reservoirs | *SHETRAN-Reservoir User Guide*, the three example models |
| 9 Calibration | *Producing a good hydrological simulation*, Data Requirements 6 |
| 10 Windows GUI (version of 2012) | *Shetran windows Userguide*, *worked example* and *Create dem and mask*, complete with screenshots. A warning box at the start: describes old programs that are not part of this repository |
| A Soil and aquifer properties | Data Requirements A |
| B Vegetation properties | Data Requirements B |

## manual_theory — "Equations and Algorithms"

| Chapter | Source |
|:--|:--|
| 1 Introduction | Water flow 1 |
| 2 Frame: elements, order of execution, timestep | Water flow 2 |
| 3 Interception and evapotranspiration | Water flow 3, Data Requirements C |
| 4 Overland and channel flow | Water flow 4 |
| 5 Variably saturated subsurface | Water flow 5 |
| 6 Snowmelt | Water flow 6 |
| 7 Bank elements | Water flow 7 |
| 8 Sediment transport | Sediment report, own wording; user manual appendix B |
| 9 Contaminant transport | Contaminant chapter, own wording |
| 10 Nitrate | Nitrate paper, own wording; formula doc on plant uptake |
| 11 Reservoir outflow | *SHETRAN-Reservoir Technical Guide* |
| A Symbols | the symbol lists of chapters 8 to 10, one table each, as symbols have several meanings. In chapters 1 to 7 and 11 the symbols are explained below the equations |
| Bibliography | all reference lists, merged |

## manual_developer — "Developer Guide"

| Chapter | Source |
|:--|:--|
| 1 The source code and its documentation | new: modules and folders; what FORD is, how to build the pages (`--ford`, `--docs-only`), which question is answered where |
| 2 Nitrate component | overview from `Nitrate Component MNmod.md`, with the names of the FORD pages |
| 3 Reservoir module | the same from `ZQ module.md` |
| 4 HDF5 output file structure | `format_hdf5.md` |

FORD is the reference for modules, routines, arguments and variables. This manual names the page to look at and repeats
nothing that is there. The other manuals mention FORD in their introduction.

## Not taken over

*V4 User Guide* (replaced by the present user manual); signature and distribution pages of the reports; instructions to double-click old
executables, outside the GUI chapter; code excerpts and argument lists that FORD has; tests of the 2020 reservoir code are shortened to one paragraph.

## Shared building blocks

| Function | Use |
|:--|:--|
| `#code-warning(source: "SMmod.f90")[...]` | Warning box: "Differs from the program". States what the program does |
| `#source-note(<key>)[...]` | Box at the start of a chapter: origin of the text, with citation |
| `#manual-ref("user", "line-SM4")` | Reference to another manual: "User Guide, line SM4" |

`#input-line("SM4")` is the short form for input lines and shows only the code.

The compiler cannot check references between manuals by itself, so `cmake/BuildUserManual.cmake` runs Typst twice.
It first asks every manual for its labels with their numbers (`typst eval`), writes them to `build/manual/links.json`, and then
compiles with this file. A missing target stops the build. The shown section numbers come from the same file and are never
typed. No Python is needed for this, contrary to the first draft of this plan.

| File in `docs/manual_common/` | Contents |
|:--|:--|
| `template.typ` | title page with authors ("SHETRAN Team", after a known person as second author), contents, numbering, table style; `equations: true` numbers block equations by chapter |
| `records.typ` | input lines (from the user manual) |
| `links.typ` | `manual-ref`, `input-line` |
| `boxes.typ` | `code-warning`, `source-note`, `unnumbered` for equations without a number |
| `drawing.typ` | `canvas`, `node`, `note`, `segment`, `arrow` for redrawn figures; no Typst package has to be downloaded |
| `version.typ` | version from `CMakeLists.txt` |
| `references.bib` | BibTeX bibliography of all manuals; reports are entered as `@book` with `series = {Report <number>}` |
| `harvard-newcastle-university.csl` | citation style of Newcastle University (user's choice), as in Zotero; changes are listed at its top |

Write `0~°C` with a tilde, so that number and unit stay together.

## Tables

Rules of the user (2026-12-29):

- A column is centred if all its entries are one "word" (letters, numbers or signs without a space), e.g. symbol, unit, dimension, name, number. Lists of such words count too. Other columns are left-aligned.
- Rows that belong to the same property are joined in the first column (`table.cell(rowspan: n)`), not in the others.
- Lists of symbols below an equation (`#symbols`) are banded in grey and white like tables.
