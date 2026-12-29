# Analysis of the sources

Done on 2026-12-28 at commit `d68ba2a`. The web page lists 16 downloads and all 16 are in `docs/from_webpage/`
(page last modified 25/02/2021).

## Sources

Checksums are the first 12 digits of SHA-256.

| Source (`docs/from_webpage/`) | Pages | Date | Checksum | Condition |
|:--|--:|:--|:--|:--|
| `general/water flow equations.pdf` | 55 | 2008 | `0d8ff0221e67` | Text usable. Many equations are images. 16 figures |
| `general/sediment equations.pdf` | 54 | Oct 1995 | `c3440f282c41` | **Scan without text.** 49 equations, 8 pages of symbols |
| `general/contaminant transport equations.pdf` | 27 | 1995/96 | `b01a138ac969` | **Scan without text.** 30 equations, 6 figures |
| `general/Producing a good hydrological simulation.pdf` | 3 | 2013 | `88e278098af0` | Text only |
| `general/SHETRAN-Res-documentationV1.zip` | – | Jun 2020 | `18aafbc403f3` | User guide and technical guide (docx), three example models |
| `simple/Shetran Standard Version.pdf` | 5 | 2016 | `b4cdb4a0e49a` | |
| `simple/Shetran-easy setup.pdf` | 5 | 2016 | `fe11ee804e50` | Much of it is screenshots |
| `simple/Shetran Easy Setup- sediment and snow.pdf` | 7 | 2016 | `b57cbaa22fc0` | |
| `simple/Shetran Outputs.pdf` | 4 | 2016 | `d61fb655c9b8` | |
| `simple/Shetran HDF5 Outputs.pdf` | 9 | 2016 | `ead23d65e008` | 14 screenshots |
| `simple/Initial conditions in Shetran simulations.pdf` | 2 | 2016 | `ccd2c08075a7` | |
| `complete/SHETRAN V4 User Guide.pdf` | 91 | 2016 | `508169d76401` | V4.4.5, an older edition of the present user manual |
| `complete/SHETRAN V4 Data Requirements.pdf` | 59 | 2008 | `dd8078e33e35` | Says itself "this report needs some work on it"; web page: "Needs updating" |
| `gui_windows/Shetran windows Userguide.pdf` | 5 | 2012 | `9e64ba8c8002` | |
| `gui_windows/Shetran windows worked example.pdf` | 20 | 2012 | `c160a764b734` | 27 images, mostly screenshots |
| `gui_windows/Create dem and mask.pdf` | 3 | 2009/2013 | `a6da8fbbc602` | ArcView 9 |

From the repository: `module_docs/Nitrate Component MNmod.md`, `module_docs/ZQ module.md`,
`formula_docs/Plant uptake of nitrogen (subroutine mnplant).md`; proposed in addition `Hotstart.md` and
`format_hdf5.md`. `publications/birkinshaw-nitrateequations-journalhydrology.pdf` (17 pages) is the only full
description of the nitrate equations.

Six of the "simple" guides belong to a YouTube video each. The links are kept.

## Origin and rights

| Source | Origin | Concern |
|:--|:--|:--|
| Contaminant equations | J. Ewen, chapter 16 of S. T. Trudgill (ed.), *Solute Modelling in Catchment Systems*, 1995; also report WRSRU/TR/9612/75 | Footer "© 1995 John Wiley & Sons Ltd". Cover: "Commercial in Confidence", "should not be used or quoted without permission" |
| Sediment equations | Lukey, Bathurst, Hiley and Ewen, report WRSRU/TR/9510/60.0, October 1995, under contract to UK Nirex Ltd | Every page "Commercial-in-Confidence"; the same sentence on the cover |
| Nitrate paper | S. J. Birkinshaw and J. Ewen, *Journal of Hydrology* 230 (2000) 1–17 | "© 2000 Elsevier Science B.V. All rights reserved" |
| Water flow equations | Newcastle University, based on WRSRU/TR/9510/61.0 and G. Parkin's PhD thesis (1995) | None stated |
| Reservoir guides | EngD project, V1, 30 June 2020; refer to Hughes et al. (2020, "submission pending") | None stated. Find out whether the article has appeared |
| All others | Newcastle University, mostly S. J. Birkinshaw | None stated |

The first two are on the university's public web page. That does not settle whether their text may go into a
GPL-licensed repository. Equations and parameter values can be described in own words with a citation; wording and
figures are the sensitive part. This is an observation from the documents, not legal advice. Decided (D1): own wording with citation.

## Overlaps

| Subject | Sources | Leading text |
|:--|:--|:--|
| Whole user guide | V4 User Guide, `manual_user` | `manual_user`. An automatic comparison (runs of four words, 300 paragraphs) flagged 81 for viewing; the ones viewed are input tables with a new layout or places corrected in V4.7. Nothing found that needs converting; step 3.13 confirms this |
| Output files | Shetran Outputs, user manual 3.1 | user manual, plus the practical advice from the guide |
| HDF5 viewing | HDF5 Outputs, user manual 3, `format_hdf5.md` | user manual; file structure to the developer manual (D3) |
| Initial conditions | Initial conditions, user manual 2.5 (VS03, VS04) and 3.1, `Hotstart.md` | new chapter in the setup manual; input lines stay in the user manual |
| Running a simulation | Standard Version, user manual 1.1, 1.2, 1.5 | user manual; the Cobres walk-through to the setup manual |
| Reservoir (ZQ) | Reservoir user guide and technical guide, `ZQ module.md`, user manual 2.14 ("To be done") | file format: user manual 2.14; procedure: setup; method: theory |
| Penman-Monteith | Water flow 3.2, Data Requirements appendix C | theory |
| Vegetation and soil parameters | Data Requirements appendices A and B, GUI guide (ranges) | setup manual, parameter library |
| Sediment concentration | User manual appendix B, sediment report | theory (as suggested by the user) |
| Nitrate uptake | formula doc, nitrate paper, FORD comments in `MNmod.f90` | theory |

The Data Requirements report refers to 62 different input lines (FR, OC, VS ...). All 62 exist in the present user
manual, so these references can become links.

## Conversion problems

1. **Scans.** OCR (300 dpi) gives good prose, but equations, exponents and symbols are wrong. About 80 equations and
   two symbol lists must be typed from the page images.
2. **Water flow report.** Equations 3.1 to 3.4, 4.2 to 4.10 and 6.12 to 6.16, among others, are images and vanish from
   the extracted text. **Equation 5.13 (spring discharge) is missing in the PDF itself** ("Install Equation Editor and
   double-click here"). It has to come from `VSSPR` in `VSmod.f90` or from Parkin's thesis. There are two equations 6.1.
3. **Old screenshots.** The GUI chapter keeps all of them (D2). Elsewhere, keep those of data and results. Leave out file-dialog and program-window pictures, or replace
   them with text or listings.
4. **References between separate PDFs.** Typst checks labels only within one document. See `structure.md`.
5. **Broken build.** Commit `d68ba2a` renamed `docs/user_manual` to `docs/manual_user`, but
   `cmake/BuildUserManual.cmake:11` still has the old path, so `--manual-only` fails now. Also outdated: `README.md`,
   `COMPILING.md`, `CHANGELOG.md`, the README of the manual and the earlier plan. The manual itself compiles (75 pages).

## Example models

Only the reservoir zip contains models (Upper Cocker, 500 m). Run with the release build on Linux:

| Model | In `examples/`? | Result |
|:--|:--|:--|
| Step 1 Standard | no | Normal completion. Cumulative discharge 14 477 mm, 14 518 mm in the supplied results |
| Step 2 Lakes | no | **Stops with error 0024**: the rundata file names a ZQ file (unit 51) that is not in the zip. Without this entry: normal completion |
| Step 3 Reservoirs | yes, `reservoir-ZQmodule-example` | All input files used are identical (ignoring line ends). Normal completion |

The guide says that step 2 has no reservoir structures, so removing the unit 51 entry agrees with its intention. Steps 1
and 2 are to be added (step 2 of the plan), about 0.8 MB each. The supplied results of steps 2 and 3 stop
long before the end date in their input files, so they are no reference for a comparison.

The guides also use Cobres, Slapton and Aire at Kildwick Bridge; all three are in `examples/`. The Gais Gill data of the
GUI example is not supplied. The Windows programs in the zip (`shetran-prepare-2.2.9.exe`, `start.exe`) were not run.

## Known differences from the code

Found while planning, by reading; not complete. Step 6 checks everything.

| Document | Statement | Code |
|:--|:--|:--|
| Water flow 6.4.1 | Degree-day melt starts at 0 °C | `SMmod.f90:346`: melt is `ddf*(TA - 2)`, so it starts at **2 °C** |
| Water flow 5 | Relative conductivity follows the chosen soil curve | `VSSOIL` replaces it for all soils (already noted in the user manual) |
| Water flow 5.4.8, 5.4.9 | Free drainage and lateral gradient boundaries | Have no effect (already noted in the user manual) |
| Reservoir guide | ZQ column changes at the operation hour H | `ZQmod.f90:341` adds H to the time, so the change comes at 24 − H hours. Same only for H = 12, as in table 1 of the example. Possible code error |
| Reservoir guide | "Discharge is looked up" | No interpolation: the next higher table row is used. Above the table the discharge becomes −999 (`ZQmod.f90:363`) |
| `ZQ module.md` | Code excerpts and line numbers | Outdated: `ZQTable` is now `get_ZQTable_value`, debug files `fort.777` to `779` are no longer written |
| HDF5 Outputs | No HDF5 file on Linux | It is written on Linux (seen in the test runs) |
| Standard Version and others | `sv4.4.5x64.exe`, folder names, `helpmessages` | Now `shetran`, command line options, no such folder |
| Easy setup | Prepare 2.2.9 with separate sediment and snow versions | The library files in `examples/Aire_*` have switches for sediment, snow, banks and solute in one file |
| Nitrate uptake formula | Uses `F_t`; the table defines `F_r` | Typing error. The growth limits 15, 30 and 45 days agree with `MNmod.f90` |
| Nitrate uptake formula | L is the "Total Leaf Area Index", L_max a parameter | The code uses the canopy leaf area index `CLAI`, and L_max is fixed at 2 |
| Nitrate interface | Air temperature `TA` is an input | `MNCONT` overwrites it with 10 °C |

A missing input file is opened as a new, empty file (`FRmod.f90:1922`, `1962`), and the run then stops with "End of file".
Worth a sentence in the setup manual, as the message does not mention a missing file.

## Comparison with FORD

The FORD comments in the source were compared with the four Markdown documents (names of arguments and variables by
script, contents by reading the module and routine headers).

| Document | Covered by FORD? | Consequence |
|:--|:--|:--|
| `Nitrate Component MNmod.md` | **Yes.** All arguments of `MNCONT` are described in the source, and the header of `MNmod` explains the coupling, files and limitations in more detail. The utility routines are described in their own modules | Superfluous. Only a one-page overview with links to the FORD pages |
| `ZQ module.md` | **Yes.** It is a list of code changes from 2020. Header of `ZQmod.f90`, `OCmod2.f90` and git describe the present state | Superfluous. A short paragraph with links |
| `Plant uptake of nitrogen.md` | Yes, header of `MNPLANT`, and closer to the code | Belongs in the theory manual all the same, as its readers do not use FORD. Take the equations from the code |
| `format_hdf5.md` | **Partly.** FORD describes the routines that write the file. The structure as seen by someone reading it, the list of all variables and the advice on reading are not collected there | Keep, in full |

The developer manual is therefore short: how the source is organised, how to build and use the FORD pages, the overviews
above, and the HDF5 file structure. `ford_project.md` still gives version 4.6.4.

Good starting point for step 6: the FORD comments in the source already state most equations as implemented. They were
partly written with AI help (see `CHANGELOG.md`, V4.7.1), so compare with the statements themselves, not only the comments.
