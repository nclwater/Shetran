# Plan: move the SHETRAN user manual from Word to Typst

Goal: replace `docs/user_manual/SHETRAN V4.7 User Guide.doc` with a Typst manual that is split
into sensible files, has working internal references, and is built by the project's build scripts.

| File | Contents |
|:--|:--|
| `README.md` | Status, decisions, how to resume (this file) |
| `steps.md` | The steps in order, each with its own completion check |
| `design.md` | File layout, naming, record function, conversion rules |
| `analysis.md` | What is in the Word file and what goes wrong when converting it |
| `issues.md` | Errors found in the manual's text: to fix, or to decide |
| `prototype/` | Small multi-file manual and build script, both tested; starting point for steps 2 and 7 |
| `tools/inventory.py` | Lists every input-line code per section of the Word manual |
| `tools/extract.py` | Writes a draft Typst file for every section of the Word manual |
| `tools/compare.py` | Compares the words of a converted section with the Word manual (uses `single.typ`) |

## How to resume

1. Read this file and `design.md`. Read `analysis.md` before working on extraction or tables.
2. Run `git status` and `git log --oneline -10`, and compare them with the status table below.
3. Take the first step not marked `done`. Its section in `steps.md` stands on its own.
4. When its check passes, update the status table and add a line to the log.
   Mark a partly finished step `in progress` and write what is left in the log.

Never mark a step `done` if its check failed or was skipped.

## Status

| Step | Title | Status |
|:--|:--|:--|
| 1 | Extract the Word manual | done |
| 2 | Template, record function and pilot section | done |
| 2a | **User approves the look of the pilot** | done, with changes |
| 3.01–3.20 | Convert the sections (checklist in `steps.md`) | done |
| 4 | Internal references | done |
| 5 | Full check against the Word manual | done |
| 6 | Fix obvious text errors | done |
| 7 | Build scripts and CMake target | done on Linux; `build.bat` to be tested by the user |
| 8 | Readme and other project documents | done |
| 9 | Hand over for removal of the Word manual, clean up | waiting for the user |

## Decisions (user, 2026-12-28)

| Topic | Decision |
|:--|:--|
| Input-format tables | Structured records: one function call per input line, every line code a link target |
| Errors in the text | Fix obvious ones, in commits separate from the conversion. Log technical doubts in `issues.md` for the user and Steve Birkinshaw |
| Word manual | To be removed once the Typst version is checked. **The user deletes the `.doc` personally**; never delete it |
| PDF | Build only, never committed; attached to releases |
| Page layout | Landscape for 2.2–2.12, as in Word; portrait elsewhere |
| Tables | Light grey on every second row with lines in between; cells centred vertically; title rows and the columns "Code", "Format", "Default value", "Repeat count" and "Data only required if" centred |
| Manual against code | Checked afterwards, not during the conversion |
| Version | Taken from `project(SHETRAN VERSION ...)` in `CMakeLists.txt`; commit id shown on the title page |

Defaults chosen in planning, open to change:

- Script options `--manual` (after a build) and `--manual-only` (no Fortran compile), like
  `--ford` and `--docs-only`. `--docs-only` keeps its present meaning. CMake: `ENABLE_USER_MANUAL`.
- Output: `build/manual/shetran_user_guide.pdf`. `build/` is already ignored by git.
- One CMake script, `cmake/BuildUserManual.cmake`, builds the PDF for `build.sh`, `build.bat` and the CMake target.
- Only fonts built into Typst, so Windows and Linux give the same PDF.

## Rules

- The Word file is the source for all wording. `test.typ` comes from an older version: do not copy from it.
- Do not edit the Word file. If its checksum differs from the one in `analysis.md`, see step 1.
- Work on the branch `manual_to_typst`. Commit after each finished step (approved by the user). Do not push.
- Do not touch other untracked files in the repository. Those in `docs/user_manual/` are handled in step 9.

## Log

| Date | Step | Note |
|:--|:--|:--|
| 2026-12-28 | – | Analysis, prototype and plan written. No manual files changed. |
| 2026-12-28 | – | Plan changed at the user's request: landscape, version and commit id, user deletes the `.doc`. Prototype updated and tested. |
| 2026-12-28 | 1 | `CMakeLists.txt` raised to 4.7.5.0, as approved. 297 input lines extracted, both text boxes present. `compare.py` finds a deliberately deleted line. |
| 2026-12-28 | 2 | 2.2 Frame (3.03) and 2.8 Sediment (3.10) converted. No words missing against Word; the extra words in 2.2 are the labels of the redrawn figure and two table headings. All other sections are stubs marked "Not converted yet". |
| 2026-12-28 | 2a | User asked for a larger Figure 2.1 with clear labels, banded tables and vertical centring. Done; further rows of an input line are now `row()` inside `record()`. |
| 2026-12-28 | 3 | All sections converted. `compare.py`: nothing missing except typed heading numbers and a stray "NY" in SM11, which repeats the repeat count. Added words are new table headings, `°C` for "oC", and INTYPE repeated for its real-variable cases. The 297 input lines are in Word's order. Names and descriptions compared with the Word pages; word order checked in chapters 1 and 3, 2.13 and Appendix A. Strict compile (no missing link targets): 73 pages in the final version, all looked at. |
| 2026-12-28 | 4 | Links for all codes, tables, figures, sections and appendices, compared with the numbers Word shows. Plain text on purpose: FR40, FR42 (removed lines) and UZ21 (no such line). |
| 2026-12-28 | 5 | 297 distinct input lines, 9 tables and 11 figures numbered as in Word, same contents list, landscape exactly 2.2 to 2.12. No unexplained word differences. Links are checked by the compiler; the PDF was not clicked through by hand. |
| 2026-12-28 | 6 | All items under "Fix" in `issues.md` corrected. `compare.py` now reports these corrections as differences. |
| 2026-12-28 | 7 | Tested in a separate clone: `--manual-only` from another folder, `--manual` after a full gfortran build, `--docs-only`, missing typst (clear error, exit 1), version, commit and `-dirty` on the title page, CMake target `user_manual`. `build.bat` was only read through. |
| 2026-12-28 | 8 | README, COMPILING, CHANGELOG ("Unreleased", as V4.7.5 is already tagged) and `docs/user_manual/README.md` written; its examples compile. Windows commands not run. |
| 2026-12-28 | 9 | Word file has the same checksum as in step 1. User told that it can go; asked about the old files and this folder. |
| 2026-12-28 | – | User asked for centred title rows and Format/Default value columns: done. Length checked again (Word 102 pages, Typst 73) by comparing the full text of both PDFs: nothing missing; the difference is layout. Table in 1.3 had its first data row styled as a title: corrected. |
| 2026-12-28 | – | Repeat count and condition columns centred. Two bad breaks fixed in `records.typ`: ET8's condition was cut by a page break, and comparisons such as "NLF > 0" wrapped in the middle. |
| 2026-12-28 | – | Code column centred. Each variable of an input line has its own row with a fine line; code, repeat count, condition and note are joined beside them (`records.typ`; the section files did not need changing for this). |
| 2026-12-28 | – | Whole manual compared with the Fortran source. Clear differences corrected; the evidence, possible code errors and open questions are in `code_check.md`. Line VS13 removed (the program does not read it), link lists added to VS17 and VS18. |
| 2026-12-28 | – | On the user's decision: comments on possible code errors 1 to 3 in VS05, VS14, VS17, Table 2.2 and MNP11, and in `VSmod.f90` for the first. New section 2.14 for the files of units 45, 46, 47, 51 and 52, each marked "To be done" in bold red. |
