# Plan: bring all SHETRAN documentation into Typst manuals

Goal: convert the documents from the SHETRAN web page, `docs/module_docs/` and `docs/formula_docs/` to Typst,
sort them together with the existing user manual into a small set of manuals, merge what is said twice, and
check everything against the code. **The code has primacy**: where a document differs markedly from it, the
manual carries a warning box.

| File | Contents |
|:--|:--|
| `README.md` | Status, decisions, rules, how to resume (this file) |
| `analysis.md` | What each source contains, its origin, its problems, overlaps; example models; known differences from the code |
| `structure.md` | Chapters of each manual, and where every source goes |
| `steps.md` | The steps in order, each with its own completion check |

Created while working: `code_check.md` (every difference found, with evidence), `review_<manual>.md` (reports of
the reviewing agent), `review_answers.md` (what was done about each finding), `coverage.md` (where each section of each source went).

The earlier conversion of the Word user manual is documented in `docs/typst_conversion_user_manual/`. Its rules for
records, labels and tables (`design.md`) stay valid here.

## How to resume

1. Read this file and `structure.md`; read the entry of the source you are working on in `analysis.md`.
2. Compare `git status` and `git log --oneline -10` with the status table.
3. Take the first step not marked `done`. When its check passes, update the table and add a line to the log.
   Never mark a step `done` if its check failed or was skipped.

## Status

| Step | Title | Status |
|:--|:--|:--|
| 0 | Analysis and plan | done |
| 0a | User decides the open questions | done |
| 1 | Shared template, warning and source boxes, build for several manuals | done |
| 2 | Add the two missing example models | done |
| 3 | Convert the sources (3.01 to 3.13) | done |
| 4 | Review of the conversion by a different agent | done |
| 5 | Sort into the manuals, merge duplicates | done |
| 6 | Check against the code, warning boxes | done |
| 7 | Review of the finished manuals by a different agent | done |
| 8 | Project documents, clean up, hand over | open: the user decides about deleting the old documents and tests `build.bat` on Windows |

## Decisions (user, 2026-12-28)

| No. | Topic | Decision |
|:--|:--|:--|
| D1 | Sources under someone else's copyright (contaminant chapter, sediment report, nitrate paper) | **Own wording with full citation.** Equations, parameters and symbols are kept; figures redrawn or left out |
| D2 | Windows GUI and ArcView documents | **Convert completely**, with screenshots, as a chapter marked as describing the 2012 version |
| D3 | Text about source code | **Fourth manual, `manual_developer`.** It names the FORD in-code documentation explicitly and does not repeat it. Result of the comparison with FORD: `analysis.md`, "Comparison with FORD" |
| D4 | Code to check against | **V4.7.5**, i.e. the current branch. The check after the merge of `time_step_refactor` is a separate work package and not part of this plan |
| D5 | Citations (added after the pilot) | BibTeX file and the citation style **Harvard (Newcastle University)**, as in Zotero |

Defaults chosen in planning, open to change:

- Each manual is one PDF with its own title page; the individual documents become chapters of it.
- Shared Typst files move to `docs/manual_common/`.
- `docs/Hotstart.md` and `docs/format_hdf5.md` are included too, as they cover the same subjects.
- Commit after each finished step on the branch `manual_to_typst`; do not push.
- `docs/from_webpage/` (36 MB) stays out of git. `analysis.md` lists checksums, so the files can be identified.
- Markdown originals are deleted only in step 8 and only after the user agrees.

## Rules

- Never copy an equation from OCR or PDF text. Type it while looking at the page image, then compare the rendered
  result with the page.
- Conversion (step 3) does not change content. Doubts go to `code_check.md`, corrections follow in step 6.
- The three sources of D1 are the exception: no sentence is copied, but every statement, equation and value must be there.
- Every chapter based on a report or publication starts with a source box (author, title, number, year, link).
- A **warning box** is for a marked difference: a different equation, threshold, unit or default, an option without
  effect, or a program that no longer exists. Small things (file name, version number, typing error) are just corrected.
- No Fortran code is changed. Possible code errors go to `code_check.md` for the user and Steve Birkinshaw.
- Do not touch other untracked files in the repository.

## Log

| Date | Step | Note |
|:--|:--|:--|
| 2026-12-28 | 0 | All sources read or viewed; the two scans only by OCR and page overview. Reservoir models run in a temporary folder. No manual, example or source file changed. |
| 2026-12-28 | 0a | User decided D1 to D4. Module and formula documents compared with the FORD comments at the user's request; `structure.md` and `steps.md` adapted. |
| 2026-12-28 | 1 | Files, skeletons of the new manuals and build finished; chapter 6 of the theory manual converted completely as the pilot. User manual: 75 pages, text unchanged. A wrong `manual-ref` stops the build. Links are checked by Typst itself instead of a Python script. The user approved the look. |
| 2026-12-28 | 2 | Done before the approval in step 1, as it does not depend on it. Both models: normal completion (105 s each), no difference in a second run. Scripts need the conda environment `shetran` (pandas, h5py). |
| 2026-12-28 | 3 | All sources converted; what went where is in `coverage.md`, doubts are in `code_check.md`. Equations and tables compared with the page images; tables of the library file and of the HDF5 variables compared by script. Build without warnings: user 82, setup 75, theory 85, developer 14 pages. |
| 2026-12-28 | 4 | One new agent per manual. 95 findings, 8 of them errors (unit in table 2.2, a wrong citation, the HDF5 chapter); all answered in `review_answers.md`. The reviewers looked at the corrections again. No equation was wrong. |
| 2026-12-28 | 5 | Changes are listed at the end of `coverage.md`. Repetitions searched by word sequences (12 words and more) in all four PDFs: only titles, input lines, table texts and short parallel instructions remain. |
| 2026-12-29 | 6 | 173 equations and the setup, user and developer items are in `code_check.md`; a script confirmed that no numbered equation is missing. 18 warning boxes, each with evidence. 17 possible code errors listed. The user's wishes for the layout (centred columns, joined rows, banded symbol lists, authors) are done; rules in `structure.md`. |
| 2026-12-29 | 7 | `review_final.md`: 34 findings (9 errors), corrected except one question to the user (CM17). As some "agrees" entries were wrong, the reviewer then checked all entries of chapters 3, 7, 8, 9 and 10 and looked at the corrections: 7 more points, among them that water from springs is lost. Now 20 warning boxes. Another session of the user sent further findings, which were checked and added. |
| 2026-12-29 | 8 | README, COMPILING, CHANGELOG and `docs/manual_common/README.md` written. All four manuals build from a fresh clone: user 83, setup 75, theory 90, developer 15 pages. All pages looked at, most of them as small overviews. Nothing deleted. |
| 2026-12-29 | after 8 | Rest of the check: CM17 solved (2 · DBS, a possible code error); FR, ET, OC, SM, SY and BK lines read against their READ statements; setup manual compared with all its sources; nitrate tests with the paper; all 154 entries of the bibliography with the reference lists of the sources and, where listed there, with CrossRef. Corrected: CM17, names of two files of SHETRAN-Prepare, title of Ma et al. (1999); order of the tables added at ET14. |
