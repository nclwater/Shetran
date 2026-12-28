# Steps

## 1. Shared files and build

- Move `template.typ` and `records.typ` to `docs/manual_common/`; the title "SHETRAN Standard Version" stays a parameter.
  Add equation numbering per chapter, a bibliography, and the boxes of `structure.md`.
- Create `main.typ`, `summary.typ` and `chapters/` for each new manual.
- `cmake/BuildUserManual.cmake`: build all manuals into `build/manual/`; repair the path broken by the renaming.
  Options and the target name `user_manual` stay as they are.
- Pilot: section 6.4 of the water flow report (images as equations, a figure, a warning box for the 2 °C threshold).

**Check:** `./build.sh --manual-only` builds all PDFs. The user manual has 75 pages as before, and its text (`pdftotext`)
is unchanged. A wrong `manual-ref` stops the build. **The user approves the look of the pilot.**

## 2. Example models

- `examples/reservoir-step1-standard/` and `examples/reservoir-step2-lakes/`, laid out like the others (`model/`,
  `prepare_files/`, `Readme.md`). No supplied output, no programs.
- Step 2: remove the unit 51 entry and say so in the Readme. Keep the `_changes` files; they document the edits.
- Add both to the lists in `examples/_methods/settings.py`.

**Check:** both run through `setup_results_check.py` with exit code 0; `check_results_consistency.py` finds no difference
in a second run; `git status` shows only the intended files.

## 3. Conversion

One source at a time, content unchanged apart from what D1 requires. Each goes to its final manual at once, still as a
separate file. After each: compile, compare every page with the source, fill in `coverage.md`.

| No. | Source | Main difficulty |
|:--|:--|:--|
| 3.01 | Water flow 1 to 4 | equations as images, figures to redraw |
| 3.02 | Water flow 5 to 8 | equation 5.13 missing |
| 3.03 | Sediment report 1 and 2 | scan; own wording |
| 3.04 | Sediment report 3 to 6 | scan, longest list of symbols; own wording |
| 3.05 | Contaminant chapter | scan, long equations 15 to 30; own wording |
| 3.06 | Nitrate paper, formula doc | own wording |
| 3.07 | Data Requirements 1 to 9 | 62 different input lines to link |
| 3.08 | Data Requirements A to C | large tables of values, soil triangle |
| 3.09 | Reservoir user guide and technical guide | |
| 3.10 | Standard Version, Easy Setup, Sediment and Snow | outdated program names |
| 3.11 | Outputs, HDF5 Outputs, Initial conditions, `Hotstart.md` | |
| 3.12 | GUI documents and Create dem and mask, complete; Producing a good simulation | 27 images to extract and name |
| 3.13 | `module_docs`, `format_hdf5.md`; confirm that the V4 User Guide holds nothing new | leave out what FORD has |

**Check for each:** compiles without warnings; number of equations, tables and figures agrees with the source or the
difference is explained in `coverage.md`; every equation compared as image beside image; every table value compared.

## 4. Review of the conversion by a different agent

For each manual, start a new agent that did not take part in the conversion. It gets the source files, the Typst files
and the task below, but not the converter's notes or conclusions:

> Compare the Typst text with the source, page by page. Render both to images for equations and tables. Report every
> missing, added or changed statement, wrong sign, exponent, subscript, unit, table value, figure or citation, with
> source page and Typst file and line. Report what you did not check. Do not change any file.
> For the contaminant, sediment and nitrate chapters the wording must differ from the source: compare the content, and
> also report sentences that are copied or nearly so.

The report goes unedited into `review_<manual>.md`. The converting agent corrects each finding or gives a reason for
not doing so. Corrections to equations and tables are looked at again by the reviewer.

**Check:** every finding has an answer; no equation or table of values is left unreviewed.

## 5. Sorting and merging

Move and join the texts as in `structure.md`: one account of each subject, references in the other places. Merge the
bibliographies. Move appendix B of the user manual. Even out headings, terms and symbols within each manual.

**Check:** every row of `coverage.md` has a place in a manual or a reason for leaving it out; builds with all links;
no paragraph occurs twice (comparison of word sequences across all manuals).

## 6. Check against the code

- Theory: compare every equation, constant, limit and option with the statements in the source.
- Setup and user manual: input lines, units, defaults, file names, output; run the commands and the examples shown.
- Record each result in `code_check.md`: agrees, differs (with file and line), or not found in the code.
- Add warning boxes for marked differences; correct small ones. Equation numbers of the reports are kept in the
  source note, so that comments in the code that refer to them can still be followed.
- The reference is V4.7.5. The source on this branch differs from the tag only in a comment and small changes to the error output.
  The check after the merge of `time_step_refactor` is a separate work package; `code_check.md` is its starting point.

**Check:** `code_check.md` has a line for every numbered equation; every warning box has an entry with evidence.

## 7. Review of the finished manuals by a different agent

A new agent, again without the earlier notes, takes each warning box and at least a third of the "agrees" entries,
chosen by itself, and checks them against the source code. It also reads each manual once from start to end for
contradictions, repeated text and broken references. Report and answers as in step 4. If one of the "agrees" entries
turns out wrong, the whole chapter is checked again.

## 8. Project documents and hand over

`README.md`, `COMPILING.md`, `CHANGELOG.md` (also its link to `ZQ module.md`), a README for editing the manuals. Give the
user the list of possible code errors. Ask before deleting `module_docs/`, `formula_docs/`, `Hotstart.md`,
`format_hdf5.md` or anything in `from_webpage/`, which is not in git, so deletion there is permanent.

**Check:** all manuals build from a fresh clone; no file links to a removed one; every page of every PDF looked at.
`build.bat` can only be tested by the user on Windows.
